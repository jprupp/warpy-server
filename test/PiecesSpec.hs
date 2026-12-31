{-# LANGUAGE CPP #-}

-- | The pieces of an answer ('Pieces'): how 'openPieces' reads them, and
-- how the server writes them.
module PiecesSpec (spec) where

import Control.Concurrent.Async (withAsync)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar, tryTakeMVar)
import Control.Exception (ErrorCall (..), bracket, finally, mask_, onException, throwIO, try)
import Control.Monad (forM_, when)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as L
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Maybe (isNothing)
import Data.Text qualified as T
import Network.HTTP.Client qualified as H
import Network.HTTP.Types (hAcceptEncoding, status200)
import Network.Socket qualified as S
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai.Handler.Warp.Internal qualified as WarpI
import Numeric (readHex)
import System.Timeout (timeout)
import Test.Hspec
import Toy
import Warpy
import Warpy.Server

-- | Pieces of no bytes around them, read so many at once.
pieces :: Int -> [IO (Maybe L.ByteString)] -> Pieces
pieces = Pieces mempty mempty mempty

-- | A piece of these bytes.
plain :: L.ByteString -> IO (Maybe L.ByteString)
plain = return . Just

-- | A piece that fails.
broken :: IO (Maybe L.ByteString)
broken = throwIO (ErrorCall "gone")

-- | Every piece that 'openPieces' gives, each handed to the action, until
-- the end.
pullAll :: IO (Maybe PieceRead) -> (L.ByteString -> IO ()) -> IO ()
pullAll pull out = pull >>= maybe (return ()) (\p -> out p.bytes >> pullAll pull out)

-- | The pieces that 'openPieces' gives, in order.
given :: Pieces -> IO [L.ByteString]
given ps = do
  (pull, _) <- openPieces ps
  seen <- newIORef []
  pullAll pull (\b -> atomicModifyIORef' seen (\bs -> (b : bs, ())))
  reverse <$> readIORef seen

-- | The body that the server sends for these pieces, and for the next
-- ones, through the same route.
withServed :: ((Pieces -> IO L.ByteString) -> IO a) -> IO a
withServed act = do
  current <- newIORef (pieces 1 [])
  let reply () = (\ps -> Outgoing status200 [] (InPieces ps)) <$> readIORef current
  case application (defaultSettings toyInfo toyErrors) [serveReply bestItem reply] of
    Left ps -> fail (T.unpack (T.unlines ps))
    Right app -> Warp.testWithApplication (return app) $ \port -> do
      mgr <- H.newManager H.defaultManagerSettings
      req <- H.parseRequest ("http://127.0.0.1:" <> show port <> "/item/best")
      act $ \ps -> atomicModifyIORef' current (const (ps, ())) >> H.responseBody <$> H.httpLbs req mgr

-- | What the server hands to the socket for an answer of these pieces, one
-- string a send. The pieces are given an action that waits for the next
-- send: the first call for the first, and so on.
sends :: (IO () -> Pieces) -> IO [B.ByteString]
sends ps = sendsOf (Outgoing status200 [] . InPieces . ps)

-- | Wrap an accepted socket, supplying the connection context required by Warp 3.5.
connectionFor :: S.Socket -> IO WarpI.Connection
#if MIN_VERSION_warp(3,5,0)
connectionFor client = do
  fresh <- WarpI.newConnContext Warp.defaultSettings
  WarpI.socketConnection Warp.defaultSettings fresh client
#else
connectionFor client = WarpI.socketConnection Warp.defaultSettings client
#endif

-- | 'sends' of any answer, to a client that reads no compressed one.
sendsOf :: (IO () -> Outgoing) -> IO [B.ByteString]
sendsOf answer = do
  sent <- newIORef []
  gone <- newChan
  let reply () = return (answer (readChan gone))
      noted sock = do
        (client, from) <- S.accept sock
        conn <- connectionFor client
        let handOver b = do
              -- a copy, forced now: the server writes the next send into the same buffer
              let !bytes' = B.copy b
              atomicModifyIORef' sent (\bs -> (bytes' : bs, ()))
              WarpI.connSendAll conn b
              writeChan gone ()
        return (conn {WarpI.connSendAll = handOver}, from)
  app <-
    either
      (fail . T.unpack . T.unlines)
      return
      (application (defaultSettings toyInfo toyErrors) [serveReply bestItem reply])
  bracket Warp.openFreePort (S.close . snd) $ \(port, sock) ->
    withAsync (WarpI.runSettingsConnection Warp.defaultSettings (noted sock) app) $ \_ -> do
      mgr <- H.newManager H.defaultManagerSettings
      req <- H.parseRequest ("http://127.0.0.1:" <> show port <> "/item/best")
      -- an empty header: the client asks for no compression
      answered <- timeout 10000000 (H.httpLbs req {H.requestHeaders = [(hAcceptEncoding, "")]} mgr)
      when (isNothing answered) (fail "a piece waits for a send that is not made")
      reverse <$> readIORef sent

-- | The body in a send of a chunked answer: its chunks, without their
-- lengths and without the head.
bodyIn :: B.ByteString -> B.ByteString
bodyIn sent = chunks (if "HTTP/" `B.isPrefixOf` sent then B.drop 4 (snd (B.breakSubstring "\r\n\r\n" sent)) else sent)
  where
    chunks b = case readHex (C.unpack size) of
      [(n, "")] | n > 0 -> B.take n (B.drop 2 rest) <> chunks (B.drop (n + 4) rest)
      _ -> ""
      where
        (size, rest) = C.break (== '\r') b

spec :: Spec
spec = around_ (\run -> timeout 10000000 run >>= maybe (expectationFailure "hung") return) $
  describe "an answer in pieces" $ do
    it "has the bytes of its pieces, in order" $ do
      given (pieces 3 []) `shouldReturn` []
      given (pieces 3 [plain "a"]) `shouldReturn` ["a"]
      given (pieces 3 (map plain ["a", "", "bc", "d"])) `shouldReturn` ["a", "", "bc", "d"]
    it "tells the last piece of its list from the others" $ do
      let finals ps = do
            (pull, _) <- openPieces ps
            let go = pull >>= maybe (return []) (\p -> (p.final :) <$> go)
            go
      finals (pieces 3 [plain "a"]) `shouldReturn` [True]
      forM_ [1, 2, 9] $ \n ->
        finals (pieces n (map plain ["a", "b", "", "c"])) `shouldReturn` [False, False, False, True]
      -- an action that ends the body is not known to before it runs
      finals (pieces 2 [plain "a", return Nothing, plain "b"]) `shouldReturn` [False]
    it "ends the body where a piece gives nothing" $
      given (pieces 2 [plain "a", return Nothing, plain "b", plain "c"]) `shouldReturn` ["a"]
    it "has the same bytes when its pieces take turns to finish" $ do
      -- the last piece is done first: the others wait for it
      lastDone <- newEmptyMVar
      let waiting b = readMVar lastDone >> plain b
          ps = [plain "a", waiting "b", waiting "", waiting "cd", plain "e" <* putMVar lastDone ()]
      given (pieces 4 ps) `shouldReturn` ["a", "b", "", "cd", "e"]
    it "writes the separator only between pieces that are not empty" $ withServed $ \answer -> do
      let around' ps = (pieces 2 ps) {before = "[", between = ",", after = "]"}
          cases =
            [ ([], "[]"),
              ([plain "a"], "[a]"),
              ([plain "a", plain "b", plain "c"], "[a,b,c]"),
              (map plain ["", "a", "", "", "b", ""], "[a,b]"),
              (map plain ["", ""], "[]"),
              ([plain "a", return Nothing, plain "b"], "[a]")
            ]
      forM_ cases $ \(ps, expected) -> answer (around' ps) `shouldReturn` expected
    it "is sent with its head and its end in one packet if it is one piece" $ do
      let listed n ps = (pieces n ps) {before = "[", between = ",", after = "]"}
      forM_ [([], "[]"), ([plain ""], "[]"), ([plain "a"], "[a]")] $ \(ps, whole) -> do
        got <- sends (\_ -> listed 4 ps)
        map bodyIn got `shouldBe` [whole]
        got `shouldSatisfy` all ("HTTP/1.1 200" `B.isPrefixOf`)
        got `shouldSatisfy` all ("0\r\n\r\n" `B.isSuffixOf`)
    it "is sent piece by piece, each before the next is there" $ do
      -- a piece after the first is made only once the one before is sent
      let listed ps = (pieces 1 ps) {before = "[", between = ",", after = "]"}
      got <- sends $ \waitSent -> listed [plain "a", waitSent >> plain "b", waitSent >> plain "c"]
      map bodyIn got `shouldBe` ["[a", ",b", ",c]"]
    it "sends the head at once when its first piece is empty, and nothing for the empty ones after" $ do
      let listed ps = (pieces 1 ps) {before = "[", between = ",", after = "]"}
      got <- sends $ \waitSent -> listed [plain "", waitSent >> plain "", plain "a", waitSent >> plain "", plain ""]
      map bodyIn got `shouldBe` ["[", "a", "]"]
    it "is in no more sends than its length needs" $ do
      -- a list of so many bytes: its items have 97, two quotes and a comma
      let items size = replicate (size `div` 100) (T.replicate 97 "a")
          listed = (jsonList (aeson "Letters" string)).send
          sizes = [100, 14000, 26000, 50000]
          -- the head goes with the first 14 kB, a longer chunk goes alone,
          -- and the end of a chunked body follows it
          counts = [1, 1, 3, 3]
      whole <- mapM (\size -> length <$> sendsOf (\_ -> listed (streamOf (items size)))) sizes
      whole `shouldBe` counts
      paged <- mapM (\size -> length <$> sendsOf (\_ -> listed (stream (replicate 3 (return (items size)))))) sizes
      paged `shouldBe` map (3 *) counts
    it "throws what a piece throws, once the pieces before it are given" $ do
      (pull, _) <- openPieces (pieces 2 [plain "[1", plain "2", broken, plain "3"])
      a <- pull
      b <- pull
      r <- try pull
      (a, b) `shouldBe` (Just (PieceRead "[1" False), Just (PieceRead "2" False))
      either (\(ErrorCall e) -> e) (const "") r `shouldBe` "gone"
    it "reads as many pieces at once as it is told, and no more" $
      forM_ [1, 3] $ \n -> do
        now <- newIORef (0 :: Int)
        most <- newIORef 0
        -- the first piece is read alone; the others come in groups of n, and
        -- a piece waits until its whole group has started, so n are open
        -- together if the reader allows n
        counts <- mapM (const (newIORef (0 :: Int))) [0 .. 9 :: Int]
        gates <- mapM (const newEmptyMVar) [0 .. 9 :: Int]
        let busy 0 = plain "x"
            busy i = do
              k <- atomicModifyIORef' now (\c -> (c + 1, c + 1))
              atomicModifyIORef' most (\m -> (max m k, ()))
              let g = (i - 1) `div` n
                  size = min n (9 - (g * n))
              started <- atomicModifyIORef' (counts !! g) (\c -> (c + 1, c + 1))
              when (started == size) (putMVar (gates !! g) ())
              readMVar (gates !! g)
              atomicModifyIORef' now (\c -> (c - 1, ()))
              plain "x"
        (pull, _) <- openPieces (pieces n (map busy [0 .. 9]))
        pullAll pull (const (return ()))
        readIORef most `shouldReturn` n
    it "reads no further ahead than it is told, of the piece that it writes" $ do
      let n = 2
      taken <- newIORef (0 :: Int)
      -- each piece notes how many have been given when it starts
      starts <- newIORef []
      let reading i = do
            t <- readIORef taken
            atomicModifyIORef' starts (\s -> ((i, t) : s, ()))
            plain "x"
      (pull, _) <- openPieces (pieces n (map reading [1 .. 8 :: Int]))
      pullAll pull (\_ -> atomicModifyIORef' taken (\t -> (t + 1, ())))
      seen <- readIORef starts
      length seen `shouldBe` 8
      -- piece i starts once the ones before the n that are ahead of it are given
      forM_ seen $ \(i, t) -> t `shouldSatisfy` (>= i - 1 - n)
    it "cancels the reads that are still running when it is stopped" $ do
      started <- newEmptyMVar
      blocker <- newEmptyMVar
      cancelled <- newEmptyMVar
      finished <- newIORef False
      let slow = do
            putMVar started ()
            (takeMVar blocker >> atomicModifyIORef' finished (const (True, ()))) `finally` putMVar cancelled ()
            plain "late"
      (pull, stop) <- openPieces (pieces 3 [plain "a", broken, slow])
      _ <- pull
      r <- try pull
      either (\(ErrorCall e) -> e) (const "") r `shouldBe` "gone"
      takeMVar started
      stop
      takeMVar cancelled
      readIORef finished `shouldReturn` False
    it "cancels the read that it waited for, if it is stopped after its thread was" $ do
      started <- newEmptyMVar
      blocker <- newEmptyMVar
      cancelled <- newEmptyMVar
      let slow = do
            putMVar started ()
            takeMVar blocker `onException` putMVar cancelled ()
            plain "late"
      (pull, stop) <- openPieces (pieces 3 [plain "a", slow])
      _ <- pull
      -- masked, the thread is stopped only where it waits for the piece
      withAsync (mask_ pull) $ \_ -> takeMVar started
      stop
      stopped <- tryTakeMVar cancelled
      putMVar blocker ()
      stopped `shouldBe` Just ()
