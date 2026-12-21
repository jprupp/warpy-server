-- | The pieces of an answer ('Pieces'): how 'openPieces' reads them, and
-- how the server writes them.
module PiecesSpec (spec) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Exception (ErrorCall (..), finally, throwIO, try)
import Control.Monad (forM_, when)
import Data.ByteString.Lazy qualified as L
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Text qualified as T
import Network.HTTP.Client qualified as H
import Network.HTTP.Types (status200)
import Network.Wai.Handler.Warp qualified as Warp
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
pullAll :: IO (Maybe L.ByteString) -> (L.ByteString -> IO ()) -> IO ()
pullAll pull out = pull >>= maybe (return ()) (\b -> out b >> pullAll pull out)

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

spec :: Spec
spec = around_ (\run -> timeout 10000000 run >>= maybe (expectationFailure "hung") return) $
  describe "an answer in pieces" $ do
    it "has the bytes of its pieces, in order" $ do
      given (pieces 3 []) `shouldReturn` []
      given (pieces 3 [plain "a"]) `shouldReturn` ["a"]
      given (pieces 3 (map plain ["a", "", "bc", "d"])) `shouldReturn` ["a", "", "bc", "d"]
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
    it "throws what a piece throws, once the pieces before it are given" $ do
      (pull, _) <- openPieces (pieces 2 [plain "[1", plain "2", broken, plain "3"])
      a <- pull
      b <- pull
      r <- try pull
      (a, b) `shouldBe` (Just "[1", Just "2")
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
