module ServerSpec (spec) where

import Control.Concurrent (myThreadId)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket, throwIO)
import Control.Monad (forM_, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as L
import Data.Bytewise.Json qualified as A
import Data.Bytewise.Json.KeyMap qualified as KM
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import Network.HTTP.Client qualified as H
import Network.HTTP.Types
import Network.Socket qualified as S
import Network.Socket.ByteString qualified as SB
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai.Handler.WarpTLS qualified as WarpTLS
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO.Unsafe (unsafePerformIO)
import System.Mem (performMajorGC)
import System.Timeout (timeout)
import Test.Hspec
import Toy
import ToyServer
import Warpy
import Warpy.Cors qualified as Cors
import Warpy.Server
import Warpy.Server.Upgrade (isWebSocketsReq)

-- | The toy application with settings, or a failed test.
toyApp :: (Settings ToyError () () -> Settings ToyError () ()) -> State -> IO Wai.Application
toyApp change st = case application (change (defaultSettings toyInfo toyErrors)) (routes Main st) of
  Left ps -> fail (T.unpack (T.unlines ps))
  Right app -> return app

-- | Run the toy server on a port of the loopback, and a client of it.
withToy :: (Settings ToyError () () -> Settings ToyError () ()) -> (State -> Int -> Client ToyError -> IO a) -> IO a
withToy change act = do
  st <- newState
  app <- toyApp change st
  Warp.testWithApplication (return app) $ \port -> do
    c <- newClient toyErrors defaultTransportSettings ("http://127.0.0.1:" <> T.pack (show port) <> "/")
    either (fail . T.unpack) (act st port) c

-- | Run the toy server over TLS, with the certificate of the tests for
-- localhost, on a port of the loopback, and an action with the port.
withToyTls :: (Int -> IO a) -> IO a
withToyTls act = do
  app <- newState >>= toyApp id
  let tls = WarpTLS.tlsSettings "test/data/test-server.pem" "test/data/test-server-key.pem"
  bracket open S.close $ \sock -> do
    port <- S.socketPort sock
    withAsync (WarpTLS.runTLSSocket tls Warp.defaultSettings sock app) (\_ -> act (fromIntegral port))
  where
    open = do
      sock <- S.socket S.AF_INET S.Stream S.defaultProtocol
      S.bind sock (S.SockAddrInet 0 (S.tupleToHostAddress (127, 0, 0, 1)))
      S.listen sock 16
      return sock

-- | A client of the toy API with settings, at a base URL.
clientWith :: TransportSettings -> Text -> IO (Client ToyError)
clientWith settings url = newClient toyErrors settings url >>= either (fail . T.unpack) return

-- | Whether a call failed with nothing sent.
unreachable :: Either (Failure e) a -> Bool
unreachable = \case
  Left (Unreachable _) -> True
  _ -> False

-- | A request as it is, for what the client does not show: statuses,
-- headers, exact bodies.
raw :: Int -> Method -> ByteString -> RequestHeaders -> L.ByteString -> IO (H.Response L.ByteString)
raw port m target hs b = do
  mgr <- H.newManager H.defaultManagerSettings
  req <- H.parseRequest ("http://127.0.0.1:" <> show port <> C.unpack target)
  H.httpLbs req {H.method = m, H.requestHeaders = hs, H.requestBody = H.RequestBodyLBS b, H.redirectCount = 0} mgr

rawGet :: Int -> ByteString -> IO (H.Response L.ByteString)
rawGet port target = raw port methodGet target [] ""

-- | The servers of an OpenAPI file.
serversOf :: A.Value -> Maybe [A.Value]
serversOf = \case
  A.Object o -> case KM.lookup "servers" o of
    Just (A.Array xs) -> Just xs
    _ -> Nothing
  _ -> Nothing

-- | The exact body of the API's error for a parameter.
userError' :: Text -> L.ByteString
userError' m = L.fromStrict ("{\"error\":\"user-error\",\"message\":" <> L.toStrict (A.encode m) <> "}")

notFoundBody :: L.ByteString
notFoundBody = "{\"error\":\"not-found-or-invalid-arg\",\"message\":\"Item not found or argument invalid\"}"

-- | The settings of the router that answers @OPTIONS@ as a browser asks it.
answering :: Settings ToyError () () -> Settings ToyError () ()
answering s = s {answersOptions = Just (Cors.preflightHeaders ["Accept", "Content-Type"] 86400)}

-- | @GET \/{name}@: a capture at the root.
rootItem :: Endpoint Text Item
rootItem = get "An item by its name" (capture "name" textCodec id) (json itemJson)

-- | The bytes that a server answers to bytes sent as they are, until it
-- closes the connection.
rawRequest :: Int -> ByteString -> IO ByteString
rawRequest port request = bracket open S.close $ \sock -> do
  SB.sendAll sock request
  BS.concat <$> readAll sock
  where
    open = do
      sock <- S.socket S.AF_INET S.Stream S.defaultProtocol
      S.connect sock (S.SockAddrInet (fromIntegral port) (S.tupleToHostAddress (127, 0, 0, 1)))
      return sock
    readAll sock = do
      chunk <- SB.recv sock 4096
      if BS.null chunk then return [] else (chunk :) <$> readAll sock

spec :: Spec
spec = do
  describe "a JSON GET with a capture and a flag" $ do
    it "answers the typed call" $ withToy id $ \_ _ c -> do
      call c getItem (GetItem (ItemId 7) False) `shouldReturn` Right (Item (ItemId 7) "lamp" ["light"] (Just 1200))
      call c getItem (GetItem (ItemId 7) True) `shouldReturn` Right (Item (ItemId 7) "lamp" [] (Just 1200))
    it "answers the error's exact JSON" $ withToy id $ \_ port _ -> do
      r <- rawGet port "/item/8"
      H.responseStatus r `shouldBe` status404
      H.responseBody r `shouldBe` notFoundBody
  describe "the router" $ do
    it "answers a capture that does not parse as not found" $ withToy id $ \_ port _ -> do
      r <- rawGet port "/item/zzz"
      (H.responseStatus r, H.responseBody r) `shouldBe` (status404, notFoundBody)
    it "answers a wrong method 405 with the methods of the path in Allow" $ withToy id $ \_ port _ -> do
      r <- raw port methodDelete "/item/7" [] ""
      H.responseStatus r `shouldBe` status405
      lookup "Allow" (H.responseHeaders r) `shouldBe` Just "GET, HEAD"
      H.responseBody r `shouldBe` "{\"error\":\"method-not-allowed\",\"message\":\"Method not allowed\"}"
      posted <- raw port methodDelete "/items" [] ""
      lookup "Allow" (H.responseHeaders posted) `shouldBe` Just "GET, HEAD, POST"
    it "names OPTIONS in Allow when the router answers it" $
      withToy answering $ \_ port _ -> do
        r <- raw port methodDelete "/item/7" [] ""
        H.responseStatus r `shouldBe` status405
        lookup "Allow" (H.responseHeaders r) `shouldBe` Just "GET, HEAD, OPTIONS"
    it "answers OPTIONS 405 when the router is not to answer it" $ withToy id $ \_ port _ -> do
      r <- raw port methodOptions "/item/7" [] ""
      H.responseStatus r `shouldBe` status405
      lookup "Allow" (H.responseHeaders r) `shouldBe` Just "GET, HEAD"
    it "answers OPTIONS 204 with the methods of the path" $ withToy answering $ \_ port _ -> do
      r <- raw port methodOptions "/item/7" [] ""
      H.responseStatus r `shouldBe` status204
      H.responseBody r `shouldBe` ""
      let hs = H.responseHeaders r
      lookup "Allow" hs `shouldBe` Just "GET, HEAD, OPTIONS"
      lookup "Access-Control-Allow-Methods" hs `shouldBe` Just "GET, HEAD, OPTIONS"
      lookup "Access-Control-Allow-Headers" hs `shouldBe` Just "Accept, Content-Type"
      lookup "Access-Control-Max-Age" hs `shouldBe` Just "86400"
      posted <- raw port methodOptions "/items" [] ""
      H.responseStatus posted `shouldBe` status204
      lookup "Allow" (H.responseHeaders posted) `shouldBe` Just "GET, HEAD, POST, OPTIONS"
    it "answers OPTIONS 404 where a wrong method gets 404, and for OPTIONS *" $ do
      withToy answering $ \_ port _ -> do
        forM_ ["/nothing", "/item/zzz"] $ \target -> do
          r <- raw port methodOptions target [] ""
          (H.responseStatus r, H.responseBody r) `shouldBe` (status404, notFoundBody)
      -- a root capture would take the path of OPTIONS *
      st <- newState
      let rootRoute = serve rootItem (\_ -> throwIO NotFound)
      app <- case application (answering (defaultSettings toyInfo toyErrors)) (rootRoute : routes Main st) of
        Left ps -> fail (T.unpack (T.unlines ps))
        Right a -> return a
      Warp.testWithApplication (return app) $ \port -> do
        slash <- raw port methodOptions "/anything" [] ""
        H.responseStatus slash `shouldBe` status204
        star <- rawRequest port "OPTIONS * HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
        C.takeWhile (/= '\r') star `shouldBe` "HTTP/1.1 404 Not Found"
        star `shouldSatisfy` (L.toStrict notFoundBody `BS.isInfixOf`)
    it "keeps a 404 for a wrong method when the settings say so" $
      withToy (\s -> s {wrongMethod = NotFound404}) $ \_ port _ -> do
        r <- raw port methodDelete "/item/7" [] ""
        (H.responseStatus r, H.responseBody r) `shouldBe` (status404, notFoundBody)
    it "answers OPTIONS 204 under wrongMethod = NotFound404, the other methods 404" $
      withToy (\s -> (answering s) {wrongMethod = NotFound404}) $ \_ port _ -> do
        o <- raw port methodOptions "/item/7" [] ""
        H.responseStatus o `shouldBe` status204
        r <- raw port methodDelete "/item/7" [] ""
        (H.responseStatus r, H.responseBody r) `shouldBe` (status404, notFoundBody)
    it "answers OPTIONS 204 on a path with routes and the fallback's error elsewhere" $
      withToy (\s -> (answering s) {fallback = Just (\_ -> return Busy)}) $ \_ port _ -> do
        o <- raw port methodOptions "/item/7" [] ""
        H.responseStatus o `shouldBe` status204
        r <- raw port methodOptions "/nothing" [] ""
        H.responseStatus r `shouldBe` status503
    it "answers OPTIONS 204 on the paths of the documentation site" $ withToy answering $ \_ port _ -> do
      forM_ ["/docs/", "/docs"] $ \target -> do
        r <- raw port methodOptions target [] ""
        H.responseStatus r `shouldBe` status204
        lookup "Allow" (H.responseHeaders r) `shouldBe` Just "GET, HEAD, OPTIONS"
    it "answers HEAD as GET, without the body" $ withToy id $ \_ port _ -> do
      r <- raw port methodHead "/item/7" [] ""
      H.responseStatus r `shouldBe` status200
      lookup hContentType (H.responseHeaders r) `shouldBe` Just "application/json"
      H.responseBody r `shouldBe` ""
    it "refuses at start two routes of one method and path" $ do
      st <- newState
      let twice = application (defaultSettings toyInfo toyErrors) (routes Main st <> take 1 (routes Main st))
      either (const True) (const False) twice `shouldBe` True
  describe "a capture that does not parse, refused by its route" $ do
    let byRoute s' = s' {badCapture = RefusedByRoute}
    it "is a parameter of the route of the path's shape" $ withToy byRoute $ \_ port _ -> do
      r <- rawGet port "/item/zzz"
      (H.responseStatus r, H.responseBody r) `shouldBe` (status400, userError' "Invalid value for parameter id: zzz")
    it "comes after the refusal of unknown parameters, as haskoin-store's router" $ withToy byRoute $ \_ port _ -> do
      r <- rawGet port "/item/zzz?foo=1"
      (H.responseStatus r, H.responseBody r) `shouldBe` (status400, userError' "Unknown parameter: foo")
      -- no match, by default: the path is not found
      withToy id $ \_ port' _ -> do
        r' <- rawGet port' "/item/zzz?foo=1"
        (H.responseStatus r', H.responseBody r') `shouldBe` (status404, notFoundBody)
    it "leaves a fixed segment and a parsed capture to their routes" $ withToy byRoute $ \_ _ c -> do
      call c bestItem () `shouldReturn` Right (Item (ItemId 1) "best" [] Nothing)
      call c getItem (GetItem (ItemId 7) True) `shouldReturn` Right (Item (ItemId 7) "lamp" [] (Just 1200))
    it "is tried once for a request" $ do
      tried <- newIORef []
      let noted = mapCodec "Name" (\t -> unsafePerformIO (modifyIORef' tried (t :) >> return (Right t))) id textCodec
          byName = get "An item by its name" (path "named" *> capture "name" noted id) (json itemJson)
          item name = return (Item (ItemId 1) name [] Nothing)
      app <-
        either (fail . T.unpack . T.unlines) return $
          application (byRoute (defaultSettings toyInfo toyErrors)) [serve byName item]
      Warp.testWithApplication (return app) $ \port -> do
        r <- rawGet port "/named/lamp"
        H.responseStatus r `shouldBe` status200
      readIORef tried `shouldReturn` ["lamp"]
    it "is not found under a method that the path does not take" $ withToy byRoute $ \_ port _ -> do
      r <- raw port methodDelete "/item/zzz" [] ""
      (H.responseStatus r, H.responseBody r) `shouldBe` (status404, notFoundBody)
  describe "a fallback" $ do
    let preparing s' = s' {fallback = Just (\_ -> return Busy)}
        busyBody = "{\"error\":\"server-busy\",\"message\":\"Server busy\"}"
    it "answers every path and method that no route takes with its error" $ withToy preparing $ \_ port _ -> do
      forM_ [(methodGet, "/nothing"), (methodDelete, "/item/7"), (methodPost, "/item/best")] $ \(m, t) -> do
        r <- raw port m t [] ""
        (H.responseStatus r, H.responseBody r) `shouldBe` (status503, busyBody)
        lookup "Retry-After" (H.responseHeaders r) `shouldBe` Just "1"
    it "leaves the routes to answer" $ withToy preparing $ \_ _ c ->
      call c height () `shouldReturn` Right 100
  describe "an unknown parameter" $
    it "comes to the API with the parameters that the route takes" $ do
      let naming s' = s' {errors = toyErrors {param = naming'}}
          naming' = \case
            Unknown ns ks -> UserError (T.intercalate ", " ns <> " is not one of " <> T.intercalate ", " ks)
            other -> toyErrors.param other
      withToy naming $ \_ port _ -> do
        r <- rawGet port "/items?limt=1"
        H.responseBody r `shouldBe` userError' "limt is not one of tags, order, limit, offset"
  describe "query parameters" $ do
    it "refuses a limit above the server's maximum" $ withToy id $ \_ port _ -> do
      r <- rawGet port "/items?limit=5000"
      H.responseStatus r `shouldBe` status400
      H.responseBody r `shouldBe` userError' "Invalid value for parameter limit: 5000"
    it "refuses unknown parameters, all named" $ withToy id $ \_ port _ -> do
      r <- rawGet port "/items?foo=1&bar=2"
      (H.responseStatus r, H.responseBody r) `shouldBe` (status400, userError' "Unknown parameter: foo, bar")
    it "answers the handler's own error" $ withToy id $ \_ port _ -> do
      r <- rawGet port "/items?offset=20000"
      H.responseBody r `shouldBe` userError' "offset exceeded: 20000 > 10000"
    it "takes the parameters in a form under POST" $ withToy id $ \_ port _ -> do
      r <- raw port methodPost "/items" [(hContentType, "application/x-www-form-urlencoded")] "tags=x&limit=2"
      H.responseStatus r `shouldBe` status200
      length <$> A.decode @[A.Value] (H.responseBody r) `shouldBe` Just 2
  describe "forms" $ do
    let form = [(hContentType, "application/x-www-form-urlencoded")]
        balanceOfMab = "{\"mab\":{\"final_balance\":3000,\"n_tx\":1}}"
    it "reads a form only when the content type says it is one" $ withToy id $ \_ port _ -> do
      r <- raw port methodPost "/compat/balance" [(hContentType, "text/plain")] "active=mab"
      (H.responseStatus r, H.responseBody r) `shouldBe` (status400, userError' "invalid address")
    it "reads a form whose content type has parameters" $ withToy id $ \_ port _ -> do
      let typed = [(hContentType, "Application/X-WWW-Form-Urlencoded; charset=utf-8")]
      r <- raw port methodPost "/compat/balance" typed "active=mab"
      H.responseBody r `shouldBe` balanceOfMab
    it "reads no body of a GET, as HTTP gives it no meaning" $ withToy id $ \_ port _ -> do
      r <- raw port methodGet "/compat/balance" form "active=mab"
      (H.responseStatus r, H.responseBody r) `shouldBe` (status400, userError' "invalid address")
    it "reads the form of a GET when the settings say so" $
      withToy (\s' -> s' {readsForm = formsInAnyMethod}) $ \_ port _ -> do
        r <- raw port methodGet "/compat/balance" form "active=mab"
        H.responseBody r `shouldBe` balanceOfMab
    it "takes a form posted to a route of a body as parameters, not as the body" $ withToy id $ \_ port _ -> do
      r <- raw port methodPost "/notes" form "a=1"
      (H.responseStatus r, H.responseBody r) `shouldBe` (status400, userError' "Unknown parameter: a")
  describe "a POST of hexadecimal text" $ do
    it "answers 202 when new and 200 when known" $ withToy id $ \_ port c -> do
      call c postNote (BS.pack [1, 2, 255]) `shouldReturn` Right (True, "0102ff")
      call c postNote (BS.pack [1, 2, 255]) `shouldReturn` Right (False, "0102ff")
      r <- raw port methodPost "/notes" [] " 0a0b\n0c "
      H.responseStatus r `shouldBe` status202
    it "refuses a body that is not hexadecimal" $ withToy id $ \_ port _ -> do
      r <- raw port methodPost "/notes" [] "zz"
      H.responseStatus r `shouldBe` status400
    it "refuses a body over its limit with 413" $ withToy id $ \_ port _ -> do
      r <- raw port methodPost "/notes" [] (L.replicate 2000 0x30)
      H.responseStatus r `shouldBe` status413
  describe "a health report" $
    it "is answered 503 with its body and Retry-After when bad, and read as a report" $
      withToy id $ \st port c -> do
        call c health () `shouldReturn` Right (Health True (Just 100) [])
        writeIORef st.healthy False
        call c health () `shouldReturn` Right (Health False (Just 100) ["the toy is unwell"])
        r <- rawGet port "/health"
        H.responseStatus r `shouldBe` status503
        lookup "Retry-After" (H.responseHeaders r) `shouldBe` Just "5"
  describe "Blockchain.info's style" $ do
    it "takes addresses of the server's network, split on pipes" $ withToy id $ \_ port c -> do
      call c (balances Main) [Address "mab", Address "mc"]
        `shouldReturn` Right (Map.fromList [(Address "mab", Balance 3000 1), (Address "mc", Balance 2000 1)])
      r <- rawGet port "/compat/balance?active=mab|mc"
      H.responseBody r
        `shouldBe` "{\"mab\":{\"final_balance\":3000,\"n_tx\":1},\
                   \\"mc\":{\"final_balance\":2000,\"n_tx\":1}}"
      bad <- rawGet port "/compat/balance?active=tab"
      H.responseStatus bad `shouldBe` status400
    it "refuses a parameter in the endpoint's own words" $ withToy id $ \_ port _ -> do
      bad <- rawGet port "/compat/balance?active=mab|tab"
      (H.responseStatus bad, H.responseBody bad) `shouldBe` (status400, userError' "invalid address")
      -- the other endpoints keep the API's words
      other <- rawGet port "/items?limit=x"
      H.responseBody other `shouldBe` userError' "Invalid value for parameter limit: x"
    it "answers a POST of a form too, under the operation's own name" $ withToy id $ \_ port _ -> do
      r <- raw port methodPost "/compat/balance" [(hContentType, "application/x-www-form-urlencoded")] "active=mab"
      H.responseBody r `shouldBe` "{\"mab\":{\"final_balance\":3000,\"n_tx\":1}}"
    it "answers text" $ withToy id $ \_ port c -> do
      call c height () `shouldReturn` Right 100
      r <- rawGet port "/compat/q/getblockcount"
      lookup hContentType (H.responseHeaders r) `shouldBe` Just "text/plain; charset=utf-8"
      H.responseBody r `shouldBe` "100"
    it "answers JSON or hexadecimal, as a parameter chooses" $ withToy id $ \_ _ c -> do
      call c rawTx (RawTx (BS.pack [0xab]) AsJson) `shouldReturn` Right (Left (TxJson "ab" 250))
      call c rawTx (RawTx (BS.pack [0xab]) AsHex) `shouldReturn` Right (Right "0100ab")
  describe "database statistics" $
    it "writes null for what is not known" $
      withToy id $ \_ port c -> do
        r <- rawGet port "/dbstats"
        H.responseBody r
          `shouldBe` "{\"time\":1764900000,\"cache\":{\"capacity\":1073741824,\"usage\":null},\
                     \\"families\":[{\"name\":\"default\",\"live_data\":4096,\"files_by_level\":[1,null]}]}"
        fmap (.cache) <$> call c dbStats () `shouldReturn` Right (Cache (Just 1073741824) Nothing)
  describe "a list of 100,000 items sent in pieces" $ do
    it "is read one item at a time, in constant memory" $ withToy id $ \_ _ c -> do
      performMajorGC
      start <- liveBytes
      count <- newIORef (0 :: Int)
      samples <- newIORef []
      r <- timeout 60000000 . callEach c numbers 100000 $ \x -> do
        k <- readIORef count
        when (x /= Number k (k * k)) (fail ("item " <> show k <> " is " <> show x))
        writeIORef count (k + 1)
        -- the live memory after a collection, every 10,000 items: what
        -- both ends hold at that moment
        when (k `mod` 10000 == 0) $ do
          performMajorGC
          -- signed: memory freed since the start makes a sample negative
          liveBytes >>= \b -> modifyIORef' samples ((k, toInteger b - toInteger start) :)
        return True
      r `shouldBe` Just (Right ())
      readIORef count `shouldReturn` 100000
      -- the whole list would hold 100,000 items of six words and more, and
      -- 2.4 MB of JSON: pieces of 1,000 items, four ahead, hold a few
      -- hundred kilobytes
      grown <- reverse <$> readIORef samples
      grown `shouldSatisfy` all ((< 1500000) . snd)
    it "would hold megabytes if read whole, which shows that the measure sees them" $ withToy id $ \_ _ c -> do
      performMajorGC
      start <- liveBytes
      Right xs <- callStrict c numbers 100000
      performMajorGC
      held <- subtract start <$> liveBytes
      length xs `shouldBe` 100000
      held `shouldSatisfy` (> 5000000)
  describe "a stream of JSON lines without end" $ do
    it "is read one value at a time until the client stops" $ withToy id $ \_ _ c -> do
      seen <- newIORef []
      r <- timeout 10000000 . callEach c ticks () $ \x -> do
        modifyIORef' seen (x :)
        (< 10) . length <$> readIORef seen
      r `shouldBe` Just (Right ())
      reverse <$> readIORef seen `shouldReturn` [Number k (k * k) | k <- [0 .. 9]]
    it "sends its status and headers before its first value" $ withToy id $ \st port _ -> do
      _ <- takeMVar st.ticking
      mgr <- H.newManager H.defaultManagerSettings
      req <- H.parseRequest ("http://127.0.0.1:" <> show port <> "/ticks")
      got <- timeout 10000000 . H.withResponse req mgr $ \res -> do
        -- the head came with no value sent: the gate is still closed
        let headOf = (H.responseStatus res, lookup hContentType (H.responseHeaders res))
        putMVar st.ticking ()
        first <- H.brRead (H.responseBody res)
        return (headOf, first)
      got `shouldBe` Just ((status200, Just "application/x-ndjson"), "{\"n\":0,\"square\":0}\n")
  describe "a WebSocket" $ do
    it "talks in typed messages each way" $ withToy id $ \_ _ c -> do
      r <- connect c events () $ \ch -> do
        ch.send (Subscribe ["a", "b"])
        sequence [ch.receive, ch.receive, ch.receive]
      r `shouldBe` Right [Message (Event "a" 1), Message (Event "b" 2), Closed 1000 "done"]
    it "lets the handler close on a message that does not decode" $ withToy id $ \_ _ c -> do
      let wrong = websocket "Wrong" (segment "events") eventJson eventJson
      r <- connect c wrong () $ \ch -> ch.send (Event "x" 1) >> ch.receive
      r `shouldBe` Right (Closed 1008 "not a subscription")
  describe "TLS" $ do
    let trusting = defaultTransportSettings {authorities = Just "test/data/test-ca.pem"}
        conversation c = connect c events () $ \ch -> do
          ch.send (Subscribe ["a"])
          sequence [ch.receive, ch.receive]
    it "carries a call and a WebSocket when the client trusts the server's authority" $ withToyTls $ \port -> do
      c <- clientWith trusting ("https://localhost:" <> T.pack (show port) <> "/")
      call c getItem (GetItem (ItemId 7) True) `shouldReturn` Right (Item (ItemId 7) "lamp" [] (Just 1200))
      conversation c `shouldReturn` Right [Message (Event "a" 1), Closed 1000 "done"]
    it "sends nothing to a server whose authority the client does not trust" $ withToyTls $ \port -> do
      c <- clientWith defaultTransportSettings ("https://localhost:" <> T.pack (show port) <> "/")
      call c getItem (GetItem (ItemId 7) True) >>= (`shouldSatisfy` unreachable)
      conversation c >>= (`shouldSatisfy` unreachable)
    it "sends nothing to a server whose certificate has another name" $ withToyTls $ \port -> do
      -- the certificate is for localhost only
      c <- clientWith trusting ("https://127.0.0.1:" <> T.pack (show port) <> "/")
      call c getItem (GetItem (ItemId 7) True) >>= (`shouldSatisfy` unreachable)
      conversation c >>= (`shouldSatisfy` unreachable)
  describe "the documentation site" $ do
    it "serves the page, which loads Swagger UI from the package" $ withToy id $ \_ port _ -> do
      moved <- rawGet port "/docs"
      lookup hLocation (H.responseHeaders moved) `shouldBe` Just "/docs/"
      page <- rawGet port "/docs/"
      L.toStrict (H.responseBody page) `shouldSatisfy` BS.isInfixOf "swagger-ui-5.36.0/swagger-ui-bundle.js"
      bundle <- rawGet port "/docs/swagger-ui-5.36.0/swagger-ui-bundle.js"
      H.responseStatus bundle `shouldBe` status200
      L.length (H.responseBody bundle) `shouldSatisfy` (> 1000000)
      lookup hCacheControl (H.responseHeaders bundle) `shouldBe` Just "public, max-age=31536000, immutable"
      licence <- rawGet port "/docs/swagger-ui-5.36.0/LICENSE"
      L.toStrict (H.responseBody licence) `shouldSatisfy` BS.isInfixOf "Apache License"
    it "sends the requests of the page to the root of the API, relative to the file" $ withToy id $ \_ port _ -> do
      j <- rawGet port "/docs/openapi.json"
      (serversOf =<< A.decode (H.responseBody j)) `shouldBe` Just [A.object [("url", "../")]]
    it "serves the page at the root, as haskoin-store does" $ do
      let storePaths = DocsPaths {page = [], json = ["openapi.json"], assets = []}
      withToy (\s -> s {docs = Just storePaths}) $ \_ port _ -> do
        page <- rawGet port "/"
        H.responseStatus page `shouldBe` status200
        L.toStrict (H.responseBody page) `shouldSatisfy` BS.isInfixOf "url: \"openapi.json\""
        L.toStrict (H.responseBody page) `shouldSatisfy` BS.isInfixOf "href=\"swagger-ui-5.36.0/swagger-ui.css\""
        j <- rawGet port "/openapi.json"
        (serversOf =<< A.decode (H.responseBody j)) `shouldBe` Just [A.object [("url", "./")]]
        lookup hContentType (H.responseHeaders j) `shouldBe` Just "application/json"
        gone <- rawGet port "/docs/openapi.json"
        H.responseStatus gone `shouldBe` status404
        css <- rawGet port "/swagger-ui-5.36.0/swagger-ui.css"
        H.responseStatus css `shouldBe` status200
    it "adds the application's HTML to the head, after Swagger UI's stylesheet" $ do
      withToy (\s -> s {docsHead = "<style>body { margin: 0 }</style>"}) $ \_ port _ -> do
        page <- rawGet port "/docs/"
        L.toStrict (H.responseBody page)
          `shouldSatisfy` BS.isInfixOf "/swagger-ui.css\">\n<style>body { margin: 0 }</style></head>"
    it "reads the file from another folder by a relative address" $ do
      let apart = DocsPaths {page = ["docs"], json = ["openapi.json"], assets = ["static"]}
      withToy (\s -> s {docs = Just apart}) $ \_ port _ -> do
        page <- rawGet port "/docs/"
        let shown = L.toStrict (H.responseBody page)
        shown `shouldSatisfy` BS.isInfixOf "url: \"../openapi.json\""
        shown `shouldSatisfy` BS.isInfixOf "href=\"../static/swagger-ui-5.36.0/swagger-ui.css\""
        css <- rawGet port "/static/swagger-ui-5.36.0/swagger-ui.css"
        H.responseStatus css `shouldBe` status200
  describe "a handler's failure" $ do
    it "is answered with the API's error that the handler threw" $ withToy id $ \_ port _ -> do
      r <- rawGet port "/items?offset=20000"
      H.responseStatus r `shouldBe` status400
    it "is answered with the API's internal error when it is anything else" $ do
      let failing = [serve bestItem (\() -> error "a bug")]
      case application (defaultSettings toyInfo toyErrors) failing of
        Left ps -> expectationFailure (T.unpack (T.unlines ps))
        Right app -> Warp.testWithApplication (return app) $ \port -> do
          r <- rawGet port "/item/best"
          (H.responseStatus r, H.responseBody r)
            `shouldBe` (status500, "{\"error\":\"server-error\",\"message\":\"Server error\"}")
    it "sends the headers that the API documents for an error" $ do
      let busy = [serve bestItem (\() -> throwIO Busy)]
      case application (defaultSettings toyInfo toyErrors) busy of
        Left ps -> expectationFailure (T.unpack (T.unlines ps))
        Right app -> Warp.testWithApplication (return app) $ \port -> do
          r <- rawGet port "/item/best"
          (H.responseStatus r, lookup "Retry-After" (H.responseHeaders r)) `shouldBe` (status503, Just "1")
          H.responseBody r `shouldBe` "{\"error\":\"server-busy\",\"message\":\"Server busy\"}"
  describe "the application's work around requests" $ do
    it "runs after routing and before parsing, and may answer itself" $ do
      let busy s = s {around = \_ i _ respond next -> if i.name == "items" then respond tooMany else next () respond}
          tooMany = Wai.responseLBS status429 [] "busy"
      withToy busy $ \_ port c -> do
        r <- rawGet port "/items?limit=notanumber"
        H.responseStatus r `shouldBe` status429
        call c getItem (GetItem (ItemId 7) False) `shouldReturn` Right (Item (ItemId 7) "lamp" ["light"] (Just 1200))
    it "comes after the refusal of unknown parameters, as in haskoin-store" $ do
      let busy s = s {around = \_ _ _ respond _ -> respond (Wai.responseLBS status429 [] "busy")}
      withToy busy $ \_ port _ -> do
        r <- rawGet port "/items?foo=1"
        H.responseStatus r `shouldBe` status400
  describe "what was sent, told to around" $ do
    -- The server tells around once the answer is sent, so the client can
    -- read all of it before the report: each test waits for the report.
    let telling seen s' = s' {around = \_ _ _ respond next -> next () (observing (putMVar seen) respond)}
        report seen = timeout 10000000 (takeMVar seen)
    it "is the status and size of a whole answer and of an error" $ do
      seen <- newEmptyMVar
      withToy (telling seen) $ \_ port _ -> do
        r <- rawGet port "/item/7"
        report seen `shouldReturn` Just (Sent status200 (L.length (H.responseBody r)) True)
        e <- rawGet port "/item/8"
        report seen `shouldReturn` Just (Sent status404 (L.length (H.responseBody e)) True)
    it "counts an answer in pieces as it is written" $ do
      seen <- newEmptyMVar
      withToy (telling seen) $ \_ port _ -> do
        r <- rawGet port "/numbers?count=5000"
        report seen `shouldReturn` Just (Sent status200 (L.length (H.responseBody r)) True)
  describe "a request to upgrade" $
    it "is one of a WebSocket by its header alone, in letters of either case" $ do
      let asks headers = isWebSocketsReq Wai.defaultRequest {Wai.requestHeaders = headers}
      map asks [[("Upgrade", "websocket")], [("upgrade", "WebSocket")], [("Upgrade", "h2c")], []]
        `shouldBe` [True, True, False, False]
  describe "a WebSocket refused before it opens" $ do
    it "is answered with the API's error, its status and its body" $ withToy id $ \st port _ -> do
      writeIORef st.healthy False
      let upgrade =
            [ ("Connection", "Upgrade"),
              ("Upgrade", "websocket"),
              ("Sec-WebSocket-Version", "13"),
              ("Sec-WebSocket-Key", "dGhlIHNhbXBsZSBub25jZQ==")
            ]
      r <- raw port methodGet "/events" upgrade ""
      (H.responseStatus r, H.responseBody r)
        `shouldBe` (status503, "{\"error\":\"server-busy\",\"message\":\"Server busy\"}")
    it "is a failure of the client's connect, with the status" $ withToy id $ \st _ c -> do
      writeIORef st.healthy False
      r <- connect c events () (\_ -> return ())
      r `shouldSatisfy` \case
        Left (Unexpected st' _) -> st' == status503
        _ -> False
  describe "pieces" $ do
    let served rs act = case application (defaultSettings toyInfo toyErrors) rs of
          Left ps -> expectationFailure (T.unpack (T.unlines ps))
          Right app -> Warp.testWithApplication (return app) act
    it "end where an action says so, the body whole, the actions after it not waited for" $ do
      let ending =
            streamUntil $
              [return (Just [Number 1 1]), return (Just [Number 2 4]), return Nothing]
                <> repeat (throwIO ServerError)
      served [serve numbers (\_ -> return ending)] $ \port -> do
        r <- rawGet port "/numbers?count=1"
        (H.responseStatus r, H.responseBody r)
          `shouldBe` (status200, "[{\"n\":1,\"square\":1},{\"n\":2,\"square\":4}]")
    it "start no read ahead before the body of the answer runs" $ do
      -- so that nothing outlives an answer whose body never runs, as when
      -- an HTTP/2 client resets the stream before it: only the first piece
      -- is read before the status
      started <- newIORef (0 :: Int)
      let later = modifyIORef' started (+ 1) >> return [Number 2 4]
          pieces = readingAhead 2 (stream [return [Number 1 1], later, later])
      case application (defaultSettings toyInfo toyErrors) [serve numbers (\_ -> return pieces)] of
        Left ps -> expectationFailure (T.unpack (T.unlines ps))
        Right app -> do
          let req =
                Wai.defaultRequest
                  { Wai.pathInfo = ["numbers"],
                    Wai.rawPathInfo = "/numbers",
                    Wai.queryString = [("count", Just "1")],
                    Wai.rawQueryString = "?count=1"
                  }
          app req (\_ -> throwIO (userError "reset")) `shouldThrow` anyIOException
          readIORef started `shouldReturn` 0
    it "end a stream of lines, which the client reads to its end" $ do
      let ending = readingAhead 1 (streamUntil [return (Just [Number 3 9]), return Nothing])
      served [serve ticks (\() -> return ending)] $ \port -> do
        c <- clientWith defaultTransportSettings ("http://127.0.0.1:" <> T.pack (show port) <> "/")
        seen <- newIORef []
        callEach c ticks () (\x -> modifyIORef' seen (x :) >> return True) `shouldReturn` Right ()
        readIORef seen `shouldReturn` [Number 3 9]
    it "read the first in the thread of the request: an answer of one piece starts no thread" $ do
      let one () = do
            asked <- myThreadId
            return . stream . pure $ do
              reading <- myThreadId
              return [if reading == asked then "same" else "other"]
          oneJson = Json "Word" string (A.text . T.pack) (const (fail "not read")) []
          endpoint' = get "One" (segment "one") (jsonList oneJson)
      served [serve endpoint' one] $ \port -> do
        r <- rawGet port "/one"
        H.responseBody r `shouldBe` "[\"same\"]"
    it "of objects, each with a list inside, as one value" $ do
      let word = Json "Word" string (A.text . T.pack) (const (fail "not read")) []
          heightOf = Json "Height" string (\h -> A.pairs ("height" A..= (h :: Int))) (const (fail "not read")) []
          form = InField "blocks" (ArrayOfParts (Headed heightOf "words" (ArrayOf word)))
          endpoint' = get "Nested" (segment "nested") (jsonStream (list word) form)
          pages () =
            return . stream $
              [return [Opens 1, Inside "a"], return [], return [Inside "b", Opens 2], return [Opens 3, Inside "c"]]
      served [serve endpoint' pages] $ \port -> do
        r <- rawGet port "/nested"
        H.responseBody r
          `shouldBe` ( "{\"blocks\":[{\"height\":1,\"words\":[\"a\",\"b\"]},"
                         <> "{\"height\":2,\"words\":[]},{\"height\":3,\"words\":[\"c\"]}]}"
                     )
    it "not of its form, from the first page, as an error" $ do
      let word = Json "Word" string (A.text . T.pack) (const (fail "not read")) []
          heightOf = Json "Height" string (\h -> A.pairs ("height" A..= (h :: Int))) (const (fail "not read")) []
          endpoint' = get "Nested" (segment "nested") (jsonStream (list word) (Headed heightOf "words" (ArrayOf word)))
      served [serve endpoint' (\() -> return (stream [return [Inside "a"]]))] $ \port -> do
        r <- rawGet port "/nested"
        statusCode (H.responseStatus r) `shouldBe` 500
  describe "a reply that the handler makes" $ do
    let inParts = Pieces mempty mempty mempty 1 [return (Just "pla"), return (Just "in")]
        kinds =
          [ ("bytes", Bytes "plain"),
            ("pieces", InPieces inParts),
            ("pieces set up first", Prepared (return (InPieces inParts)))
          ]
    forM_ kinds $
      \(kind, payload) -> it ("sends the status and headers that the handler chooses, with " <> kind) $ do
        let reply () = return (Outgoing status200 [(hContentType, "text/plain")] payload)
        case application (defaultSettings toyInfo toyErrors) [serveReply bestItem reply] of
          Left ps -> expectationFailure (T.unpack (T.unlines ps))
          Right app -> Warp.testWithApplication (return app) $ \port -> do
            r <- rawGet port "/item/best"
            (lookup hContentType (H.responseHeaders r), H.responseBody r) `shouldBe` (Just "text/plain", "plain")
  describe "a Unix socket" $
    it "carries calls" $ do
      tmp <- getTemporaryDirectory
      let file = tmp <> "/warpy-spec.sock"
      st <- newState
      app <- toyApp id st
      bracket (unixListener file) (\s -> S.close s >> removeFile file) $ \sock ->
        withAsync (Warp.runSettingsSocket Warp.defaultSettings sock app) $ \_ -> do
          Right t <- unixTransport defaultTransportSettings file "http://localhost/"
          let c = Client t toyErrors
          call c height () `shouldReturn` Right 100
  where
    liveBytes = (.gc.gcdetails_live_bytes) <$> getRTSStats
    unixListener file = do
      sock <- S.socket S.AF_UNIX S.Stream S.defaultProtocol
      S.bind sock (S.SockAddrUnix file)
      S.listen sock 16
      return sock
