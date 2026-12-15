module CompressionSpec (spec) where

import Codec.Compression.Zstd.FFI qualified as Z
import Control.Concurrent (yield)
import Control.Concurrent.Async (mapConcurrently)
import Control.Exception (bracket, evaluate, throwIO)
import Control.Monad (forM, forM_, unless, when)
import Data.Bits (shiftL, shiftR, xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as L
import Data.ByteString.Unsafe qualified as BU
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Streaming.Zlib qualified as Zlib
import Data.Text qualified as T
import Data.Word (Word64, Word8)
import Foreign.C.Types (CSize)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (castPtr)
import Foreign.Storable (peek, poke)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import Network.HTTP.Types
import Network.Wai qualified as Wai
import Network.Wai.Internal qualified as WaiI
import System.Mem (getAllocationCounter, performMajorGC)
import Test.Hspec
import Test.QuickCheck
import Warpy.Compression

-- | The middleware of the default settings, and those of another.
middleware :: Wai.Middleware
middleware = with defaultCompression

with :: Compression -> Wai.Middleware
with s = either (error . T.unpack) id (compressing s)

-- | What a client of the middleware got: the status, the headers, and
-- the pieces of the body, with the flushes among them.
data Got = Got
  { status :: Status,
    headers :: ResponseHeaders,
    events :: [Event],
    -- | the kind of the response that reached the server
    kind :: Kind
  }

data Event = Wrote ByteString | Flushed
  deriving (Eq, Show)

data Kind = Bytes | File | Raw
  deriving (Eq, Show)

-- | The bytes of a body, without its flushes.
bodyOf :: Got -> ByteString
bodyOf g = BS.concat [b | Wrote b <- g.events]

-- | Run an application behind a middleware with a request, and keep what
-- the server would send.
run :: Wai.Middleware -> Wai.Application -> Wai.Request -> IO Got
run mw app req = do
  got <- newIORef Nothing
  _ <- mw app req $ \res -> do
    let (st, hs, withBody) = Wai.responseToStream res
        k = case res of
          WaiI.ResponseFile {} -> File
          WaiI.ResponseRaw {} -> Raw
          _ -> Bytes
    events <- newIORef []
    when (k == Bytes) $
      withBody $ \body ->
        body
          (\b -> modifyIORef' events (Wrote (L.toStrict (B.toLazyByteString b)) :))
          (modifyIORef' events (Flushed :))
    evs <- reverse <$> readIORef events
    writeIORef got (Just (Got st hs (filter (/= Wrote "") evs) k))
    return WaiI.ResponseReceived
  readIORef got >>= maybe (fail "no answer") return

-- | A GET with these values of @Accept-Encoding@.
accepting :: [ByteString] -> Wai.Request
accepting vs = Wai.defaultRequest {Wai.requestHeaders = [(hAcceptEncoding, v) | v <- vs]}

-- | An application that answers with a builder.
built :: Status -> ResponseHeaders -> L.ByteString -> Wai.Application
built st hs body _ respond = respond (Wai.responseLBS st hs body)

-- | An application that answers with a stream of pieces, each followed
-- by a flush or not.
streamed :: ResponseHeaders -> [(ByteString, Bool)] -> Wai.Application
streamed hs pieces _ respond =
  respond . Wai.responseStream status200 hs $ \write flush ->
    forM_ pieces $ \(p, flushed) -> write (B.byteString p) >> when flushed flush

json :: ResponseHeaders
json = [(hContentType, "application/json")]

-- | JSON of some length, which compresses as JSON does.
jsonOf :: Int -> L.ByteString
jsonOf n = L.take (fromIntegral n) (L.cycle "{\"txid\":\"9f2c41a0\",\"value\":12345,\"spent\":false},")

-- | The bytes decoded from a body of a coding, given in pieces: what the
-- client can read after each piece, and whether the stream ended.
decode :: Coding -> [ByteString] -> IO ([ByteString], Bool)
decode Gzip pieces = do
  inf <- Zlib.initInflate (Zlib.WindowBits 31)
  let drain popper acc =
        popper >>= \case
          Zlib.PRDone -> return (BS.concat (reverse acc))
          Zlib.PRNext b -> drain popper (b : acc)
          Zlib.PRError e -> fail (show e)
  outs <- forM pieces $ \p -> do
    a <- Zlib.feedInflate inf p >>= \popper -> drain popper []
    b <- Zlib.flushInflate inf
    return (a <> b)
  ended <- Zlib.isCompleteInflate inf
  return (outs, ended)
decode Zstd pieces =
  bracket Z.createDStream Z.freeDStream $ \ds ->
    allocaBytes size $ \obuf -> alloca $ \outB -> alloca $ \inB -> do
      _ <- Z.initDStream ds
      ended <- newIORef False
      outs <- forM pieces $ \p -> BU.unsafeUseAsCStringLen p $ \(ptr, n) -> do
        poke inB (Z.Buffer ptr (fromIntegral n) 0 :: Z.Buffer Z.In)
        let go acc = do
              poke outB (Z.Buffer obuf (fromIntegral size) 0 :: Z.Buffer Z.Out)
              r <- Z.decompressStream ds outB inB
              when (Z.isError r) (fail (Z.getErrorName r))
              writeIORef ended (r == 0)
              o <- positionOf <$> peek outB
              out <- BS.packCStringLen (castPtr obuf, fromIntegral o)
              i <- positionOf <$> peek inB
              if fromIntegral i < n || fromIntegral o == size
                then go (out : acc)
                else return (BS.concat (reverse (out : acc)))
        go []
      (outs,) <$> readIORef ended
  where
    size = fromIntegral Z.dstreamOutSize :: Int
    positionOf :: Z.Buffer io -> CSize
    positionOf (Z.Buffer _ _ pos) = pos

-- | The whole of a body of a coding, which must end.
decodeWhole :: Coding -> ByteString -> IO ByteString
decodeWhole c body = do
  (outs, ended) <- decode c [body]
  unless ended (fail "the compressed stream does not end")
  return (BS.concat outs)

-- | The coding of an answer, from its @Content-Encoding@.
codingOf :: Got -> Maybe Coding
codingOf g = case lookup hContentEncoding g.headers of
  Just "zstd" -> Just Zstd
  Just "gzip" -> Just Gzip
  _ -> Nothing

spec :: Spec
spec = do
  describe "chooseCoding" $ do
    let cases =
          [ ("no header", [], Nothing),
            ("an empty header: no coding wanted", [""], Nothing),
            ("gzip alone", ["gzip"], Just Gzip),
            ("zstd alone", ["zstd"], Just Zstd),
            ("both: zstd, whatever the order", ["gzip, zstd"], Just Zstd),
            ("both, the other order", ["zstd, gzip"], Just Zstd),
            ("Chrome's", ["gzip, deflate, br, zstd"], Just Zstd),
            ("curl --compressed without zstd", ["deflate, gzip"], Just Gzip),
            ("two headers", ["gzip", "zstd"], Just Zstd),
            ("a higher weight for gzip", ["zstd;q=0.5, gzip;q=0.8"], Just Gzip),
            ("equal weights", ["zstd;q=0.8, gzip;q=0.8"], Just Zstd),
            ("the lowest weight that is not 0", ["zstd;q=0.001"], Just Zstd),
            ("zstd refused", ["zstd;q=0, gzip"], Just Gzip),
            ("gzip refused", ["gzip;q=0"], Nothing),
            ("q=0.000 refuses", ["gzip;q=0.000"], Nothing),
            ("q=1.000 is 1", ["gzip;q=1.000"], Just Gzip),
            ("a star", ["*"], Just Zstd),
            ("a star refused", ["*;q=0"], Nothing),
            ("a star but zstd", ["*, zstd;q=0"], Just Gzip),
            ("a star weighs less than gzip", ["deflate, gzip;q=1.0, *;q=0.5"], Just Gzip),
            ("RFC 9110's example", ["gzip;q=1.0, identity; q=0.5, *;q=0"], Just Gzip),
            ("identity preferred", ["gzip;q=0.5, identity"], Nothing),
            ("identity less preferred", ["gzip, identity;q=0.5"], Just Gzip),
            ("identity alone", ["identity"], Nothing),
            ("unknown codings", ["br, deflate, compress"], Nothing),
            ("x-gzip is gzip", ["x-gzip"], Just Gzip),
            ("names in capitals", ["GZIP"], Just Gzip),
            ("Q in capitals", ["Zstd;Q=0"], Nothing),
            ("a weight above 1 is ignored", ["gzip;q=2"], Nothing),
            ("four decimals are ignored", ["gzip;q=0.0001"], Nothing),
            ("1.001 is ignored", ["gzip;q=1.001"], Nothing),
            ("a weight that is no number is ignored", ["gzip;q=abc, zstd;q=0.1"], Just Zstd),
            ("empty entries", [" , gzip ,, "], Just Gzip),
            ("a refusal is never overruled", ["zstd, zstd;q=0"], Nothing),
            ("spaces and tabs", ["zstd ;\tq=0.2 ,gzip; q=0.1"], Just Zstd)
          ]
    forM_ cases $ \(name, header, expected) ->
      it (name <> ": " <> show header) $ chooseCoding header `shouldBe` expected

  describe "compressing" $ do
    it "refuses levels out of range, and 0 for zstd" $ do
      let refused s = either (const True) (const False) (compressing s)
      refused defaultCompression {zstdLevel = 0} `shouldBe` True
      refused defaultCompression {zstdLevel = 20} `shouldBe` True
      refused defaultCompression {gzipLevel = 0} `shouldBe` True
      refused defaultCompression {gzipLevel = 10} `shouldBe` True
      refused defaultCompression {zstdLevel = -5} `shouldBe` False
      refused defaultCompression {zstdLevel = 19, gzipLevel = 9} `shouldBe` False

  describe "an answer of JSON" $ do
    let body = jsonOf 100000
    forM_ [(Zstd, "zstd"), (Gzip, "gzip")] $ \(c, name) ->
      it ("is compressed with " <> C.unpack name <> " for a client that reads it") $ do
        g <- run middleware (built status200 ((hContentLength, "100000") : json) body) (accepting [name])
        codingOf g `shouldBe` Just c
        lookup hContentLength g.headers `shouldBe` Nothing
        lookup hVary g.headers `shouldBe` Just "Accept-Encoding"
        BS.length (bodyOf g) `shouldSatisfy` (< 10000)
        decodeWhole c (bodyOf g) `shouldReturn` L.toStrict body
    it "is left as it is, with Vary, for a client that reads neither" $ do
      forM_ [[], ["br"], ["identity"]] $ \offered -> do
        g <- run middleware (built status200 json body) (accepting offered)
        codingOf g `shouldBe` Nothing
        lookup hVary g.headers `shouldBe` Just "Accept-Encoding"
        bodyOf g `shouldBe` L.toStrict body
    it "is compressed at the levels of the settings" $
      forM_ [(-5, 1), (3, 6), (19, 9)] $ \(z, gz) -> do
        let mw = with defaultCompression {zstdLevel = z, gzipLevel = gz}
        forM_ [(Zstd, "zstd"), (Gzip, "gzip")] $ \(c, name) -> do
          g <- run mw (built status200 json body) (accepting [name])
          decodeWhole c (bodyOf g) `shouldReturn` L.toStrict body

  describe "what is left alone" $ do
    let body = jsonOf 5000
        plain g = do
          codingOf g `shouldBe` Nothing
          bodyOf g `shouldBe` L.toStrict body
        unvaried g = lookup hVary g.headers `shouldBe` Nothing
        zstd = accepting ["zstd"]
    it "an answer shorter than the threshold, which still gets Vary" $ do
      let short = jsonOf (smallestCompressed - 1)
      g <- run middleware (built status200 json short) zstd
      (codingOf g, bodyOf g) `shouldBe` (Nothing, L.toStrict short)
      lookup hVary g.headers `shouldBe` Just "Accept-Encoding"
      atThreshold <- run middleware (built status200 json (jsonOf smallestCompressed)) zstd
      codingOf atThreshold `shouldBe` Just Zstd
    it "a builder made of one long piece is not short" $ do
      let long = L.fromStrict (L.toStrict (jsonOf 70000))
      g <- run middleware (\_ respond -> respond (Wai.responseBuilder status200 json (B.lazyByteString long))) zstd
      decodeWhole Zstd (bodyOf g) `shouldReturn` L.toStrict long
    it "a stream whose Content-Length is under the threshold, but not one without" $ do
      let pieces = [("[1,2,3]", True)]
      declared <- run middleware (streamed ((hContentLength, "7") : json) pieces) zstd
      codingOf declared `shouldBe` Nothing
      bodyOf declared `shouldBe` "[1,2,3]"
      undeclared <- run middleware (streamed json pieces) zstd
      codingOf undeclared `shouldBe` Just Zstd
    forM_ [status101, status204, status206, status304] $ \st ->
      it ("an answer of status " <> show (statusCode st)) $ do
        g <- run middleware (built st json body) zstd
        g.status `shouldBe` st
        plain g >> unvaried g
    it "a request that the application exempts" $ do
      let mw = with defaultCompression {exempt = \r -> Wai.pathInfo r == ["events"]}
      g <- run mw (built status200 json body) zstd {Wai.pathInfo = ["events"]}
      plain g >> unvaried g
      other <- run mw (built status200 json body) zstd {Wai.pathInfo = ["blocks"]}
      codingOf other `shouldBe` Just Zstd
    it "an answer encoded already" $ do
      g <- run middleware (built status200 ((hContentEncoding, "br") : json) body) zstd
      lookup hContentEncoding g.headers `shouldBe` Just "br"
      bodyOf g `shouldBe` L.toStrict body
      unvaried g
    it "an answer of a type that does not compress, or of no type" $
      forM_ [[(hContentType, "image/png")], [(hContentType, "application/octet-stream")], []] $ \hs -> do
        g <- run middleware (built status200 hs body) zstd
        plain g >> unvaried g
    it "a file" $ do
      g <- run middleware (\_ respond -> respond (Wai.responseFile status200 json "test/Spec.hs" Nothing)) zstd
      (g.kind, codingOf g) `shouldBe` (File, Nothing)
      unvaried g
    it "a raw answer" $ do
      let raw = Wai.responseRaw (\_ _ -> return ()) (Wai.responseLBS status500 [] "")
      g <- run middleware (\_ respond -> respond raw) zstd
      g.kind `shouldBe` Raw

  describe "an answer to HEAD" $ do
    let long = jsonOf 5000
        asHead r = r {Wai.requestMethod = methodHead}
        pair hs body req =
          (,)
            <$> run middleware (built status200 hs body) req
            <*> run middleware (built status200 hs body) (asHead req)
    forM_ [(Zstd, "zstd"), (Gzip, "gzip")] $ \(c, name) ->
      it ("has the headers of the GET and no body, with " <> C.unpack name) $ do
        (get, hd) <- pair json long (accepting [name])
        codingOf hd `shouldBe` Just c
        hd.headers `shouldBe` get.headers
        bodyOf hd `shouldBe` ""
    it "has the headers of the GET for a client that does not read a coding" $ do
      (get, hd) <- pair json long (accepting [])
      hd.headers `shouldBe` get.headers
    it "has the headers of the GET for a short answer" $ do
      (get, hd) <- pair ((hContentLength, "7") : json) "[1,2,3]" (accepting ["zstd"])
      hd.headers `shouldBe` get.headers
      codingOf hd `shouldBe` Nothing
    it "is left alone when the application exempts it" $ do
      let mw = with defaultCompression {exempt = const True}
      g <- run mw (built status200 json long) (asHead (accepting ["zstd"]))
      codingOf g `shouldBe` Nothing
      lookup hVary g.headers `shouldBe` Nothing

  describe "the types that compress" $ do
    it "takes text, JSON, JSON lines, JavaScript, XML, YAML and SVG"
      $ forM_
        [ "text/html; charset=utf-8",
          "text/plain",
          "application/json",
          "Application/JSON",
          "application/problem+json",
          "application/x-ndjson",
          "application/yaml",
          "text/javascript; charset=utf-8",
          "image/svg+xml"
        ]
      $ \t -> (t, compressible t) `shouldBe` (t, True)
    it "leaves out the rest" $
      forM_ ["image/png", "application/octet-stream", "application/zip", "video/mp4", ""] $ \t ->
        (t, compressible t) `shouldBe` (t, False)

  describe "the headers of an answer" $ do
    let body = jsonOf 5000
        zstd = accepting ["zstd"]
        varyOf hs = do
          g <- run middleware (built status200 (hs <> json) body) zstd
          return [v | (k, v) <- g.headers, k == hVary]
    it "add Accept-Encoding to a Vary already there" $
      varyOf [(hVary, "Origin")] `shouldReturn` ["Origin, Accept-Encoding"]
    it "do not name it twice" $ do
      varyOf [(hVary, "accept-encoding")] `shouldReturn` ["accept-encoding"]
      varyOf [(hVary, "Origin, Accept-Encoding")] `shouldReturn` ["Origin, Accept-Encoding"]
    it "leave Vary: * as it is" $
      varyOf [(hVary, "*")] `shouldReturn` ["*"]
    it "make a strong ETag weak, and leave a weak one" $ do
      strong <- run middleware (built status200 ((hETag, "\"abc\"") : json) body) zstd
      lookup hETag strong.headers `shouldBe` Just "W/\"abc\""
      weak <- run middleware (built status200 ((hETag, "W/\"abc\"") : json) body) zstd
      lookup hETag weak.headers `shouldBe` Just "W/\"abc\""

  describe "a stream" $ do
    let decodes c ps = do
          g <- run middleware (streamed json ps) (accepting [if c == Zstd then "zstd" else "gzip"])
          let input = BS.concat (map fst ps)
          (outs, ended) <- decode c [b | Wrote b <- g.events]
          return (codingOf g == Just c && ended && BS.concat outs == input)
        readableAtEachFlush c ps = do
          g <- run middleware (streamed json ps) (accepting [if c == Zstd then "zstd" else "gzip"])
          -- what the application had written at each of its flushes, and
          -- what the client could read at each flush that reached it
          let written = [BS.concat (map fst (take (i + 1) ps)) | (i, (_, True)) <- zip [0 :: Int ..] ps]
          readable <- readableAtFlushes c g.events
          return (readable == written)
        big = L.toStrict (jsonOf 200000)
        -- the edges that random pieces meet by chance only
        edges =
          [ [],
            [("", True)],
            [("", False), ("{}", False)],
            [("{}", True), ("", True), ("[]", True)],
            [("{\"a\":1}", False), ("{\"b\":2}", False)],
            [(big, True), ("", False), (big, False)]
          ]
    forM_ [Zstd, Gzip] $ \c -> do
      it ("decodes to what the application wrote, however cut and flushed (" <> show c <> ")") $
        property $
          forAll arbitraryPieces $
            \ps -> ioProperty (decodes c ps)
      it ("lets the client read at each flush all that was written before (" <> show c <> ")") $
        property $
          forAll arbitraryPieces $
            \ps -> ioProperty (readableAtEachFlush c ps)
      it ("does both with no piece, empty pieces, flushes in a row or none, and large pieces (" <> show c <> ")") $
        forM_ edges $ \ps -> do
          decodes c ps `shouldReturn` True
          readableAtEachFlush c ps `shouldReturn` True

  describe "an answer after another" $ do
    -- a compressor is kept from one answer to the next: each answer must
    -- still be its own
    let asked c = accepting [if c == Zstd then "zstd" else "gzip"]
        -- an answer written in pieces of 50 bytes, with a pause after each,
        -- so that the answers of one capability are compressed in turns
        inTurns body _ respond = respond . Wai.responseStream status200 json $ \write _ ->
          forM_ (L.toChunks body) $ \p -> write (B.byteString p) >> yield
        own c app body = do
          g <- run middleware app (asked c)
          (outs, ended) <- decode c [b | Wrote b <- g.events]
          return (codingOf g == Just c && ended && BS.concat outs == L.toStrict body)
        -- a stream that fails after its first piece, which the flush has
        -- put through the compressor, as when the client leaves
        broken _ respond = respond . Wai.responseStream status200 json $ \write flush ->
          write (B.lazyByteString (jsonOf 5000)) >> flush >> throwIO (userError "the client left")
    forM_ [Zstd, Gzip] $ \c -> do
      it ("decodes to its own body after an answer that failed in the middle (" <> show c <> ")") $
        forM_ [1 .. 8 :: Int] $ \n -> do
          run middleware broken (asked c) `shouldThrow` anyIOException
          let body = jsonOf (3000 + n)
          own c (built status200 json body) body `shouldReturn` True
      it ("decodes to its own body when 64 are compressed in turns (" <> show c <> ")") $ do
        let bodies = [jsonOf (1000 + 997 * n) | n <- [1 .. 64]]
        mapConcurrently (\body -> own c (inTurns body) body) bodies `shouldReturn` replicate 64 True

  describe "a short answer" $ do
    -- 1,000 answers of 1,093 bytes, as the report of a server's health,
    -- each from a builder: the bytes that the compression of one of them
    -- allocates, beyond those of the same answer sent as it is. Both are
    -- measured in the same build, and the body is read whole in both: the
    -- code of the application, of the test and of the libraries allocates
    -- about three times more without optimisation (haskell-dev build) than
    -- with it, so only the difference measures the middleware in either.
    -- The allocation counter of this thread counts each byte; the
    -- statistics of the runtime count them only at a collection.
    let app _ respond = respond (Wai.responseBuilder status200 json (B.lazyByteString (jsonOf 1093)))
        allocatedFor accepted = do
          start <- getAllocationCounter
          forM_ [1 .. 1000 :: Int] $ \_ -> do
            g <- run middleware app (accepting accepted)
            evaluate (sum [BS.length b | Wrote b <- g.events])
          end <- getAllocationCounter
          return ((start - end) `div` 1000)
        allocatedBy c = do
          plain <- allocatedFor []
          coded <- allocatedFor [if c == Zstd then "zstd" else "gzip"]
          return (coded - plain)
    -- the room that zstd asks for a stream is 132 kB, more than the whole
    -- of what such an answer takes without it
    it "takes no room for the output of a long stream (Zstd)" $
      allocatedBy Zstd >>= (`shouldSatisfy` (< 100000))
    -- a second buffer of 32 kB for the end of the body, and 32 kB for the
    -- output of zlib, were each more than this
    forM_ [Zstd, Gzip] $ \c ->
      it ("takes memory by its length, a few times its bytes (" <> show c <> ")") $
        allocatedBy c >>= (`shouldSatisfy` (< 32000))

  describe "a long stream" $ do
    -- 64 pieces of 1 MB of random bytes, which neither coding can shrink:
    -- 64 MB of output, which a middleware that held the body would hold
    let piece = randomBytes 1048576
        app _ respond = respond . Wai.responseStream status200 json $ \write flush ->
          forM_ [1 .. 64 :: Int] $ \_ -> write (B.byteString piece) >> flush
        grows keep c = do
          performMajorGC
          start <- liveBytes
          held <- newIORef []
          count <- newIORef (0 :: Int)
          most <- newIORef 0
          _ <- middleware app (accepting [if c == Zstd then "zstd" else "gzip"]) $ \res -> do
            let (_, _, withBody) = Wai.responseToStream res
            withBody $ \body ->
              body
                (\b -> when keep (modifyIORef' held (L.toStrict (B.toLazyByteString b) :)))
                ( do
                    k <- readIORef count
                    writeIORef count (k + 1)
                    when (k `mod` 8 == 7) $ do
                      performMajorGC
                      live <- liveBytes
                      modifyIORef' most (max (toInteger live - toInteger start))
                )
            return WaiI.ResponseReceived
          n <- sum . map BS.length <$> readIORef held
          when keep (n `shouldSatisfy` (> 60000000))
          readIORef most
    forM_ [Zstd, Gzip] $ \c ->
      it ("is compressed in constant memory (" <> show c <> ")") $
        grows False c >>= (`shouldSatisfy` (< 8000000))
    -- the measure is the same for both codings: one of them shows that it
    -- sees what is kept
    it "would hold tens of megabytes if kept, which shows that the measure sees them" $
      grows True Zstd >>= (`shouldSatisfy` (> 32000000))
  where
    liveBytes = (.gc.gcdetails_live_bytes) <$> getRTSStats

-- | What the client could read at each flush that reached it.
readableAtFlushes :: Coding -> [Event] -> IO [ByteString]
readableAtFlushes c evs = go evs [] []
  where
    go [] _ acc = return (reverse acc)
    go (Wrote b : more) sofar acc = go more (b : sofar) acc
    go (Flushed : more) sofar acc = do
      (outs, _) <- decode c (reverse sofar)
      go more sofar (BS.concat outs : acc)

-- | Arbitrary pieces of a stream: text that compresses some, of lengths from none
-- to a few kilobytes, each flushed or not.
arbitraryPieces :: Gen [(ByteString, Bool)]
arbitraryPieces = do
  n <- chooseInt (0, 30)
  vectorOf n $ do
    len <- frequency [(1, pure 0), (6, chooseInt (1, 200)), (3, chooseInt (200, 5000))]
    bytes <- vectorOf len (elements (C.unpack "{}[],:\"0123456789abcdef txid value"))
    flushed <- arbitrary
    return (C.pack bytes, flushed)

-- | Bytes that look random to a compressor, from a generator of
-- xorshift: the same each run.
randomBytes :: Int -> ByteString
randomBytes n = fst (BS.unfoldrN n step (0x9E3779B97F4A7C15 :: Word64))
  where
    step :: Word64 -> Maybe (Word8, Word64)
    step x0 =
      let x1 = x0 `xor` shiftL x0 13
          x2 = x1 `xor` shiftR x1 7
          x3 = x2 `xor` shiftL x2 17
       in Just (fromIntegral (shiftR x3 56), x3)
