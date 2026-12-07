-- | The cost of compressing answers with "Warpy.Compression": for each
-- file of JSON given, the bytes that each coding and level makes of it
-- and the CPU time that it takes, through the middleware itself, and
-- through wai-extra's gzip middleware at its defaults for comparison.
--
-- > stack bench --ba 'health.json block.json ...'
--
-- The README's table was made so, on answers of haskoin-store.
module Main (main) where

import Control.Monad (forM, forM_, when)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as L
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text qualified as T
import Network.HTTP.Types (hAcceptEncoding, hContentType, status200)
import Network.Wai qualified as Wai
import Network.Wai.Internal qualified as WaiI
import Network.Wai.Middleware.Gzip qualified as Gzip
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import Text.Printf (printf)
import Warpy.Compression

-- | A way to compress: its name, the middleware and what the client
-- accepts.
data Way = Way String Wai.Middleware BS.ByteString

ways :: [Way]
ways =
  [ Way "gzip, wai-extra" (Gzip.gzip Gzip.defaultGzipSettings) "gzip",
    Way "gzip 1" (level 1 1) "gzip",
    Way "gzip 6" (level 1 6) "gzip"
  ]
    <> [Way ("zstd " <> show z) (level z 1) "zstd" | z <- [-3, -1, 1, 2, 3]]
  where
    level z g = either (error . T.unpack) id (compressing defaultCompression {zstdLevel = z, gzipLevel = g})

-- | How the application answers: with the whole body, as warpy-server
-- answers a value, or in a stream of pieces of 512 kB, each flushed, as
-- haskoin-store answers a raw block.
data Form = Whole | Pieces
  deriving (Eq, Show)

-- | The bytes sent for an answer, through a middleware.
sent :: Form -> Wai.Middleware -> BS.ByteString -> L.ByteString -> IO Int
sent form mw accept body = do
  total <- newIORef 0
  let json = [(hContentType, "application/json")]
      app _ respond = respond $ case form of
        Whole -> Wai.responseLBS status200 json body
        Pieces -> Wai.responseStream status200 json $ \write flush ->
          forM_ (cut body) $ \p -> write (B.lazyByteString p) >> flush
      cut b
        | L.null b = []
        | otherwise = let (p, rest) = L.splitAt 524288 b in p : cut rest
      req = Wai.defaultRequest {Wai.requestHeaders = [(hAcceptEncoding, accept)]}
  _ <- mw app req $ \res -> do
    let (_, _, withBody) = Wai.responseToStream res
    withBody $ \stream ->
      stream (\b -> modifyIORef' total (+ fromIntegral (L.length (B.toLazyByteString b)))) (return ())
    return WaiI.ResponseReceived
  readIORef total

-- | The bytes out and the CPU seconds of one answer, over as many runs
-- as take a second of CPU, and at least one.
measure :: Form -> Way -> L.ByteString -> IO (Int, Double)
measure form (Way _ mw accept) body = go 0 0
  where
    go :: Int -> Integer -> IO (Int, Double)
    go runs spent = do
      start <- getCPUTime
      out <- sent form mw accept body
      end <- getCPUTime
      let spent' = spent + (end - start)
      if spent' >= 1000000000000 || runs >= 9999
        then return (out, fromIntegral spent' / 1e12 / fromIntegral (runs + 1))
        else go (runs + 1) spent'

main :: IO ()
main = do
  files <- getArgs
  when (null files) (fail "give the files of JSON to compress")
  printf
    header
    ("answer" :: String)
    ("bytes" :: String)
    ("way" :: String)
    ("out" :: String)
    ("ratio" :: String)
    ("CPU" :: String)
  forM_ files $ \file -> do
    body <- L.fromStrict <$> BS.readFile file
    -- an answer longer than a piece is measured as a stream of pieces too
    forM_ (Whole : [Pieces | L.length body > 524288]) $ \form -> do
      results <- forM ways $ \w@(Way name _ _) -> (name,) <$> measure form w body
      forM_ results $ \(name, (out, cpu)) -> do
        let named = file <> (if form == Pieces then " (pieces)" else "")
            ratio = 100 * fromIntegral out / fromIntegral (L.length body) :: Double
        printf row named (L.length body) name out ratio (showTime cpu)

header, row :: String
header = "%-28s %10s  %-16s %12s %7s %12s\n"
row = "%-28s %10d  %-16s %12d %6.1f%% %12s\n"

showTime :: Double -> String
showTime s
  | s >= 1 = printf ("%.2f s" :: String) s
  | s >= 1e-3 = printf ("%.2f ms" :: String) (s * 1e3)
  | otherwise = printf ("%.1f us" :: String) (s * 1e6)
