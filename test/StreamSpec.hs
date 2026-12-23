{-# LANGUAGE NumericUnderscores #-}
-- No full laziness: with optimisation, GHC would float the toy server's
-- long lists out to constants of the module, which stay live once read
-- and count against the bound of the tests after them.
{-# OPTIONS_GHC -fno-full-laziness #-}

-- | Streams of each form served by 'serve', 50 MB of them through a client
-- whose bound on an answer is 4 KiB: each is read whole, in the memory of a
-- few pieces at both ends, and 'callStrict' refuses it at the bound.
module StreamSpec (spec) where

import Control.Monad (when)
import Data.Aeson qualified as A
import Data.Aeson.Encoding qualified as E
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import Network.Wai.Handler.Warp qualified as Warp
import System.Mem (performMajorGC)
import Test.Hspec
import Toy (ToyError, toyErrors, toyInfo)
import Warpy
import Warpy.Server

-- | The size of each stream, and the bound on an answer.
total, bound :: Int
total = 50_000_000
bound = 4096

-- | A text of a thousand bytes, one item of a list or line.
wordJson :: Json Text
wordJson = jsonOf "Word" string E.text (A.withText "Word" return)

-- | The documentation of the hex in a field: the value whole.
rawJson :: Json ByteString
rawJson =
  jsonOf "Raw" (object [field "result" string]) (const (E.pairs mempty)) (const (fail "documentation only"))

longList, longLines :: Endpoint () (Stream Text)
longList = get "A long list" (segment "list") (jsonList wordJson)
longLines = get "Long lines" (segment "lines") (jsonLines wordJson)

longBytes, longHex :: Endpoint () (Stream ByteString)
longBytes = get "Many bytes" (segment "bytes") (octets "application/octet-stream" string)
longHex = get "A long hex string in a field" (segment "hex") (jsonStream rawJson (InField "result" HexString))

-- | A page of one item, so many times.
pages :: Int -> a -> Stream a
pages n x = stream (replicate n (return [x]))

-- | The four streams on warpy-server, and a client bounded at 4 KiB.
withBounded :: (Client ToyError -> IO a) -> IO a
withBounded act = case application (defaultSettings toyInfo toyErrors) routes of
  Left ps -> fail (T.unpack (T.unlines ps))
  Right app -> Warp.testWithApplication (return app) $ \port -> do
    let url = "http://127.0.0.1:" <> T.pack (show port) <> "/"
    newClient toyErrors defaultTransportSettings {maxAnswer = Just bound} url >>= either (fail . T.unpack) act
  where
    word = T.replicate 1000 "x"
    routes :: [Route () ()]
    routes =
      [ serve longList (\() -> return (pages (total `div` 1002) word)),
        serve longLines (\() -> return (pages (total `div` 1003) word)),
        serve longBytes (\() -> return (pages (total `div` 1000) (BS.replicate 1000 120))),
        -- each byte is two digits of hex
        serve longHex (\() -> return (pages (total `div` 2000) (BS.replicate 1000 171)))
      ]

-- | Read a stream with 'withCall': how many items and bytes came, and the
-- most memory live at a major collection every 5 MB above what was live
-- before, server included.
measured :: Client ToyError -> Endpoint () (Stream a) -> (a -> Int) -> IO (Either (Failure ToyError) (Int, Int, Int))
measured c e size = withCall c e () $ \next -> do
  -- what was live before the read (the rest of the process, earlier
  -- tests included) is not the read's
  performMajorGC
  base <- fromIntegral . (.gc.gcdetails_live_bytes) <$> getRTSStats
  peak <- newIORef 0
  let loop !n !b !mark =
        next >>= \case
          Nothing -> return (n, b)
          Just x -> do
            let b' = b + size x
            when (b' >= mark) $ do
              performMajorGC
              live <- fromIntegral . (.gc.gcdetails_live_bytes) <$> getRTSStats
              modifyIORef' peak (max (live - base))
            loop (n + 1) b' (if b' >= mark then mark + 5_000_000 else mark)
  (n, b) <- loop (0 :: Int) 0 5_000_000
  (,,) n b <$> readIORef peak

spec :: Spec
spec = describe "a stream of 50 MB served through a bound of 4 KiB" $ do
  -- a few pieces read ahead, the chunks of the network, and the rest of the
  -- process: a body held whole would be 50 MB, and the actions that were
  -- run, held until the end, 3 MB or more with optimisation
  let fits peak = peak < 1_500_000
  it "sends a JSON list a page at a time" $ withBounded $ \c -> do
    Right (n, b, peak) <- measured c longList T.length
    (n, b) `shouldBe` (total `div` 1002, 1000 * (total `div` 1002))
    peak `shouldSatisfy` fits
  it "sends JSON lines a page at a time" $ withBounded $ \c -> do
    Right (n, b, peak) <- measured c longLines T.length
    (n, b) `shouldBe` (total `div` 1003, 1000 * (total `div` 1003))
    peak `shouldSatisfy` fits
  it "sends bytes a part at a time" $ withBounded $ \c -> do
    Right (_, b, peak) <- measured c longBytes BS.length
    b `shouldBe` total
    peak `shouldSatisfy` fits
  it "sends hex in a field of JSON a part at a time" $ withBounded $ \c -> do
    Right (_, b, peak) <- measured c longHex BS.length
    b `shouldBe` total `div` 2
    peak `shouldSatisfy` fits
  it "is refused whole by the client at the bound" $ withBounded $ \c -> do
    let tooLarge = \case
          Left (AnswerTooLarge _) -> True
          _ -> False
    callStrict c longHex () >>= (`shouldSatisfy` tooLarge)
