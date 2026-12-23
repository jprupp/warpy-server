module QuerySpec (spec) where

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Internal qualified as BI
import Data.IORef (newIORef, readIORef, writeIORef)
import Foreign.ForeignPtr (plusForeignPtr)
import Network.HTTP.Types (status200)
import Network.HTTP.Types qualified as H
import Network.Wai qualified as Wai
import Network.Wai.Internal (ResponseReceived (..))
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (elements, forAll, listOf, (===))
import Warpy.Server.Query

spec :: Spec
spec = do
  describe "parseQuery" $ do
    prop "reads any query string as http-types does" $
      forAll (BS.concat <$> listOf (elements pieces)) $
        \q -> parseQuery q === H.parseQuery q
    it "reads empty parameters, and none after the last separator" $ do
      parseQuery "?a=1&&b&c=&" `shouldBe` [("a", Just "1"), ("", Nothing), ("b", Nothing), ("c", Just "")]
      map parseQuery ["", "?", "&"] `shouldBe` [[], [], [("", Nothing)]]
    it "copies no value that has no escapes" $ do
      let query@(BI.BS start _) = "?txids=" <> C.replicate 64 'a' <> "," <> C.replicate 64 'b'
      [value `plusForeignPtr` (-7) | (_, Just (BI.BS value _)) <- parseQuery query] `shouldBe` [start]
  describe "quickQuery" $
    it "gives the parameters of the raw query string" $ do
      seen <- newIORef Nothing
      let app req respond = writeIORef seen (Just (Wai.queryString req)) >> respond (Wai.responseLBS status200 [] "")
          asked = Wai.defaultRequest {Wai.rawQueryString = "?count=1&all", Wai.queryString = []}
      ResponseReceived <- quickQuery app asked (\_ -> return ResponseReceived)
      readIORef seen `shouldReturn` Just [("count", Just "1"), ("all", Nothing)]
  where
    pieces = ["a", "b", "=", "&", ";", "?", "+", "%", "%2", "%2C", "%2c", "%zz", "%C3%A9", "\xff", "é"]
