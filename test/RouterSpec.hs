module RouterSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec
import Warpy.Request (PathPiece (..))
import Warpy.Server.Router

-- | A capture that takes any text.
anyText :: Text -> PathPiece
anyText n = Variable n "Text" (const True)

-- | A capture that takes decimal digits.
digits :: Text -> PathPiece
digits n = Variable n "Natural" (\t -> not (T.null t) && T.all (`elem` ['0' .. '9']) t)

-- | The routes of a path's shape, by name, with their captures.
shaped :: [([PathPiece], Text)] -> [Text] -> [(Text, [(Text, Text)])]
shaped routes segments = [(m.route, m.captures) | m <- lookupShape segments trie]
  where
    trie = foldl (\t (p, x) -> insert p x t) emptyTrie routes

-- | The routes that take a path, by name, with their captures.
found :: [([PathPiece], Text)] -> [Text] -> [(Text, [(Text, Text)])]
found routes segments = [(m.route, m.captures) | m <- lookupPath segments trie]
  where
    trie = foldl (\t (p, x) -> insert p x t) emptyTrie routes

spec :: Spec
spec = describe "the router" $ do
  it "takes a fixed segment before a capture, whatever the order of the routes" $ do
    let routes = [([Fixed "tag", anyText "name"], "tag"), ([Fixed "tag", Fixed "best"], "best")]
    map fst (found routes ["tag", "best"]) `shouldBe` ["best", "tag"]
    found routes ["tag", "red"] `shouldBe` [("tag", [("name", "red")])]
  it "goes on to the next capture when one refuses the segment" $ do
    let routes = [([Fixed "block", digits "height"], "height"), ([Fixed "block", anyText "hash"], "hash")]
    found routes ["block", "12"] `shouldBe` [("height", [("height", "12")]), ("hash", [("hash", "12")])]
    found routes ["block", "ab"] `shouldBe` [("hash", [("hash", "ab")])]
  it "backtracks out of a fixed segment that leads nowhere" $ do
    let routes = [([Fixed "a", Fixed "b", Fixed "c"], "abc"), ([Fixed "a", anyText "x", Fixed "d"], "axd")]
    found routes ["a", "b", "d"] `shouldBe` [("axd", [("x", "b")])]
  it "drops empty segments: a trailing slash is the same path" $ do
    let routes = [([Fixed "health"], "health")]
    map fst (found routes ["health", ""]) `shouldBe` ["health"]
  it "finds nothing for an unknown path" $
    found [([Fixed "health"], "health")] ["wealth"] `shouldBe` []
  it "keeps routes of one path in the order given" $ do
    let routes = [([Fixed "x"], "first"), ([Fixed "x"], "second")]
    map fst (found routes ["x"]) `shouldBe` ["first", "second"]
  it "finds the routes of a path's shape whatever the captures hold, fixed segments first" $ do
    let routes = [([Fixed "block", digits "height"], "height"), ([Fixed "block", Fixed "best"], "best")]
    found routes ["block", "zzz"] `shouldBe` []
    shaped routes ["block", "zzz"] `shouldBe` [("height", [("height", "zzz")])]
    map fst (shaped routes ["block", "best"]) `shouldBe` ["best", "height"]
    shaped routes ["block", "1", "x"] `shouldBe` []
