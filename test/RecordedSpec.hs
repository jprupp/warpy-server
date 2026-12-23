-- |
-- Module      : RecordedSpec
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The exact bytes of the JSON that a server writes, and what becomes of the
-- JSON that it is sent, as recorded in two files:
--
-- * @test\/data\/written.txt@: errors, the OpenAPI document, the page of the
--   documentation, and values of the toy API;
-- * @test\/data\/read.txt@: documents, each with the value read from it, as
--   the codec writes it back, or @Nothing@ for one refused; and the answers
--   to a few refused bodies, whose wording a user of the server sees.
--
-- A line of a file is the name of its section, what went in and what came
-- out, as Haskell shows them. The inputs are those of this module. Another
-- way to write or read JSON changes the three functions at its top, and not
-- the files.
--
-- To make a file again, delete it and run this module in the folder of the
-- package: it writes the file and fails, saying so. Read the difference
-- before you commit it: it is a change of what users of the server see.
module RecordedSpec (spec) where

import Control.Exception (ErrorCall (..), throwIO)
import Control.Monad (forM, forM_, unless)
import Data.ByteString (ByteString)
import Data.ByteString.Builder qualified as B
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as L
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types
import Network.Wai qualified as Wai
import Network.Wai.Internal qualified as WaiI
import System.Directory (doesFileExist)
import Test.Hspec
import Toy
import ToyServer
import Warpy
import Warpy.Docs (docsPage)
import Warpy.Pattern qualified as P
import Warpy.Server

-- | The JSON of a value.
encoded :: Json a -> a -> L.ByteString
encoded = encodeJson

-- | The value of a JSON document, or why it is refused.
decoded :: Json a -> L.ByteString -> Either Text a
decoded = decodeJson

-- | Numbers with a fraction, which no type of the toy API has.
doublesJson :: Json [Double]
doublesJson = aeson "Doubles" (array number)

spec :: Spec
spec = do
  describe "what is written" (recorded "test/data/written.txt" written)
  describe "what is read" (recorded "test/data/read.txt" readBack)

-- | A name without spaces, and the lines of what the code does now.
type Section = (String, IO [String])

-- | Hold each section to its lines in a file, or make the file.
recorded :: FilePath -> [Section] -> Spec
recorded file sections = beforeAll linesOfFile $ do
  forM_ sections $ \(name, make) -> it name $ \old -> do
    now <- make
    let earlier = filter ((== name) . takeWhile (/= ' ')) old
    [(was, is) | (was, is) <- zip earlier now, was /= is] `shouldBe` []
    length now `shouldBe` length earlier
  it "has no other sections" $ \old ->
    filter ((`notElem` map fst sections) . takeWhile (/= ' ')) old `shouldBe` []
  where
    linesOfFile = do
      there <- doesFileExist file
      unless there $ do
        concat <$> mapM snd sections >>= writeFile file . unlines
        expectationFailure (file <> " was missing and is now written: read it, and run the tests again")
      lines <$> readFile file

-- | A line of a section: what went in, and what came out.
line :: (Show a, Show b) => String -> a -> b -> String
line name x y = unwords [name, showsPrec 11 x "", showsPrec 11 y ""]

-- * What is written

written :: [Section]
written =
  [ values "item" itemJson itemsToWrite,
    values "number" numberJson [Number 0 1, Number minBound maxBound, Number (-1) 10],
    values "health" healthJson [Health True Nothing [], Health False (Just 0) awkward, Health True (Just huge) [""]],
    values "balances-main" (balancesJson Main) (balancesOf "m"),
    values "balances-test" (balancesJson Test) (balancesOf "t"),
    values "tx" txJson [TxJson "" 0, TxJson "00ff" 250, TxJson (T.replicate 32 "ab") maxBound],
    values "dbstats" dbStatsJson stats,
    values "subscribe" subscribeJson [Subscribe [], Subscribe awkward],
    values "event" eventJson ([Event "" minBound, Event "blocks" maxBound] <> [Event t 1 | t <- awkward]),
    values "list" (list numberJson) [[], [Number 1 1], [Number k (k * k) | k <- [1 .. 200]]],
    values "nullable" (nullableJson numberJson) [Nothing, Just (Number 1 1)],
    values "boolean" booleanJson [True, False],
    ("errors", mapM errorLine errorsToWrite),
    ("answers", concat <$> sequence [toyAnswers, unwellAnswers, changedAnswers, streamAnswers]),
    ("page", return [line "page" (t, f, a) (docsPage t f a) | (t, f, a) <- pages]),
    ("document", documents)
  ]
  where
    values :: (Show a) => String -> Json a -> [a] -> Section
    values name j xs = (name, return [line name x (encoded j x) | x <- xs])
    errorLine e = line "errors" e <$> answerOf (errorResponse toyErrors e)

-- | Texts that JSON escapes, or might.
awkward :: [Text]
awkward =
  [ "",
    "say \"hi\" \\ / 'there'",
    T.pack ['\0' .. '\31'],
    "\DEL\x80\x9f\xa0",
    "caf\xe9 \x20bf \x65e5\x672c",
    "\x2028\x2029\xfeff\xfffd\xffff",
    "\x1f600\x10ffff",
    "</script><!-- & -->"
  ]

-- | A number that no machine word holds.
huge :: (Num a) => a
huge = 123456789012345678901234567890

itemsToWrite :: [Item]
itemsToWrite =
  [ Item (ItemId 0) "" [] Nothing,
    Item (ItemId maxBound) "lamp" ["light"] (Just 0),
    Item (ItemId 7) "coin" ["a", "", "a"] (Just 2100000000000000),
    Item (ItemId 8) "huge" [] (Just huge),
    Item (ItemId 9) "long" [T.pack (show k) | k <- [1 .. 300 :: Int]] (Just 18446744073709551616)
  ]
    <> [Item (ItemId 1) t [t] (Just 1) | t <- awkward]

balancesOf :: Text -> [Map Address Balance]
balancesOf prefix =
  [ Map.empty,
    Map.fromList [(Address (prefix <> "abc"), Balance 0 0)],
    Map.fromList [(Address (prefix <> "b"), Balance 2100000000000000 1), (Address (prefix <> "a"), Balance huge huge)]
  ]

stats :: [DbStats]
stats =
  [ DbStats 0 (Cache Nothing Nothing) [],
    DbStats
      1764900000
      (Cache (Just 1073741824) (Just 0))
      [Family "default" (Just 4096) [Just 1, Nothing], Family "" Nothing [], Family "x" (Just huge) (replicate 7 Nothing)]
  ]

errorsToWrite :: [ToyError]
errorsToWrite =
  [NotFound, ServerError, TooLarge, Busy, WrongMethod ["GET", "HEAD"], Conflict [], Conflict awkward]
    <> [Conflict [T.pack (show k) | k <- [1 .. 200 :: Int]]]
    <> map UserError awkward

-- | An answer of an application: its status, headers and body.
type Answer = (Int, ResponseHeaders, L.ByteString)

answerOf :: Wai.Response -> IO Answer
answerOf res = do
  let (st, hs, withBody) = Wai.responseToStream res
  out <- newIORef mempty
  withBody $ \send -> send (\b -> modifyIORef' out (<> b)) (return ())
  sent <- B.toLazyByteString <$> readIORef out
  return (st.statusCode, hs, sent)

-- | The answer of an application to a request, with no connection between.
asked :: Wai.Application -> Method -> ByteString -> RequestHeaders -> ByteString -> IO Answer
asked app m target hs sent = do
  chunks <- newIORef [sent]
  got <- newIORef Nothing
  let (p, q) = C.break (== '?') target
      next = atomicModifyIORef' chunks $ \case
        [] -> ([], "")
        c : cs -> (cs, c)
      req =
        Wai.setRequestBodyChunks
          next
          Wai.defaultRequest
            { Wai.requestMethod = m,
              Wai.rawPathInfo = p,
              Wai.pathInfo = decodePathSegments p,
              Wai.rawQueryString = q,
              Wai.queryString = parseQuery q,
              Wai.requestHeaders = hs
            }
  _ <- app req $ \res -> do
    answerOf res >>= writeIORef got . Just
    return WaiI.ResponseReceived
  readIORef got >>= maybe (throwIO (ErrorCall "no answer")) return

applicationOf :: Settings ToyError () () -> [Route () ()] -> IO Wai.Application
applicationOf s = either (fail . T.unpack . T.unlines) return . application s

toySettings :: Settings ToyError () ()
toySettings = defaultSettings toyInfo toyErrors

-- | The lines of requests to an application.
answersTo :: String -> String -> Wai.Application -> [(Method, ByteString, RequestHeaders, ByteString)] -> IO [String]
answersTo section about app reqs =
  forM reqs $ \(m, target, hs, sent) -> line section (about, m, target, sent) <$> asked app m target hs sent

gets :: [ByteString] -> [(Method, ByteString, RequestHeaders, ByteString)]
gets targets = [(methodGet, t, [], "") | t <- targets]

toyAnswers :: IO [String]
toyAnswers = do
  app <- newState >>= applicationOf toySettings . routes Main
  answersTo "answers" "toy" app $
    gets
      [ "/item/7",
        "/item/7?brief=true",
        "/item/8",
        "/item/zzz",
        "/item/4294967296",
        "/nothing/here",
        "/items?limit=2&tags=a|b,%22%C3%A9%22",
        "/items?limit=0",
        "/items?offset=10001",
        "/items?order=%22%5C%0A%F0%9F%98%80%FF",
        "/items?%22%5C%0A=1&x=2",
        "/numbers",
        "/numbers?count=0",
        "/numbers?count=3",
        "/numbers?count=1001",
        "/health",
        "/compat/balance?active=ma|mb",
        "/compat/balance?active=ta",
        "/compat/rawtx/00ff",
        "/dbstats",
        "/events"
      ]
      <> [ (methodDelete, "/item/7", [], ""),
           (methodDelete, "/items", [], ""),
           (methodPost, "/items", [(hContentType, "application/x-www-form-urlencoded")], "limit=1&tags=%C3%A9"),
           (methodPost, "/notes", [], "00 ff"),
           (methodPost, "/notes", [], "0"),
           (methodPost, "/notes", [], "\xff"),
           (methodPost, "/notes", [], C.replicate 1001 '0')
         ]

unwellAnswers :: IO [String]
unwellAnswers = do
  st <- newState
  writeIORef st.healthy False
  app <- applicationOf toySettings (routes Main st)
  answersTo "answers" "unwell" app $ gets ["/health"] <> [(methodGet, "/events", upgrade, "")]
  where
    upgrade =
      [ ("Connection", "Upgrade"),
        ("Upgrade", "websocket"),
        ("Sec-WebSocket-Version", "13"),
        ("Sec-WebSocket-Key", "dGhlIHNhbXBsZSBub25jZQ==")
      ]

-- | Under settings that answer otherwise, and from a handler that breaks.
changedAnswers :: IO [String]
changedAnswers = do
  toy <- routes Main <$> newState
  let broken = serve (get "Broken" (segment "broken") (json numberJson)) (\() -> throwIO (ErrorCall "broken"))
      under s = applicationOf s (broken : toy)
  internal <- under toySettings
  named' <- under toySettings {badCapture = RefusedByRoute}
  hidden <- under toySettings {wrongMethod = NotFound404}
  starting <- under toySettings {fallback = Just (\_ -> return Busy)}
  concat
    <$> sequence
      [ answersTo "answers" "internal" internal (gets ["/broken"]),
        answersTo "answers" "refused-by-route" named' (gets ["/item/%22%C3%A9%5C"]),
        answersTo "answers" "wrong-method-hidden" hidden [(methodDelete, "/item/7", [], "")],
        answersTo "answers" "fallback" starting (gets ["/nothing/here"])
      ]

-- | Lists whole and in pages, some of them empty, as an array and as lines.
streamAnswers :: IO [String]
streamAnswers = do
  app <-
    applicationOf toySettings $
      concat
        [ [ serve (get "Array" (segment ("array-" <> name)) (jsonList itemJson)) (\() -> return s),
            serve (get "Lines" (segment ("lines-" <> name)) (jsonLines itemJson)) (\() -> return s)
          ]
        | (name, s) <- streams
        ]
  answersTo "answers" "streams" app . gets $
    [TE.encodeUtf8 ("/" <> kind <> name) | kind <- ["array-", "lines-"], (name, _) <- streams]
  where
    a = Item (ItemId 1) "a\"\n" [] Nothing
    b = Item (ItemId 2) "\x1f600" ["x"] (Just 1)
    streams =
      [ ("none", streamOf []),
        ("one", streamOf [a]),
        ("two", streamOf [a, b]),
        ("no-pages", stream []),
        ("empty-pages", stream (map return [[], [], []])),
        ("pages", stream (map return [[], [a, b], [], [a]]))
      ]

-- | Titles, addresses of the file and folders of the assets.
pages :: [(Text, Text, Text)]
pages =
  ("Toy API", "openapi.json", "swagger-ui")
    : [(t, "../openapi.json", "../../swagger-ui") | t <- awkward]
      <> [("Toy API", t, "") | t <- awkward]

documents :: IO [String]
documents = do
  toy <- newState >>= applicationOf toySettings . routes Main
  whole <- answersTo "document" "toy" toy (gets ["/docs/", "/docs/openapi.json"])
  small <- fmap concat . forM smallDocuments $ \(about, i, rs) -> do
    app <- applicationOf toySettings {apiInfo = i} rs
    answersTo "document" about app (gets ["/docs/openapi.json"])
  placed <- forM placements $ \(about, ps, targets) -> do
    app <- applicationOf toySettings {apiInfo = info "Small" "1", docs = Just ps} [tick]
    answersTo "document" about app (gets targets)
  return (whole <> small <> concat placed)
  where
    placements =
      [ ( "as-an-older-site",
          DocsPaths {page = [], json = ["openapi.json"], alsoJson = [["swagger.yaml"], ["old", "api.json"]], assets = []},
          ["/", "/openapi.json", "/swagger.yaml", "/old/api.json"]
        ),
        ( "apart",
          DocsPaths {page = ["a", "page"], json = ["a", "files", "api\"<\x1f600>.json"], alsoJson = [], assets = ["b"]},
          ["/a/page/", "/a/files/api%22%3C%F0%9F%98%80%3E.json"]
        )
      ]

tick :: Route () ()
tick = serve (get "A number" (segment "tick") (json numberJson)) (\() -> return (Number 1 1))

-- | Small APIs: each part of what a document says of its API, absent and
-- present, and each kind of schema.
smallDocuments :: [(String, Info, [Route () ()])]
smallDocuments =
  [ ("no-routes", info "Small" "1", []),
    ("info-empty-parts", Info "" "" (Just "") (Just (Contact Nothing Nothing Nothing)) (Just (License "" Nothing)) [] [], [tick]),
    ( "info-full",
      Info
        "Small"
        "1.2.3"
        (Just "A *small* API.\n\nTwo paragraphs.")
        (Just (Contact (Just "Maker") (Just "https://example.com") (Just "maker@example.com")))
        (Just (License "MIT" (Just "https://example.com/licence")))
        ["https://example.com/", "/v1"]
        [("One", "The first"), ("Two", "")],
      [tick]
    ),
    ("schemas", info "Small" "1", [answering "schemas" (jsonOf "Shapes" shapes numberJson.encode numberJson.decode) (Number 1 1)]),
    ("examples", info "Small" "1", [answering "examples" doublesJson doubles]),
    ("balances-main", info "Small" "1", [serve (balances Main) (\_ -> return Map.empty)]),
    ("balances-test", info "Small" "1", [serve (balances Test) (\_ -> return Map.empty)]),
    ( "error-samples",
      info "Small" "1",
      [ serve
          (foldr (documentError toyErrors "Refused") (get "Refuses" (segment "refuses") (json numberJson)) (map UserError awkward))
          (\() -> throwIO NotFound)
      ]
    )
  ]
    <> [("info-text-" <> show k, Info t t (Just t) Nothing Nothing [t] [(t, t)], [tick]) | (k, t) <- zip [0 :: Int ..] awkward]
  where
    answering name j x = serve (exampleAnswers [x] (get "An example" (segment name) (json j))) (\() -> return x)
    doubles = [0, -0.0, 1, 0.1, -2.5, 1.0e-2, 1.0e-7, 123456.789, 1.0e20, 1.0e21, 1.0e22, 5.0e-324, 1.7976931348623157e308]
    shapes =
      openObject
        [ field "any" anything,
          field "text" (described "Any \"text\"" string),
          field "date" (withFormat "date-time" string),
          field "short" (lengthBetween (Just 0) (Just 1000000) string),
          field "long" (lengthBetween Nothing (Just maxBound) string),
          field "hex" (hexString (Just 32)),
          field "decimal" decimalString,
          field "pattern" (matching (P.literal "\\\"/" <> P.oneOrMore (P.charIn [('a', 'z')])) string),
          field "integer" integer,
          field "int32" (integerBetween (Just (-2147483648)) (Just 2147483647)),
          field "uint64" (integerBetween (Just 0) (Just 18446744073709551615)),
          field "huge" (integerBetween (Just (negate huge)) (Just huge)),
          field "round" (integerBetween Nothing (Just 1000000000000000000000000)),
          field "number" number,
          field "boolean" boolean,
          field "null" nullSchema,
          field "nullable" (nullable string),
          field "array" (array (array boolean)),
          field "dictionary" (dictionary integer),
          field "enum" (enum awkward),
          optionalField "optional" (object []),
          optionalField "key \"\\\x1f600" (anyOf [])
        ]

-- * What is read

readBack :: [Section]
readBack =
  [ documentsOf "item" itemJson itemDocuments,
    documentsOf "number" numberJson $
      variations "{\"n\":1,\"square\":2}"
        <> ["{\"square\":2,\"n\":1}", "{\"n\":1}", "{\"n\":null,\"square\":2}", "{\"n\":1,\"n\":3,\"square\":2}"]
        <> ["{\"n\":" <> v <> ",\"square\":2}" | v <- numberTexts],
    documentsOf "health" healthJson $
      variations "{\"ok\":true,\"height\":100,\"problems\":[]}"
        <> [ "{\"problems\":[\"a\",\"b\"],\"height\":null,\"ok\":false}",
             "{\"ok\":true,\"problems\":[]}",
             "{\"ok\":1,\"height\":100,\"problems\":[]}",
             "{\"ok\":\"true\",\"height\":100,\"problems\":[]}",
             "{\"ok\":True,\"height\":100,\"problems\":[]}",
             "{\"ok\":null,\"height\":100,\"problems\":[]}",
             "{\"ok\":true,\"height\":100,\"problems\":null}",
             "{\"ok\":true,\"height\":100,\"problems\":[null]}",
             "{\"ok\":true,\"height\":100,\"problems\":\"a\"}",
             "{\"ok\":true,\"height\":100,\"problems\":{}}"
           ],
    documentsOf "balances-main" (balancesJson Main) balanceDocuments,
    documentsOf "balances-test" (balancesJson Test) balanceDocuments,
    documentsOf "tx" txJson (variations "{\"hash\":\"00ff\",\"size\":250}" <> ["{\"hash\":\"zz\",\"size\":-1}"]),
    documentsOf "dbstats" dbStatsJson $
      variations "{\"time\":1,\"cache\":{\"capacity\":2,\"usage\":3},\"families\":[]}"
        <> [ "{\"families\":[{\"files_by_level\":[1,null],\"live_data\":null,\"name\":\"x\"}],\"cache\":{},\"time\":0}",
             "{\"time\":1,\"cache\":null,\"families\":[]}",
             "{\"time\":1,\"cache\":[],\"families\":[]}",
             "{\"time\":1,\"cache\":{},\"families\":[{\"name\":\"x\",\"files_by_level\":[]}]}",
             "{\"time\":1,\"cache\":{},\"families\":[[]]}"
           ]
        <> ["{\"time\":" <> v <> ",\"cache\":{\"capacity\":" <> v <> "},\"families\":[]}" | v <- ["-1", "1.0", "1e3", "1.5", "null"]]
        <> ["{\"time\":1,\"cache\":{\"capacity\":" <> v <> "},\"families\":[]}" | v <- numberTexts],
    documentsOf "subscribe" subscribeJson $
      variations "{\"subscribe\":[\"blocks\"]}" <> ["{\"subscribe\":[]}", "{\"subscribe\":[1]}", "{\"subscribe\":\"blocks\"}"],
    documentsOf "event" eventJson (variations "{\"topic\":\"blocks\",\"seq\":1}"),
    documentsOf "list" (list numberJson) $
      variations "[{\"n\":1,\"square\":1},{\"n\":2,\"square\":4}]" <> ["[]", " [ ] ", "[null]", "[,]", "[[]]", "null", "[{\"n\":1,\"square\":1} {}]"],
    documentsOf "nullable" (nullableJson numberJson) ["null", " null ", "nul", "nulll", "NULL", "null null", "{\"n\":1,\"square\":1}", "0"],
    documentsOf "boolean" booleanJson ["true", "false", " true\n", "True", "tru", "truee", "1", "\"true\"", "null"],
    ("bodies", bodiesSent)
  ]
  where
    documentsOf :: String -> Json a -> [L.ByteString] -> Section
    documentsOf name j ds = (name, return [line name d (either (const Nothing) (Just . encoded j) (decoded j d)) | d <- ds])
    balanceDocuments =
      variations "{\"mabc\":{\"final_balance\":1,\"n_tx\":2}}"
        <> variations "{\"tabc\":{\"final_balance\":1,\"n_tx\":2}}"
        <> [ "{}",
             "{\"mb\":{\"n_tx\":2,\"final_balance\":1},\"ma\":{\"final_balance\":3,\"n_tx\":4}}",
             "{\"m\\u0061\":{\"final_balance\":1,\"n_tx\":2}}",
             "{\"ma\":{\"final_balance\":1,\"n_tx\":2},\"ma\":{\"final_balance\":3,\"n_tx\":4}}",
             "{\"ma\":{\"final_balance\":1,\"n_tx\":2},\"m\\u0061\":{\"final_balance\":3,\"n_tx\":4}}",
             "{\"ma\":null}",
             "{\"m1\":{\"final_balance\":1,\"n_tx\":2}}"
           ]

-- | What surrounds a document and what breaks it, for any object or array.
variations :: L.ByteString -> [L.ByteString]
variations d =
  [ d,
    " \t\r\n" <> d <> " \t\r\n",
    spacedOut,
    "\f" <> d,
    d <> "\v",
    "\xc2\xa0" <> d,
    d <> "\0",
    "\xef\xbb\xbf" <> d,
    d <> d,
    d <> " x",
    d <> ",",
    d <> " // comment",
    "[" <> d <> "]",
    "",
    " ",
    "null",
    "{}",
    "[]",
    "0",
    "\"\"",
    "\xff\xfe"
  ]
    <> [L.take n d | n <- [1, 7 .. L.length d - 1]]
    <> [ unended <> more <> close
       | more <- [",", " ,", ",\"new\":1", ",\"new\":{\"a\":[1,\"\\u00e9\",null,{}]}", ",new:1", ",'new':1", ",\"new\"", ",\"new\":", " \"new\":1"]
       ]
  where
    close = L.drop (L.length d - 1) d
    unended = L.take (L.length d - 1) d
    spacedOut = L.concatMap (\c -> if L.elem c "{}[]:," then " " <> L.singleton c <> "\n" else L.singleton c) d

itemDocuments :: [L.ByteString]
itemDocuments =
  variations "{\"id\":7,\"name\":\"lamp\",\"tags\":[\"light\"],\"price\":1200}"
    <> [ "{\"price\":1200,\"tags\":[\"light\"],\"name\":\"lamp\",\"id\":7}",
         -- a field twice, and once by an escape
         "{\"id\":7,\"id\":8,\"name\":\"lamp\",\"tags\":[],\"price\":1}",
         "{\"id\":7,\"id\":null,\"name\":\"lamp\",\"tags\":[],\"price\":1}",
         "{\"id\":\"x\",\"id\":8,\"name\":\"lamp\",\"tags\":[],\"price\":1}",
         "{\"id\":7,\"\\u0069d\":8,\"name\":\"lamp\",\"tags\":[],\"price\":1}",
         "{\"\\u0069\\u0064\":7,\"name\":\"lamp\",\"tags\":[],\"price\":1}",
         "{\"ID\":7,\"name\":\"lamp\",\"tags\":[],\"price\":1}",
         -- absent, and null
         "{\"id\":7,\"name\":\"lamp\",\"tags\":[\"light\"]}",
         "{\"id\":7,\"name\":\"lamp\",\"tags\":[\"light\"],\"price\":null}",
         "{\"name\":\"lamp\",\"tags\":[\"light\"],\"price\":1}",
         "{\"id\":7,\"name\":\"lamp\",\"tags\":null,\"price\":1}",
         "{\"id\":7,\"name\":\"lamp\",\"tags\":[\"light\",],\"price\":1}",
         -- an ignored field is checked all the same
         "{\"id\":7,\"name\":\"lamp\",\"tags\":[],\"price\":1,\"x\":01}",
         "{\"id\":7,\"name\":\"lamp\",\"tags\":[],\"price\":1,\"x\":\"\\ud800\"}",
         "{\"id\":7,\"name\":\"lamp\",\"tags\":[],\"price\":1,\"x\":\"\xff\"}",
         "{\"id\":7,\"name\":\"lamp\",\"tags\":[],\"price\":1,\"\xff\":1}",
         "{\"id\":7,\"name\":\"lamp\",\"tags\":[],\"price\":1,\"x\":1e1000000000}",
         "{\"id\":7,\"name\":\"lamp\",\"tags\":[],\"price\":1,\"x\":" <> L.replicate 500 91 <> L.replicate 500 93 <> "}",
         "{\"id\":7,\"name\":\"lamp\",\"tags\":[],\"price\":1,\"x\":" <> L.replicate 500 91 <> L.replicate 499 93 <> "}"
       ]
    <> ["{\"id\":" <> v <> ",\"name\":\"lamp\",\"tags\":[],\"price\":1}" | v <- numberTexts]
    <> ["{\"id\":7,\"name\":\"lamp\",\"tags\":[],\"price\":" <> v <> "}" | v <- numberTexts]
    <> ["{\"id\":7,\"name\":" <> v <> ",\"tags\":[],\"price\":1}" | v <- stringTexts]

-- | What stands where a number is wanted.
numberTexts :: [L.ByteString]
numberTexts =
  ["0", "-0", "-0.0", "1.0", "1e3", "1E3", "1e+3", "1.50e1", "1000e-3", "0e5", "1.5", "1e-1", "-1", "-1e2"]
    <> ["4294967295", "4294967296", "9223372036854775807", "9223372036854775808", "-9223372036854775808", "-9223372036854775809"]
    <> ["9223372036854775807.0", "18446744073709551616", "123456789012345678901234567890"]
    <> ["1e18", "1e19", "1e400", "1E400", "1e1024", "1e1025", "10e1024", "1e-1024", "1e-1025", "0e1000000000", "1e1000000000", "1e-1000000000"]
    <> ["01", "-", "-01", "+1", ".5", "1.", "1.e1", "1e", "1e+", "0x10", "1_000", "NaN", "Infinity", "1 2"]
    <> ["\"1\"", "\"\"", "null", "true", "[1]", "[]", "{}"]

-- | What stands where a text is wanted.
stringTexts :: [L.ByteString]
stringTexts =
  ["\"\"", "\"a\\\"b\\\\c\\/d\\b\\f\\n\\r\\t\"", "\"\\u0041\\u00e9\\u00E9\\u20ac\"", "\"\\u0000\"", "\"\\u007f\\u001f\""]
    -- surrogates: a pair, one alone, two in the wrong order
    <> ["\"\\ud83d\\ude00\"", "\"\\uD83D\\uDE00\"", "\"\\ud83d\"", "\"\\ude00\"", "\"\\ude00\\ud83d\"", "\"\\ud83dx\"", "\"\\ud83d\\n\"", "\"\\ud83d\\u0041\""]
    <> ["\"\\U0041\"", "\"\\u004\"", "\"\\u00g1\"", "\"\\x41\"", "\"\\'\"", "\"\\a\"", "\"\\\"", "\"a", "'a'", "a"]
    -- bytes as they are: control characters, UTF-8, and what is not UTF-8
    <> ["\"\n\"", "\"\t\"", "\"\0\"", "\"\x1f\"", "\"\x7f\"", "\"\xc2\x80\"", "\"\xc3\xa9\"", "\"\xe2\x82\xac\"", "\"\xf0\x9f\x98\x80\"", "\"\xf4\x8f\xbf\xbf\""]
    <> ["\"\xff\"", "\"\xe9\"", "\"\xc0\x80\"", "\"\xe2\x82\"", "\"\xed\xa0\x80\"", "\"\xf4\x90\x80\x80\"", "\"\xf0\x9f\x98\""]
    <> ["1", "null", "true", "[\"a\"]", "{}"]

-- | The answers of a server that reads bodies: the reason of a refusal is in
-- its text.
bodiesSent :: IO [String]
bodiesSent = do
  app <- applicationOf toySettings [serve endpointOfItem return, serve endpointOfBalances return]
  answersTo "bodies" "reads" app $
    [ (methodPost, "/read/item", [], d)
    | d <-
        [ "{\"id\":7,\"name\":\"lamp\",\"tags\":[],\"price\":null}",
          "",
          "{",
          "null",
          "[]",
          "\"lamp\"",
          "{} x",
          "{\"id\":7,}",
          "{\"id\":01}",
          "{\"id\":\"\\ud800\"}",
          "{\"id\":\"\xff\"}",
          "{\"id\":\"a\nb\"}",
          "{}",
          "{\"id\":null}",
          "{\"id\":\"7\"}",
          "{\"id\":1.5}",
          "{\"id\":-1}",
          "{\"id\":4294967296}",
          "{\"id\":1e1000000000}",
          "{\"id\":7,\"name\":7}",
          "{\"id\":7,\"name\":\"lamp\",\"tags\":[\"a\",1]}",
          "{\"id\":7,\"name\":\"lamp\",\"tags\":[],\"price\":-1}",
          "{\"id\":7,\"name\":\"lamp\",\"tags\":[],\"price\":\"\\\"\\u00e9\\ud83d\\ude00\"}"
        ]
    ]
      <> [ (methodPost, "/read/balances", [], d)
         | d <- ["{\"x\\\"\\u00e9\":{}}", "{\"ma\":1}", "{\"ma\":{\"n_tx\":1}}"]
         ]
      <> [(methodPost, "/read/balances", [], C.replicate 1001 ' ')]
  where
    endpointOfItem = echo "item" itemJson
    endpointOfBalances = echo "balances" (balancesJson Main)
    echo :: Text -> Json a -> Endpoint a a
    echo name j = post "Read a value and write it" (segment "read" *> segment name *> body (jsonBody 1000 j) id) (json j)
