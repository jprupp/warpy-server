-- |
-- Module      : Toy
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- A toy API whose endpoints mirror each hard shape of haskoin-store's: a
-- GET with a capture and a flag beside a fixed path that a capture could
-- take; query parameters with defaults, a limit that the server sets when
-- it starts, and a list split on pipes or commas; a POST of hexadecimal
-- text; a list of 100,000 items sent in pieces; errors with the store's
-- exact JSON; a health report answered 503 when it is bad; endpoints in the
-- style of Blockchain.info (a map keyed by address, an answer in text, an
-- answer in JSON or hexadecimal as a parameter chooses); a report of
-- database statistics with nulls; and a WebSocket. Its handlers keep their
-- state in memory.
module Toy
  ( -- * Types
    ItemId (..),
    Item (..),
    GetItem (..),
    Order (..),
    ListItems (..),
    Limits (..),
    Number (..),
    ToyError (..),
    Health (..),
    Net (..),
    Address (..),
    Balance (..),
    Format (..),
    RawTx (..),
    TxJson (..),
    DbStats (..),
    Cache (..),
    Family (..),
    Subscribe (..),
    Event (..),

    -- * Codecs
    itemId,
    address,
    itemJson,
    numberJson,
    healthJson,
    balancesJson,
    txJson,
    dbStatsJson,
    subscribeJson,
    eventJson,
    toyErrors,

    -- * Endpoints
    getItem,
    bestItem,
    listItems,
    postNote,
    numbers,
    ticks,
    health,
    balances,
    height,
    rawTx,
    dbStats,
    events,

    -- * The documentation
    describedApi,
    toyInfo,
    limits,
  )
where

import Control.Exception (Exception, SomeException, fromException)
import Data.Aeson (Encoding, Value, (.:), (.:?))
import Data.Aeson qualified as A
import Data.Aeson.Encoding qualified as E
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import Network.HTTP.Types
  ( status200,
    status202,
    status400,
    status404,
    status405,
    status409,
    status413,
    status500,
    status503,
  )
import Numeric.Natural (Natural)
import Test.QuickCheck
import Warpy
import Warpy.Pattern qualified as P

-- | The number of an item.
newtype ItemId = ItemId Word32
  deriving stock (Eq, Ord, Show)

instance Arbitrary ItemId where
  arbitrary = ItemId <$> arbitrary

-- | The number of an item, in decimal digits.
itemId :: Codec ItemId
itemId = mapCodec "ItemId" (Right . ItemId) (\(ItemId w) -> w) (bounded "Word32")

-- | An item, with a field that may be null.
data Item = Item
  { id :: !ItemId,
    name :: !Text,
    tags :: ![Text],
    price :: !(Maybe Natural)
  }
  deriving stock (Eq, Show)

instance Arbitrary Item where
  arbitrary =
    Item
      <$> arbitrary
      <*> (T.pack <$> arbitrary)
      <*> listOf (T.pack <$> listOf1 (elements ['a' .. 'z']))
      <*> (fmap (fromInteger . getNonNegative) <$> arbitrary)

-- | An item in JSON, written by hand with its schema, as the store's types.
itemJson :: Json Item
itemJson =
  jsonExamples [Item (ItemId 7) "lamp" ["light"] (Just 1200)] $
    jsonOf "Item" schema enc dec
  where
    schema =
      object
        [ field "id" (integerBetween (Just 0) (Just 4294967295)),
          field "name" string,
          field "tags" (array string),
          field "price" (nullable (integerBetween (Just 0) Nothing))
        ]
    enc :: Item -> Encoding
    enc x =
      E.pairs
        ( E.pair "id" (E.word32 (let ItemId w = x.id in w))
            <> E.pair "name" (E.text x.name)
            <> E.pair "tags" (E.list E.text x.tags)
            <> E.pair "price" (maybe E.null_ (E.integer . toInteger) x.price)
        )
    dec = A.withObject "Item" $ \o ->
      Item
        <$> (ItemId <$> o .: "id")
        <*> o .: "name"
        <*> o .: "tags"
        <*> o .: "price"

-- | The input of 'getItem'.
data GetItem = GetItem
  { id :: !ItemId,
    brief :: !Bool
  }
  deriving stock (Eq, Show)

instance Arbitrary GetItem where
  arbitrary = GetItem <$> arbitrary <*> arbitrary

-- | @GET \/item\/{id}?brief=true@: a capture and a flag.
getItem :: Endpoint GetItem Item
getItem =
  exampleAnswers [Item (ItemId 7) "lamp" ["light"] (Just 1200)]
    . documentError toyErrors "No item has this number." NotFound
    . tagged ["Items"]
    $ get "An item by its number" request (json itemJson)
  where
    request =
      GetItem
        <$ segment "item"
        -- an example of this parameter, not of every item number
        <*> capture "id" (withCodecExamples [ItemId 7] itemId) (.id)
        <*> flag "brief" "Leave the tags out" (.brief)

-- | @GET \/item\/best@: a fixed path where a capture could be, and no input.
bestItem :: Endpoint () Item
bestItem = tagged ["Items"] (get "The best item" (path "item/best") (json itemJson))

-- | The order of a list.
data Order = Ascending | Descending
  deriving stock (Eq, Show, Enum, Bounded)

instance Arbitrary Order where
  arbitrary = arbitraryBoundedEnum

-- | The input of 'listItems'.
data ListItems = ListItems
  { tags :: ![Text],
    order :: !Order,
    limit :: !Word32,
    offset :: !Word32
  }
  deriving stock (Eq, Show)

-- | The limits that the server sets when it starts.
data Limits = Limits
  { maxLimit :: !Word32,
    maxOffset :: !Word32
  }

-- | The limits of the toy server.
limits :: Limits
limits = Limits 500 10000

instance Arbitrary ListItems where
  arbitrary =
    ListItems
      <$> listOf (T.pack <$> listOf1 (elements ['a' .. 'z']))
      <*> arbitrary
      <*> choose (1, limits.maxLimit)
      <*> arbitrary

-- | @GET \/items?tags=a|b,c&order=descending&limit=10&offset=20@, and the
-- same under @POST@ with a form: defaults that the documentation shows, a
-- limit whose maximum the server sets when it starts, a list split on
-- pipes or commas.
listItems :: Limits -> Endpoint ListItems (Stream Item)
listItems lim =
  alsoPost
    . errorsAt [status400]
    . documentError toyErrors "Too busy to list items now." Busy
    . tagged ["Items"]
    $ get "Items, a page at a time" request (jsonList itemJson)
  where
    request =
      ListItems
        <$ segment "items"
        -- an example of a parameter whose default is empty, which the file
        -- does not show, and of one whose default wins on the page
        <*> doc "Only items with one of these tags" (defaulted "tags" [] tags (.tags))
        <*> defaulted "order" Ascending orderCodec (.order)
        <*> doc "How many items, at most" (defaulted "limit" 100 (withCodecExamples [10] limitCodec) (.limit))
        <*> defaulted "offset" 0 (bounded "Word32") (.offset)
    tags = withCodecExamples [["light"]] (separatedOrEmpty "|," textCodec)
    orderCodec = enumCodec "Order" [("ascending", Ascending), ("descending", Descending)] $ \case
      Ascending -> "ascending"
      Descending -> "descending"
    limitCodec =
      mapCodec
        "Limit"
        (\n -> if n >= 1 && n <= lim.maxLimit then Right n else Left "out of range")
        Prelude.id
        (bounded "Word32")

-- | @POST \/notes@: hexadecimal text in the body, white space allowed,
-- answered 202 when new and 200 when known, as the store's transactions.
postNote :: Endpoint ByteString (Bool, Text)
postNote =
  exampleRequests [BS.pack [1, 2, 255]]
    . exampleAnswers [(True, "0102ff")]
    . errorsAt [status400, status413]
    . tagged ["Notes"]
    $ post "Keep a note" (segment "notes" *> body (textBody "text/plain" 1000 (spaced hex)) Prelude.id)
    $ statuses [(status202, "Kept"), (status200, "Known already")] pick
    $ json noteJson
  where
    pick (new, _) = if new then status202 else status200
    noteJson =
      jsonOf
        "NoteId"
        (object [field "id" (hexString Nothing), field "new" boolean])
        (\(new, n) -> E.pairs (E.pair "id" (E.text n) <> E.pair "new" (E.bool new)))
        (A.withObject "NoteId" (\o -> (,) <$> o .: "new" <*> o .: "id"))

-- | An item of the long list.
data Number = Number
  { n :: !Int,
    square :: !Int
  }
  deriving stock (Eq, Show)

instance Arbitrary Number where
  arbitrary = Number <$> arbitrary <*> arbitrary

-- | A number in JSON.
numberJson :: Json Number
numberJson =
  jsonOf
    "Number"
    (object [field "n" integer, field "square" integer])
    (\x -> E.pairs (E.pair "n" (E.int x.n) <> E.pair "square" (E.int x.square)))
    (A.withObject "Number" (\o -> Number <$> o .: "n" <*> o .: "square"))

-- | @GET \/numbers?count=100000@: a long list, sent in pieces.
numbers :: Endpoint Natural (Stream Number)
numbers =
  tagged ["Numbers"] $
    get "Numbers and their squares" (segment "numbers" *> required "count" natural Prelude.id) (jsonList numberJson)

-- | @\/ticks@: numbers, one JSON value a line, as haskoin-store's
-- @\/events@ streams what happens, for as long as the client reads.
ticks :: Endpoint () (Stream Number)
ticks =
  tagged ["Numbers"] . exampleAnswers [InHand [Number 1 1, Number 2 4]] $
    get "Numbers as they come" (segment "ticks") (jsonLines numberJson)

-- | The errors of the toy API, in the JSON of haskoin-store's.
data ToyError
  = NotFound
  | UserError !Text
  | ServerError
  | TooLarge
  | Conflict ![Text]
  | WrongMethod ![ByteString]
  | -- | too busy for now: ask again in a second
    Busy
  deriving stock (Eq, Show)

instance Exception ToyError

-- | The codec of the toy API's errors.
toyErrors :: Errors ToyError
toyErrors =
  Errors
    { encode = \e -> (statusOf e, extra e, E.pairs (fields e)),
      decode = \_ v -> parseMaybe dec v,
      caught = fromException,
      param = \case
        BodyTooLarge _ -> TooLarge
        e -> UserError (describeParamError e),
      notFound = NotFound,
      methodNotAllowed = WrongMethod,
      internal = \(_ :: SomeException) -> return ServerError,
      documented =
        [ (status400, "The request is invalid", schema),
          (status404, "Not found", schema),
          (status405, "The path does not take this method", schema),
          (status409, "More than one thing matches", schema),
          (status413, "The request is too large", schema),
          (status500, "Server error", schema),
          (status503, "The server is busy", schema)
        ],
      headers =
        [ ErrorHeader
            { name = "Retry-After",
              description = "Seconds after which to ask again",
              schema = integerBetween (Just 0) Nothing,
              statuses = [status503],
              value = \case
                Busy -> Just "1"
                _ -> Nothing
            }
        ]
    }
  where
    schema =
      named "Error" $
        object [field "error" string, field "message" string, optionalField "txids" (array string)]
    statusOf = \case
      NotFound -> status404
      UserError _ -> status400
      ServerError -> status500
      TooLarge -> status413
      Conflict _ -> status409
      WrongMethod _ -> status405
      Busy -> status503
    extra _ = []
    fields = \case
      NotFound -> pair2 "not-found-or-invalid-arg" "Item not found or argument invalid"
      UserError m -> pair2 "user-error" m
      ServerError -> pair2 "server-error" "Server error"
      TooLarge -> pair2 "request-too-large" "Request too large"
      Conflict xs -> pair2 "multiple-tx-index" "Multiple txs match that index" <> E.pair "txids" (E.list E.text xs)
      WrongMethod _ -> pair2 "method-not-allowed" "Method not allowed"
      Busy -> pair2 "server-busy" "Server busy"
    pair2 :: Text -> Text -> E.Series
    pair2 e m = E.pair "error" (E.text e) <> E.pair "message" (E.text m)
    dec :: Value -> Parser ToyError
    dec = A.withObject "Error" $ \o -> do
      e <- o .: "error"
      case e :: Text of
        "not-found-or-invalid-arg" -> return NotFound
        "user-error" -> UserError <$> o .: "message"
        "server-error" -> return ServerError
        "request-too-large" -> return TooLarge
        "multiple-tx-index" -> Conflict <$> o .: "txids"
        "method-not-allowed" -> return (WrongMethod [])
        "server-busy" -> return Busy
        _ -> fail "not an error of the toy API"

-- | A health report.
data Health = Health
  { ok :: !Bool,
    height :: !(Maybe Natural),
    problems :: ![Text]
  }
  deriving stock (Eq, Show)

instance Arbitrary Health where
  arbitrary =
    Health
      <$> arbitrary
      <*> (fmap (fromInteger . getNonNegative) <$> arbitrary)
      <*> listOf (T.pack <$> arbitrary)

-- | A health report in JSON.
healthJson :: Json Health
healthJson =
  jsonOf
    "Health"
    ( object
        [ field "ok" boolean,
          field "height" (nullable (integerBetween (Just 0) Nothing)),
          field "problems" (array string)
        ]
    )
    ( \h ->
        E.pairs
          ( E.pair "ok" (E.bool h.ok)
              <> E.pair "height" (maybe E.null_ (E.integer . toInteger) h.height)
              <> E.pair "problems" (E.list E.text h.problems)
          )
    )
    (A.withObject "Health" (\o -> Health <$> o .: "ok" <*> o .: "height" <*> o .: "problems"))

-- | @GET \/health@: 200 or 503 with the same body, and @Retry-After@ when it
-- is bad.
health :: Endpoint () Health
health =
  exampleAnswers [Health True (Just 100) [], Health False (Just 100) ["the toy is unwell"]]
    . tagged ["Health"]
    $ get "The health of the server" (segment "health")
    $ withHeaders [("Retry-After", "Seconds before asking again, when unhealthy")] retry
    $ statuses [(status200, "Healthy"), (status503, "Unhealthy")] (\h -> if h.ok then status200 else status503)
    $ json healthJson
  where
    retry h = [("Retry-After", "5") | not h.ok]

-- | The network, chosen when the server starts: it decides how addresses
-- are written.
data Net = Main | Test
  deriving stock (Eq, Show)

-- | An address of a network.
newtype Address = Address Text
  deriving stock (Eq, Ord, Show)

-- | The codec of the addresses of a network: those of the main network
-- start with @m@, of the test network with @t@. An address of the other
-- network has no text on this one: the client refuses to write it, as
-- haskoin-store's client refuses an address that its network cannot write.
address :: Net -> Codec Address
address net =
  withCodecExamples [Address (prefix <> "abc")] $
    Codec
      { name = "Address",
        schema = matching (P.literal prefix <> P.oneOrMore (P.charIn [('a', 'z')])) string,
        parse = \t -> if valid t then Right (Address t) else Left "not an address of this network",
        render = \(Address t) -> t,
        refuse = \(Address t) -> if valid t then Nothing else Just "not an address of this network",
        examples = []
      }
  where
    valid t = prefix `T.isPrefixOf` t && T.length t > 1 && T.all (`elem` ['a' .. 'z']) (T.drop 1 t)
    prefix = case net of
      Main -> "m"
      Test -> "t"

-- | A balance, as Blockchain.info writes it.
data Balance = Balance
  { finalBalance :: !Natural,
    txs :: !Natural
  }
  deriving stock (Eq, Show)

-- | Balances by address: a JSON object whose keys are the addresses.
balancesJson :: Net -> Json (Map Address Balance)
balancesJson net =
  jsonOf "Balances" (dictionary balanceSchema) enc dec
  where
    balanceSchema =
      named "Balance" $
        object [field "final_balance" count, field "n_tx" count]
    count = integerBetween (Just 0) Nothing
    enc m =
      E.dict
        (E.text . (address net).render)
        ( \b ->
            E.pairs
              ( E.pair "final_balance" (E.integer (toInteger b.finalBalance))
                  <> E.pair "n_tx" (E.integer (toInteger b.txs))
              )
        )
        Map.foldrWithKey
        m
    dec = A.withObject "Balances" $ \o ->
      Map.fromList
        <$> mapM
          ( \(k, v) -> do
              a <- either (fail . T.unpack) return ((address net).parse (K.toText k))
              b <- A.withObject "Balance" (\x -> Balance <$> x .: "final_balance" <*> x .: "n_tx") v
              return (a, b)
          )
          (KM.toList o)

-- | @GET \/compat\/balance?active=a|b,c@, Blockchain.info's style: the
-- addresses of the network that the server runs on, in one parameter.
balances :: Net -> Endpoint [Address] (Map Address Balance)
balances net =
  errorsAt [status400] . tagged ["Compatibility"] $
    alsoPostAs "postBalances" "Balances of many addresses" (Just "As the GET, with the addresses in a form.") $
      get "Balances of addresses" request (json (balancesJson net))
  where
    -- Blockchain.info's words for any address that it cannot read
    request =
      path "compat/balance"
        *> refusedWith "invalid address" (required "active" (separatedOrEmpty "|," (address net)) Prelude.id)

-- | @GET \/compat\/q\/getblockcount@: a number, as text.
height :: Endpoint () Natural
height = tagged ["Compatibility"] (get "The height of the chain" (path "compat/q/getblockcount") (text natural))

-- | The form of an answer.
data Format = AsJson | AsHex
  deriving stock (Eq, Show, Enum, Bounded)

instance Arbitrary Format where
  arbitrary = arbitraryBoundedEnum

-- | The input of 'rawTx'.
data RawTx = RawTx
  { txid :: !ByteString,
    format :: !Format
  }
  deriving stock (Eq, Show)

-- | A transaction, as JSON.
data TxJson = TxJson
  { txid :: !Text,
    size :: !Int
  }
  deriving stock (Eq, Show)

-- | A transaction in JSON.
txJson :: Json TxJson
txJson =
  jsonOf
    "Tx"
    (object [field "hash" (hexString Nothing), field "size" integer])
    (\t -> E.pairs (E.pair "hash" (E.text t.txid) <> E.pair "size" (E.int t.size)))
    (A.withObject "Tx" (\o -> TxJson <$> o .: "hash" <*> o .: "size"))

-- | @GET \/compat\/rawtx\/{txid}?format=hex@: JSON, or hexadecimal text when
-- the parameter says so.
rawTx :: Endpoint RawTx (Either TxJson Text)
rawTx =
  errorsAt [status404] . tagged ["Compatibility"] $
    get "A transaction" request (choice (json txJson) (text textCodec))
  where
    request =
      RawTx
        <$ path "compat/rawtx"
        <*> capture "txid" hex (.txid)
        <*> defaulted "format" AsJson formatCodec (.format)
    formatCodec = enumCodec "Format" [("json", AsJson), ("hex", AsHex)] $ \case
      AsJson -> "json"
      AsHex -> "hex"

-- | Statistics of a database, with nulls where a number is not known: never
-- a zero that would read as a measurement.
data DbStats = DbStats
  { time :: !Natural,
    cache :: !Cache,
    families :: ![Family]
  }
  deriving stock (Eq, Show)

-- | The statistics of a block cache.
data Cache = Cache
  { capacity :: !(Maybe Natural),
    usage :: !(Maybe Natural)
  }
  deriving stock (Eq, Show)

-- | The statistics of a column family.
data Family = Family
  { name :: !Text,
    liveData :: !(Maybe Natural),
    filesByLevel :: ![Maybe Natural]
  }
  deriving stock (Eq, Show)

instance Arbitrary DbStats where
  arbitrary = DbStats <$> nat <*> (Cache <$> mnat <*> mnat) <*> listOf (Family <$> name' <*> mnat <*> listOf mnat)
    where
      nat = fromInteger . getNonNegative <$> arbitrary
      mnat = oneof [return Nothing, Just <$> nat]
      name' = T.pack <$> listOf1 (elements ['a' .. 'z'])

-- | Database statistics in JSON.
dbStatsJson :: Json DbStats
dbStatsJson = jsonOf "DbStats" schema enc dec
  where
    count = nullable (integerBetween (Just 0) Nothing)
    schema =
      object
        [ field "time" (integerBetween (Just 0) Nothing),
          field "cache" (named "Cache" (object [field "capacity" count, field "usage" count])),
          field
            "families"
            ( array . named "Family" $
                object [field "name" string, field "live_data" count, field "files_by_level" (array count)]
            )
        ]
    nat = E.integer . toInteger
    mnat = maybe E.null_ nat
    enc s =
      E.pairs
        ( E.pair "time" (nat s.time)
            <> E.pair "cache" (cacheOf s.cache)
            <> E.pair "families" (E.list family s.families)
        )
    cacheOf c = E.pairs (E.pair "capacity" (mnat c.capacity) <> E.pair "usage" (mnat c.usage))
    family f =
      E.pairs
        ( E.pair "name" (E.text f.name)
            <> E.pair "live_data" (mnat f.liveData)
            <> E.pair "files_by_level" (E.list mnat f.filesByLevel)
        )
    dec = A.withObject "DbStats" $ \o ->
      DbStats
        <$> o .: "time"
        <*> (o .: "cache" >>= A.withObject "Cache" (\c -> Cache <$> c .:? "capacity" <*> c .:? "usage"))
        <*> ( o .: "families"
                >>= mapM
                  ( A.withObject "Family" $ \f ->
                      Family <$> f .: "name" <*> f .: "live_data" <*> f .: "files_by_level"
                  )
            )

-- | @GET \/dbstats@.
dbStats :: Endpoint () DbStats
dbStats = tagged ["Health"] (get "Statistics of the database" (segment "dbstats") (json dbStatsJson))

-- | What a client of the WebSocket sends.
newtype Subscribe = Subscribe [Text]
  deriving stock (Eq, Show)

-- | What the server of the WebSocket sends.
data Event = Event
  { topic :: !Text,
    seq :: !Int
  }
  deriving stock (Eq, Show)

-- | A subscription in JSON.
subscribeJson :: Json Subscribe
subscribeJson =
  jsonOf
    "Subscribe"
    (object [field "subscribe" (array string)])
    (\(Subscribe ts) -> E.pairs (E.pair "subscribe" (E.list E.text ts)))
    (A.withObject "Subscribe" (\o -> Subscribe <$> o .: "subscribe"))

-- | An event in JSON.
eventJson :: Json Event
eventJson =
  jsonOf
    "Event"
    (object [field "topic" string, field "seq" integer])
    (\e -> E.pairs (E.pair "topic" (E.text e.topic) <> E.pair "seq" (E.int e.seq)))
    (A.withObject "Event" (\o -> Event <$> o .: "topic" <*> o .: "seq"))

-- | @\/events@, a WebSocket: the client subscribes to topics, and the
-- server sends an event of each.
events :: SocketEndpoint () Subscribe Event
events = websocket "Events of topics" (segment "events") subscribeJson eventJson

-- | The API as the documentation reads it.
describedApi :: Net -> [Described]
describedApi net =
  [ document getItem,
    document bestItem,
    document (listItems limits),
    document postNote,
    document numbers,
    document ticks,
    document health,
    document (balances net),
    document height,
    document rawTx,
    document dbStats,
    documentSocket events
  ]

-- | What the OpenAPI file says of the toy API.
toyInfo :: Info
toyInfo =
  (info "Toy API" "1.0")
    { description = Just "A toy API in the shapes of haskoin-store's.",
      contact = Just (Contact (Just "Toy maker") (Just "https://example.com") Nothing),
      license = Just (License "MIT" Nothing),
      tags = [("Items", "The things the toy sells."), ("Network", "The state of the toy.")]
    }
