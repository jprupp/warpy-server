-- |
-- Module      : Warpy.Compression
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- Compression of the answers of a server, with zstd or gzip, for the
-- clients that say they read it.
--
-- JSON shrinks two to five times when compressed. gzip, the coding that
-- every client reads, is slow: on a long answer it can cost more time than
-- sending the bytes it saves. zstd makes most answers smaller than gzip
-- does, in less than half of its CPU time, and curl, Chrome and Firefox
-- read it. This middleware gives zstd to a client that reads it, gzip to a
-- client that reads only that, and the answer as it is to the rest. Use it
-- in front of any server of JSON or text. Leave it out when the answers are
-- short or compressed already, or when a proxy in front compresses.
--
-- @
-- main = case (compressing defaultCompression, application settings routes) of
--   (Right compress, Right app) -> Warp.run 3000 (compress app)
--   (Left problem, _) -> fail (Text.unpack problem)
--   (_, Left problems) -> mapM_ print problems
-- @
--
-- = Which coding
--
-- The client says what it reads in the header @Accept-Encoding@, a list
-- of codings each with a weight @q@ between 0 and 1 (1 when it is left
-- out), as RFC 9110 defines in its section 12.5.3. 'chooseCoding' reads
-- it:
--
-- * A coding with the weight 0 is refused. One that the list does not
--   name has the weight of @*@ if the list has one, and is refused
--   otherwise. @x-gzip@ is @gzip@.
-- * Of zstd and gzip, the one with the higher weight is chosen, as the
--   RFC says a client's weights are to be read. When they weigh the same,
--   zstd is chosen, whatever the order of the list: it is faster, and the
--   order of a list says nothing in HTTP.
-- * When the list names @identity@ (the answer as it is) with a weight
--   higher than the chosen coding's, the answer is left as it is.
-- * When the request has no @Accept-Encoding@, or one that accepts
--   neither coding, the answer is left as it is. The RFC lets a server
--   compress for a client that says nothing, but such a client may not
--   read it.
--
-- = Which answers
--
-- An answer is compressed when the client accepts a coding and all of
-- these hold, and left as it is otherwise:
--
-- * The application does not exempt the request ('exempt'), and it is
--   not a @HEAD@, whose answer has no body to compress.
-- * The answer is made of a builder or a stream: a file is sent by
--   Warp from the disk, with ranges, which compression would lose, and a
--   raw answer (a WebSocket) is not HTTP at all.
-- * Its status has a body that is the whole resource: not 1xx, 204, 304
--   or 206 (a part of the resource, whose ranges count the bytes as they
--   are).
-- * It has no @Content-Encoding@ already.
-- * Its @Content-Type@ is text that compresses ('compressible'): @text\/*@,
--   JSON, JSON lines, JavaScript, XML, YAML, SVG. An answer without one,
--   or of a type that is compressed already (images, archives) or of
--   unknown bytes (@application\/octet-stream@), is left alone.
-- * It is not shorter than 'smallestCompressed' bytes. A builder is run
--   until that many bytes to know; a stream is taken at its
--   @Content-Length@ if it has one, and compressed otherwise, since its
--   length is known only at its end.
--
-- A compressed answer loses its @Content-Length@, which is no longer
-- true, gets @Content-Encoding@, and a strong @ETag@ becomes weak, since
-- the bytes are no longer those that it named.
--
-- Every answer that passes the checks above but the last, of its length,
-- gets @Accept-Encoding@ in its @Vary@ header, added to what is already
-- there, whether it is compressed for this client or not: a cache between
-- the client and the server must not give a compressed answer to a client
-- that cannot read it. The length is left out of that rule so that an
-- answer to a client that reads no coding is never run ahead to measure
-- it; a short answer then says that it varies when it does not, which
-- costs a cache at most a copy of it for each way of asking.
--
-- = A stream stays a stream
--
-- The body is compressed as it is written, in pieces, and never held
-- whole: the memory of an answer is that of its compressor, whatever the
-- length of the answer. At the default levels that is 1.4 MB for zstd
-- and about 270 kB for gzip, for each answer being compressed at the
-- time; a compressor of each coding is then kept for the next answer,
-- one for each capability of the runtime. When the application flushes its stream, the compressor flushes
-- what it holds too, and the client can read everything written so far:
-- a stream of events or a list sent in pieces still leaves piece by
-- piece. A flush costs a few bytes.
--
-- = The levels
--
-- The defaults are zstd level 1 and gzip level 1 (the level that wai-extra's
-- gzip middleware uses for a stream too). @bench\/Compression.hs@ measures
-- other levels on answers of your own.
module Warpy.Compression
  ( -- * The middleware
    compressing,
    Compression (..),
    defaultCompression,

    -- * Its rules
    Coding (..),
    chooseCoding,
    compressible,
    smallestCompressed,
  )
where

import Codec.Compression.Zstd.FFI qualified as Z
import Control.Concurrent (getNumCapabilities, myThreadId, threadCapability)
import Control.Exception (bracket, throwIO)
import Control.Monad (replicateM, unless, void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Builder.Extra qualified as BE
import Data.ByteString.Builder.Internal qualified as BI
import Data.ByteString.Char8 qualified as C
import Data.ByteString.Lazy qualified as L
import Data.ByteString.Unsafe qualified as BU
import Data.Char (isSpace, toLower)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (sortOn)
import Data.Maybe (isJust, mapMaybe)
import Data.Ord (Down (..))
import Data.Streaming.ByteString.Builder (allNewBuffersStrategy, newBuilderRecv)
import Data.Streaming.Zlib qualified as Zlib
import Data.Streaming.Zlib.Lowlevel qualified as ZL
import Data.Text (Text)
import Data.Text qualified as T
import Foreign.C.Types (CInt (..), CSize)
import Foreign.ForeignPtr (ForeignPtr, finalizeForeignPtr, newForeignPtr, withForeignPtr)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek, poke)
import GHC.IORef (atomicSwapIORef)
import Network.HTTP.Types
  ( ResponseHeaders,
    Status,
    hAcceptEncoding,
    hContentEncoding,
    hContentLength,
    hContentType,
    hETag,
    hVary,
    methodHead,
    statusCode,
  )
import Network.Wai qualified as Wai
import Network.Wai.Internal qualified as WaiI
import System.IO.Unsafe (unsafePerformIO)

-- | The settings of the compression: the level of each coding, and which
-- requests are left alone.
data Compression = Compression
  { -- | The level of zstd: 1 by default. From -131072 to 19, but not 0. The
    -- negative levels are faster and compress less; the higher ones are
    -- slower and gain less and less. Levels above 19 are refused, because
    -- they pass the 8 MB window that RFC 9659 allows zstd in HTTP. 0 is
    -- refused too: it means zstd's default, 3, and a reader should see the
    -- level that runs.
    zstdLevel :: Int,
    -- | The level of gzip, from 1 to 9: 1 by default.
    gzipLevel :: Int,
    -- | The requests whose answers are left alone, whatever they are: a
    -- stream that the client reads with a tool that does not decompress,
    -- or answers that are compressed already. None by default.
    --
    -- For example, to exempt a stream of events whose clients read plain
    -- lines:
    --
    -- > defaultCompression {exempt = \req -> Wai.pathInfo req == ["events"]}
    exempt :: Wai.Request -> Bool
  }

-- | zstd at level 1, gzip at level 1, no request exempt.
defaultCompression :: Compression
defaultCompression = Compression {zstdLevel = 1, gzipLevel = 1, exempt = const False}

-- | The middleware that compresses answers by the settings, or why the
-- settings are wrong: a level out of its range is refused rather than
-- moved into it, so that the level that runs is the one written.
compressing :: Compression -> Either Text Wai.Middleware
compressing s
  | s.zstdLevel == 0 = Left "zstd level 0 means its default, 3: write 3"
  | s.zstdLevel < zstdMinLevel || s.zstdLevel > 19 =
      Left (T.unwords ["zstd level", tshow s.zstdLevel, "is not between", tshow zstdMinLevel, "and 19"])
  | s.gzipLevel < 1 || s.gzipLevel > 9 =
      Left (T.unwords ["gzip level", tshow s.gzipLevel, "is not between 1 and 9"])
  | otherwise = Right (compressWith s)
  where
    tshow = T.pack . show

-- | The middleware, its settings checked.
compressWith :: Compression -> Wai.Middleware
compressWith s app req respond
  | s.exempt req = app req respond
  | Wai.requestMethod req == methodHead = app req headAnswer
  | otherwise = app req answer
  where
    chosen = chooseCoding [v | (k, v) <- Wai.requestHeaders req, k == hAcceptEncoding]
    answer res = case candidate res of
      Nothing -> respond res
      Just (st, hs, body) -> case chosen of
        Just c | not (declaredShort hs) -> encoded c st hs body
        _ -> respond (Wai.mapResponseHeaders varied res)
    -- HEAD has the headers that the GET has and no body: the body is
    -- not built nor compressed. An answer without a declared length
    -- is taken as long enough to be compressed.
    headAnswer res = case candidate res of
      Nothing -> respond res
      Just (st, hs, _) -> case chosen of
        Just c
          | not (declaredShort hs) ->
              respond (Wai.responseStream st (codedHeaders c hs) (\_ _ -> return ()))
        _ -> respond (Wai.mapResponseHeaders varied res)
    encoded c st hs = \case
      Built b -> case filter (not . BS.null) (L.toChunks (measured b)) of
        chunks | short chunks -> respond (Wai.responseLBS st (varied hs) (L.fromChunks chunks))
        chunks -> do
          -- the stream takes the pieces from a reference and leaves it
          -- empty, so that the pieces sent can be collected while the
          -- rest is sent, whatever holds the function of the stream
          -- its length is counted now, and not in the stream, which
          -- would hold the pieces to count them
          let !whole = sum (map BS.length chunks)
          held <- newIORef chunks
          respond . Wai.responseStream st (codedHeaders c hs) $ \write _ ->
            withEncoder c (level c) (Just whole) (write . B.byteString) $ \e -> do
              atomicModifyIORef' held ([],) >>= mapM_ e.feed
              e.finish
      Streamed body ->
        respond . Wai.responseStream st (codedHeaders c hs) $ \write flush ->
          withEncoder c (level c) Nothing (write . B.byteString) $ \e -> do
            (recv, rest) <- newBuilderRecv (allNewBuffersStrategy BE.defaultChunkSize)
            let pour popper = popper >>= \bytes -> unless (BS.null bytes) (e.feed bytes >> pour popper)
                put b = recv b >>= pour
            body put (put BE.flush >> e.flush >> flush)
            rest >>= mapM_ e.feed
            e.finish
    level = \case
      Zstd -> s.zstdLevel
      Gzip -> s.gzipLevel
    -- a builder run into a first buffer of the threshold: one piece
    -- shorter than it is the whole of a short answer
    measured = BE.toLazyByteStringWith growingBuffers L.empty
    short = \case
      [] -> True
      [only] -> BS.length only < smallestCompressed
      _ -> False
    declaredShort hs = case lookup hContentLength hs >>= C.readInt of
      Just (n, rest) | BS.null rest -> n < smallestCompressed
      _ -> False

-- | The buffers that a builder is run into: the first of the threshold,
-- then each one twice the one before, up to the 32 kB of a chunk of a
-- lazy byte string, and none is trimmed, since they are compressed and
-- dropped at once.
--
-- A second buffer of 32 kB at once, as 'BE.untrimmedStrategy' gives, is
-- 32 kB of pinned memory for the last 200 bytes of an answer of 1 kB,
-- which costs the collector as the room of the compressor did (see
-- 'withEncoder'). A long answer reaches the buffers of 32 kB after 54 kB,
-- and the bytes that a compressor makes do not depend on where its input
-- is cut.
growingBuffers :: BE.AllocationStrategy
growingBuffers = BI.customStrategy next smallestCompressed (\_ _ -> False)
  where
    next = \case
      Nothing -> BI.newBuffer smallestCompressed
      Just (full, least) -> BI.newBuffer (max least (min BE.defaultChunkSize (2 * BI.bufferSize full)))

-- | The body of an answer that may be compressed.
data Body = Built B.Builder | Streamed Wai.StreamingBody

-- | The answer, if it is of a kind that may be compressed for a client
-- that reads it: of a builder or a stream, of a status that has the
-- whole resource as its body, not encoded already, of a type that
-- compresses.
candidate :: Wai.Response -> Maybe (Status, ResponseHeaders, Body)
candidate = \case
  WaiI.ResponseBuilder st hs b -> worth st hs (Built b)
  WaiI.ResponseStream st hs body -> worth st hs (Streamed body)
  WaiI.ResponseFile {} -> Nothing
  WaiI.ResponseRaw {} -> Nothing
  where
    worth st hs body
      | whole (statusCode st) && not (isJust (lookup hContentEncoding hs)) && typed hs = Just (st, hs, body)
      | otherwise = Nothing
    whole code = code >= 200 && code `notElem` [204, 206, 304]
    typed hs = maybe False compressible (lookup hContentType hs)

-- | The headers of an answer compressed with a coding: its
-- @Content-Encoding@, no @Content-Length@, @Accept-Encoding@ in @Vary@,
-- and a strong @ETag@ made weak.
codedHeaders :: Coding -> ResponseHeaders -> ResponseHeaders
codedHeaders c hs =
  (hContentEncoding, codingName c) : varied [weakened h | h@(k, _) <- hs, k /= hContentLength]
  where
    weakened (k, v)
      | k == hETag && "\"" `BS.isPrefixOf` v = (k, "W/" <> v)
      | otherwise = (k, v)

-- | The headers with @Accept-Encoding@ in @Vary@: added to the first
-- @Vary@ if none names it already (or is @*@, which names everything),
-- or in a @Vary@ of its own if there is none.
varied :: ResponseHeaders -> ResponseHeaders
varied hs
  | any covers [v | (k, v) <- hs, k == hVary] = hs
  | otherwise = case break ((== hVary) . fst) hs of
      (before, (k, v) : after)
        | BS.null (trim v) -> before <> ((k, "Accept-Encoding") : after)
        | otherwise -> before <> ((k, v <> ", Accept-Encoding") : after)
      _ -> hs <> [(hVary, "Accept-Encoding")]
  where
    covers v = any ((`elem` ["*", "accept-encoding"]) . lower . trim) (C.split ',' v)

-- | The codings that the middleware sends.
data Coding
  = -- | Zstandard (RFC 8878, in HTTP RFC 9659)
    Zstd
  | -- | gzip (RFC 1952)
    Gzip
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The name of a coding in @Content-Encoding@.
codingName :: Coding -> ByteString
codingName = \case
  Zstd -> "zstd"
  Gzip -> "gzip"

-- | The names by which a client may accept a coding: RFC 9110 asks that
-- @x-gzip@ be taken for @gzip@.
acceptedNames :: Coding -> [ByteString]
acceptedNames = \case
  Zstd -> ["zstd"]
  Gzip -> ["gzip", "x-gzip"]

-- | The coding to send to a client, from the values of the
-- @Accept-Encoding@ headers of its request (none when it has none), by the
-- rules of RFC 9110, section 12.5.3; nothing to send the answer as it is.
--
-- * No header: nothing. The RFC lets a server choose any coding, but a
--   client that says nothing may read none.
-- * A coding's weight is that of its entry, or of @*@ when it has none,
--   or 0 when there is no @*@ either. A weight of 0 refuses it. An entry
--   whose weight is not a valid @q@ value is ignored. A coding named twice
--   has the lower of its weights, so that a refusal is never overruled.
-- * Of zstd and gzip, the one of the highest weight that is not 0. Equal
--   weights: zstd.
-- * Nothing if the list names @identity@ with a weight higher than that
--   coding's: the client prefers the answer as it is. An @identity@ that
--   only @*@ covers does not count: a client that wanted the answer as it
--   is would name it.
--
-- >>> chooseCoding ["gzip, deflate, br, zstd"]
-- Just Zstd
-- >>> chooseCoding ["zstd;q=0.5, gzip"]
-- Just Gzip
-- >>> chooseCoding ["*;q=0.1, zstd;q=0"]
-- Just Gzip
-- >>> chooseCoding []
-- Nothing
chooseCoding :: [ByteString] -> Maybe Coding
chooseCoding [] = Nothing
chooseCoding fields =
  case sortOn (\(c, q) -> (Down q, c)) [(c, q) | c <- [minBound .. maxBound], let q = weight c, q > 0] of
    (c, q) : _ | maybe True (<= q) (named ["identity"]) -> Just c
    _ -> Nothing
  where
    offers = concatMap (mapMaybe offer . C.split ',') fields
    named ns = case [q | (n, q) <- offers, n `elem` ns] of
      [] -> Nothing
      qs -> Just (minimum qs)
    weight c = case (named (acceptedNames c), named ["*"]) of
      (Just q, _) -> q
      (Nothing, Just q) -> q
      -- neither named nor covered by a star: not acceptable
      (Nothing, Nothing) -> 0

-- | An entry of @Accept-Encoding@: its coding, in lower case, and its
-- weight in thousandths; nothing for an empty entry or a weight that is
-- not a @q@ value.
offer :: ByteString -> Maybe (ByteString, Int)
offer item = case map trim (C.split ';' item) of
  token : params | not (BS.null token) -> (lower token,) <$> weightOf params
  _ -> Nothing
  where
    weightOf params = case [v | p <- params, let (k, v) = C.break (== '=') p, lower (trim k) == "q"] of
      [] -> Just 1000
      v : _ -> qvalue (trim (BS.drop 1 v))

-- | A @q@ value in thousandths: @0@, or @0.@ and up to three digits, or
-- @1@, or @1.@ and up to three zeros (RFC 9110, section 12.4.2).
qvalue :: ByteString -> Maybe Int
qvalue v = case C.uncons v of
  Just ('0', rest) -> fraction rest
  Just ('1', rest) -> fraction rest >>= \f -> if f == 0 then Just 1000 else Nothing
  _ -> Nothing
  where
    fraction rest = case C.uncons rest of
      Nothing -> Just 0
      Just ('.', digits)
        | BS.length digits <= 3 && C.all (`elem` ['0' .. '9']) digits ->
            fst <$> C.readInt (C.take 3 (digits <> "000"))
      _ -> Nothing

-- | Whether a @Content-Type@ is worth compressing: text, and the types of
-- text of the application: JSON, JSON lines, JavaScript, XML, YAML, and
-- the types that end in @+json@, @+xml@ or @+yaml@, and SVG. Not images,
-- sound, video or archives, which are compressed already, nor
-- @application\/octet-stream@, whose bytes may be anything.
compressible :: ByteString -> Bool
compressible contentType = case C.break (== '/') (lower (trim (C.takeWhile (/= ';') contentType))) of
  ("text", _) -> True
  ("application", slashed) ->
    let sub = BS.drop 1 slashed
     in sub `elem` texts || any (`BS.isSuffixOf` sub) ["+json", "+xml", "+yaml"]
  ("image", "/svg+xml") -> True
  _ -> False
  where
    texts = ["json", "x-ndjson", "javascript", "ecmascript", "xml", "yaml", "x-yaml"]

-- | The length under which an answer is left as it is, in bytes: 860,
-- as in wai-extra's gzip. Under it, an answer fits in one packet of the
-- network as it is, so compression saves no time on the way, and it
-- would cost the work of a compressor (zstd prepares 1.4 MB of tables for
-- each answer) for a few hundred bytes.
smallestCompressed :: Int
smallestCompressed = 860

-- | A compressor that sends what it makes as it goes.
data Encoder = Encoder
  { -- | compress bytes; what is made of them may stay inside until later
    feed :: ByteString -> IO (),
    -- | send everything fed so far, so that the client can read it
    flush :: IO (),
    -- | end the stream
    finish :: IO ()
  }

-- | Run an action with a compressor of a coding at a level, which sends
-- its bytes to a function. Its input is cut in slices of 64 kB, so that a
-- call into C, during which the runtime cannot collect garbage, is short
-- even for a long piece that compresses well.
--
-- The length of the body, when it is known before the first byte (a
-- builder, not a stream), sets the room for what the compressor gives at
-- a time. zstd asks 132 kB for a stream of any length. That much pinned
-- memory for each answer, however short, makes the collector run for
-- every 30 answers, and leaves holes in the heap that the small objects
-- between two of them keep from joining: a server of answers of 1 kB
-- held 120 MB more than it used. A body of 1 kB gets 1.2 kB.
withEncoder :: Coding -> Int -> Maybe Int -> (ByteString -> IO ()) -> (Encoder -> IO a) -> IO a
withEncoder c lvl whole out act = case c of
  Gzip ->
    bracket (takeDeflate lvl) (giveDeflate lvl) $ \held -> withForeignPtr held $ \zs ->
      allocaBytes gzipSize $ \obuf -> do
        let emptyOut = ZL.c_set_avail_out zs obuf (fromIntegral gzipSize)
            -- one call of zlib, and how many bytes the room holds after it;
            -- zlib says Z_BUF_ERROR when a call had nothing to do
            made call = do
              r <- call zs
              when (r < 0 && r /= zBufError) (throwIO (Zlib.ZlibException (fromIntegral r)))
              left <- ZL.c_get_avail_out zs
              return (gzipSize - fromIntegral left)
            emit n = BS.packCStringLen (obuf, n) >>= out >> emptyOut
            -- what zlib makes of a piece stays in the room until it is
            -- full, and zlib has read the whole piece when it is not
            feedG bytes = BU.unsafeUseAsCStringLen bytes $ \(p, n) -> do
              ZL.c_set_avail_in zs p (fromIntegral n)
              let go = made ZL.c_call_deflate_noflush >>= \n' -> when (n' == gzipSize) (emit n' >> go)
              go
            -- flush or end: until a call leaves nothing in the room
            drainG call = made call >>= \n -> when (n > 0) (emit n >> drainG call)
        emptyOut
        act (sliced feedG (drainG ZL.c_call_deflate_flush) (drainG ZL.c_call_deflate_finish))
  Zstd -> do
    outSize <- zstdRoom whole
    bracket takeStream giveStream $ \cs ->
      allocaBytes outSize $ \obuf -> alloca $ \outB -> alloca $ \inB -> do
        _ <- checked "ZSTD_initCStream" (Z.initCStream cs (fromIntegral lvl))
        let emptyOut = poke outB (Z.Buffer obuf (fromIntegral outSize) 0) :: IO ()
            emit = do
              n <- positionOf <$> (peek outB :: IO (Z.Buffer Z.Out))
              when (n > 0) (BS.packCStringLen (castPtr obuf, fromIntegral n) >>= out)
            feedZ bytes = BU.unsafeUseAsCStringLen bytes $ \(p, n) -> do
              poke inB (Z.Buffer p (fromIntegral n) 0 :: Z.Buffer Z.In)
              let go = do
                    emptyOut
                    _ <- checked "ZSTD_compressStream" (Z.compressStream cs outB inB)
                    emit
                    used <- positionOf <$> peek inB
                    when (fromIntegral used < n) go
              go
            -- flush or end: as many times as it says that bytes are left
            drainWith name step = do
              emptyOut
              left <- checked name (step cs outB)
              emit
              when (left > 0) (drainWith name step)
        act (sliced feedZ (drainWith "ZSTD_flushStream" Z.flushStream) (drainWith "ZSTD_endStream" Z.endStream))
  where
    gzipSize = gzipRoom whole
    checked name call = do
      r <- call
      when (Z.isError r) (ioError (userError (name <> ": " <> Z.getErrorName r)))
      return r
    sliced feedIt = Encoder (mapM_ feedIt . slices)
    slices bytes
      | BS.null bytes = []
      | otherwise = let (a, b) = BS.splitAt 65536 bytes in a : slices b

-- | A new compressor of gzip (zlib with the window of 32 kB and the
-- header of gzip) at a level, which 'finalizeForeignPtr' frees.
--
-- 'Zlib.initDeflate' of streaming-commons was used before. It leaves the
-- 270 kB of zlib to a finalizer, which runs after a collection that finds
-- the compressor dead: a server of short answers held 30 MB of dead
-- compressors, and 2 GB under the collector that does not move, which
-- runs finalizers late. It also takes 32 kB of pinned memory for the
-- output of each answer, whatever its length. So the calls of zlib are
-- made here, through the low level of the same package.
newDeflate :: Int -> IO (ForeignPtr ZL.ZStreamStruct)
newDeflate lvl = do
  zs <- ZL.zstreamNew
  ZL.deflateInit2 zs lvl (Zlib.WindowBits 31) 8 ZL.StrategyDefault
  newForeignPtr ZL.c_free_z_stream_deflate zs

-- | The compressors of gzip that wait for their next answer, each with
-- its level, as 'idleStreams' for zstd.
--
-- The 270 kB of a compressor are more than the C library gives back to
-- the system at once: to make one and free it for each answer cost 6
-- page faults an answer, and 12 of the 42 microseconds of an answer of
-- 1 kB, in the kernel. A compressor that waits is started again with
-- @deflateReset@, which keeps its level and its memory.
idleDeflates :: IntMap (IORef (Maybe (Int, ForeignPtr ZL.ZStreamStruct)))
idleDeflates = unsafePerformIO $ do
  places <- getNumCapabilities
  IntMap.fromList . zip [0 ..] <$> replicateM places (newIORef Nothing)
{-# NOINLINE idleDeflates #-}

-- | The compressor that waits in the place of this capability, started
-- again, or a new one when the place is empty or holds one of another
-- level. The compressor may come from an answer that failed in the
-- middle: @deflateReset@ drops what it held, and its input, which may
-- point into a piece of that answer, is set to nothing.
takeDeflate :: Int -> IO (ForeignPtr ZL.ZStreamStruct)
takeDeflate lvl =
  idlePlace idleDeflates >>= (`atomicSwapIORef` Nothing) >>= \case
    Just (kept, held) | kept == lvl -> do
      r <- withForeignPtr held $ \zs -> ZL.c_set_avail_in zs nullPtr 0 >> c_deflateReset zs
      if r == 0 then return held else finalizeForeignPtr held >> newDeflate lvl
    Just (_, held) -> finalizeForeignPtr held >> newDeflate lvl
    Nothing -> newDeflate lvl

-- | Put a compressor of a level back for the next answer, and free the
-- one that another thread put in the place meanwhile.
giveDeflate :: Int -> ForeignPtr ZL.ZStreamStruct -> IO ()
giveDeflate lvl held =
  idlePlace idleDeflates >>= (`atomicSwapIORef` Just (lvl, held)) >>= mapM_ (finalizeForeignPtr . snd)

foreign import ccall unsafe "deflateReset"
  c_deflateReset :: Ptr ZL.ZStreamStruct -> IO CInt

-- | The room for what zlib gives at a time, in bytes: a little more than
-- the body when its length is known, since a body that does not compress
-- comes out longer by a few bytes, and never more than 32 kB, which is
-- also the room of a body of unknown length. The bytes that zlib makes do
-- not depend on it: a room that fills is sent and filled again.
gzipRoom :: Maybe Int -> Int
gzipRoom = maybe BE.defaultChunkSize (\whole -> min BE.defaultChunkSize (whole + whole `div` 16 + 64))

-- | The answer of zlib to a call that had nothing to read and nothing
-- more to write, @Z_BUF_ERROR@: not a failure.
zBufError :: CInt
zBufError = -5

-- | The compressors of zstd that wait for their next answer: one place
-- for each capability of the runtime when the first answer is compressed,
-- empty (a null pointer) until a compressor is put back there.
--
-- A compressor of level 1 is 1.4 MB of tables, and to make one and free
-- it for each answer took 1.5 of the 4.2 microseconds of an answer of
-- 1 kB. A compressor that has ended an answer starts the next with
-- @ZSTD_initCStream@, which makes the same bytes as a new one. The price
-- is the memory of one compressor for each capability, kept as long as
-- the program runs. A place for each capability, and not one list for
-- all, so that the capabilities do not wait for each other; the places
-- are of the program and not of a middleware, because 'compressing' is
-- pure and has nowhere to make them.
idleStreams :: IntMap (IORef (Ptr Z.CStream))
idleStreams = unsafePerformIO $ do
  places <- getNumCapabilities
  IntMap.fromList . zip [0 ..] <$> replicateM places (newIORef nullPtr)
{-# NOINLINE idleStreams #-}

-- | The place of the capability that runs this thread, in a table of
-- places. The thread may move to another capability before it puts its
-- compressor back: it then goes to the place of that one, which is as
-- good.
idlePlace :: IntMap (IORef a) -> IO (IORef a)
idlePlace places = do
  (capability, _) <- myThreadId >>= threadCapability
  return (places IntMap.! (capability `mod` IntMap.size places))

-- | The compressor that waits in the place of this capability, or a new
-- one when the place is empty.
takeStream :: IO (Ptr Z.CStream)
takeStream = do
  kept <- idlePlace idleStreams >>= (`atomicSwapIORef` nullPtr)
  if kept /= nullPtr
    then return kept
    else do
      cs <- Z.createCStream
      when (cs == nullPtr) (ioError (userError "zstd: no memory for a compressor"))
      return cs

-- | Put a compressor back for the next answer, whatever happened to this
-- one: @ZSTD_initCStream@ starts a new frame from any state. The
-- compressor that another thread put in the place meanwhile is freed.
giveStream :: Ptr Z.CStream -> IO ()
giveStream cs = do
  other <- idlePlace idleStreams >>= (`atomicSwapIORef` cs)
  when (other /= nullPtr) (void (Z.freeCStream other))

-- | The room for what zstd gives at a time, in bytes: the most that a
-- body of this length can compress to, so that one call takes the whole
-- of it, and never more than the size that zstd asks for a stream, which
-- is also the room of a body of unknown length. The bytes that zstd makes
-- do not depend on it: a smaller room only cuts them in more pieces.
zstdRoom :: Maybe Int -> IO Int
zstdRoom = \case
  Nothing -> return most
  Just whole -> min most . fromIntegral <$> Z.compressBound (fromIntegral whole)
  where
    most = fromIntegral Z.cstreamOutSize

-- | Where a buffer of zstd is: how much of the input it read, or of the
-- output it wrote.
positionOf :: Z.Buffer io -> CSize
positionOf (Z.Buffer _ _ pos) = pos

-- | The lowest level of zstd, @-131072@, from the library.
zstdMinLevel :: Int
zstdMinLevel = fromIntegral c_minCLevel

foreign import ccall unsafe "ZSTD_minCLevel"
  c_minCLevel :: CInt

-- | Spaces and tabs off both ends.
trim :: ByteString -> ByteString
trim = C.dropWhile isSpace . C.dropWhileEnd isSpace

-- | Lower case, for the names of HTTP, which are of ASCII.
lower :: ByteString -> ByteString
lower = C.map toLower
