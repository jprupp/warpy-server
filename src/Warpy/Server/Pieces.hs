-- |
-- Module      : Warpy.Server.Pieces
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- A response sent piece by piece as it is read, in the memory of a few
-- pieces, whatever its length: the long lists of an API (all the
-- transactions of an address), and bytes made in parts (a raw block).
--
-- = Pieces
--
-- A t'Pieces' is a list of actions, each of which reads one piece: a batch
-- of items of a JSON array, a few lines of JSON, or a part of a body. The
-- server runs the first, in the thread of the request, before it sends the
-- status line, so that an error in it is answered as an error of the API
-- with its status; it then sends the first piece and runs the others as the
-- client takes them. A first action that gives no bytes sends the status at
-- once: a stream of events ('linePieces'), whose first may be long in
-- coming, starts so. Once the first piece is read, up to so many of the
-- others are read and encoded ahead, in parallel, as haskoin-store does:
-- the database and the encoder work while the network sends. Each piece is
-- encoded by the thread that reads it, so that the sending thread only
-- copies bytes. An answer of one piece starts no thread.
--
-- = The end
--
-- The body ends after the last action, or where an action of the variants
-- that may end it ('arrayPiecesUntil', 'linePiecesUntil',
-- 'rawPiecesUntil') gives 'Nothing': a paged read that finds its last page
-- short, a stream of events whose source closes. The actions after it are
-- not run, and those already run ahead are cancelled; what comes after the
-- pieces (the @]@ of an array) is still written, so the body is whole. A
-- list of actions can then be one without end, @repeat nextPage@.
--
-- An error after the first piece cannot change a status that is sent: the
-- server ends the connection, and the client sees a body that ends before
-- its end ('Warpy.Client.callEach' says so).
--
-- = Why a list of actions
--
-- A list of 'IO' actions is the plainest thing that a handler can build from
-- a paged query (one action for each page) and that the server can run
-- ahead of the network. A Conduit would do too, but would bring its
-- library into every handler's type, and a callback that writes would leave
-- the server no way to read ahead or to send an error before the status.
-- An end given by an action, rather than an exception that ends the list,
-- keeps exceptions for failures: a body that ends so is whole.
module Warpy.Server.Pieces
  ( Pieces (..),
    arrayPieces,
    linePieces,
    rawPieces,
    arrayPiecesUntil,
    linePiecesUntil,
    rawPiecesUntil,
    erase,
    openPieces,
    ahead,
  )
where

import Control.Concurrent.Async (Async, async, cancel, wait)
import Control.Exception (evaluate, mask_)
import Data.Aeson.Encoding qualified as E
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as L
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Warpy.Json (Json (..))

-- | A body of type @o@ made of pieces, each read by an action.
data Pieces o = Pieces
  { -- | what comes before the first piece, between two, and after the last
    before :: !Builder,
    between :: !Builder,
    after :: !Builder,
    -- | how many pieces to read ahead of the network
    readAhead :: !Int,
    -- | the actions that read the pieces, in order; a piece that is empty is
    -- skipped, and no separator is written for it; 'Nothing' ends the body
    -- there
    actions :: [IO (Maybe L.ByteString)]
  }

-- | A JSON array of the items that the actions read, batch by batch, read
-- up to so many batches ahead.
arrayPieces :: Int -> Json a -> [IO [a]] -> Pieces [a]
arrayPieces n j batches = arrayPiecesUntil n j (map (fmap Just) batches)

-- | 'arrayPieces' whose actions may end the array: 'Nothing' ends it, and
-- the actions after it are not run.
arrayPiecesUntil :: Int -> Json a -> [IO (Maybe [a])] -> Pieces [a]
arrayPiecesUntil n j batches =
  Pieces
    { before = "[",
      between = ",",
      after = "]",
      readAhead = n,
      actions = map (fmap (fmap encodeBatch)) batches
    }
  where
    -- the batch is written whole here, in the thread that read it
    encodeBatch xs = B.toLazyByteString (commaSeparated (map (E.fromEncoding . j.encode) xs))
    commaSeparated = \case
      [] -> mempty
      x : xs -> x <> foldMap ("," <>) xs

-- | JSON values one a line ('Warpy.Response.jsonLines'), as the actions
-- read them, batch by batch, up to so many batches ahead. The list of
-- actions may have no end: each action waits for what happens next (an
-- event) and gives it, and the stream lasts until the client goes. Begin
-- it with @return []@ to send the status before the first event.
linePieces :: Int -> Json a -> [IO [a]] -> Pieces [a]
linePieces n j batches = linePiecesUntil n j (map (fmap Just) batches)

-- | 'linePieces' whose actions may end the stream: 'Nothing' ends it, as
-- when the source of its events closes.
linePiecesUntil :: Int -> Json a -> [IO (Maybe [a])] -> Pieces [a]
linePiecesUntil n j batches =
  Pieces
    { before = mempty,
      between = mempty,
      after = mempty,
      readAhead = n,
      actions = map (fmap (fmap encodeBatch)) batches
    }
  where
    -- each value with its newline, written here, in the thread that read it
    encodeBatch xs = B.toLazyByteString (foldMap (\x -> E.fromEncoding (j.encode x) <> "\n") xs)

-- | Bytes made of parts that the actions read, up to so many ahead.
rawPieces :: Int -> [IO L.ByteString] -> Pieces o
rawPieces n = rawPiecesUntil n . map (fmap Just)

-- | 'rawPieces' whose actions may end the body: 'Nothing' ends it.
rawPiecesUntil :: Int -> [IO (Maybe L.ByteString)] -> Pieces o
rawPiecesUntil n = Pieces mempty mempty mempty n

-- | The same pieces, as a body of any type: for the server, which sends
-- them as bytes.
erase :: Pieces o -> Pieces p
erase p = Pieces p.before p.between p.after p.readAhead p.actions

-- | Start reading pieces: an action that gives each piece in order, read
-- and encoded whole by the thread that ran it, 'Nothing' after the last or
-- where an action ended the body; and an action that cancels those still
-- running. The first piece is read by the thread that asks for it, and the
-- others are read ahead once it is: an answer of one piece, the most
-- common, starts no thread, and the first piece, which the status waits
-- for anyway, loses nothing by it.
openPieces :: Pieces o -> IO (IO (Maybe L.ByteString), IO ())
openPieces p = start p.readAhead p.actions

-- | 'openPieces' of so many ahead and of actions. Nothing here holds the
-- record of the pieces: it holds the head of the list of actions, and with
-- it every piece read, which would make the memory of an answer its length.
start :: Int -> [IO (Maybe L.ByteString)] -> IO (IO (Maybe L.ByteString), IO ())
start n actions = do
  state <- newIORef (NotStarted actions)
  let finish = writeIORef state Finished >> return Nothing
      pull =
        readIORef state >>= \case
          NotStarted [] -> finish
          NotStarted (first : rest) ->
            -- the read ahead starts only once the first piece is read
            forced first >>= \case
              Nothing -> finish
              Just bytes -> do
                (pullRest, stopRest) <- ahead n (map forced rest)
                writeIORef state (Reading pullRest stopRest)
                return (Just bytes)
          Reading pullRest stopRest ->
            pullRest >>= \case
              Just (Just bytes) -> return (Just bytes)
              -- an action ended the body: the ones run ahead are not wanted
              Just Nothing -> stopRest >> finish
              Nothing -> finish
          Finished -> return Nothing
      stop =
        readIORef state >>= \case
          Reading _ stopRest -> stopRest
          _ -> return ()
  return (pull, stop)
  where
    -- the bytes are made where the piece is read, not where it is sent
    forced act = act >>= mapM (\bytes -> evaluate (L.length bytes) >> return bytes)

-- | Where the reading of pieces is.
data Reading
  = NotStarted [IO (Maybe L.ByteString)]
  | -- | the first piece read: the read ahead of the others, and its stop
    Reading (IO (Maybe (Maybe L.ByteString))) (IO ())
  | Finished

-- | Run actions up to so many ahead, in parallel, and give an action that
-- gives their results in order, 'Nothing' after the last, and an action that
-- cancels the ones still running. An exception of an action comes out of
-- the action that gives its result.
ahead :: Int -> [IO a] -> IO (IO (Maybe a), IO ())
ahead n acts = do
  ref <- newIORef ([], acts)
  let fill = mask_ $ do
        -- start actions until n run, or none is left
        let step (running, waiting)
              | length running >= max 1 n = ((running, waiting), Nothing)
              | otherwise = case waiting of
                  [] -> ((running, waiting), Nothing)
                  a : rest -> ((running, rest), Just a)
        next <- atomicModifyIORef' ref step
        case next of
          Nothing -> return ()
          Just a -> do
            started <- async a
            atomicModifyIORef' ref (\(running, waiting) -> ((running <> [started], waiting), ()))
            fill
      pull = do
        fill
        first <- atomicModifyIORef' ref $ \case
          ([], waiting) -> (([], waiting), Nothing)
          (x : xs, waiting) -> ((xs, waiting), Just x)
        case first of
          Nothing -> return Nothing
          Just x -> do
            r <- wait x
            fill
            return (Just r)
      stop = readIORef ref >>= mapM_ (cancel :: Async a -> IO ()) . fst
  return (pull, stop)
