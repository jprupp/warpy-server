-- |
-- Module      : Warpy.Server.Pieces
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- How the server sends a body made of pieces ('Warpy.Response.Pieces' of
-- warpy) in the memory of a few pieces, whatever its length: the long lists
-- of an API (all the transactions of an address), and bytes made in parts (a
-- raw block).
--
-- = Pieces
--
-- An endpoint whose response is a t'Warpy.Stream.Stream' writes its pages as
-- pieces by itself ('Warpy.Response.jsonList'), and its route is a plain
-- 'Warpy.Server.serve'. A 'Warpy.Response.Pieces' is a list of actions, each
-- of which reads one piece: a page of items of a JSON array, a few lines of
-- JSON, or a part of a body.
--
-- The server runs the first action in the thread of the request, before it
-- sends the status line, so that an error in it is answered as an error of
-- the API with its status. It then sends the first piece, in one packet with
-- the status and headers if it is small, and runs the others as the client
-- takes them. Each piece is sent as soon as it is read, and the last one
-- together with what ends the body: an answer of one small piece is one
-- packet. A first action that gives no bytes (a page without items) sends
-- the status at once if others follow, which lets a stream of events start
-- although its first event may be long in coming.
--
-- Once the first piece is read, up to so many of the others are read and
-- encoded ahead, in parallel: the database and the encoder work while the
-- network sends. Each piece is encoded by the thread that reads it, so the
-- sending thread only copies bytes. An answer of one piece starts no
-- thread.
--
-- = The end
--
-- The body ends after the last action, or where an action gives 'Nothing'
-- ('Warpy.Stream.streamUntil'): a paged read that finds its last page
-- short, or a stream of events whose source closes. The actions after it are
-- not run, and those already run ahead are cancelled. What comes after the
-- pieces (the @]@ of an array) is still written, so the body is whole. A
-- list of actions can therefore have no end, @repeat nextPage@.
--
-- An error after the first piece cannot change a status that is sent: the
-- server ends the connection, and the client sees a body that ends before
-- its end ('Warpy.Client.callEach' says so).
module Warpy.Server.Pieces
  ( Pieces (..),
    PieceRead (..),
    openPieces,
    ahead,
  )
where

import Control.Concurrent.Async (Async, async, cancel, wait)
import Control.Exception (evaluate, mask_)
import Data.ByteString.Lazy qualified as L
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Warpy.Response (Pieces (..))

-- | A piece read: its bytes, and whether the actions end with it, so that
-- what follows the pieces can be sent with it.
data PieceRead = PieceRead
  { bytes :: !L.ByteString,
    final :: !Bool
  }
  deriving stock (Eq, Show)

-- | Start reading pieces: an action that gives each piece in order, read
-- and encoded whole by the thread that ran it, 'Nothing' after the last or
-- where an action ended the body; and an action that cancels those still
-- running. The first piece is read by the thread that asks for it, and the
-- others are read ahead once it is: an answer of one piece, the most
-- common, starts no thread, and the first piece, which the status waits
-- for anyway, loses nothing by it.
openPieces :: Pieces -> IO (IO (Maybe PieceRead), IO ())
openPieces p = start p.readAhead p.actions

-- | 'openPieces' of so many ahead and of actions. Nothing here may hold the
-- record of the pieces, which holds the head of the list of actions: every
-- action run would stay until the answer ends. So how many to read ahead is
-- taken out of the record at once, and not by a thunk that keeps the record.
start :: Int -> [IO (Maybe L.ByteString)] -> IO (IO (Maybe PieceRead), IO ())
start !n actions = do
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
                return (Just (PieceRead bytes (null rest)))
          Reading pullRest stopRest ->
            pullRest >>= \case
              Just (Just bytes, final) -> return (Just (PieceRead bytes final))
              -- an action ended the body: the ones run ahead are not wanted
              Just (Nothing, _) -> stopRest >> finish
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
    Reading (IO (Maybe (Maybe L.ByteString, Bool))) (IO ())
  | Finished

-- | Run actions up to so many ahead, in parallel, and give an action that
-- gives their results in order, each with whether it is the last, 'Nothing'
-- after that, and an action that cancels the ones still running. An exception
-- of an action comes out of the action that gives its result.
ahead :: Int -> [IO a] -> IO (IO (Maybe (a, Bool)), IO ())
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
        readIORef ref >>= \case
          ([], _) -> return Nothing
          (x : xs, waiting) -> do
            let !final = null xs && null waiting
            -- among the running until its result is there, so that stop
            -- cancels it if this thread is stopped while it waits
            r <- wait x
            atomicModifyIORef' ref (\(running, rest) -> ((drop 1 running, rest), ()))
            fill
            return (Just (r, final))
      stop = readIORef ref >>= mapM_ (cancel :: Async a -> IO ()) . fst
  return (pull, stop)
