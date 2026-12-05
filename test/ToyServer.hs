-- |
-- Module      : ToyServer
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The handlers of the toy API of "Toy", which keep their state in memory,
-- and its routes. "Toy" is the same file as in the tests of warpy, where
-- the client calls it; this module is what only a server has.
module ToyServer
  ( State (..),
    newState,
    routes,
  )
where

import Control.Exception (throwIO)
import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Control.Concurrent.MVar (MVar, newMVar, readMVar)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Toy
import Warpy
import Warpy.Server

-- | What the toy server keeps.
data State = State
  { notes :: !(IORef (Map ByteString ())),
    healthy :: !(IORef Bool),
    -- | full when the stream of @\/ticks@ may begin: what it waits for
    -- before its first number, as @\/events@ waits for an event
    ticking :: !(MVar ())
  }

-- | A new state: no notes, healthy, and @\/ticks@ free to begin.
newState :: IO State
newState = State <$> newIORef Map.empty <*> newIORef True <*> newMVar ()

-- | The routes of the toy server, on a network.
routes :: Net -> State -> [Route () ()]
routes net st =
  [ serve getItem $ \q -> case q.id of
      ItemId 7 -> return (Item q.id "lamp" (if q.brief then [] else ["light"]) (Just 1200))
      _ -> throwIO NotFound,
    serve bestItem $ \() -> return (Item (ItemId 1) "best" [] Nothing),
    serve (listItems limits) $ \q -> do
      if q.offset > limits.maxOffset
        then throwIO (UserError ("offset exceeded: " <> tshow q.offset <> " > " <> tshow limits.maxOffset))
        else return [Item (ItemId (q.offset + i)) "item" q.tags Nothing | i <- [0 .. min 3 q.limit - 1]],
    serve postNote $ \note -> do
      new <- atomicModifyIORef' st.notes $ \m -> (Map.insert note () m, Map.notMember note m)
      return (new, hex.render note),
    servePieces numbers $ \count -> do
      let final = fromIntegral count :: Int
          batch = 1000
          pages = [[k .. min final (k + batch) - 1] | k <- [0, batch .. final - 1]]
      return (arrayPieces 4 numberJson [return [Number k (k * k) | k <- page] | page <- pages]),
    -- a stream without end: the status at once, then a number each time
    -- one is asked for, after the first waits for the gate
    servePieces ticks $ \() ->
      return . linePieces 1 numberJson $
        return [] : (readMVar st.ticking >> return [Number 0 0]) : [return [Number k (k * k)] | k <- [1 ..]],
    serve health $ \() -> do
      ok <- atomicModifyIORef' st.healthy (\h -> (h, h))
      return (Health ok (Just 100) ["the toy is unwell" | not ok]),
    serve (balances net) $ \as ->
      return (Map.fromList [(a, Balance (fromIntegral (T.length t) * 1000) 1) | a@(Address t) <- as]),
    serve height $ \() -> return 100,
    serve rawTx $ \q -> case q.format of
      AsJson -> return (Left (TxJson (hex.render q.txid) 250))
      AsHex -> return (Right ("0100" <> hex.render q.txid)),
    serve dbStats $ \() ->
      return (DbStats 1764900000 (Cache (Just 1073741824) Nothing) [Family "default" (Just 4096) [Just 1, Nothing]]),
    -- refused before the upgrade, with the API's error, while the toy is
    -- unwell
    serveSocket events $ \() -> do
      ok <- readIORef st.healthy
      if not ok
        then throwIO Busy
        else return $ \ch ->
          ch.receive >>= \case
            Message (Subscribe ts) -> do
              forM_ (zip [1 ..] ts) $ \(i, t) -> ch.send (Event t i)
              ch.close 1000 "done"
            Garbled _ -> ch.close 1008 "not a subscription"
            Closed _ _ -> return ()
  ]
  where
    tshow :: (Show a) => a -> Text
    tshow = T.pack . show

