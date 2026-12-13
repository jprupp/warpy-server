-- |
-- Module      : Warpy.Server.Router
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The router: from the segments of a path to the routes that take it, over
-- a trie of path pieces.
--
-- = The rules
--
-- * A fixed segment is tried before a capture at the same place, whatever
--   the order the routes were given in: @\/block\/best@ goes to its own route
--   and not to @\/block\/{hash}@, as haskoin-store answers it.
-- * Captures at the same place are tried in the order their routes were
--   given; captures of the same name and codec share a node.
-- * A capture whose codec refuses the segment is no match ('lookupPath'):
--   the router goes on to the next candidate, and if none takes the path,
--   the path is not found. @\/block\/zzz@ is a 404 like any unknown path,
--   as in the store. 'lookupShape' gives the routes whose path has the
--   shape of the request whatever its captures hold, for a server that
--   refuses such a segment as a parameter of its route instead.
-- * Empty segments are dropped, so a trailing slash and a doubled one are
--   the same path as without them, as in the store.
--
-- = The cost
--
-- A lookup walks the trie once for each segment, a map lookup for the fixed
-- segments and a parse for each capture tried. It backtracks only where a
-- path could be taken by a fixed segment and by a capture, which in a real
-- API is a handful of places. It never compares a path with every route, as
-- a list of patterns would.
module Warpy.Server.Router
  ( Trie,
    emptyTrie,
    insert,
    Match (..),
    lookupPath,
    lookupShape,
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Warpy.Request (PathPiece (..))

-- | Routes of type @a@ by their paths.
data Trie a = Trie
  { -- | the routes whose path ends here, in the order they were given
    here :: [a],
    fixed :: Map Text (Trie a),
    -- | the captures at this place: name, codec name, test, and what follows
    variables :: [Slot a]
  }

-- | A capture at a place of the trie.
data Slot a = Slot
  { name :: !Text,
    codecName :: !Text,
    accepts :: Text -> Bool,
    next :: Trie a
  }

-- | No routes.
emptyTrie :: Trie a
emptyTrie = Trie [] Map.empty []

-- | Add a route at a path. Routes added later come later among those of
-- the same path, and among captures at the same place.
insert :: [PathPiece] -> a -> Trie a -> Trie a
insert [] x t = t {here = t.here <> [x]}
insert (Fixed s : rest) x t =
  t {fixed = Map.alter (Just . insert rest x . fromMaybe emptyTrie) s t.fixed}
insert (Variable n c ok : rest) x t = t {variables = go t.variables}
  where
    go = \case
      [] -> [Slot n c ok (insert rest x emptyTrie)]
      v : vs
        | v.name == n && v.codecName == c -> v {next = insert rest x v.next} : vs
        | otherwise -> v : go vs

-- | A route that takes a path, with the values of its captures by name.
data Match a = Match
  { route :: a,
    captures :: [(Text, Text)]
  }

-- | The routes that take a path, the first the best: fixed segments before
-- captures at each place. The list is lazy: a router that takes the first
-- match that fits walks no further.
lookupPath :: [Text] -> Trie a -> [Match a]
lookupPath = lookupWith (\v s -> v.accepts s)

-- | The routes whose path has the shape of a path, each capture taking any
-- segment, in the order of 'lookupPath': the route of @\/block\/zzz@ is
-- that of @\/block\/{hash}@, though @zzz@ is no hash.
lookupShape :: [Text] -> Trie a -> [Match a]
lookupShape = lookupWith (\_ _ -> True)

-- | The routes of a path, with the test of a segment by a capture.
lookupWith :: (Slot a -> Text -> Bool) -> [Text] -> Trie a -> [Match a]
lookupWith takes segments = go (filter (/= "") segments) []
  where
    go [] caps t = [Match x (reverse caps) | x <- t.here]
    go (s : rest) caps t =
      maybe [] (go rest caps) (Map.lookup s t.fixed)
        <> concat [go rest ((v.name, s) : caps) v.next | v <- t.variables, takes v s]
