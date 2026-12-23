-- |
-- Module      : Warpy.Server.Query
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- Query strings and forms, read by searching for their separators.
--
-- Warp reads the query string of a request with 'Network.HTTP.Types.parseQuery'
-- of http-types, which searches the two separators for every byte of it, and
-- copies every key and value a byte at a time: a lot of work for a query of a
-- hundred transaction ids. 'parseQuery' here gives the same parameters, and
-- copies only what has escapes. An application puts it in place of Warp's with
-- the middleware 'quickQuery'.
module Warpy.Server.Query
  ( parseQuery,
    quickQuery,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe)
import Network.HTTP.Types (Query, urlDecode)
import Network.Wai qualified as Wai

-- | A middleware that reads the query string with 'parseQuery', when the
-- application first asks for it. It reads the raw query string, so it goes
-- outside any middleware that changes the parameters of a request.
--
-- > quickQuery <$> application settings routes
quickQuery :: Wai.Middleware
quickQuery app req
  | BS.null (Wai.rawQueryString req) = app req
  | otherwise = app req {Wai.queryString = parseQuery (Wai.rawQueryString req)}

-- | The parameters of a query string or of a form, exactly as
-- 'Network.HTTP.Types.parseQuery' gives them. They are parts of the text
-- given, not copies, unless they have escapes.
parseQuery :: ByteString -> Query
parseQuery given = map parameter (items pieces)
  where
    query = fromMaybe given (BS.stripPrefix "?" given)
    -- a search for one byte looks at many at a time
    pieces
      | BS.elem semicolon query = BS.splitWith (\w -> w == ampersand || w == semicolon) query
      | otherwise = BS.split ampersand query
    -- nothing after the last separator is no parameter
    items = \case
      [] -> []
      [end] | BS.null end -> []
      piece : rest -> piece : items rest
    parameter piece =
      let (key, value) = BS.break (== equals) piece
       in (unescaped key, unescaped . snd <$> BS.uncons value)
    unescaped t
      | BS.elem percent t || BS.elem plus t = urlDecode True t
      | otherwise = t
    ampersand = 38
    semicolon = 59
    equals = 61
    percent = 37
    plus = 43
