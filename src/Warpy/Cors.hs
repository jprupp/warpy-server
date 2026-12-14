-- |
-- Module      : Warpy.Cors
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- Cross-origin requests for a public API: any origin may read every answer,
-- and a browser's preflight is answered with the methods and headers that
-- the path takes.
--
-- A preflight is the @OPTIONS@ request that a browser sends to a path before
-- some requests from another site (a @DELETE@, a @POST@ of JSON, a request
-- with headers of its own). The router answers it, since only the router
-- knows the methods of a path: the setting 'Warpy.Server.answersOptions'
-- turns that on, with 'preflightHeaders' for the headers of the answer.
-- A browser also needs @Access-Control-Allow-Origin@ on the answer, which the
-- router does not write: 'anyOrigin' is a WAI middleware that wraps the
-- application of 'Warpy.Server.application' and adds it to every answer.
--
-- > settings {answersOptions = Just (preflightHeaders ["Accept", "Content-Type"] 86400)}
-- >
-- > anyOrigin <$> application settings routes
--
-- An API that is not public leaves both out. A finer policy, by origin or by
-- route, is the application's: a middleware of its own, or the package
-- wai-cors.
module Warpy.Cors
  ( anyOrigin,
    preflightHeaders,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C
import Network.HTTP.Types (Method, ResponseHeaders)
import Network.Wai qualified as Wai

-- | Let any origin read every answer: @Access-Control-Allow-Origin: *@.
anyOrigin :: Wai.Middleware
anyOrigin = Wai.modifyResponse (Wai.mapResponseHeaders (("Access-Control-Allow-Origin", "*") :))

-- | The headers of a preflight answer, from the request headers that the API
-- takes, how many seconds a browser may keep the answer, and the methods of
-- the path: @Access-Control-Allow-Methods@, @Access-Control-Allow-Headers@
-- and @Access-Control-Max-Age@. It is the value of the setting
-- 'Warpy.Server.answersOptions' once the first two are given.
--
-- A browser needs @Access-Control-Allow-Origin@ too, which this does not
-- give: keep 'anyOrigin' (or a header of your own) around the application.
--
-- > answersOptions = Just (preflightHeaders ["Accept", "Content-Type"] 86400)
preflightHeaders :: [ByteString] -> Int -> [Method] -> ResponseHeaders
preflightHeaders headers maxAge methods =
  [ ("Access-Control-Allow-Methods", BS.intercalate ", " methods),
    ("Access-Control-Allow-Headers", BS.intercalate ", " headers),
    ("Access-Control-Max-Age", C.pack (show maxAge))
  ]
