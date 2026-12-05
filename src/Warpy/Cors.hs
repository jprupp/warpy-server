-- |
-- Module      : Warpy.Cors
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- Cross-origin requests for a public API, as haskoin-store answers them: any
-- origin may read every answer, and a preflight @OPTIONS@ is answered at once
-- for any path, with the methods and headers that the API takes.
--
-- These are WAI middlewares, which wrap the application of
-- 'Warpy.Server.application', and not part of the router: a preflight is
-- about the server, not about an endpoint, and an API that is not public
-- leaves them out. A finer policy, by origin or by route, is the
-- application's: a middleware of its own, or the package wai-cors.
module Warpy.Cors
  ( anyOrigin,
    preflight,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C
import Network.HTTP.Types (Method, status204)
import Network.Wai qualified as Wai

-- | Let any origin read every answer: @Access-Control-Allow-Origin: *@.
anyOrigin :: Wai.Middleware
anyOrigin = Wai.modifyResponse (Wai.mapResponseHeaders (("Access-Control-Allow-Origin", "*") :))

-- | Answer every @OPTIONS@ request with 204, the methods given, the request
-- headers given, and how many seconds a browser may keep the answer.
--
-- haskoin-store:
--
-- > preflight ["GET", "HEAD", "POST", "DELETE", "OPTIONS"] ["Accept", "Content-Type"] 86400
preflight :: [Method] -> [ByteString] -> Int -> Wai.Middleware
preflight methods headers maxAge inner req respond
  | Wai.requestMethod req == "OPTIONS" =
      respond $
        Wai.responseLBS
          status204
          [ ("Allow", allowed),
            ("Access-Control-Allow-Methods", allowed),
            ("Access-Control-Allow-Headers", BS.intercalate ", " headers),
            ("Access-Control-Max-Age", C.pack (show maxAge))
          ]
          ""
  | otherwise = inner req respond
  where
    allowed = BS.intercalate ", " methods
