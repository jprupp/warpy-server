-- |
-- Module      : Warpy.Server.Upgrade
-- Copyright   : (c) 2026 JP Rupp, (c) 2012 Michael Snoyman
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The upgrade of a request to a WebSocket: the bridge between wai, which
-- gives the request, and websockets, which speaks the protocol. It is the
-- code of @Network.Wai.Handler.WebSockets@ of wai-websockets 3.0.1.2 (MIT;
-- its notice is in LICENSE), copied so that this one module does not need
-- that package.
module Warpy.Server.Upgrade
  ( isWebSocketsReq,
    websocketsApp,
  )
where

import Control.Exception (bracket, tryJust)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C8
import Data.ByteString.Lazy qualified as L
import Data.Char (toLower)
import Network.HTTP.Types (status500)
import Network.Wai qualified as Wai
import Network.WebSockets qualified as WS
import Network.WebSockets.Connection qualified as WS
import Network.WebSockets.Stream qualified as WS

-- | Whether a request asks to become a WebSocket: its header @Upgrade@ is
-- @websocket@, in letters of either case.
isWebSocketsReq :: Wai.Request -> Bool
isWebSocketsReq req =
  fmap (C8.map toLower) (lookup "upgrade" (Wai.requestHeaders req)) == Just "websocket"

-- | The answer to a request that a WebSocket application takes, or 'Nothing'
-- if the request is not one of a WebSocket. The connection is closed when the
-- application ends or throws.
websocketsApp :: WS.ConnectionOptions -> WS.ServerApp -> Wai.Request -> Maybe Wai.Response
websocketsApp opts app req
  | isWebSocketsReq req = Just (Wai.responseRaw (runWebSockets opts (requestHead req) app) unsupported)
  | otherwise = Nothing
  where
    -- what a server other than Warp sends, if it cannot give the connection
    unsupported =
      Wai.responseLBS status500 [("Content-Type", "text/plain")] "This server does not support WebSockets."

requestHead :: Wai.Request -> WS.RequestHead
requestHead req =
  WS.RequestHead (Wai.rawPathInfo req <> Wai.rawQueryString req) (Wai.requestHeaders req) (Wai.isSecure req)

-- | Runs an application on a connection, given what reads a piece of it (empty
-- at its end) and what writes one.
runWebSockets ::
  WS.ConnectionOptions -> WS.RequestHead -> WS.ServerApp -> IO ByteString -> (ByteString -> IO ()) -> IO ()
runWebSockets opts req app receive send = bracket stream close (app . pending)
  where
    stream = WS.makeStream (nonEmpty <$> receive) (mapM_ (mapM_ send . L.toChunks))
    nonEmpty bytes = if BS.null bytes then Nothing else Just bytes
    -- a connection that the client has closed already is no error
    close = tryJust (\case WS.ConnectionClosed -> Just (); _ -> Nothing) . WS.close
    pending s =
      WS.PendingConnection
        { WS.pendingOptions = opts,
          WS.pendingRequest = req,
          WS.pendingOnAccept = \_ -> return (),
          WS.pendingStream = s
        }
