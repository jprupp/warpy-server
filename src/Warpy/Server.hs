-- |
-- Module      : Warpy.Server
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The server of an API: routes made of endpoint values and handlers in
-- 'IO', made into a WAI application that Warp runs.
--
-- @
-- routes :: State -> [Route () ()]
-- routes st =
--   [ serve getBlock (blockHandler st),
--     serve health (\\() -> healthHandler st)
--   ]
--
-- main = case application (defaultSettings (info \"Blocks\" \"1.0\") apiErrors) (routes st) of
--   Left problems -> mapM_ print problems
--   Right app -> Warp.run 3000 app
-- @
--
-- = What happens to a request
--
-- 1. The documentation site answers its paths ("Warpy.Docs").
-- 2. The router finds the route of the path and method
--    ("Warpy.Server.Router"). None: the error that the setting 'fallback'
--    gives, if it gives one; otherwise the API's error 'notFound', or, when
--    the path has routes of other methods, the API's error
--    'methodNotAllowed', status 405, with the header @Allow@ (unless the
--    settings say 'NotFound404'). @HEAD@ is answered as @GET@, without the
--    body. A capture that does not parse is no match, unless the settings
--    say 'RefusedByRoute' ('badCapture').
-- 3. If the settings say so ('readBodyFirst'), the body is read now, within
--    the limit of the route, and a longer one is refused before anything
--    else; and the parameters that the route does not take are refused
--    ('ParamError' 'Unknown'). A body is a form of parameters when its
--    content type says so and the setting 'readsForm' takes it.
-- 4. The application's 'around' runs, with the route's metadata, what the
--    route is, and the raw request: it may answer at once (a full server
--    answers 429 without parsing anything), or time and log the rest, and
--    gives the handler its context @r@, and the server the function that
--    answers ('observing' tells it what was sent).
-- 5. The request is parsed by the endpoint's description; an error is the
--    API's error 'param'. The handler runs; what it throws is answered by
--    the API's codec of errors.
--
-- = A handler's failure
--
-- A handler stops with an error of the API by throwing it ('throwIO') as
-- an exception that the API's 'caught' recognises: the server answers it
-- with the API's 'encode', its status and its JSON. Any other exception,
-- an 'error' or a failed pattern included, is given to the API's
-- 'internal', which logs it as the application likes and gives the error
-- to answer, a 500 as a rule. An asynchronous exception (a timeout, the
-- thread killed) is never answered: it goes on, to Warp.
--
-- = Context and metadata
--
-- A t'Route' @r m@ has a handler that takes a context @r@, which 'around'
-- makes for each request (a database snapshot, a deadline, a logger), and
-- metadata @m@ that the application attaches ('withMeta') and 'around'
-- reads: haskoin-store classes each route as light or heavy, and admits it
-- under a limit of its class. warpy knows nothing of either: they are type
-- parameters, read only by the application's own functions. This is the
-- whole of what warpy offers for the cross-cutting work of a server, and it
-- is plain functions: no monad stack, no middleware type of warpy's own.
module Warpy.Server
  ( -- * Routes
    Route (..),
    RouteInfo (..),
    serve,
    serveWith,
    servePieces,
    servePiecesWith,
    serveReply,
    serveReplyWith,
    serveSocket,
    serveSocketWith,
    withMeta,
    Action (..),
    Reply (..),

    -- * Pieces
    module Warpy.Server.Pieces,

    -- * Settings
    Settings (..),
    defaultSettings,
    WrongMethod (..),
    BadCapture (..),
    formsAsHttpSays,
    formsInAnyMethod,
    Around,
    Respond,
    observing,
    Sent (..),
    DocsPaths (..),
    docsUnder,

    -- * The application
    application,
    openApiOf,
    errorResponse,
  )
where

import Control.Exception (SomeAsyncException, SomeException, fromException, onException, throwIO, try)
import Control.Exception qualified as Ex
import Data.Aeson.Encoding qualified as E
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as L
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import Network.HTTP.Types
  ( Method,
    ResponseHeaders,
    Status,
    hContentType,
    methodDelete,
    methodGet,
    methodHead,
    methodPost,
    parseQueryText,
    status101,
    status200,
  )
import Network.Wai qualified as Wai
import Network.Wai.Internal qualified as WaiI
import Network.Wai.Handler.WebSockets qualified as WaiWS
import Network.WebSockets qualified as WS
import Warpy.Client (channelOf)
import Warpy.Docs (DocsPaths (..), Site, answerDocs, docsUnder, site)
import Warpy.Endpoint (Endpoint (..))
import Warpy.Error (Errors (..), ParamError (..), errorAnswer)
import Warpy.OpenApi (Described, Info (..), document, documentSocket, openApi)
import Warpy.Request
  ( BodyDoc (..),
    Incoming (..),
    PathPiece (..),
    bodyOf,
    parseRequest,
    pathPieces,
    pathTemplate,
    queryNames,
  )
import Warpy.Response (Outcome (..), Outgoing (..), Response (..), mediaType)
import Warpy.Server.Pieces
import Warpy.Server.Router
import Warpy.Socket (Channel, SocketEndpoint (..))
import Warpy.Tree (Tree)

-- | What a route is, for the application's 'around' and its logs.
data RouteInfo = RouteInfo
  { method :: !Method,
    -- | the path as OpenAPI writes it: @\/block\/{hash}@
    template :: !Text,
    summary :: !Text,
    -- | the fixed segments of the path joined by @_@, a name for metrics:
    -- @block@ for @\/block\/{hash}@
    name :: !Text
  }
  deriving stock (Eq, Show)

-- | A route: an endpoint, its handler, and the application's metadata.
data Route r m = Route
  { info :: !RouteInfo,
    meta :: m,
    path :: [PathPiece],
    -- | the parameters of the query string that it takes
    accepted :: [Text],
    -- | the most bytes of its body, if it takes one
    bodyLimit :: !(Maybe Int),
    alsoPosted :: !Bool,
    -- | how many bodies its request names: one at most
    bodies :: !Int,
    described :: Described,
    action :: Action r
  }

-- | What a route does with a request that it parsed.
data Action r
  = Http (r -> Incoming -> Either ParamError (IO Reply))
  | -- | a WebSocket: the action runs before the upgrade, and an error of the
    -- API that it throws is answered with its status; what it gives takes
    -- the pending connection, which it accepts or rejects
    Socket (r -> Incoming -> Either ParamError (IO (WS.PendingConnection -> IO ())))

-- | What a handler gives the server to send: a whole answer, as
-- @Whole (e.response.send x)@ writes a value @x@ of an endpoint @e@; or an
-- answer in pieces, with its status and headers ('erase' makes the pieces
-- of any type into these).
data Reply
  = Whole !Outgoing
  | Streamed !Status !ResponseHeaders (Pieces ())

-- | What a route is, from its endpoint's description.
infoOf :: Method -> Text -> [PathPiece] -> RouteInfo
infoOf m s ps =
  RouteInfo
    { method = m,
      template = "/" <> T.intercalate "/" (map piece ps),
      summary = s,
      name = T.intercalate "_" [t | Fixed t <- ps]
    }
  where
    piece = \case
      Fixed t -> t
      Variable n _ _ -> "{" <> n <> "}"

-- | A route of an endpoint and its handler, which gets the parsed input.
serve :: Endpoint i o -> (i -> IO o) -> Route r ()
serve e h = serveWith e (const h)

-- | A route of an endpoint and its handler, which also gets the context
-- that 'around' made for the request: for an application that makes one.
serveWith :: Endpoint i o -> (r -> i -> IO o) -> Route r ()
serveWith e h = routeOf e (\r inc -> (\i -> Whole . e.response.send <$> h r i) <$> parseRequest e.request inc)

-- | A route whose handler gives its answer in pieces, sent as they are read
-- (see "Warpy.Server.Pieces"), with the status 200 and the content type of
-- the endpoint's response: of its first outcome, for a response of one
-- content type. A response of several ('Warpy.Response.choice'), whose
-- content type the request decides, is served with 'serveReply'.
servePieces :: Endpoint i o -> (i -> IO (Pieces o)) -> Route r ()
servePieces e h = servePiecesWith e (const h)

-- | 'servePieces' with the context that 'around' made.
servePiecesWith :: Endpoint i o -> (r -> i -> IO (Pieces o)) -> Route r ()
servePiecesWith e h = routeOf e $ \r inc ->
  (\i -> Streamed status200 headers . erase <$> h r i) <$> parseRequest e.request inc
  where
    headers = [(hContentType, o.contentType) | o <- take 1 e.response.outcomes]

-- | A route whose handler gives the server what to send ('Reply'): a whole
-- answer, or pieces with the status and headers that it chooses. For an
-- answer whose headers the request decides, as haskoin-store's block of
-- Blockchain.info, sent as hexadecimal text or as JSON; and for a stream
-- whose headers are sent at once. The input is still typed and parsed by
-- the endpoint's description; what the handler sends is not held to the
-- endpoint's response by the compiler, which is why 'serve' and
-- 'servePieces' are the rule and this the exception.
serveReply :: Endpoint i o -> (i -> IO Reply) -> Route r ()
serveReply e h = serveReplyWith e (const h)

-- | 'serveReply' with the context that 'around' made.
serveReplyWith :: Endpoint i o -> (r -> i -> IO Reply) -> Route r ()
serveReplyWith e h = routeOf e (\r inc -> h r <$> parseRequest e.request inc)

-- | The route of an endpoint, given what it does.
routeOf :: Endpoint i o -> (r -> Incoming -> Either ParamError (IO Reply)) -> Route r ()
routeOf e act =
  Route
    { info = (infoOf e.method e.summary (pathPieces e.request)) {template = pathTemplate e.request},
      meta = (),
      path = pathPieces e.request,
      accepted = queryNames e.request,
      bodyLimit = case bodyOf e.request of
        b : _ -> Just b.maxBytes
        [] -> Nothing,
      alsoPosted = isJust e.alsoPosted,
      bodies = length (bodyOf e.request),
      described = document e,
      action = Http act
    }

-- | A route of a WebSocket endpoint. Its handler runs in two steps: first,
-- before the connection is upgraded, it gets the parsed input and may
-- refuse it by throwing an error of the API, which is answered with its
-- status and body like any other (a client asking for something that does
-- not exist gets a 404, not a socket that closes at once); then what it
-- gives talks through a channel that sends @down@ and receives @up@, and
-- the connection closes when it returns.
--
-- @
-- serveSocket events $ \\req -> do
--   watch <- openWatch req   -- may throw: answered before the upgrade
--   return (\\ch -> talk watch ch)
-- @
--
-- One step, the handler given the channel at once, was the first form: it
-- made the server accept every upgrade whose parameters parsed, and left
-- the handler only a close code to say no with.
serveSocket :: SocketEndpoint i up down -> (i -> IO (Channel down up -> IO ())) -> Route r ()
serveSocket e h = serveSocketWith e (const h)

-- | 'serveSocket' with the context that 'around' made.
serveSocketWith :: SocketEndpoint i up down -> (r -> i -> IO (Channel down up -> IO ())) -> Route r ()
serveSocketWith e h =
  Route
    { info = infoOf methodGet e.summary (pathPieces e.request),
      meta = (),
      path = pathPieces e.request,
      accepted = queryNames e.request,
      bodyLimit = Nothing,
      alsoPosted = False,
      bodies = 0,
      described = documentSocket e,
      action = Socket $ \r inc -> do
        i <- parseRequest e.request inc
        return $ do
          talk <- h r i
          return $ \pending -> do
            conn <- WS.acceptRequest pending
            talk (channelOf e.down e.up conn)
    }

-- | Give a route the application's metadata.
withMeta :: m -> Route r a -> Route r m
withMeta m r = Route r.info m r.path r.accepted r.bodyLimit r.alsoPosted r.bodies r.described r.action

-- | What the application does around every request that a route takes,
-- before its parameters are parsed: given the route's metadata, what the
-- route is, the raw request, the function that answers it, and the rest of
-- the work, which takes the context of the handler and the function that
-- the server answers with. It answers once: by running the rest, or by
-- answering itself.
--
-- The rest takes a function that answers so that the application sees
-- what is answered: @next ctx (observing record respond)@ gives @record@
-- the status and size of the answer once it is sent, for metrics and logs.
-- An application that does not look passes @respond@ on.
type Around r m =
  m ->
  RouteInfo ->
  Wai.Request ->
  Respond ->
  (r -> Respond -> IO Wai.ResponseReceived) ->
  IO Wai.ResponseReceived

-- | The function that sends an answer, as WAI gives it.
type Respond = Wai.Response -> IO Wai.ResponseReceived

-- | What was sent of an answer: its status, the bytes of its body as the
-- application made it (a @HEAD@ is told the bytes of the @GET@, which
-- Warp does not send), and whether all of it went out. The upgrade of a
-- WebSocket is a 101 of no bytes: what the socket carries after it is not
-- the answer's.
data Sent = Sent
  { status :: !Status,
    bytes :: !Int64,
    whole :: !Bool
  }
  deriving stock (Eq, Show)

-- | A function that answers, which tells what it sent once it is sent, or
-- once it fails (with 'whole' false, and the exception thrown on). A
-- streamed answer is counted as it is written, so the count of a stream
-- cut short is what went out.
--
-- It costs a copy of each answer: the body is made into bytes to be
-- counted, where Warp would write a builder straight into its buffer. It is
-- the application's choice, in 'around', for the routes it measures;
-- warpy's own work does not measure.
observing :: (Sent -> IO ()) -> Respond -> Respond
observing told respond = \case
  WaiI.ResponseBuilder st hs b -> do
    let body = B.toLazyByteString b
    sent <- respond (Wai.responseLBS st hs body) `onException` told (Sent st 0 False)
    told (Sent st (L.length body) True)
    return sent
  WaiI.ResponseRaw raw backup -> do
    sent <- respond (WaiI.ResponseRaw raw backup) `onException` told (Sent status101 0 False)
    told (Sent status101 0 True)
    return sent
  res -> do
    let (st, hs, withBody) = Wai.responseToStream res
    count <- newIORef 0
    let counted body write flush =
          body
            ( \b -> do
                let bytes = B.toLazyByteString b
                modifyIORef' count (+ L.length bytes)
                write (B.lazyByteString bytes)
            )
            flush
        tell w = readIORef count >>= \n -> told (Sent st n w)
    sent <- withBody (\body -> respond (Wai.responseStream st hs (counted body))) `onException` tell False
    tell True
    return sent

-- | How the server runs.
data Settings e r m = Settings
  { errors :: Errors e,
    around :: Around r m,
    -- | read the body before 'around', and refuse a body that is too long
    -- and parameters that the route does not take before it, as
    -- haskoin-store does; otherwise the body is read after 'around', which
    -- can then refuse a request before reading what it sends
    readBodyFirst :: !Bool,
    -- | refuse parameters of the query string, and of a form, that the
    -- route does not take
    refuseUnknown :: !Bool,
    -- | whether the body of a request of a method, with a content type, is
    -- a form of parameters (@application\/x-www-form-urlencoded@), read as
    -- the query string is: 'formsAsHttpSays' by default
    readsForm :: Method -> Maybe BS.ByteString -> Bool,
    -- | the most bytes of a form in a body
    maxFormBytes :: !Int,
    -- | what a capture that does not parse means: no match by default
    badCapture :: !BadCapture,
    -- | the error that answers a request that no route takes, in place of
    -- the API's 'notFound' and 'methodNotAllowed': 'Nothing' by default.
    -- A server that answers everything alike while it prepares (a 503 of
    -- haskoin-store while its database is built) has its own routes, those
    -- that answer then, and this for the rest
    fallback :: !(Maybe (Wai.Request -> IO e)),
    -- | what the OpenAPI file says of the API
    apiInfo :: !Info,
    -- | the paths of the documentation site, 'Nothing' for none
    docs :: !(Maybe DocsPaths),
    -- | how to answer a path that has routes, none of the request's method
    wrongMethod :: !WrongMethod,
    -- | methods that something outside the application answers on every
    -- path, which the header @Allow@ of a 405 names too: @OPTIONS@ when
    -- 'Warpy.Cors.preflight' is around it
    alsoAllowed :: ![Method]
  }

-- | How to answer a request whose path has routes, none of its method.
data WrongMethod
  = -- | the API's 'methodNotAllowed', status 405, with the header @Allow@
    -- that lists the methods of the path, as HTTP asks (RFC 9110, section
    -- 15.5.6): the path exists, and does not take this method
    NotAllowed405
  | -- | the API's 'notFound', as if the path did not exist: for an API that
    -- has always answered so, and must go on
    NotFound404
  deriving stock (Eq, Show)

-- | When a body is a form ('readsForm'): when its content type is
-- @application\/x-www-form-urlencoded@, parameters aside and in any case,
-- and its method is not @GET@, @HEAD@ or @DELETE@, whose content RFC 9110
-- gives no meaning (sections 9.3.1, 9.3.2 and 9.3.5: it "cannot alter the
-- meaning or target of the request"). A @GET@ with a body is answered as if
-- it had none: the body is not read. A body of another content type is not
-- a form whatever it holds; it is the body of a route that takes one, and
-- not read for a route that takes none.
--
-- Refusing a @GET@ that has a body (400) was the alternative: the RFC
-- allows it, but a client whose library sends an empty body or a form by
-- mistake would be refused for what cannot change its answer.
formsAsHttpSays :: Method -> Maybe BS.ByteString -> Bool
formsAsHttpSays m ct = m `notElem` [methodGet, methodHead, methodDelete] && formsInAnyMethod m ct

-- | A body is a form in a request of any method whose content type says so:
-- for an API that read the forms of @GET@s and must go on. haskoin-store's
-- router did, and compared the content type whole, without parameters,
-- which its setting writes as
-- @\\_ ct -> ct == Just \"application\/x-www-form-urlencoded\"@.
formsInAnyMethod :: Method -> Maybe BS.ByteString -> Bool
formsInAnyMethod _ = maybe False ((== "application/x-www-form-urlencoded") . mediaType)

-- | What a capture whose codec refuses the segment of a path means.
data BadCapture
  = -- | no match: the router tries the other routes that may take the
    -- path, and if none does, the path is not found, as @\/block\/zzz@ is
    -- in haskoin-store. The path names no resource, so 404 is the answer
    NoMatch
  | -- | when no route takes the path with its captures parsed, the first
    -- whose path has its shape ('lookupShape') takes it, and the segment
    -- is refused as its parameter, @'Invalid' 'Warpy.Error.InPath'@, which
    -- the API's 'param' answers as it likes: a 400 that names the
    -- parameter, or the API's 404. That route's work comes first, as for
    -- any parameter: its unknown parameters are refused before it, as
    -- haskoin-store's router did
    RefusedByRoute
  deriving stock (Eq, Show)

-- | Settings with no work around the handlers, whose context is @()@: the
-- body read before routing, unknown parameters refused, forms as HTTP says
-- of up to a megabyte, a capture that does not parse no match, a wrong
-- method answered 405, no fallback, and the documentation under
-- @\/docs\/@ ('docsUnder').
defaultSettings :: Info -> Errors e -> Settings e () m
defaultSettings i errs =
  Settings
    { errors = errs,
      around = \_ _ _ respond next -> next () respond,
      readBodyFirst = True,
      refuseUnknown = True,
      readsForm = formsAsHttpSays,
      maxFormBytes = 1024 * 1024,
      badCapture = NoMatch,
      fallback = Nothing,
      apiInfo = i,
      docs = Just (docsUnder ["docs"]),
      wrongMethod = NotAllowed405,
      alsoAllowed = []
    }

-- | The OpenAPI file of routes, or what is wrong with it.
openApiOf :: Settings e r m -> [Route r m] -> Either [Text] Tree
openApiOf s routes = openApi s.apiInfo s.errors (map (.described) routes)

-- | The response of an error of the API: its status, its headers, those of
-- the API's documented t'Warpy.Error.ErrorHeader's included, and its JSON.
errorResponse :: Errors e -> e -> Wai.Response
errorResponse errs e =
  let (st, hs, enc) = errorAnswer errs e
   in Wai.responseLBS st ((hContentType, "application/json") : hs) (E.encodingToLazyByteString enc)

-- | The application of routes, or what is wrong with them: two routes of
-- one method and path, a request with two bodies, an OpenAPI file that
-- cannot be written.
application :: Settings e r m -> [Route r m] -> Either [Text] Wai.Application
application s routes
  | not (null problems) = Left problems
  | otherwise = case openApiOf s routes of
      Left ps -> Left ps
      Right tree -> Right (app (fmap (\p -> site p s.apiInfo.title tree) s.docs))
  where
    problems =
      [ "two routes have the method and path " <> TE.decodeLatin1 m <> " " <> t
      | ((m, t, _), n) <- Map.toList (Map.fromListWith (+) [(key r, 1 :: Int) | r <- routes]),
        n > 1
      ]
        <> ["the request of " <> r.info.template <> " has more than one body" | r <- routes, r.bodies > 1]
    -- routes of the same method and path pieces, sockets apart from HTTP
    key r = (r.info.method, T.intercalate "/" (map shape r.path), isSocket r)
    shape = \case
      Fixed t -> t
      Variable _ c _ -> "{" <> c <> "}"
    trie = foldl (\t r -> insert r.path r t) emptyTrie routes
    app :: Maybe Site -> Wai.Application
    app docs req respond = case docs >>= (`answerDocs` req) of
      Just res -> respond res
      Nothing -> route req respond
    route req respond =
      let matches = lookupPath (Wai.pathInfo req) trie
          ws = WaiWS.isWebSocketsReq req
          m = Wai.requestMethod req
          wanted = if m == methodHead then methodGet else m
          fits r =
            isSocket r == ws
              && (r.info.method == wanted || (r.alsoPosted && m == methodPost && r.info.method == methodGet))
          -- the routes of the path's shape, looked up only if no route takes
          -- the path with its captures parsed
          shaped = case s.badCapture of
            RefusedByRoute -> [x | x <- lookupShape (Wai.pathInfo req) trie, fits x.route]
            NoMatch -> []
       in case [x | x <- matches, fits x.route] <> shaped of
            Match r caps : _ -> handle r caps req respond
            []
              | Just f <- s.fallback ->
                  tryHandler (f req) >>= either (`failed` respond) (respond . errorResponse s.errors)
              | null matches -> respond (errorResponse s.errors s.errors.notFound)
              | otherwise -> case s.wrongMethod of
                  NotFound404 -> respond (errorResponse s.errors s.errors.notFound)
                  NotAllowed405 -> do
                    let allowed = nub (concatMap (methodsOf . (.route)) matches <> s.alsoAllowed)
                    respond (addAllow allowed (errorResponse s.errors (s.errors.methodNotAllowed allowed)))
    methodsOf r
      | isSocket r = [methodGet]
      | r.info.method == methodGet = [methodGet, methodHead] <> [methodPost | r.alsoPosted]
      | otherwise = [r.info.method]
    addAllow ms = Wai.mapResponseHeaders (("Allow", BS.intercalate ", " ms) :)
    paramError = errorResponse s.errors . s.errors.param
    handle r caps req respond = do
      early <- if s.readBodyFirst then Just <$> readBody r req else return Nothing
      case early of
        Just (Left err) -> respond (paramError err)
        _ -> do
          let earlyBody = case early of
                Just (Right body) -> body
                _ -> Nothing
              query = queryOf req <> formOf req earlyBody
              unknown = nub [k | (k, _) <- query, k `notElem` r.accepted]
          if s.refuseUnknown && not (null unknown) && (s.readBodyFirst || not (isForm req))
            then respond (paramError (Unknown unknown r.accepted))
            else s.around r.meta r.info req respond $ \ctx respond' -> do
              late <- maybe (readBody r req) return early
              case late of
                Left err -> respond' (paramError err)
                Right body -> do
                  let query' = queryOf req <> formOf req body
                      unknown' = nub [k | (k, _) <- query', k `notElem` r.accepted]
                      incoming =
                        Incoming
                          { captures = caps,
                            query = query',
                            headers = Wai.requestHeaders req,
                            bodyBytes = if isForm req then Nothing else body
                          }
                  if s.refuseUnknown && not (null unknown')
                    then respond' (paramError (Unknown unknown' r.accepted))
                    else run r ctx incoming req respond'
    run r ctx incoming req respond = case r.action of
      Http f -> case f ctx incoming of
        Left err -> respond (paramError err)
        Right act -> reply act respond
      Socket f -> case f ctx incoming of
        Left err -> respond (paramError err)
        -- the handler's first step, before the upgrade: what it throws is
        -- answered as an error, with its status
        Right opening ->
          tryHandler opening >>= \case
            Left ex -> failed ex respond
            Right sock -> case WaiWS.websocketsApp WS.defaultConnectionOptions sock req of
              Just res -> respond res
              Nothing -> respond (errorResponse s.errors s.errors.notFound)
    reply act respond = do
      r <- tryHandler act
      case r of
        Left ex -> failed ex respond
        Right (Whole out) -> respond (Wai.responseLBS out.status out.headers out.body)
        Right (Streamed st hs pieces) -> do
          -- only the separators are kept from here on: the record holds the
          -- head of the list of actions, and with it every piece already
          -- read, which would make the memory of the answer its length
          let !before = pieces.before
              !between = pieces.between
              !after = pieces.after
          (pull, stop) <- openPieces pieces
          -- only the first action runs before the status: one that gives no
          -- bytes sends the status at once, for a stream whose first piece
          -- may be long in coming
          first <- tryHandler pull
          case first of
            Left ex -> stop >> failed ex respond
            Right firstPiece ->
              respond . Wai.responseStream st hs $ \write flush ->
                flip Ex.finally stop $ do
                  write before
                  flush
                  -- wrote: whether a piece is written, and a separator is
                  -- due before the next
                  let loop wrote =
                        nextPiece pull >>= \case
                          Nothing -> return ()
                          Just more -> do
                            write ((if wrote then between else mempty) <> B.lazyByteString more)
                            flush
                            loop True
                  case firstPiece of
                    Nothing -> return ()
                    Just bytes
                      | L.null bytes -> loop False
                      | otherwise -> write (B.lazyByteString bytes) >> flush >> loop True
                  write after
    -- the next piece that is not empty
    nextPiece pull =
      pull >>= \case
        Just bytes | L.null bytes -> nextPiece pull
        other -> return other
    failed ex respond = case s.errors.caught ex of
      Just e -> respond (errorResponse s.errors e)
      Nothing -> s.errors.internal ex >>= respond . errorResponse s.errors
    -- whether the body of a request is a form of parameters
    isForm req = s.readsForm (Wai.requestMethod req) (lookup hContentType (Wai.requestHeaders req))
    -- the body that the route reads, within its limit: a form, or its own
    readBody r req =
      let limit = if isForm req then Just s.maxFormBytes else r.bodyLimit
       in case limit of
            Nothing -> return (Right Nothing)
            Just most -> maybe (Left (BodyTooLarge most)) (Right . Just) <$> readUpTo most req
    formOf req = \case
      Just bytes | isForm req -> textPairs (parseQueryText (L.toStrict bytes))
      _ -> []
    queryOf req = textPairs [(utf8 k, utf8 <$> v) | (k, v) <- Wai.queryString req]
    utf8 = TE.decodeUtf8With lenientDecode
    textPairs kvs = [(k, maybe "" id v) | (k, v) <- kvs]

-- | Whether a route is a WebSocket endpoint.
isSocket :: Route r m -> Bool
isSocket r = case r.action of
  Socket _ -> True
  Http _ -> False

-- | Run a handler, its exceptions as values, but not those that stop its
-- thread from outside: a timeout or a server that shuts down must not be
-- answered as an error.
tryHandler :: IO a -> IO (Either SomeException a)
tryHandler act =
  try act >>= \case
    Left ex | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
    other -> return other

-- | Read a body up to so many bytes: 'Nothing' if it is longer.
readUpTo :: Int -> Wai.Request -> IO (Maybe L.ByteString)
readUpTo most req = go 0 []
  where
    go n acc = do
      chunk <- Wai.getRequestBodyChunk req
      if BS.null chunk
        then return (Just (L.fromChunks (reverse acc)))
        else
          let n' = n + BS.length chunk
           in if n' > most then return Nothing else go n' (chunk : acc)
