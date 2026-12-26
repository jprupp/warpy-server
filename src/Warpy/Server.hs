-- |
-- Module      : Warpy.Server
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The server of an API: routes made of endpoint values and handlers in
-- 'IO', turned into a WAI application that Warp runs.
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
-- 1. The documentation site answers its own paths ("Warpy.Docs").
-- 2. The router finds the route for the path and method
--    ("Warpy.Server.Router"). If there is none, the answer is, in order:
--    the error of the setting 'fallback', if there is one; the API's
--    'methodNotAllowed' (status 405 with an @Allow@ header), if the path has
--    routes of other methods and the setting 'wrongMethod' is not
--    'NotFound404'; otherwise the API's 'notFound'. @HEAD@ is answered as
--    @GET@, without the body. A capture that does not parse is no match,
--    unless the setting 'badCapture' is 'RefusedByRoute'. An @OPTIONS@
--    request that no route of the application takes is answered 204 by the
--    router itself when the setting 'answersOptions' is set and the path has
--    routes or belongs to the documentation site: the header @Allow@ lists the
--    methods of the path, and the setting adds the headers of its own (a
--    preflight of "Warpy.Cors"). The handler and 'around' do not run.
--    @OPTIONS *@ is not found.
-- 3. If 'readBodyFirst' is set, the server now reads the body, within the
--    route's limit, and refuses a longer one. It also refuses the
--    parameters that the route does not take ('ParamError' 'Unknown'). A
--    body is a form of parameters when its content type says so and
--    'readsForm' takes it.
-- 4. The application's 'around' runs. It gets the route's metadata, what the
--    route is, and the raw request. It may answer at once (a full server
--    answers 429 without parsing anything), or time and log the rest. It
--    gives the handler its context @r@, and the server the function that
--    answers ('observing' tells it what was sent).
-- 5. The endpoint parses the request; a failure is the API's error 'param'.
--    The handler runs, and the API answers what it throws.
--
-- = A handler's failure
--
-- A handler stops with an error of the API by throwing it ('throwIO') as an
-- exception that the API's 'caught' recognises. The server answers it with
-- the API's 'encode': its status and JSON. Any other exception, an 'error'
-- or a failed pattern included, goes to the API's 'internal', which logs it
-- as the application likes and gives the error to answer, a 500 as a rule.
-- An asynchronous exception (a timeout, a killed thread) is never answered:
-- it goes on to Warp.
--
-- = Context and metadata
--
-- A t'Route' @r m@ has a handler that takes a context @r@, which 'around'
-- makes for each request (a database snapshot, a deadline, a logger), and
-- metadata @m@ that the application attaches ('withMeta') and 'around'
-- reads. For example, an application may class each route as light, short or
-- long, and admit it under a limit for its class. warpy knows nothing of
-- either: they are type parameters, read only by the application's own
-- functions. This is all that warpy offers for the cross-cutting work of a
-- server. It is plain functions, with no monad stack and no middleware type
-- of its own.
module Warpy.Server
  ( -- * Routes
    Route (..),
    RouteInfo (..),
    serve,
    serveWith,
    serveReply,
    serveReplyWith,
    serveSocket,
    serveSocketWith,
    withMeta,
    Action (..),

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
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Bytewise.Json qualified as J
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
    methodOptions,
    methodPost,
    status101,
    status204,
  )
import Network.Wai qualified as Wai
import Network.Wai.Handler.WebSockets qualified as WaiWS
import Network.Wai.Internal qualified as WaiI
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
    Request,
    bodyOf,
    parseRequest,
    pathPieces,
    pathTemplate,
    queryNames,
  )
import Warpy.Response (Outgoing (..), Payload (..), Response (..), mediaType)
import Warpy.Server.Pieces
import Warpy.Server.Query (parseQuery)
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
  = Http (r -> Incoming -> Either ParamError (IO Outgoing))
  | -- | a WebSocket: the action runs before the upgrade, and an error of the
    -- API that it throws is answered with its status; what it gives takes
    -- the pending connection, which it accepts or rejects
    Socket (r -> Incoming -> Either ParamError (IO (WS.PendingConnection -> IO ())))

-- | What a route is, from its endpoint's description.
infoOf :: Method -> Text -> Request i a -> RouteInfo
infoOf m s r =
  RouteInfo
    { method = m,
      template = pathTemplate r,
      summary = s,
      name = T.intercalate "_" [t | Fixed t <- pathPieces r]
    }

-- | A route of an endpoint and its handler, which gets the parsed input.
serve :: Endpoint i o -> (i -> IO o) -> Route r ()
serve e h = serveWith e (const h)

-- | A route of an endpoint and its handler, which also gets the context
-- that 'around' made for the request: for an application that makes one.
serveWith :: Endpoint i o -> (r -> i -> IO o) -> Route r ()
serveWith e h = routeOf e (\r inc -> (\i -> e.response.send <$> h r i) <$> parseRequest e.request inc)

-- | A route whose handler chooses what to send ('Warpy.Response.Outgoing'):
-- the status, the headers, and a body of bytes or of pieces. Use it for an
-- answer whose headers depend on the request. The endpoint still parses the
-- input, but the compiler does not check what the handler sends against the
-- endpoint's response, so 'serve' is the rule and this the exception. A
-- stream needs no such route: 'serve' sends an endpoint whose response is a
-- t'Warpy.Stream.Stream' in pieces.
serveReply :: Endpoint i o -> (i -> IO Outgoing) -> Route r ()
serveReply e h = serveReplyWith e (const h)

-- | 'serveReply' with the context that 'around' made.
serveReplyWith :: Endpoint i o -> (r -> i -> IO Outgoing) -> Route r ()
serveReplyWith e h = routeOf e (\r inc -> h r <$> parseRequest e.request inc)

-- | The route of an endpoint, given what it does.
routeOf :: Endpoint i o -> (r -> Incoming -> Either ParamError (IO Outgoing)) -> Route r ()
routeOf e act =
  Route
    { info = infoOf e.method e.summary e.request,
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

-- | A route of a WebSocket endpoint. Its handler runs in two steps. First,
-- before the connection is upgraded, it gets the parsed input and may
-- refuse it by throwing an error of the API, which is answered like any
-- other (a client that asks for something that does not exist gets a 404,
-- not a socket that closes at once). Then the function that it returns
-- talks through a channel that sends @down@ and receives @up@, and the
-- connection closes when that function returns.
--
-- @
-- serveSocket events $ \\req -> do
--   watch <- openWatch req   -- may throw: answered before the upgrade
--   return (\\ch -> talk watch ch)
-- @
serveSocket :: SocketEndpoint i up down -> (i -> IO (Channel down up -> IO ())) -> Route r ()
serveSocket e h = serveSocketWith e (const h)

-- | 'serveSocket' with the context that 'around' made.
serveSocketWith :: SocketEndpoint i up down -> (r -> i -> IO (Channel down up -> IO ())) -> Route r ()
serveSocketWith e h =
  Route
    { info = infoOf methodGet e.summary e.request,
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
-- before its parameters are parsed. It gets the route's metadata, what the
-- route is, the raw request, the function that answers it, and the rest of
-- the work. The rest takes the handler's context and the function that the
-- server answers with. The application answers once: by running the rest,
-- or by answering itself.
--
-- To see what is answered, pass the rest a wrapped function:
-- @next ctx (observing record respond)@ gives @record@ the status and size
-- of the answer once it is sent, for metrics and logs. An application that
-- does not look passes @respond@ on.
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
-- application made it, and whether all of it went out. For a @HEAD@ the
-- bytes are those of the @GET@, which Warp does not send. The upgrade of a
-- WebSocket is a 101 of no bytes: what the socket carries after that is not
-- part of the answer.
data Sent = Sent
  { status :: !Status,
    bytes :: !Int64,
    whole :: !Bool
  }
  deriving stock (Eq, Show)

-- | A function that answers and tells what it sent once it is sent, or once
-- it fails (with 'whole' false, and the exception thrown on). A streamed
-- answer is counted as it is written, so the count of a stream cut short is
-- what went out.
--
-- It costs a copy of each answer: the body is made into bytes to be
-- counted, where Warp would write a builder straight into its buffer. The
-- application chooses in 'around' which routes to measure; warpy does not
-- measure anything itself.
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
    -- and parameters that the route does not take before it; otherwise the
    -- body is read after 'around', which can then refuse a request before
    -- reading what it sends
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
    -- A server that answers everything alike while it starts up (a 503)
    -- has the few routes that answer then, and this for the rest
    fallback :: !(Maybe (Wai.Request -> IO e)),
    -- | what the OpenAPI file says of the API
    apiInfo :: !Info,
    -- | the paths of the documentation site, 'Nothing' for none
    docs :: !(Maybe DocsPaths),
    -- | HTML added as it is at the end of the head of the documentation
    -- page, after the stylesheet of Swagger UI: a @\<style\>@ element that
    -- changes its look, an icon. Empty by default
    docsHead :: !Text,
    -- | how to answer a path that has routes, none of the request's method
    wrongMethod :: !WrongMethod,
    -- | answer an @OPTIONS@ request in the router, with 204, for a path that
    -- has routes (or belongs to the documentation site) and no @OPTIONS@
    -- route of the application: the header @Allow@ lists the methods of the
    -- path, @OPTIONS@ last, and the function gives the other headers from
    -- those methods ('Warpy.Cors.preflightHeaders' for a browser's
    -- preflight). A browser also needs @Access-Control-Allow-Origin@, which
    -- is not written here: see "Warpy.Cors". 'Nothing' by default, which
    -- leaves @OPTIONS@ a method like any other, answered 405 or 404
    answersOptions :: !(Maybe ([Method] -> ResponseHeaders))
  }

-- | How to answer a request whose path has routes, none of its method.
data WrongMethod
  = -- | the API's 'methodNotAllowed', status 405, with the header @Allow@
    -- that lists the methods of the path, as HTTP asks (RFC 9110, section
    -- 15.5.6): the path exists, and does not take this method
    NotAllowed405
  | -- | the API's 'notFound', as if the path did not exist: for an API that
    -- has always answered so, and must go on doing so
    NotFound404
  deriving stock (Eq, Show)

-- | A body is a form ('readsForm') when its content type is
-- @application\/x-www-form-urlencoded@ (parameters aside) and its method is
-- not @GET@, @HEAD@ or @DELETE@. RFC 9110 gives the content of those three
-- no meaning (sections 9.3.1, 9.3.2 and 9.3.5: it "cannot alter the meaning
-- or target of the request"), so a @GET@ with a body is answered as if it
-- had none, and the body is not read. A body of another content type is
-- never a form: it is the body of a route that takes one, and not read for a
-- route that takes none.
formsAsHttpSays :: Method -> Maybe BS.ByteString -> Bool
formsAsHttpSays m ct = m `notElem` [methodGet, methodHead, methodDelete] && formsInAnyMethod m ct

-- | A body is a form in a request of any method, when its content type says
-- so: for an API that reads the forms of @GET@s. The content type is
-- compared without its parameters.
formsInAnyMethod :: Method -> Maybe BS.ByteString -> Bool
formsInAnyMethod _ = maybe False ((== "application/x-www-form-urlencoded") . mediaType)

-- | What a capture whose codec refuses the segment of a path means.
data BadCapture
  = -- | no match: the router tries the other routes that may take the
    -- path, and if none does, the path is not found (@\/block\/zzz@ names
    -- no resource, so the answer is 404)
    NoMatch
  | -- | when no route takes the path with its captures parsed, the first
    -- route whose path has its shape ('lookupShape') takes it, and the
    -- segment is refused as its parameter, @'Invalid' 'Warpy.Error.InPath'@,
    -- which the API's 'param' answers as it likes: a 400 that names the
    -- parameter, or the API's 404. That route's own checks come first, as for
    -- any parameter: its unknown parameters are refused before it
    RefusedByRoute
  deriving stock (Eq, Show)

-- | Settings with no work around the handlers (the context is @()@):
--
-- * the body is read before 'around', and unknown parameters are refused;
-- * forms are read as HTTP says ('formsAsHttpSays'), up to a megabyte;
-- * a capture that does not parse is no match, and a wrong method gets 405;
-- * there is no fallback, and the documentation is under @\/docs\/@
--   ('docsUnder');
-- * @OPTIONS@ is a method like any other: 'answersOptions' is 'Nothing'.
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
      docsHead = "",
      wrongMethod = NotAllowed405,
      answersOptions = Nothing
    }

-- | The OpenAPI file of routes, or what is wrong with it.
openApiOf :: Settings e r m -> [Route r m] -> Either [Text] Tree
openApiOf s routes = openApi s.apiInfo s.errors (map (.described) routes)

-- | The response of an error of the API: its status, its headers, those of
-- the API's documented t'Warpy.Error.ErrorHeader's included, and its JSON.
errorResponse :: Errors e -> e -> Wai.Response
errorResponse errs e =
  let (st, hs, enc) = errorAnswer errs e
   in Wai.responseLBS st ((hContentType, "application/json") : hs) (J.encodingToLazyByteString enc)

-- | The application of routes, or what is wrong with them: two routes of
-- one method and path, a request with two bodies, an OpenAPI file that
-- cannot be written.
application :: Settings e r m -> [Route r m] -> Either [Text] Wai.Application
application s routes
  | not (null problems) = Left problems
  | otherwise = case openApiOf s routes of
      Left ps -> Left ps
      Right tree -> Right (app (fmap (\p -> site p s.docsHead s.apiInfo.title tree) s.docs))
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
      Nothing -> route (maybe False (isJust . (`answerDocs` req {Wai.requestMethod = methodGet})) docs) req respond
    -- whether the path is one of the documentation site is asked only of an
    -- OPTIONS request that the router may answer, since the site answers
    -- GET and HEAD alone
    route onDocs req respond =
      let matches = lookupPath (Wai.pathInfo req) trie
          ws = WaiWS.isWebSocketsReq req
          m = Wai.requestMethod req
          wanted = if m == methodHead then methodGet else m
          -- @OPTIONS *@, which Warp gives as the path @["*"]@: it asks about
          -- the server, and no path of the API answers it
          isStar = isJust s.answersOptions && m == methodOptions && Wai.rawPathInfo req == "*"
          fits (Match r _) =
            isSocket r == ws
              && (r.info.method == wanted || (r.alsoPosted && m == methodPost && r.info.method == methodGet))
          candidates = case s.badCapture of
            NoMatch -> filter fits matches
            RefusedByRoute -> case filter fits (lookupShape (Wai.pathInfo req) trie) of
              -- the route that takes the path or refuses it, whatever its
              -- captures hold: the only one, or one that captures nothing.
              -- Its request parses them, and they are not parsed here too
              found@(Match _ caps : others) | null others || null caps -> found
              shaped -> filter fits matches <> shaped
       in case candidates of
            Match r caps : _ -> handle r caps req respond
            []
              | Just f <- s.answersOptions,
                m == methodOptions,
                not isStar,
                onDocs || not (null matches) ->
                  let docsMethods = if onDocs then [methodGet, methodHead] else []
                      allowed = nub (docsMethods <> concatMap (methodsOf . (.route)) matches <> [methodOptions])
                   in respond (Wai.responseLBS status204 (("Allow", BS.intercalate ", " allowed) : f allowed) "")
              | Just f <- s.fallback ->
                  tryHandler (f req) >>= either (`failed` respond) (respond . errorResponse s.errors)
              | null matches || isStar -> respond (errorResponse s.errors s.errors.notFound)
              | otherwise -> case s.wrongMethod of
                  NotFound404 -> respond (errorResponse s.errors s.errors.notFound)
                  NotAllowed405 -> do
                    let viaOptions = [methodOptions | isJust s.answersOptions]
                        allowed = nub (concatMap (methodsOf . (.route)) matches <> viaOptions)
                    respond (addAllow allowed (errorResponse s.errors (s.errors.methodNotAllowed allowed)))
    methodsOf r
      | isSocket r = [methodGet]
      | r.info.method == methodGet = [methodGet, methodHead] <> [methodPost | r.alsoPosted]
      | otherwise = [r.info.method]
    addAllow ms = Wai.mapResponseHeaders (("Allow", BS.intercalate ", " ms) :)
    paramError = errorResponse s.errors . s.errors.param
    handle r caps req respond =
      if s.readBodyFirst
        then
          readWhole >>= \case
            Left err -> respond (paramError err)
            Right incoming -> s.around r.meta r.info req respond $ \ctx respond' -> run r ctx incoming req respond'
        else case if form then Nothing else refusedQuery of
          Just err -> respond (paramError err)
          Nothing -> s.around r.meta r.info req respond $ \ctx respond' ->
            readWhole >>= \case
              Left err -> respond' (paramError err)
              Right incoming -> run r ctx incoming req respond'
      where
        -- whether the body of the request is a form of parameters
        form = s.readsForm (Wai.requestMethod req) (lookup hContentType (Wai.requestHeaders req))
        queried = texts (Wai.queryString req)
        refusedQuery = refused queried
        refused query = case nub [k | (k, _) <- query, k `notElem` r.accepted] of
          unknown | s.refuseUnknown, not (null unknown) -> Just (Unknown unknown r.accepted)
          _ -> Nothing
        -- the request with the body that the route reads, a form or its own,
        -- within its limit; or what it is refused for
        readWhole = do
          body <- case if form then Just s.maxFormBytes else r.bodyLimit of
            Nothing -> return (Right Nothing)
            Just most -> maybe (Left (BodyTooLarge most)) (Right . Just) <$> readUpTo most req
          return $ do
            read' <- body
            let fields = maybe [] (texts . parseQuery . L.toStrict) read'
                query = if form then queried <> fields else queried
            maybe (Right ()) Left (if form then refused query else refusedQuery)
            return
              Incoming
                { captures = caps,
                  query,
                  headers = Wai.requestHeaders req,
                  bodyBytes = if form then Nothing else read'
                }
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
        Right (Outgoing st hs (Bytes bytes)) -> respond (Wai.responseLBS st hs bytes)
        -- matched by its constructor, so that nothing holds the t'Outgoing'
        -- and with it the head of the list of actions
        Right (Outgoing st hs (InPieces pieces)) -> sendPieces st hs pieces respond
        -- set up before the status, so that its failure is answered as one
        Right (Outgoing st hs (Prepared set)) -> reply (Outgoing st hs <$> set) respond
    sendPieces st hs pieces respond = do
      -- only the separators are kept from here on: the record holds the
      -- head of the list of actions, and with it every piece already
      -- read, which would make the memory of the answer its length
      let !before = pieces.before
          !between = pieces.between
          !after = pieces.after
      (pull, stop) <- openPieces pieces
      -- only the first action runs before the status, which goes out with
      -- its piece; one that gives no bytes sends the status at once, for a
      -- stream whose first piece may be long in coming
      first <- tryHandler pull
      case first of
        Left ex -> stop >> failed ex respond
        -- stopped whatever happens: also when the body never runs, as when
        -- an HTTP/2 client resets the stream before it, the read ahead of
        -- the pieces after the first must not outlive the answer
        Right firstPiece ->
          flip Ex.finally stop . respond . Wai.responseStream st hs $ \write flush ->
            -- unsent: what goes out with the next piece; wrote: whether a
            -- piece is written, and a separator is due before the next
            let send unsent wrote = \case
                  Nothing -> write (unsent <> after)
                  Just p
                    | p.final -> write (unsent <> item <> after)
                    -- sent now: the next one may be long in coming
                    | otherwise -> do
                        write (unsent <> item)
                        flush
                        nextPiece pull >>= send mempty (wrote || some)
                    where
                      some = not (L.null p.bytes)
                      item
                        | some = (if wrote then between else mempty) <> B.lazyByteString p.bytes
                        | otherwise = mempty
             in send before False firstPiece
    -- the next piece that is not empty, or the last
    nextPiece pull =
      pull >>= \case
        Just p | L.null p.bytes, not p.final -> nextPiece pull
        other -> return other
    failed ex respond = case s.errors.caught ex of
      Just e -> respond (errorResponse s.errors e)
      Nothing -> s.errors.internal ex >>= respond . errorResponse s.errors
    texts parameters = [(utf8 k, maybe "" utf8 v) | (k, v) <- parameters]
    utf8 = TE.decodeUtf8With lenientDecode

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
