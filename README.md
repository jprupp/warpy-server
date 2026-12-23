# warpy-server

Serves a JSON web API on [Warp](https://hackage.haskell.org/package/warp).
It is the server half of [warpy](https://github.com/jprupp/warpy), where an
endpoint is a plain Haskell value. Read for a client, that value is a typed
call. Read here, it is a route with a typed handler. The same value also
becomes an operation of the API's OpenAPI 3.1 file, which this package serves
by default: as JSON, as YAML, and as a Swagger UI page that works offline.

You write a list of routes, each an endpoint and an `IO` function:

```haskell
routes st =
  [ serve getBlock (blockHandler st),
    serve health (\() -> healthHandler st)
  ]
```

There are no type-level lists and no monad transformers. What an application
does around every request (admission, timing, logging) is a plain function in
its settings. Why warpy is built this way is in warpy's
[`DESIGN.md`](https://github.com/jprupp/warpy/blob/master/DESIGN.md).

## A complete example

A server with two endpoints and its documentation at `/docs/`, and a client
that calls it. It needs both packages, `warpy` and `warpy-server`, and the
threaded runtime (`-threaded`).

```haskell
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (Exception, fromException, throwIO)
import Data.Aeson ((.:))
import Data.Aeson qualified as A
import Data.Aeson.Encoding qualified as E
import Data.Text (Text)
import Data.Word (Word32)
import Network.HTTP.Types (status400, status404, status405, status500)
import Network.Wai.Handler.Warp qualified as Warp
import Warpy
import Warpy.Server

-- | A greeting, in JSON.
data Greeting = Greeting {name :: Text, times :: Word32}
  deriving (Eq, Show)

greetingJson :: Json Greeting
greetingJson =
  jsonOf
    "Greeting"
    (object [field "name" string, field "times" (integerBetween (Just 0) (Just 4294967295))])
    (\g -> E.pairs (E.pair "name" (E.text g.name) <> E.pair "times" (E.word32 g.times)))
    (A.withObject "Greeting" (\o -> Greeting <$> o .: "name" <*> o .: "times"))

-- | The input of the endpoint: a capture and a parameter with a default.
data Greet = Greet {name :: Text, times :: Word32}
  deriving (Eq, Show)

-- | @GET /greet/{name}?times=3@
greet :: Endpoint Greet Greeting
greet = errorsAt [status400, status404] (get "Greet someone" request (json greetingJson))
  where
    request =
      Greet
        <$ segment "greet"
        <*> capture "name" textCodec (.name)
        <*> defaulted "times" 1 (bounded "Word32") (.times)

-- | @GET /health@: an endpoint without input.
health :: Endpoint () Text
health = get "Health" (segment "health") (text textCodec)

-- | The errors of the API: one type, one JSON form.
data ApiError = NotFound | BadParam Text | NotAllowed | Internal
  deriving (Eq, Show)

instance Exception ApiError

apiErrors :: Errors ApiError
apiErrors =
  Errors
    { encode = \e -> case e of
        NotFound -> (status404, [], message "not found")
        BadParam m -> (status400, [], message m)
        NotAllowed -> (status405, [], message "method not allowed")
        Internal -> (status500, [], message "server error"),
      decode = \st v -> case (st, A.fromJSON v) of
        (_, A.Error _) -> Nothing
        (s, A.Success m)
          | s == status404 -> Just NotFound
          | s == status405 -> Just NotAllowed
          | s == status500 -> Just Internal
          | otherwise -> Just (BadParam m),
      caught = fromException,
      param = BadParam . describeParamError,
      notFound = NotFound,
      methodNotAllowed = const NotAllowed,
      internal = \_ -> return Internal,
      documented = [(status400, "Bad request", string), (status404, "Not found", string)],
      headers = []
    }
  where
    message = E.text

main :: IO ()
main = do
  let routes =
        [ serve greet (\g -> if g.name == "nobody" then throwIO NotFound else return (Greeting g.name g.times)),
          serve health (\() -> return "ok")
        ]
  case application (defaultSettings (info "Greetings" "1.0") apiErrors) routes of
    Left problems -> mapM_ print problems
    Right app -> do
      ready <- newEmptyMVar
      let settings = Warp.setPort 8080 (Warp.setBeforeMainLoop (putMVar ready ()) Warp.defaultSettings)
      _ <- forkIO (Warp.runSettings settings app)
      takeMVar ready
      Right client <- newClient apiErrors defaultTransportSettings "http://127.0.0.1:8080/"
      call client greet (Greet "world" 3) >>= print
      -- => Right (Greeting {name = "world", times = 3})
      call client greet (Greet "nobody" 1) >>= print
      -- => Left (Refused (Status {statusCode = 404, statusMessage = "Not Found"}) NotFound)
```

While it runs, `http://127.0.0.1:8080/docs/` shows the API, and
`/docs/openapi.json` and `/docs/openapi.yaml` are its OpenAPI file.

## When a handler fails

- **An error of the API.** The handler throws it with `throwIO`, and the
  API's `caught` recognises it (`fromException` above). The server answers
  with the API's `encode`: status, headers and JSON. In the example,
  `NotFound` is a 404. A header that the API documents for some errors, such
  as `Retry-After` on a 503, is an `ErrorHeader` in the API's `headers`: the
  server sends the value that `headers` gives for the error, and the
  documentation shows it.
- **Any other exception** (an `error`, a failed pattern, an `IOException`)
  goes to the API's `internal`, which may log it and returns the error to
  answer. The example answers `Internal`, a 500 with `"server error"`. The
  details never reach the client.
- **An asynchronous exception** (a timeout, a killed thread) is not answered.
  It goes on to Warp.
- **A request that the endpoint cannot parse** is answered with the API's
  `param` error, a 400 as a rule. An unknown parameter reaches `param` as
  `Unknown`, with the names of the parameters that the route takes.
- **A path that no route has** is answered with `notFound`.
- **A path that has routes, but none for the request's method,** is answered
  with `methodNotAllowed`: status 405 and an `Allow` header that lists the
  path's methods. The setting `wrongMethod = NotFound404` answers `notFound`
  instead. An `OPTIONS` request gets the same 405, with `OPTIONS` listed,
  unless the setting `answersOptions` is set: then the router answers it
  with 204 (see Cross-origin requests).
- **A capture that does not parse** (`/item/zzz` for a number) is no match,
  so the path is not found. The setting `badCapture = RefusedByRoute` gives
  the request to the route of the path's shape instead. That route refuses
  the segment as its parameter: the API's `param` gets `Invalid InPath`.
- **Everything that no route takes** can get one error of the API, with the
  setting `fallback`. A server that is still starting uses it to answer 503
  on every path except the few its routes take.
- **A WebSocket handler** may refuse before the connection is upgraded: its
  first step gets the parsed input and may throw an error of the API, which
  is answered like any other.

## What it does

- **Router.** A trie. A fixed segment is tried before a capture, a trailing
  slash is ignored, and `HEAD` is answered as `GET`.
- **Handlers in `IO`.** `serve` for a handler that needs only its input,
  `serveWith` for one that also takes the context that the application's
  `around` makes for each request.
- **Application hooks.** `withMeta` attaches the application's metadata to a
  route. `around` runs after routing and before parsing, in plain `IO`, and
  may see the status and size of what is answered (`observing`).
- **Streams** are sent in pieces as they are read, in constant memory. `serve`
  does it for any endpoint whose response is warpy's `Stream` (a long list,
  JSON lines, bytes, hex), which an action may end early (`streamUntil`).
  `serveReply` is for a handler that chooses the status, headers and body.
- **Forms.** A body is a form of parameters when its content type says so,
  in the methods whose body HTTP gives a meaning (`readsForm`).
  `formsInAnyMethod` also reads the forms of a `GET`.
- **WebSocket endpoints** with typed messages each way, on the same router.
- **Documentation site.** The OpenAPI file as JSON and YAML, and a Swagger UI
  page embedded in the library (`swaggerUiVersion`), at paths that the
  application chooses (`DocsPaths`). It can take the place of a hand-written
  site at the addresses its readers know.
- **Cross-origin requests.** The router answers a browser's preflight
  (`OPTIONS`) itself, for the paths that have routes, when the setting
  `answersOptions` is set, with the methods of the path and the headers of
  `Warpy.Cors.preflightHeaders`. The middleware `Warpy.Cors.anyOrigin`, kept
  around the application, adds the header that lets any origin read the
  answers, the preflight's included.
- **Compression** with zstd or gzip, as the client asks, of every answer as it
  is sent, streams included (`Warpy.Compression`).
- **Long query strings.** The middleware `Warpy.Server.Query.quickQuery`, kept
  outside the others, reads the query string in place of Warp, with the same
  result and far less work when it holds a hundred ids or addresses.

## Compression

`Warpy.Compression` is a WAI middleware. It gives zstd to a client that reads
it, gzip to a client that reads only that, and the plain answer to the
others. JSON shrinks two to five times. zstd makes most answers smaller than
gzip does, in less than half of gzip's CPU time, and curl (`--compressed`),
Chrome and Firefox ask for it.

```haskell
{-# LANGUAGE OverloadedStrings #-}

import Data.Text qualified as T
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Warpy.Compression

-- | Serve an application with its answers compressed, but the stream of
-- events, whose clients read plain lines.
serveCompressed :: Wai.Application -> IO ()
serveCompressed app =
  case compressing defaultCompression {exempt = \req -> Wai.pathInfo req == ["events"]} of
    Left problem -> fail (T.unpack problem)
    Right compress -> Warp.run 8080 (compress app)
```

- **The choice** follows the client's `Accept-Encoding`, by RFC 9110. A coding
  weighted `q=0` is refused, `*` stands for the codings that the list does not
  name, the higher weight wins, and zstd wins a tie whatever the order. A
  request without the header gets the plain answer.
- **What is left alone:** a `HEAD`, a request that the application exempts, a
  file or raw answer, a status without a whole body (1xx, 204, 206, 304), an
  answer that is encoded already, an answer of a type that does not compress
  (anything but text, JSON, JavaScript, XML, YAML and SVG), and an answer
  shorter than 860 bytes.
- **Streams stay streams.** The body is compressed as it is written, in
  constant memory, and a flush of the application flushes the compressor, so
  a list sent in pieces still reaches the client piece by piece.
- **Headers.** `Content-Encoding` is set, `Content-Length` is removed, a
  strong `ETag` becomes weak, and `Accept-Encoding` is added to `Vary`.
- **Settings.** The level of each coding (zstd 1 and gzip 1 by default), and
  which requests to leave alone. `bench/Compression.hs` measures other levels
  on answers of your own.

Leave it out when a proxy in front of the server compresses, or when the
answers are short or compressed already.

## Status

Version 0.2.0 in development (0.1.0 is on Hackage), released with warpy under the same version. 0.2.0 is not on
Hackage yet, so `stack.yaml` takes warpy from a commit of its repository. It
serves the HTTP API of [haskoin-store](https://github.com/jprupp/haskoin-store)
unchanged on the wire.

## Building and testing

[haskell-dev](https://github.com/jprupp/tools) is the everyday tool, with Nix
as its builder (`haskell-dev.toml`). Run these in the repository:

```sh
haskell-dev build     # build the library and the tests
haskell-dev test      # build, then run the tests
haskell-dev docs      # build the Haddock pages and check the comments
```

They build with Cabal in the flake's development shell, compiling only what
changed. `--stack` or `--cabal` runs them with Stack or Cabal instead.

Without haskell-dev:

```sh
nix develop                   # a shell with GHC, every dependency, cabal-install and hpack
nix develop -c cabal test     # build and test with Cabal in it, offline
stack build && stack test     # with Stack, on the snapshot of stack.yaml
cabal build && cabal test     # with Cabal; the .cabal file is generated from package.yaml by hpack
```

Nix sees only the files that git knows: run `git add -N` on a new file before
a build. `flake.nix` names the project's binary cache,
`https://packages.haskoin.com/nix`; Nix uses it only for a user it trusts, or
with `--accept-flake-config`. To use the package from another flake, add
`inputs.warpy-server.url = "github:jprupp/warpy-server";` and take
`warpy-server.packages.${system}.default`.

CI builds with Stack on every push. The tests run a toy API, in the shapes of
haskoin-store's, over a real socket. It is the same toy API that warpy's tests
call with its client. A property runs 10 cases (`test/SpecHook.hs`), and the
edges of a compressed stream (no piece, empty pieces, flushes in a row or
none, large pieces) are examples of their own. For a longer search, run
`stack test --test-arguments=--qc-max-success=1000`.

## Licence

MIT, in `LICENSE`. The Swagger UI in `data/swagger-ui` is Apache-2.0, with its
licence and notice beside it. `scripts/update-swagger-ui.sh VERSION` replaces
it with another release, checked against the hash that npm publishes.
