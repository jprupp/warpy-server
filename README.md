# warpy-server

The server of [warpy](https://github.com/jprupp/warpy), on
[Warp](https://hackage.haskell.org/package/warp). In warpy, an endpoint of a
JSON web API is a plain Haskell value, which the client of warpy reads as a
typed call and its generator as an operation of an OpenAPI 3.1 file. This
package reads the same value as a route with a typed handler, and serves
the documentation of the API by default: its OpenAPI file, as JSON and
YAML, and a Swagger UI page that works offline.

```haskell
routes st =
  [ serve getBlock (blockHandler st),
    serve health (\() -> healthHandler st)
  ]
```

No type-level lists, no monad transformers: a route is an endpoint and an
`IO` function, and what an application does around every request
(admission, timing, logging) is a plain function of its settings. The
design of both packages, with what each decision rejected, is in warpy's
[`DESIGN.md`](https://github.com/jprupp/warpy/blob/master/DESIGN.md).

## A complete example

A server with two endpoints and its documentation at `/docs/`, and a client
that calls it. It needs both packages, `warpy` and `warpy-server`:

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

Warp needs the threaded runtime: compile with `-threaded`. While it runs,
`http://127.0.0.1:8080/docs/` shows the API, and `/docs/openapi.json` and
`/docs/openapi.yaml` are its OpenAPI file.

## When a handler fails

A handler stops with an error of the API by throwing it, with `throwIO`, as
an exception that the API's `caught` recognises (`fromException` above). The
server answers it with the API's `encode`: its status, its headers and its
JSON, as `NotFound` is answered 404 in the example. A header that the API
documents for some errors, as `Retry-After` on a 503, is an `ErrorHeader` of
its `headers`: the server sends the value it gives for the error, and the
documentation shows it.

Any other exception, an `error`, a failed pattern or an `IOException`, is
given to the API's `internal`, which may log it, and returns the error to
answer: the example answers `Internal`, a 500 with `"server error"`. The
details of the exception never reach the client. An asynchronous exception,
a timeout or a killed thread, is not answered: it goes on to Warp.

A request that the endpoint cannot parse is answered with the API's `param`
error, a 400 as a rule. A path that no route has is answered with
`notFound`. A path that has routes, none of them of the request's method,
is answered with `methodNotAllowed`, with the status 405 and the header
`Allow`, which lists the methods of the path. The setting
`wrongMethod = NotFound404` answers `notFound` instead. The setting
`fallback` answers everything that no route takes with one error of the
API, as a server that is starting answers 503 on every path but the few
that its routes take.

A path whose capture does not parse (`/item/zzz` for a number) is no match,
and so not found. The setting `badCapture = RefusedByRoute` gives it to the
route of the path's shape instead, which refuses the segment as its
parameter: the API's `param` gets `Invalid InPath`, and answers it as it
likes. An unknown parameter reaches `param` as `Unknown`, with the names of
the parameters that the route takes.

A WebSocket handler can refuse before the connection is upgraded: its
first step gets the parsed input and may throw an error of the API, which
is answered with its status and body like any other.

## What it does

- **A router** over a trie: a fixed segment before a capture; a capture that
  does not parse is no match, or a parameter of its route; a trailing slash
  is ignored; `HEAD` is answered as `GET`; a wrong method gets 405 with
  `Allow`; a fallback, if the application wants one, for the rest.
- **Forms** of parameters in a body when its content type says so, in the
  methods whose body HTTP gives a meaning (`readsForm`; `formsInAnyMethod`
  for an API that read the forms of `GET`s).
- **Handlers in `IO`**, `serve` for those that need nothing more than their
  input, and `serveWith` for those that take the context that the
  application's `around` makes for each request.
- **Application hooks**: metadata of the application on each route
  (`withMeta`), and `around`, which runs after routing and before parsing
  for every request, in plain `IO`, and may see the status and size of
  what is answered (`observing`).
- **Long lists sent in pieces** as they are read, in constant memory
  (`servePieces`), which an action may end early (`arrayPiecesUntil`); and
  answers whose status and headers the handler chooses (`serveReply`).
- **WebSocket endpoints** with typed messages each way, on the same router.
- **The documentation site**: the OpenAPI file as JSON and YAML, and a page
  of Swagger UI 5.36.0, embedded in the library, at paths that the
  application chooses (`DocsPaths`), so that it can take the place of a
  hand-written site at the addresses its readers know.
- **Cross-origin requests**: a preflight answer and the header that lets any
  origin read the answers (`Warpy.Cors`).

## Status

Young: version 0.1.0, released with warpy under the same version, not on
Hackage yet. Until then, `stack.yaml` takes warpy from a commit of its
repository. It is being built for
[haskoin-store](https://github.com/haskoin/haskoin-store), whose HTTP API
must stay the same on the wire when it moves onto warpy. Expect the API to
change until haskoin-store runs on it.

## Building

With [Stack](https://haskellstack.org), on the snapshot of `stack.yaml` (GHC
9.12):

```sh
stack build
stack test
```

The tests run a toy API in the shapes of haskoin-store's over a real socket:
the same toy API that warpy's tests call with its client.

## Licence

MIT, in `LICENSE`. The Swagger UI in `data/swagger-ui` is Apache-2.0, with its
licence and notice beside it. `scripts/update-swagger-ui.sh VERSION` replaces
it with another release, checked against the hash that npm publishes.
