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
- **Streams sent in pieces** as they are read, in constant memory: `serve`
  sends so any endpoint whose response is warpy's `Stream` (a long list,
  JSON lines, bytes, hex), which an action may end early (`streamUntil`);
  and answers whose status, headers and body the handler chooses
  (`serveReply`).
- **WebSocket endpoints** with typed messages each way, on the same router.
- **The documentation site**: the OpenAPI file as JSON and YAML, and a page
  of Swagger UI 5.36.0, embedded in the library, at paths that the
  application chooses (`DocsPaths`), so that it can take the place of a
  hand-written site at the addresses its readers know.
- **Cross-origin requests**: a preflight answer and the header that lets any
  origin read the answers (`Warpy.Cors`).
- **Compression** with zstd or gzip, as the client asks, of every answer
  as it is sent, streams included (`Warpy.Compression`).

## Compression

JSON shrinks two to five times when compressed. gzip, which every client
reads, is slow: on a long answer it can cost more time than the bytes it
saves take to send. zstd makes most answers smaller than gzip does, with
less than half of its CPU time, and curl (`--compressed`), Chrome and
Firefox ask for it. `Warpy.Compression` is a WAI middleware that gives
zstd to a client that reads it, gzip to one that reads only that, and the
answer as it is to the others:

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

- **The choice** follows the client's `Accept-Encoding`, by RFC 9110: a
  coding weighted `q=0` is refused, `*` stands for the codings that the
  list does not name, the higher weight wins, and zstd wins a tie, whatever
  the order of the list. A request without the header gets the answer as
  it is.
- **What is left alone**: a `HEAD`, a request that the application exempts,
  a file or raw answer, a status without a whole body (1xx, 204, 206, 304),
  an answer encoded already, of a type that does not compress (anything but
  text, JSON, JavaScript, XML, YAML and SVG), or shorter than 860 bytes.
- **Streams stay streams**: the body is compressed as it is written, in
  constant memory (1.4 MB for zstd, 270 kB for gzip, for each answer being
  sent), and a flush of the application flushes the compressor, so that a
  list sent in pieces still reaches the client piece by piece.
- **Headers**: `Content-Encoding` is set, `Content-Length` removed, a strong
  `ETag` made weak, and `Accept-Encoding` added to `Vary` on every answer
  whose form depends on it.
- **Settings**: the level of each coding, and which requests to leave alone.

Leave it out when a proxy in front of the server compresses, or when the
answers are short or compressed already.

The levels were chosen by measuring answers of
[haskoin-store](https://github.com/haskoin/haskoin-store) on its public
test network, and a block of 32 MB of Bitcoin Cash as hexadecimal in JSON,
through the middleware on the release build (`stack bench --ba 'FILE ...'`,
`bench/Compression.hs`). CPU time for one answer, on one core:

| Answer | Bytes | gzip 1 | gzip 6 | zstd -1 | zstd 1 | zstd 2 | zstd 3 |
|---|---:|---:|---:|---:|---:|---:|---:|
| a transaction | 939 | 598, 32 µs | 598, 31 µs | 878, 6 µs | 606, 9 µs | 604, 11 µs | 603, 20 µs |
| `/health` | 2,332 | 931, 32 µs | 900, 37 µs | 1,296, 8 µs | 995, 11 µs | 968, 14 µs | 941, 23 µs |
| a block, its transaction ids | 7,161 | 3,861, 68 µs | 3,854, 82 µs | 7,170, 7 µs | 3,851, 14 µs | 3,851, 17 µs | 3,865, 45 µs |
| 100 transactions of an address | 11,501 | 4,055, 70 µs | 4,033, 90 µs | 7,017, 18 µs | 3,758, 25 µs | 3,784, 28 µs | 3,866, 51 µs |
| 100 unspent outputs | 25,701 | 4,877, 79 µs | 4,829, 131 µs | 7,971, 24 µs | 4,391, 30 µs | 4,413, 33 µs | 4,511, 58 µs |
| 117 blocks, without transactions | 69,448 | 23,010, 0.46 ms | 21,755, 0.75 ms | 35,623, 0.13 ms | 19,858, 0.18 ms | 20,056, 0.17 ms | 20,820, 0.23 ms |
| a raw block of 96 kB | 192,617 | 75,455, 1.7 ms | 73,975, 2.4 ms | 132,827, 0.18 ms | 68,621, 0.30 ms | 68,729, 0.44 ms | 70,697, 0.76 ms |
| the transactions of that block | 283,705 | 93,991, 2.0 ms | 89,931, 2.9 ms | 152,722, 0.25 ms | 83,499, 0.39 ms | 83,535, 0.56 ms | 86,456, 0.93 ms |
| a raw block of 32 MB | 63,995,261 | 21.8 MB, 458 ms | 21.1 MB, 777 ms | 35.8 MB, 94 ms | 18.6 MB, 124 ms | 18.8 MB, 159 ms | 20.2 MB, 305 ms |

Each cell is the bytes sent and the CPU time. gzip 1 is what wai-extra's
gzip middleware sends, byte for byte, in the same time. zstd at level 1 is
the default: from 3 kB up it is smaller than gzip at any level, and it
takes 2.5 to 5.5 times less CPU time than gzip 1. Levels 2 and 3 take more
time and make hexadecimal larger; the negative levels leave hexadecimal at
half its size. gzip stays at level 1, which clients that read only gzip
got before. Answers under 860 bytes (a balance: 144; the best block: 504)
are sent as they are. Sent as a stream of 512 kB pieces, each flushed, the
block of 32 MB came out 3 bytes longer with zstd, in the same time.

## Status

Young: version 0.1.0, released with warpy under the same version, not on
Hackage yet. Until then, `stack.yaml` takes warpy from a commit of its
repository. It is being built for
[haskoin-store](https://github.com/haskoin/haskoin-store), whose HTTP API
must stay the same on the wire when it moves onto warpy. Expect the API to
change until haskoin-store runs on it.

## Building and testing

Nix is the builder for everyday work, chosen in `haskell-dev.toml`. Stack and Cabal work too, and are tested before a
release.

**With Nix.**

```sh
nix build             # warpy-server: builds the library and runs its tests
nix flake check       # the same, as the flake's check
nix develop           # a shell: GHC with every dependency, cabal-install, hpack
nix develop -c cabal test      # build and test with Cabal in it, offline
nix develop -c cabal haddock   # the Haddock pages
```

`nix build` builds the library and runs its test suite in Nix's sandbox (nixpkgs' default `doCheck`): a failing test fails the build. To use the package from another flake, add `inputs.warpy-server.url = "github:jprupp/warpy-server";` and take `warpy-server.packages.${system}.default`. `flake.nix` names the project's binary cache, `https://packages.haskoin.com/nix`; Nix uses it only for a user it trusts, or with `--accept-flake-config`. Nix sees only the files that git knows: `git add -N` a new file before a build.

**With Stack.** `stack build` and `stack test`, on the snapshot of `stack.yaml`.

**With Cabal.** `cabal build` and `cabal test`: the `.cabal` file is in the repository (generated from `package.yaml`
by hpack).

**The project's own checks** run on Nix, because `haskell-dev.toml` says `builder = "nix"`: `haskell-dev test` and
`haskell-dev docs` of [haskell-dev](https://github.com/jprupp/tools) build with Cabal in the flake's development shell
(`nix develop`), compiling only what changed, run the tests and check the comments. `--stack` or `--cabal` on the
command line runs them with Stack or Cabal instead.

The tests run a toy API in the shapes of haskoin-store's over a real socket:
the same toy API that warpy's tests call with its client. A property runs 10
cases (`test/SpecHook.hs`), and the edges of a compressed stream (no piece,
empty pieces, flushes in a row or none, large pieces) are examples of their
own: `stack test --test-arguments=--qc-max-success=1000` searches longer.

## Licence

MIT, in `LICENSE`. The Swagger UI in `data/swagger-ui` is Apache-2.0, with its
licence and notice beside it. `scripts/update-swagger-ui.sh VERSION` replaces
it with another release, checked against the hash that npm publishes.
