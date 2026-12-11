# Changelog

All notable changes to warpy-server are documented in this file. It is
released with [warpy](https://github.com/jprupp/warpy), whose changelog
covers the descriptions, the client and the OpenAPI generator, under the
same version.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [0.1.0]

### Added

- The server of warpy's endpoints on Warp: a router over a trie of path
  segments, handlers in `IO` (`serve`, and `serveWith` for a handler that
  takes the context of `around`), application metadata on routes and a
  wrapper around every request (`around`), streams sent in pieces read and
  encoded ahead (`serve` of an endpoint whose response is warpy's `Stream`,
  streams inside objects included, set up before the status through the
  payload `Prepared`), and WebSocket endpoints on the same router.
- A wrong method answered 405 with the methods of the path in `Allow`, or
  404 for an API that must keep it (`wrongMethod`).
- The documentation site: the OpenAPI file as JSON and YAML and a page of
  Swagger UI 5.36.0, vendored and embedded, at paths that the application
  chooses (`DocsPaths`).
- Cross-origin middlewares (`Warpy.Cors`).
- Compression of answers with zstd or gzip (`Warpy.Compression`): a WAI
  middleware that reads `Accept-Encoding` by RFC 9110 (weights, `q=0` as
  a refusal, `*`, `identity`), prefers zstd on a tie, compresses builders
  and streams as they are sent, in constant memory, with a flush of the
  application flushing the compressor, and leaves alone what must not or
  need not be compressed (`HEAD`, files, raw answers, 1xx, 204, 206, 304,
  answers encoded already, types that do not compress, answers under 860
  bytes); it adds `Accept-Encoding` to `Vary`. Its settings are the two
  levels, zstd 1 and gzip 1 by default, chosen by measuring answers of
  haskoin-store (`bench/Compression.hs`, the table in the README), and the
  requests to leave alone. zstd is built from the C sources that the
  package zstd carries: nothing to install.
- An error is answered with the headers that the API documents for it
  (warpy's `ErrorHeader`, through `errorAnswer`), so that what is sent is
  what the documentation shows.
- A stream of JSON lines (warpy's `jsonLines`) is sent as each action gives
  its values, for a stream without end such as haskoin-store's `/events`.
  Only the first action of any stream runs before the status: one that gives
  no items sends the status at once, so that such a stream starts before its
  first event.
- Tests of warpy's client over TLS against the toy API served with
  warp-tls (a test dependency only): a call and a WebSocket conversation
  with the test authority trusted, and nothing sent when it is not or when
  the name does not match. The certificates are test fixtures in
  `test/data`, made by `scripts/make-test-certificates.sh`.
- A property of the tests runs 10 cases, set once in `test/SpecHook.hs`,
  and the edges of a compressed stream that random pieces meet by chance
  only are examples. The measure of memory is shown to see what is kept
  once, with zstd: it is the same for both codings. A test over a socket
  stays only for what the tests without one do not check.
- A body is a form of parameters when its content type says so
  (`application/x-www-form-urlencoded`, with parameters or not), in any
  route, and not in a `GET`, `HEAD` or `DELETE`, whose body HTTP gives no
  meaning: such a body is not read (`readsForm`, `formsAsHttpSays`).
  `formsInAnyMethod` reads the forms of every method, for an API that did.
  Before, a form was read in the `POST` of an endpoint also posted whatever
  its content type, and in no other request.
- `fallback`: the error that answers every request that no route takes,
  for a server that answers everything alike but a few routes (a 503 while
  it prepares).
- `badCapture = RefusedByRoute`: a capture that does not parse is refused
  as a parameter of the route of the path's shape (`lookupShape`), after
  its unknown parameters, rather than no match.
- `serveReply`: a handler that gives what to send (warpy's `Outgoing`), its
  status, headers and body, of bytes or of pieces, its own, for an answer
  whose content type the request decides.
- A stream ends where an action says so (warpy's `streamUntil`), the body
  whole, the actions after it not run.
- `observing` and `Sent`: what was answered, its status and size, told to
  the application once it is sent.

### Changed

- Streams are warpy's: `serve` sends in pieces any endpoint whose response is
  a `Stream`, by its description alone. Gone: `servePieces`,
  `servePiecesWith`, `Reply`, `erase`, and the builders `arrayPieces`,
  `linePieces`, `rawPieces` and their `…Until` forms. `Warpy.Server.Pieces`
  keeps the reading ahead (`openPieces`, `ahead`) of warpy's `Pieces`, and
  `serveReply`'s handler gives an `Outgoing`.

- `around` gives the rest of the work the function that it answers with,
  so that the application can see what is sent (`Around`, `Respond`).
- `serveSocket` and `serveSocketWith` run their handler in two steps: before
  the upgrade, where an error of the API is answered with its status, and
  then with the channel. `Action`'s `Socket` runs an action before the
  upgrade too.
- The first piece of an answer in pieces is read in the request's thread,
  and the read ahead of the others starts once it is: an answer of one
  piece starts no thread.
- An unknown parameter reaches the API's `param` with the names of the
  parameters that the route takes (warpy's `Unknown`).
