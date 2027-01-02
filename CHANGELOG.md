# Changelog

All notable changes to warpy-server are documented in this file. It is
released with [warpy](https://github.com/jprupp/warpy), whose changelog
covers the descriptions, the client and the OpenAPI generator, under the
same version.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## 0.2.0 - 2026-12-31

### Added

- `docsHead` of `Settings`: HTML added at the end of the head of the
  documentation page, for a look or an icon of the application's own. The page
  is the same as before without it.
- `Warpy.Server.Upgrade`: `isWebSocketsReq` and `websocketsApp`, which upgrade
  a request to a WebSocket, copied from wai-websockets.

### Changed

- No longer needs wai-websockets.
- Needs warpy 0.2.0 (released with it under the same version).
- JSON is written and read with `Data.Bytewise.Json` of bytewise, as in warpy,
  in place of aeson. The bytes written are the same.
- The head, the first piece and the end of an answer in pieces go out together,
  so an answer of one piece takes one send where it took three.
- `openPieces` of `Warpy.Server.Pieces` gives a `PieceRead`, which says which
  piece is the last.
- The query string of a request is decoded once. With `RefusedByRoute`, so is
  the capture of a route.

### Fixed

- A piece that an answer is waiting for is cancelled when the request ends
  early. It ran on before.
- The actions of an answer in pieces are let go as they are run. With
  optimisation, about 100 bytes for each piece stayed until the answer ended.

### Removed

- `stack.yaml` and `flake.nix`: those of [jprupp/haskoin](https://github.com/jprupp/haskoin)
  build the package.
- The OpenAPI file as YAML, and the field `yaml` of `DocsPaths`. The file is
  JSON, at one address.
- The library no longer depends on `case-insensitive`, `network` nor `warp`, and
  the tests no longer depend on `websockets`: none of them was imported.

## [0.1.0] - 2026-12-15

### Added

- An answer to HEAD has the compression headers (`Content-Encoding`, `Vary`,
  weak `ETag`) of the GET, and an empty body that is not built nor
  compressed.
- Upper bounds on every dependency (the next major version above what the
  Stack snapshot and the Nix pin build with).
- The server of warpy's endpoints on Warp: a router over a trie of path
  segments, handlers in `IO` (`serve`, and `serveWith` for a handler that
  takes the context of `around`), application metadata on routes
  (`withMeta`), and a wrapper around every request (`around`, with `observing`
  and `Sent` to see the status and size of what is sent).
- Streams sent in pieces, read and encoded ahead, in constant memory: `serve`
  of an endpoint whose response is warpy's `Stream`, streams inside objects
  included, set up before the status through the payload `Prepared`. A stream
  ends where an action says so (`streamUntil`); a stream of JSON lines
  without end starts before its first event. `serveReply` is for a handler
  that chooses the status, headers and body (`Outgoing`).
- WebSocket endpoints on the same router, whose handler may refuse before the
  upgrade with an error of the API (`serveSocket`, `serveSocketWith`).
- Errors answered with the headers that the API documents for them
  (`ErrorHeader`, `errorAnswer`). A wrong method is answered 405 with `Allow`,
  or 404 (`wrongMethod`). `fallback` is the error that answers every request
  that no route takes. `badCapture = RefusedByRoute` refuses a capture that
  does not parse as a parameter of the route of the path's shape
  (`lookupShape`), instead of no match. Unknown parameters reach the API's
  `param` with the names of those the route takes.
- Forms of parameters in a body when its content type says so, in the methods
  whose body HTTP gives a meaning (`readsForm`, `formsAsHttpSays`);
  `formsInAnyMethod` reads them in every method.
- The documentation site: the OpenAPI file as JSON and YAML, and a Swagger UI
  page, vendored and embedded, at paths that the application chooses
  (`DocsPaths`).
- Cross-origin requests (`Warpy.Cors`): `anyOrigin`, a middleware that lets
  any origin read the answers, and `preflightHeaders`, the headers of a
  preflight. The router answers `OPTIONS` itself when the setting
  `answersOptions` is set (off by default): 204 for a path that has routes or
  belongs to the documentation site, with `Allow` and the methods of the path;
  an `OPTIONS` route of the application comes first; 404 for any other path
  and for `OPTIONS *`. A 405 names `OPTIONS` in `Allow` then too.
- Compression of answers with zstd or gzip (`Warpy.Compression`): a WAI
  middleware that reads `Accept-Encoding` by RFC 9110, prefers zstd on a tie,
  and compresses builders and streams as they are sent, in constant memory,
  with a flush of the application flushing the compressor. It leaves alone
  what must not or need not be compressed (`HEAD`, files, raw answers, 1xx,
  204, 206, 304, answers encoded already, types that do not compress, answers
  under 860 bytes), and adds `Accept-Encoding` to `Vary`. The defaults are
  zstd level 1 and gzip level 1; `bench/Compression.hs` measures other levels.
  zstd is built from the C sources that the package zstd carries.
- Tests: a toy API served over a real socket, warpy's client against it over
  TLS with warp-tls (a test dependency only; fixtures in `test/data`, made by
  `scripts/make-test-certificates.sh`), and a property that runs 10 cases,
  set in `test/SpecHook.hs`.
