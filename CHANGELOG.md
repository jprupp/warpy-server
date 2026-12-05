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
  wrapper around every request (`around`), responses streamed in pieces read
  and encoded ahead (`servePieces`), and WebSocket endpoints on the same
  router.
- A wrong method answered 405 with the methods of the path in `Allow`, or
  404 for an API that must keep it (`wrongMethod`).
- The documentation site: the OpenAPI file as JSON and YAML and a page of
  Swagger UI 5.36.0, vendored and embedded, at paths that the application
  chooses (`DocsPaths`).
- Cross-origin middlewares (`Warpy.Cors`).
- An error is answered with the headers that the API documents for it
  (warpy's `ErrorHeader`, through `errorAnswer`), so that what is sent is
  what the documentation shows.
- `linePieces`: a response of JSON lines (warpy's `jsonLines`) sent as each
  action gives its values, for a stream without end such as haskoin-store's
  `/events`. Only the first action of any pieces runs before the status: one
  that gives no bytes sends the status at once, so that such a stream starts
  before its first event.
- Tests of warpy's client over TLS against the toy API served with
  warp-tls (a test dependency only): a call and a WebSocket conversation
  with the test authority trusted, and nothing sent when it is not or when
  the name does not match. The certificates are test fixtures in
  `test/data`, made by `scripts/make-test-certificates.sh`.
