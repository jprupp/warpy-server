{-# LANGUAGE TemplateHaskell #-}

-- |
-- Module      : Warpy.Docs
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The documentation site of an API: its OpenAPI file, as JSON and YAML, and
-- a page that shows it with Swagger UI, served by the server of the API at
-- paths that the application chooses, a t'DocsPaths': under @\/docs\/@
-- unless the settings say otherwise, or where an older site had them, so
-- that the links to it keep working. haskoin-store keeps its page at @\/@
-- and its YAML at @\/swagger.yaml@:
--
-- @
-- DocsPaths {page = [], json = [\"openapi.json\"], yaml = Just [\"swagger.yaml\"], assets = []}
-- @
--
-- = Offline, from the package
--
-- Swagger UI is in the package, in @data\/swagger-ui@, embedded in the
-- library when it is compiled: the page loads nothing from anywhere else,
-- works on a network with no way out, and shows the version that was
-- tested. It is Swagger UI 5.36.0 (Apache-2.0; its licence, its notice and
-- the licences of what its bundle holds are beside it, and go with every
-- copy). The script @scripts\/update-swagger-ui.sh@ replaces it with
-- another version, checked against the hash that npm publishes.
--
-- The page loads its files by relative paths, so that it works behind a
-- proxy that serves the API under a prefix, and the assets have the version
-- in their path, so that a browser can keep them for a year
-- (@Cache-Control: immutable@) and never mixes two versions.
--
-- = Where the requests of the page go
--
-- A file whose 'Warpy.OpenApi.Info' names no servers is served with one,
-- relative: the root of the API, seen from where the file is (@.\/@ for
-- a file at the root, @..\/@ for one under @\/docs\/@). A reader resolves
-- it against the address it read the file from, so "try it out" reaches
-- the API wherever a proxy mounts it.
--
-- = Why Swagger UI
--
-- It reads OpenAPI 3.1 and lets a reader try each endpoint from the page,
-- which is what the users of haskoin-store have had at @\/@ for years. Its
-- bundle is 1.8 MB, which is why it is in the server package and not in the
-- one that clients compile. Redoc and Scalar show a file as well and look
-- better, but Redoc cannot send a request, and Scalar's bundle is larger;
-- a viewer of warpy's own would be smaller, but would be a project of its
-- own to keep. DESIGN.md, section 8, says more.
module Warpy.Docs
  ( DocsPaths (..),
    docsUnder,
    Site,
    site,
    swaggerUiVersion,
    answerDocs,
    docsPage,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as L
import Data.Aeson.Encoding qualified as E
import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types (hCacheControl, hContentType, hLocation, methodGet, methodHead, status200, status301)
import Network.Wai qualified as Wai
import Warpy.OpenApi (openApiJson, openApiYaml)
import Warpy.Tree (Tree (..))

-- | The version of the vendored Swagger UI.
swaggerUiVersion :: Text
swaggerUiVersion = "5.36.0"

-- | Where the site answers: each a path of segments, @[]@ for the root.
data DocsPaths = DocsPaths
  { -- | the page, answered at this path with a slash at its end; without
    -- the slash, a redirection adds it, since the page loads its files
    -- relatively
    page :: ![Text],
    -- | the OpenAPI file as JSON, which the page reads
    json :: ![Text],
    -- | the same file as YAML, if it is served
    yaml :: !(Maybe [Text]),
    -- | the folder under which the folder of the assets goes, named with
    -- the version of Swagger UI
    assets :: ![Text]
  }
  deriving stock (Eq, Show)

-- | Everything under one path: @docsUnder [\"docs\"]@ is the page at
-- @\/docs\/@, @\/docs\/openapi.json@, @\/docs\/openapi.yaml@ and the
-- assets under @\/docs\/swagger-ui-5.36.0\/@.
docsUnder :: [Text] -> DocsPaths
docsUnder p = DocsPaths p (p <> ["openapi.json"]) (Just (p <> ["openapi.yaml"])) p

-- | The documentation of an API, made when the server starts.
data Site = Site
  { paths :: !DocsPaths,
    json :: !L.ByteString,
    -- | the YAML, if it is served
    yaml :: !(Maybe L.ByteString),
    page :: !L.ByteString
  }

-- | The site of an OpenAPI file at its paths, for an API of a title.
site :: DocsPaths -> Text -> Tree -> Site
site ps title tree =
  Site
    { paths = ps,
      json = openApiJson (served ps.json),
      yaml = openApiYaml . served <$> ps.yaml,
      page = docsPage title (relative ps.page ps.json) (relative ps.page (assetsOf ps))
    }
  where
    -- the file with a relative server, the root seen from its folder, if
    -- the application named none
    served file = case tree of
      TObject kvs
        | "servers" `notElem` map fst kvs -> TObject (insertServers (rootFrom file) kvs)
      _ -> tree
    -- after the info, where OpenAPI puts them
    insertServers url kvs =
      let (before, after) = break ((== "info") . fst) kvs
       in before <> take 1 after <> [("servers", TArray [TObject [("url", TString url)]])] <> drop 1 after
    rootFrom file = case length file - 1 of
      0 -> "./"
      n -> T.replicate n "../"

-- | The folder of the assets.
assetsOf :: DocsPaths -> [Text]
assetsOf ps = ps.assets <> ["swagger-ui-" <> swaggerUiVersion]

-- | The relative address of a path, from the page at a path that ends in a
-- slash.
relative :: [Text] -> [Text] -> Text
relative from to = case (from, to) of
  (f : fs, t : ts) | f == t -> relative fs ts
  _ -> T.replicate (length from) "../" <> T.intercalate "/" to

-- | The answer of the site to a request, if the request is for it.
answerDocs :: Site -> Wai.Request -> Maybe Wai.Response
answerDocs s req
  | Wai.requestMethod req `notElem` [methodGet, methodHead] = Nothing
  | path == s.paths.page && not (null path) =
      Just (Wai.responseLBS status301 [(hLocation, Wai.rawPathInfo req <> "/")] "")
  | path == s.paths.page || path == s.paths.page <> [""] = Just (html s.page)
  | path == s.paths.json = Just (file "application/json" s.json)
  | Just path == s.paths.yaml, Just y <- s.yaml = Just (file "application/yaml" y)
  | otherwise = case splitAt (length dir) path of
      (d, [name]) | d == dir -> asset name
      _ -> Nothing
  where
    path = Wai.pathInfo req
    dir = assetsOf s.paths
    html = Wai.responseLBS status200 [(hContentType, "text/html; charset=utf-8")]
    file ct = Wai.responseLBS status200 [(hContentType, ct)]
    asset = \case
      "swagger-ui-bundle.js" -> Just (immutable "text/javascript; charset=utf-8" bundleJs)
      "swagger-ui.css" -> Just (immutable "text/css; charset=utf-8" bundleCss)
      "swagger-ui-bundle.js.LICENSE.txt" -> Just (immutable "text/plain; charset=utf-8" bundleLicences)
      "LICENSE" -> Just (immutable "text/plain; charset=utf-8" licence)
      "NOTICE" -> Just (immutable "text/plain; charset=utf-8" notice)
      _ -> Nothing
    immutable ct bytes =
      Wai.responseLBS
        status200
        [(hContentType, ct), (hCacheControl, "public, max-age=31536000, immutable")]
        (L.fromStrict bytes)

-- | The page, for an API of a title, given the addresses of its file and of
-- the folder of its assets, relative to it.
docsPage :: Text -> Text -> Text -> L.ByteString
docsPage title fileUrl assets =
  L.fromStrict . TE.encodeUtf8 . T.unlines $
    [ "<!DOCTYPE html>",
      "<html lang=\"en\">",
      "<head>",
      "<meta charset=\"utf-8\">",
      "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
      "<title>" <> escape title <> "</title>",
      "<link rel=\"stylesheet\" href=\"" <> assets <> "/swagger-ui.css\">",
      "</head>",
      "<body>",
      "<div id=\"swagger-ui\"></div>",
      "<script src=\"" <> assets <> "/swagger-ui-bundle.js\"></script>",
      "<script>",
      "window.ui = SwaggerUIBundle({",
      -- a string of JSON is one of JavaScript
      "  url: " <> TE.decodeUtf8 (L.toStrict (E.encodingToLazyByteString (E.text fileUrl))) <> ",",
      "  dom_id: \"#swagger-ui\",",
      "  deepLinking: true,",
      "  presets: [SwaggerUIBundle.presets.apis],",
      "  layout: \"BaseLayout\"",
      "});",
      "</script>",
      "</body>",
      "</html>"
    ]
  where
    escape = T.concatMap $ \case
      '<' -> "&lt;"
      '>' -> "&gt;"
      '&' -> "&amp;"
      '"' -> "&quot;"
      c -> T.singleton c

bundleJs :: ByteString
bundleJs = $(makeRelativeToProject "data/swagger-ui/swagger-ui-bundle.js" >>= embedFile)

bundleCss :: ByteString
bundleCss = $(makeRelativeToProject "data/swagger-ui/swagger-ui.css" >>= embedFile)

licence :: ByteString
licence = $(makeRelativeToProject "data/swagger-ui/LICENSE" >>= embedFile)

notice :: ByteString
notice = $(makeRelativeToProject "data/swagger-ui/NOTICE" >>= embedFile)

bundleLicences :: ByteString
bundleLicences = $(makeRelativeToProject "data/swagger-ui/swagger-ui-bundle.js.LICENSE.txt" >>= embedFile)
