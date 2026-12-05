#!/usr/bin/env bash
# Replace the vendored Swagger UI in data/swagger-ui with a version of the
# npm package swagger-ui-dist, checked against the integrity hash that the
# npm registry publishes for it.
#
#   scripts/update-swagger-ui.sh 5.36.0
#
# Then change swaggerUiVersion in src/Warpy/Docs.hs to the same version, run
# the tests, and look at the page: the asset paths hold the version, so that
# browsers never mix two of them.
set -euo pipefail

if [ $# -ne 1 ]; then
  echo "usage: $0 VERSION" >&2
  exit 2
fi
version=$1
root=$(git rev-parse --show-toplevel)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

meta="https://registry.npmjs.org/swagger-ui-dist/$version"
curl --fail --silent --show-error --location "$meta" --output "$work/meta.json"

# The address of the tarball and its integrity, "sha512-" and base64.
dist_field() {
  python3 -I -c 'import json, sys; print(json.load(open(sys.argv[1]))["dist"][sys.argv[2]])' "$work/meta.json" "$1"
}
tarball=$(dist_field tarball)
integrity=$(dist_field integrity)
curl --fail --silent --show-error --location "$tarball" --output "$work/package.tgz"

actual="sha512-$(openssl dgst -sha512 -binary "$work/package.tgz" | base64 -w0)"
if [ "$actual" != "$integrity" ]; then
  echo "the tarball does not match the integrity of the registry" >&2
  exit 1
fi

mkdir "$work/unpacked"
tar -xzf "$work/package.tgz" -C "$work/unpacked"

# The files that the page loads, and the licences that go with them.
for file in swagger-ui-bundle.js swagger-ui-bundle.js.LICENSE.txt swagger-ui.css LICENSE NOTICE; do
  cp "$work/unpacked/package/$file" "$root/data/swagger-ui/$file"
done
echo "Swagger UI $version is in data/swagger-ui; now set swaggerUiVersion in src/Warpy/Docs.hs"
