#!/bin/sh
# Make the certificates of the tests of TLS, in test/data: a certificate
# authority of the tests, and a certificate for the name localhost that it
# signs, both valid for a hundred years. They are test fixtures and nothing
# else. Only the server's key, for the name localhost, is in the
# repository; the authority's key is made in a temporary folder and thrown
# away, so that nobody can sign another certificate under the test
# authority.
#
#     scripts/make-test-certificates.sh
#
# Needs openssl. Run from the root of the repository; it writes
# test/data/test-ca.pem, test/data/test-server.pem and
# test/data/test-server-key.pem again.
set -eu

out=test/data
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

# the authority
openssl req -x509 -newkey rsa:2048 -nodes -days 36500 \
  -subj "/CN=warpy-server test authority (a test fixture, do not trust)" \
  -addext "basicConstraints=critical,CA:TRUE" \
  -addext "keyUsage=critical,keyCertSign,cRLSign" \
  -keyout "$work/ca-key.pem" -out "$out/test-ca.pem"

# the server: localhost, and no other name, so that 127.0.0.1 is a name
# that the certificate does not have
openssl req -newkey rsa:2048 -nodes \
  -subj "/CN=localhost" \
  -keyout "$out/test-server-key.pem" -out "$work/server.csr"
printf '%s\n' \
  "basicConstraints=CA:FALSE" \
  "keyUsage=critical,digitalSignature,keyEncipherment" \
  "extendedKeyUsage=serverAuth" \
  "subjectAltName=DNS:localhost" > "$work/server.ext"
openssl x509 -req -in "$work/server.csr" -days 36500 \
  -CA "$out/test-ca.pem" -CAkey "$work/ca-key.pem" -CAcreateserial -CAserial "$work/ca.srl" \
  -extfile "$work/server.ext" -out "$out/test-server.pem"
