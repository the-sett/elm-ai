#!/usr/bin/env bash
# Run the package's unit suite: the provider goldens (every codec's wire format
# through the sealed ChatModel), the registry, and the failure classification.
# Arguments are forwarded to elm-test.
set -e
cd "$(dirname "$0")"
exec ./node_modules/.bin/elm-test --compiler ./node_modules/.bin/elm "$@"
