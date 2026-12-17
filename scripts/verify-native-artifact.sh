#!/usr/bin/env bash
# Verify the run-attempt-bound executable produced by Pages validation.
set -euo pipefail
if [ "$#" -ne 3 ]; then
  echo 'usage: verify-native-artifact.sh BINARY_DIRECTORY EXPECTED_SHA EXPECTED_ATTEMPT' >&2
  exit 2
fi
cd -- "$1"
test "$(cat revision)" = "$2:$3"
expected_files=$'SHA256SUMS\ncuration\nrevision'
test "$(LC_ALL=C ls -1A)" = "$expected_files"
sha256sum -c --strict SHA256SUMS
chmod 755 curation
dependencies=$(ldd ./curation)
if grep -Fq 'not found' <<<"$dependencies"; then
  printf '%s\n' "$dependencies" >&2
  exit 1
fi
