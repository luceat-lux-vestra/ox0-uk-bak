#!/usr/bin/env bash
# Negative proof verification harness:
# Confirms that LiquidHaskell is genuinely active and REJECTS intentional
# violations of proof-core invariants (cardinality, retention fail-closed).
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
CURATION_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
TMP_DIR="$(mktemp -d)"
trap 'rm -rf "$TMP_DIR"' EXIT

cp -r "$CURATION_DIR/ox0-curation.cabal" \
      "$CURATION_DIR/cabal.project" \
      "$CURATION_DIR/src-proof" \
      "$TMP_DIR/"

# Mutation 1: Violate fail-closed Retention proof (return True on visibility failure)
MUTATED="$TMP_DIR/src-proof/Ox0/Proof/Retention.hs"
sed -i 's/| riVisibilityFailure r      = False/| riVisibilityFailure r      = True/' "$MUTATED"

echo "Running negative proof check (expecting LiquidHaskell rejection)..."
if (cd "$TMP_DIR" && cabal build lib:proof-core --flags="+verify-proofs" >/dev/null 2>&1); then
  echo "FAIL: LiquidHaskell accepted a broken Retention proof!" >&2
  exit 1
fi

echo "PASS: LiquidHaskell rejected the broken Retention invariant as expected."
