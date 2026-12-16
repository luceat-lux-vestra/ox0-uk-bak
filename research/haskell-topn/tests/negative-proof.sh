#!/usr/bin/env bash
# Build the valid version first with proof enabled. Copy the core into a private
# temporary directory so controls never edit the working tree.
set -euo pipefail
project=$(cd -- "$(dirname -- "$0")/.." && pwd)
scratch=$(mktemp -d)
trap 'rm -rf -- "$scratch"' EXIT
for control in length membership; do
  work="$scratch/$control"
  mkdir -p "$work"
  cp "$project/src/TopN.hs" "$work/TopN.hs"
  case "$control" in
    length)
      sed -i 's/topN n xs = select n/topN n xs = select (n + 1)/' "$work/TopN.hs"
      ;;
    membership)
      sed -i 's/(rank xs)$/\(rank (Candidate 999999 0 0 0 : xs)\)/' "$work/TopN.hs"
      ;;
  esac
  ! cmp -s "$project/src/TopN.hs" "$work/TopN.hs"
  (cd "$work"; ghc -fno-code -fforce-recomp TopN.hs > plain.log 2>&1)
  set +e
  # Run in a Cabal environment where the pinned plugin is available.
  cabal exec --project-dir="$project" -fproof "$@" -- ghc -fno-code -fforce-recomp \
    -fplugin=LiquidHaskell "$work/TopN.hs" > "$work/proof.log" 2>&1
  status=$?
  set -e
  cat "$work/proof.log"
  if [[ "$status" == 0 ]] || ! grep -Eqi 'Liquid Type Mismatch|LiquidHaskell.*UNSAFE' "$work/proof.log"; then
    echo "Unexpected result for $control (exit=$status)." >&2
    exit 1
  fi
  echo "EXPECTED_REFINEMENT_REJECTION=$control"
done
