#!/usr/bin/env bash
# Build the valid version first with proof enabled. Copy the core into a private
# temporary directory so controls never edit the working tree.
set -euo pipefail
project=$(cd -- "$(dirname -- "$0")/.." && pwd)
scratch=$(mktemp -d)
trap 'rm -rf -- "$scratch"' EXIT
for control in length membership production-length; do
  work="$scratch/$control"
  mkdir -p "$work"
  source=TopN.hs
  if [[ "$control" == production-length ]]; then source=BoundedSelection.hs; fi
  case "$control" in
    length)
      sed 's/topN n xs = select n/topN n xs = select (n + 1)/' "$project/src/$source" > "$work/$source"
      ;;
    membership)
      sed 's/^topN n xs = select n \[\] \[\] (rank xs)$/topN n xs = select n [] [] (rank (Candidate 999999 0 0 0 : xs))/' "$project/src/$source" > "$work/$source"
      ;;
    production-length)
      sed 's/(n - 1) xs$/n xs/' "$project/src/$source" > "$work/$source"
      ;;
  esac
  if cmp -s "$project/src/$source" "$work/$source"; then
    echo "Negative proof did not modify the intended function: $control" >&2
    exit 1
  fi
  (cd "$work"; ghc -fno-code -fforce-recomp "$source" > plain.log 2>&1)
  set +e
  # Run in a Cabal environment where the pinned plugin is available.
  cabal exec --project-dir="$project" -fproof "$@" -- ghc -fno-code -fforce-recomp \
    -package liquidhaskell -fplugin=LiquidHaskell "$work/$source" > "$work/proof.log" 2>&1
  status=$?
  set -e
  cat "$work/proof.log"
  if [[ "$status" == 0 ]] || ! grep -Eqi 'Liquid Type Mismatch|LiquidHaskell.*UNSAFE' "$work/proof.log"; then
    echo "Unexpected result for $control (exit=$status)." >&2
    exit 1
  fi
  echo "EXPECTED_REFINEMENT_REJECTION=$control"
done
