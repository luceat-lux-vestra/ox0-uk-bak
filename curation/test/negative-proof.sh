#!/usr/bin/env bash
# Verify LiquidHaskell rejects intentionally defective proof-core variants.
set -euo pipefail
project=$(cd -- "$(dirname -- "$0")/.." && pwd)
scratch=$(mktemp -d)
trap 'rm -rf -- "$scratch"' EXIT

for control in length membership production-length; do
  work="$scratch/$control"
  mkdir -p "$work/Ox0/Core"
  source=Ox0/Core/TopN.hs
  if [[ "$control" == production-length ]]; then source=Ox0/Core/BoundedSelection.hs; fi
  case "$control" in
    length)
      sed 's/topN n xs = select n/topN n xs = select (n + 1)/' "$project/src-proof/$source" > "$work/$source"
      ;;
    membership)
      sed 's/^topN n xs = select n \[\] \[\] (rank xs)$/topN n xs = select n [] [] (rank (Candidate 999999 0 0 0 : xs))/' "$project/src-proof/$source" > "$work/$source"
      ;;
    production-length)
      sed 's/(n - 1)/(n)/' "$project/src-proof/$source" > "$work/$source"
      ;;
  esac
  if cmp -s "$project/src-proof/$source" "$work/$source"; then
    echo "Negative proof did not modify intended function: $control" >&2
    exit 1
  fi
  (cd "$work"; ghc -fno-code -fforce-recomp "$source")
  set +e
  cabal exec --project-file="$project/cabal.proof.project" -- ghc -fno-code -fforce-recomp \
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
