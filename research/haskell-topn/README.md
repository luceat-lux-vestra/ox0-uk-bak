# Haskell curation migration checkpoint

Continuation of [ox0.uk #4](https://github.com/luceat-lux-vestra/ox0-uk/issues/4) on an isolated candidate based on the existing curation PR. The first preview used normalized JSON and fixed inputs. This version can read the real public Engineering Knowledge, Research to Action, and Writing feeds, validate the corresponding pages, and render the Selected Updates section in the original site shell. No Python is required in this package's build, fixtures, tests, or preview generation. The live preview uses curl for HTTPS transport.

This checkpoint does **not** activate the Haskell executable in Pages, and does **not** remove Python from the existing PR's unported production pipeline. The migration is a replacement, not a dual-runtime design; the Python scripts and their workflow commands are to be removed when equivalent paths are verified. No raw feed contents, tokens, cached state or deployed HTML are written to this repository.

## Build and run

Use GHC 9.12.2 and Cabal 3.14 with curl 8.4+ for the live body-size limits. From this directory:

```sh
cabal build exe:ox0-haskell-topn
cabal test publications-contract topn-contract --test-show-details=direct
exe=$(cabal list-bin exe:ox0-haskell-topn)
bash tests/render-contract.sh "$exe"
preview=$(mktemp -d)
"$exe" live-preview ../../index.html > "$preview/index.html"
cp ../../styles.css "$preview/"
printf '%s\n' "$preview/index.html"
```

Use `preview tests/feed.json ../../index.html` instead of `live-preview ../../index.html` for a wholly offline renderer check. Fixture dates are not public evidence.

The live preview takes the first admissible item for each configured origin, using fixed section order and no cross-origin freshness claim. It never treats a Quartz feed build timestamp as the article date. Redirects, foreign hosts, incomplete evidence, unsupported path spellings, ambiguous canonical metadata and non-English card titles are outside the preview contract. For Writing the preview also requires a matching canonical page with an English language and the `-en/` path; the production locale-catalogue authority must still be ported. If an origin cannot be verified, it does not substitute a fixture. If none qualify, the command exits before writing HTML.

## Gate for removing the Python pipeline

| Existing path | Replacement status |
| --- | --- |
| Latest Updates public RSS, canonical pages and HTML | Real feeds exercised; production policy parity still required, including Blog catalogue, sitemap fallback, page date/metadata semantics, and handling of partial evidence. |
| Current Focus and Featured Projects | Port repository identity, evidence and classification, marketplace, scoring and hysteresis; check exact selection and order on equivalent observations. |
| Contributions | Port read-only GitHub evidence and closer validation without loosening visibility or identity checks. |
| Snapshot, retention and Pages | Port observation state, validation and four-file staging, freshness/degraded/retained/safe-shell decisions, atomic boundaries and public-byte verification; exercise Pages against an isolated candidate first. |
| Cleanup | Replace workflow entry points, port regression evidence, remove tracked Python scripts and Python setup/invocations, then prove that clean CI and the generated artifact require no Python interpreter. |

The existing Pages pipeline stays unchanged until the complete replacement passes the gates. Local preview success is not production publication clearance.

## Proof boundary

`cabal build lib:ox0-haskell-topn -fproof` and `bash tests/negative-proof.sh` are the separate LiquidHaskell/Z3 proof check. The annotations target normalized Top-N length and membership; they do not prove URL authority, authenticity, sorting order, or HTML correctness. No passing formal proof is claimed by this checkpoint.
