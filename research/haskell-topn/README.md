# Haskell Selected Updates preview

A bounded alternative implementation for [ox0.uk curation #4](https://github.com/luceat-lux-vestra/ox0-uk/issues/4), not a change to Pages. The executable reads normalized JSON, checks it, converts timestamps/source/URL to ordered keys, selects updates, and renders a complete static HTML preview using the existing ox0.uk layout. **Python is not in its build or runtime path.** The browser needs neither Haskell nor JavaScript for the result. Python is only used for optional differential comparison and the existing site's standalone acceptance validator.

The PoC addresses one visible section. It does not fetch or classify live articles, replace the whole curation system, touch draft PR #5, or publish on the ox0.uk domain. The checked-in fixture uses real public URLs for review; the Knowledge and Research timestamps are synthetic, not editorial metadata. The public Writing RSS supplied the two English entries' dates. Do not publish this fixture or treat it as a live freshness signal.

## Run the preview

Use GHC 9.12.2 and Cabal. From this directory:

```sh
cabal build exe:ox0-haskell-topn
exe=$(cabal list-bin exe:ox0-haskell-topn)
"$exe" ids tests/feed.json
preview=$(mktemp -d)
"$exe" preview tests/feed.json ../../index.html > "$preview/index.html"
cp ../../styles.css "$preview/"
printf '%s\n' "$preview/index.html"
```

Open the printed local file. No generated output replaces a tracked site file. Input is bounded to a 2 MiB normalized JSON file, up to 1,000 records and 20 slots; HTTPS links are restricted to the three public content hosts. The stable order is timestamp descending, source ascending, then URL ascending. Exact ties retain input order. Source and URL duplicate suppression is greedy, matching the reference for positive limits. This CLI defines zero as empty; zero is outside the Python reference's positive-slots contract.

## Compare and check proofs separately

```sh
# Optional differential test, not required to build the page:
ref=$(mktemp -d)
git worktree add --detach "$ref" 867efd668a39b2c59e98ce7ea36fcffdb05872db
python3 tests/compare_reference.py "$exe" ../../index.html "$ref"
git worktree remove "$ref"
```

LiquidHaskell 0.9.12.2.1 and Z3 are a separate build-time gate:

```sh
cabal build lib:ox0-haskell-topn -fproof
bash tests/negative-proof.sh
```

The intended formal properties are: for a nonnegative limit, the result has at most that many elements, and every returned **normalized candidate** came from the input. Sorting preserves the set of normalized candidates. These properties do not prove sorting order, greedy optimality, exact multiplicity, URL/source diversification, input authenticity, or HTML safety; use the differential and renderer checks for exercised behavior. The ranking uses insertion sort, deliberately bounded by the input limit; optimizing it is outside this first preview.

## First review checkpoint — 2026-12-16

- Built and ran the Haskell executable with GHC 9.12.2 / Cabal 3.14.2.0.
- Differential check matched the pinned Python `latest_rank` output for all 275 positive-limit fixtures, including input permutations, exact ties, overlapping source/URL, microseconds, and UTC offsets.
- Renderer checked section-only replacement, output order, title and attribute escaping, empty-result handling, and seven fail-closed inputs. The existing public contract validator passed on the generated HTML and copied static assets.
- This establishes an offline Haskell-only preview. Live source ingestion and production publication are outside this checkpoint. Do not read the refinement annotations as a proof result until the positive build and both negative controls have been recorded.
