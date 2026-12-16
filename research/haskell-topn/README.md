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

## Native integration candidate

The Haskell package now also owns public GitHub repository/release admission,
Current Focus evidence collection and scoring, Featured/Marketplace evidence,
upstream contributions and provider-backed closure checks, public Blog locale
catalogue reads, four-section rendering, static artifact validation and
atomic no-replace staging, observation state, SHA-256 manifests, and
deadline-bounded public-byte verification. It still publishes nothing.

Linux build prerequisites include pkg-config and libpcre2 development headers.
The canonical Hackage revision of cryptohash-sha256 0.11.102.1 supports GHC
9.12; the original tarball's unrevised dependency bounds do not.

```sh
cabal update
cabal build exe:ox0-haskell-topn
cabal test topn-contract site-contract focus-source curation-rank publications-contract github-evidence artifact-contract --test-show-details=direct
exe=$(cabal list-bin exe:ox0-haskell-topn)
bash tests/render-contract.sh "$exe"
"$exe" validate-site ../..
"$exe" candidate ../.. /tmp/ox0-haskell-artifact
```

`candidate` builds a local four-file artifact, prints a manifest and deliberately
returns `publish_ready: false`. The full GitHub route needs a public-read
`GITHUB_TOKEN` for REST request volume and fixed read-only GraphQL. Do not
export a personal write token just to run the diagnostic. A partial candidate
does not advance observation state. An explicit `--state` is only for
isolated local evaluation and must not overlap the artifact path.

The 126 compatibility regressions in `tests/site-contract-cases.jsonl` were
captured against the legacy validator on the pinned original shell from
`867efd668a39b2c59e98ce7ea36fcffdb05872db`. Each case is a patch relative to a
public file, and the new tests run natively without the legacy interpreter.

### Remaining cutover gates

- Authenticated exact-head acceptance of all seven project identities, public
  Marketplace and Blog locale catalogue, external GraphQL closure, and the
  full representative website. The unauthenticated run is not that acceptance.
- Resolve stricter publication false negatives and enforce the complete response
  framing/encoding/metadata authority contract. In particular do not interpret
  a missing article as a verified absence when the source could not be read.
- Compare persisted state and retained content against the legacy authority,
  including stored snapshot revalidation and live-byte provenance. The migration
  candidate does not yet issue a production retention or deploy decision.
- Preserve existing Pages deployment authorization, stale-main/re-run checks,
  archive allowlist, freshness gate and verification; prove the exact candidate
  in Actions before switching entrypoints or deleting the legacy implementation.


## Release-chain qualification record

Exact diagnostic run [49756329585](https://github.com/luceat-lux-vestra/ox0-uk/actions/runs/49756329585)
finished successfully on commit `65ae02517428db792282c121c57dc32b68c1d537`.
The runner built and tested the Haskell executable, authenticated using its
scoped read credential, ran the curation executable with only curl on its
runtime PATH, required observed cards from all four sections and at least
two verified publication sources, and checked the exact four-file artifact.
No deploy or review job was run.

Follow-up changes preserve the published card component classes, article dates
and language badges, verified upstream fix links, and explicit partial-origin
notices. They harden live and origin MIME/framing checks, support one-pass
public path encoding, and add conservative recovery. Retention requires a
current policy-bound snapshot, matching hashes reconstructed from the
current template and static files, two live canonical byte matches, fresh
revalidation of all represented project families, and exact evidence from
the other three sections. It never restages or republishes stale bytes.
Older observation files without saved cards cannot be retained. Only
a successful fresh collection writes a new observation.

`refresh-pages` sets a decision record for a guarded Pages workflow; it is
rejected on a non-main ref. It does not deploy anything by itself. The
isolated diagnostic exercises the same curation core and deliberately marks
its receipt `publish_ready: false`. Hosted acceptance must pass on the exact
follow-up commit before replacing the legacy workflow or removing the
legacy source. No Pages deployment is authorized by the diagnostic.
