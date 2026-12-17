# ox0.uk — PwTP Architecture & Ground-Up Redesign Record

## 1. Why the Previous Repository State Was Replaced

A full review of `main` and PR #12 (`refactor/ox0-curation-architecture`) surfaced four structural defects:

1. **Shallow Formal Proofs**: LiquidHaskell verified only `len v <= n` and `Set_sub` on an isolated `Candidate` type while leaving Focus scoring/hysteresis, Featured thresholds, Impact disjointness, and Retention fail-closed rules outside `src-proof/` with `Double` arithmetic and runtime `require` assertions.
2. **Unnecessary C FFI Attack Surface**: `Pcre2.hsc`, `Expat.hsc`, and `AtomicFs.hsc` introduced unsafe FFI wrappers and native OS headers (`libpcre2-dev`, `libexpat1-dev`) for small fixed patterns and simple RSS/Sitemap XML documents.
3. **Split-Brain CI & Unwired Pipeline**: `pages.yml` tracked unpinned `ghc-version: latest` while `curation-proof.yml` pinned `9.12.2` only on PR path filters, never gating production Pages deployments on passing LiquidHaskell proofs. The legacy `research/haskell-topn/` tree remained duplicated.
4. **Visual & Editorial Debt**: The v1 landing page used system defaults, pill badge clouds, CSS clip-path triangle mountains, and header brand clutter.

## 2. Rebuilt Three-Layer Trusted Computing Base

### Layer 1: `proof-core` (`curation/src-proof/Ox0/Proof/`)
Compiled with `-fplugin=LiquidHaskell --reflection --ple` against `base` and `containers` only:

| Module | Proved Invariants |
| :--- | :--- |
| `Ox0.Proof.Selection` | `len v <= n`, `Set_sub (itemSet v) (itemSet xs)`, transitive descending order (`isDesc`), dual-key uniqueness (`uniqueKeys`). |
| `Ox0.Proof.Focus` | Integer milli-point daily cap (`0 <= v <= cap`), monotone integer half-life decay (`0 <= v <= points`), exact basis-point switch margin, valid challenge invariant (`challenger /= incumbent`, `challenger ∉ selected`, `incumbent ∈ selected`, `1 <= count < confirmDays`), `len selected <= slots`, `distinctFamilies`. |
| `Ox0.Proof.Featured` | Adoption band in `[0..maxBand]`, every output satisfies `frScore >= fpMinScore`, `len v <= fpSlots`, descending order (`isDescFeatured`). |
| `Ox0.Proof.Impact` | `len outcomes <= outcomeSlots`, `len reports <= reportSlots`, `allReportEligible`, repo & URL uniqueness, and strict disjointness `Set_emp (Set_cap (impactRepos outcomes) (impactRepos reports))` + URL disjointness. |
| `Ox0.Proof.Retention` | Pure fail-closed predicate equivalence (`decideRetention r <=> retentionSafe r`) plus explicit proof lemmas blocking retention on visibility failure, clock skew/expiry, or TOCTOU mismatch; `ModeRetained` and `exactLiveMatch` provably never deploy. |

### Layer 2: Pure Haskell Shell (`curation/src/Ox0/`)
- **Zero C FFI**:
  - `Ox0.Text.Matcher`: $O(n)$ token/sublist/segment matching with zero regex backtracking (eliminates ReDoS).
  - `Ox0.Codec.StrictXml`: Fail-closed byte scan rejecting `<!DOCTYPE` and `<!ENTITY` before TagSoup parsing (eliminates XXE).
  - `Ox0.Site.Staging`: Isolated non-existent target directory, temp-file + `renameFile`, strict 4-file allowlist check, SHA-256 manifest.
- **Closed-Key Policy**: `Ox0.Policy` rejects unknown keys in `config/curation.json` so stale configuration can never drift silently from runtime behavior.
- **Bounded HTTPS**: `Ox0.Net.Http` enforces `https://`, `redirectCount = 0`, chunked byte caps, and rejects `Refresh`, `Content-Range`, and non-identity `Content-Encoding`.

### Layer 3: Zero-JS 4-File Public Contract (`site/`)
- Exact published files: `index.html`, `styles.css`, `robots.txt`, `sitemap.xml`.
- Enforced by `Ox0.Site.Contract`:
  - Canonical `https://ox0.uk/`
  - Single stylesheet `./styles.css`
  - Zero `<script>`, `<iframe>`, `<object>`, `<embed>`, or `on*` inline handlers
  - Zero internal operations hosts (`npm.ox0.uk`, `stats.ox0.uk`, `syncthing.ox0.uk`), even percent-encoded
  - Single `<h1>`, single `<main>`, valid `html[lang]`, unique IDs, valid fragment anchors, all required ecosystem links

## 3. Single-GHC Proof-Gated CI Topology

`.github/workflows/pages.yml` pins `GHC 9.12.2` + `z3` across all jobs:
1. **`prove-and-test`** (`contents: read`): `cabal build lib:proof-core --flags="+verify-proofs"` -> `negative-proof.sh` -> `cabal build all` -> `cabal test all` -> `check-policy` -> `validate-site` -> SHA-256 & run-attempt-bound binary artifact.
2. **`curate-and-stage`** (`main` only, `contents: read`): Verifies binary SHA-256 + revision, curates public evidence, renders & re-validates 4 files, uploads Pages artifact.
3. **`deploy`** (`main` only, `pages: write` + `id-token: write`): Deploys via OIDC and runs `verify-live` byte-for-byte check against `https://ox0.uk/`.
