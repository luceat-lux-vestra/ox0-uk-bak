# ox0.uk — Personal Engineering Home

`ox0.uk` is a zero-JavaScript, four-file static Personal Engineering Home (`index.html`, `styles.css`, `robots.txt`, `sitemap.xml`) built and curated by a **Pure Haskell + LiquidHaskell (PwTP)** pipeline.

## Architecture Overview

1. **Layer 1 — LiquidHaskell Proof Core (`curation/src-proof/Ox0/Proof/`)**
   Verified at compile time with Z3 SMT (`GHC 9.12.2`, `liquidhaskell >= 0.9.12.2.1`, `--reflection --ple`):
   - `Ox0.Proof.Selection` — Bounded Top-N selection proving cardinality (`len v <= n`), subset soundness, descending total order, and dual-key uniqueness.
   - `Ox0.Proof.Focus` — Fixed-point milli-point daily cap, integer half-life decay, basis-point switch margin, and hysteresis challenge state machine where illegal challenge states are unrepresentable.
   - `Ox0.Proof.Featured` — Adoption band bounds, minimum score threshold soundness, slot bounds, and descending sort order.
   - `Ox0.Proof.Impact` — Bounded outcomes & reports with proved repository and URL disjointness (`outcomes ∩ reports = ∅`) and `not_planned` exclusion.
   - `Ox0.Proof.Retention` — Pure fail-closed retention & publication decision core with explicit safety theorems (visibility failure, clock skew/expiration, and TOCTOU guards).

2. **Layer 2 — Zero-FFI Pure Haskell Shell (`curation/src/Ox0/`)**
   Zero C FFI bindings (`no libpcre2`, `no libexpat`, `no custom .hsc`):
   - Closed-key strict JSON policy parser (`config/curation.json`)
   - Linear-time deterministic classifier (`Ox0.Text.Matcher`, zero ReDoS)
   - Zero-DTD bounded XML/RSS/Sitemap parser (`Ox0.Codec.StrictXml`, zero XXE)
   - Bounded HTTPS-only `http-client-tls` transport (`redirectCount = 0`, chunked byte cap)
   - Static template renderer, 4-file contract validator, and SHA-256 staging

3. **Layer 3 — Zero-JS 4-File Public Site (`site/` + `templates/index.html`)**
   - Strictly `index.html`, `styles.css`, `robots.txt`, and `sitemap.xml`
   - Zero `<script>`, zero `<iframe>`, zero inline event handlers, zero internal operations hosts

## Local Commands (GHC 9.12.2 + Z3)

```bash
# 1. Verify LiquidHaskell proofs + negative proof check
cd curation
cabal build lib:proof-core --flags="+verify-proofs"
bash test/negative-proof.sh

# 2. Build and run full test suite
cabal build all
cabal test all --test-show-details=direct

# 3. Validate policy and 4-file static site contract
cabal run ox0-curation -- check-policy ../config/curation.json
cabal run ox0-curation -- validate-site ../config/curation.json ../site
```

See `docs/pwtp-architecture.md` for full design rationale, proof invariants, and CI topology.
