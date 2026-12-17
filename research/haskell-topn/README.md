# Native Haskell curation executable

This package implements the isolated [Haskell cutover candidate #10](https://github.com/luceat-lux-vestra/ox0-uk/issues/10)
for [portfolio curation #4](https://github.com/luceat-lux-vestra/ox0-uk/issues/4).
The candidate tracks no Python sources and has no Python build, collection,
validation, recovery or publishing entrypoint.

Use GHC 9.12.2 and Cabal 3.14.2.0, with curl 8.4+, pkg-config, and PCRE2 and
Expat development libraries. See the [curation contract](../../docs/curation.md)
for local commands, uncertainty boundaries and release gates.

- `validate-site` validates the four-file contract and can stage files into a new directory.
- `candidate` builds and validates a local four-file artifact. `--state` enables versioned observation state outside the artifact path. It never deploys.
- `refresh-pages` reports the publication decision to the trusted current-main workflow; it is rejected on non-main refs and does not deploy by itself.
- `verify-live` verifies the four canonical public bytes against an expected SHA-256 manifest under a bounded deadline.
- `preview` with `tests/feed.json` is a local renderer test, not live publication evidence.

The 126 static-contract cases in `tests/site-contract-cases.jsonl` record
compatibility checks from the prior validator at `867efd668a39b2c59e98ce7ea36fcffdb05872db`.
Tests exercise the Haskell code directly, including ranking edge cases,
visibility and publication failures, public HTTP framing, source admission,
cached observation/recovery and the four-file output boundary.

## Verified predecessor

[Diagnostic run 49758918299](https://github.com/luceat-lux-vestra/ox0-uk/actions/runs/49758918299)
passed on `93d1cba90692716889846db1eab9e61ee736b8a0`. It ran all nine native
suites, collected live public sources with an ephemeral read-scoped GitHub
credential and curl-only runtime PATH, rendered 2 Focus, 4 Featured, 3 Latest
and 4 Notable cards, and validated the four-file artifact. It did not
authorize or perform a production deployment. The Pages cutover branch
also qualifies the transfer and hash binding of the exact executable between
runner jobs, the atomic observation file, and rejection of non-main refresh.

## Proof boundary

Build the proof-only component with GHC 9.12.2, Cabal 3.14.2.0,
LiquidHaskell 0.9.12.2.1 (via the package freeze), and Z3 4.15.4:

```sh
cabal update
cabal build lib:proof-core -fproof --disable-optimization
bash tests/negative-proof.sh --disable-optimization
```

The component checks the same Haskell files compiled into the ordinary
executable. In the live Latest collector, the selector used after metadata
admission and sorting cannot return more rows than its nonnegative limit
(currently 3). For the separate normalized Top-N fixture path, the proof
also checks that every result belongs to the input. Negative controls
compile with ordinary GHC but must fail refinement checking after changing
the length limit, inserting a foreign candidate, or omitting the production
selector's recursive budget decrement.

Ranking order, source/URL deduplication, visibility, metadata authority,
external I/O, publication behavior, and generated HTML are not formal
consequences of these checks. They retain their separate tests and gates.
The production executable does not depend on LiquidHaskell or Z3 at runtime.
