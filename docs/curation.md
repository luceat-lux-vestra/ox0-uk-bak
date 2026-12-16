# Evidence-driven engineering portfolio curation

[Parent issue #4](https://github.com/luceat-lux-vestra/ox0-uk/issues/4) defines
the editorial and publication contract. [Sub-issue #10](https://github.com/luceat-lux-vestra/ox0-uk/issues/10)
tracks the Haskell cutover. The prior implementation and its engineering
records remain available in the [legacy design at the preserved revision](https://github.com/luceat-lux-vestra/ox0-uk/blob/867efd668a39b2c59e98ce7ea36fcffdb05872db/docs/curation.md).
Only the current-main Pages workflow can publish to the live site.

## Architecture

The program is build-time only. It reads the reviewed
[`config/curation.json`](../config/curation.json), collects scoped public
evidence, ranks entries deterministically, and renders the repository's HTML
template. No client-side runtime or network dependency is added.

| Surface | Core rule |
| --- | --- |
| Current Focus | Eligible public project families and recent substantive evidence; a policy-configured score plus hysteresis feeds the selection. |
| Featured Projects | Public repositories with independently verified stable distribution and bounded adoption signals. |
| Latest Updates | Canonical public articles from Knowledge, Research and Writing; source-diverse cards, language/evidence checks and explicit partial availability. |
| Notable Contributions | Public upstream evidence, verified authorship, and provider-reported closure evidence for a linked fix. |

[`research/haskell-topn`](../research/haskell-topn) contains the Haskell
program, fixtures and regression suites. HTTP is delegated to curl with
bounded HTTPS reads. GitHub request, pagination, and retry caps are enforced
by the client, not mutable policy fields. Strict XML, PCRE2, SHA-256 and HTML
parsing dependencies
are used for the corresponding low-level contracts. Undated Knowledge and Research items retain their order within each feed;
when neither origin has a verified date, their cross-origin order is a
stable source-name tie-break, not a claim of cross-feed freshness.
Linked articles may be Korean; their landing-page card titles must be English/Latin-script.
Article admission rejects HTTP or document-level refresh redirects.
No private credentials,
raw source bodies or cached state belong in published files. Keep the optional
observation file outside both the source checkout and the public output directory.

## Run and validate

Build with GHC 9.12.2, Cabal 3.14.2.0, pkg-config, PCRE2 and Expat headers.
Run the commands below from `research/haskell-topn`:

```bash
cabal update
cabal build exe:ox0-haskell-topn
cabal test all --test-show-details=direct
exe="$(cabal list-bin exe:ox0-haskell-topn)"
bash tests/render-contract.sh "$exe"
site_root="$(realpath ../..)"
preview_root="$(mktemp -d)"
"$exe" validate-site "$site_root" --stage "$preview_root/static"
"$exe" candidate "$site_root" "$preview_root/public" --state "$preview_root/observation.json"
```

The dynamic command needs an appropriate read-only GitHub credential in
`GITHUB_TOKEN` for the complete public API run. Treat an unauthenticated or
degraded run as incomplete. The candidate command emits a manifest, stages
only four files in a new directory, and does not upload or deploy.

## Pages and recovery

The production Pages workflow validates offline for pull requests and has
no diagnostic branch entrypoint. The [one-off read-only rehearsal](https://github.com/luceat-lux-vestra/ox0-uk/actions/runs/49770626647)
qualified authenticated collection without any deployment permission. The
public artifact is limited to `index.html`, `styles.css`, `robots.txt`,
and `sitemap.xml`.

Production refresh is eligible only on current `main` pushes, scheduled runs
or main-ref manual dispatches. The workflow binds the executable to the
checkout commit and run attempt, restores a versioned observation, compares
actual canonical bytes to avoid unchanged deployments, and verifies all
four live hashes after deployment. An old run attempt or superseded main
commit fails closed. Production activation requires review and a separate
merge decision; it does not change the domain or Pages settings.

A fresh run updates the policy-bound observation after clean, atomic
staging. An incomplete run does not update it. Retention is intentionally
conservative: it is available for a transient Focus failure only when prior
cards and the current template reconstruct the recorded manifest, the
represented projects remain eligible, the other sections have the same
verified content, the observation is at most 48 hours old, and the actual
public bytes match both before and after revalidation. A retained artifact
is not republished. Unknown or revoked visibility cannot justify retention.
The workflow reports non-fresh states as failures even when the verified
last-good or safe shell remains visible. Previous-format cached observations
are not treated as an authoritative retained page.

The authored HTML validation is a conservative contract, not a general
browser-equivalent HTML5 parser. The separate Curation proof workflow uses
LiquidHaskell to verify the production selection bound and the fixture
Top-N count and input membership properties. It also rejects deliberately
invalid variants. These proofs do not establish ranking, URL authenticity,
network behavior or the correctness of the full publication pipeline.

The article collector rejects ambiguous document-wide Refresh markup rather
than guessing browser parsing context. This may exclude an article that includes
unescaped markup examples inside otherwise inert text. Escaped examples and the
article itself are not republished by the collector.
