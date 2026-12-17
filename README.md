# ox0.uk

Static source for the `ox0.uk` Personal Engineering Home.

## Purpose

`ox0.uk` curates and connects four independent public surfaces:

- Projects — selected public repositories
- Knowledge — <https://ek.ox0.uk/>
- Research — <https://r2a.ox0.uk/>
- Writing — <https://blog.ox0.uk/>

It does not duplicate those systems and must not expose operations/admin surfaces.

## Implementation

The public surface remains plain static HTML/CSS:

- no application framework;
- no runtime JavaScript;
- no CMS;
- no client-side API dependency;
- build-time Haskell public evidence collection and static rendering;
- responsive layout;
- GitHub Pages deployment via Actions.

## Canonical domain

Canonical URL: `https://ox0.uk/`.

GitHub Pages supports apex custom domains. With an Actions publishing source, a repository `CNAME` file is not required. DNS mutation is deliberately outside this implementation candidate.

## Local preview and validation

Use GHC 9.12.2, Cabal 3.14, curl 8.4+, and the PCRE2 and Expat development
libraries. From the repository root:

```bash
root="$PWD"
preview_root="$(mktemp -d)"
cd research/haskell-topn
cabal update
cabal build exe:ox0-haskell-topn
exe="$(cabal list-bin exe:ox0-haskell-topn)"
"$exe" validate-site "$root" --stage "$preview_root/public"
```

Open the generated `public/index.html` in a browser. To collect a dynamic
preview using authorized public-read GitHub access, run
`"$exe" candidate "$root" "$preview_root/dynamic"`. Neither command publishes.
Only serve an output directory, never the repository or cached state.

Use `cabal test all --test-show-details=direct` and
`bash tests/render-contract.sh "$exe"` from the Haskell package before review.
Only `index.html`, `styles.css`, `robots.txt`, and `sitemap.xml` are published.
The validator checks structural safety and the static contract; it does not
claim all live links or browser layouts were independently tested.

## Deployment boundary

GitHub Pages and the custom domain are already configured. This change does
not require DNS or Pages settings changes. The main-only workflow collects
fresh evidence, restores optional selection state, generates the artifact,
checks the current main revision before deployment, and verifies all four live
files. A degraded refresh fails visibly even if retaining a verified last
good page or publishing the safe shell succeeds. See [curation](docs/curation.md)
for state, failure, recovery and verification contracts. Do not merge or deploy
a diagnostic branch.

## Explicit exclusions

The public site must not advertise or link `npm.ox0.uk`, `stats.ox0.uk`, or `syncthing.ox0.uk`.
