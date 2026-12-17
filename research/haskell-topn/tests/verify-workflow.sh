#!/usr/bin/env bash
set -euo pipefail
# Run from repository root. Protect the main-only deployment boundary and
# the exact hash/readback chain if the workflow is edited.
f=.github/workflows/pages.yml
test -z "$(git ls-files '*.py')"
if grep -F 'diagnostics/' "$f"; then
  echo 'release workflow must not include diagnostic branch entrypoints' >&2
  exit 1
fi
# Canonical unquoted spelling keeps action references visible to this check.
if grep -E '^[[:space:]]*(-[[:space:]]+)?uses[[:space:]]*:' "$f" |
  grep -Ev '^[[:space:]]*(-[[:space:]]+)?uses:[[:space:]]+[[:alnum:]_./-]+@[0-9a-f]{40}[[:space:]]*(#.*)?$'; then
  echo 'release actions must be pinned to full commit SHAs' >&2
  exit 1
fi
if grep -Ei '\bpython([23])?\b|[.]py([[:space:]]|$)' "$f"; then
  echo 'release workflow must not run Python' >&2
  exit 1
fi
for job in refresh deploy verify; do
  block=$(sed -n "/^  $job:/,/^  [a-z_]*:/p" "$f" | sed '$ { /^  [a-z_]*:/d; }')
  grep -F "github.ref == 'refs/heads/main'" <<<"$block" >/dev/null
done
grep -F 'test "$(gh api "repos/$GITHUB_REPOSITORY/git/ref/heads/main" --jq .object.sha)" = "$GITHUB_SHA"' "$f" >/dev/null
grep -F 'test "$REFRESH_ATTEMPT" = "$GITHUB_RUN_ATTEMPT"' "$f" >/dev/null
test "$(grep -Fc 'pages: write' "$f")" -eq 1
test "$(grep -Fc 'git/ref/heads/main" --jq .object.sha' "$f")" -eq 4
test "$(grep -Fc 'id-token: write' "$f")" -eq 1
grep -F 'verify-live "$RUNNER_TEMP/expected-manifest.json" 480' "$f" >/dev/null
grep -F 'test "$FRESH" = true' "$f" >/dev/null
grep -F 'sha256sum -c --strict SHA256SUMS' scripts/verify-native-artifact.sh >/dev/null
printf '%s\n' 'PASS: no Python sources or Pages invocation; main-only deploy, exact revisions, attempts and publication verification'
