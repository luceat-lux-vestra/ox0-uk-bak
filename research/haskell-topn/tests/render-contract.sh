#!/usr/bin/env bash
set -euo pipefail
# Expected invocation: bash tests/render-contract.sh /absolute/path/to/executable
project=$(cd -- "$(dirname -- "$0")/.." && pwd)
exe=$(realpath -- "$1")
tmp=$(mktemp -d)
trap 'rm -rf -- "$tmp"' EXIT
shell="$project/../../index.html"
start='<section class="section side-section" aria-labelledby="updates-title">'
without_updates() {
  awk -v start="$start" 'index($0,start) { skip=1 } !skip { print } skip && /<\/section>/ { skip=0 }' "$1"
}
"$exe" preview "$project/tests/feed.json" "$shell" > "$tmp/preview.html"
without_updates "$shell" > "$tmp/base-scope.html"
without_updates "$tmp/preview.html" > "$tmp/preview-scope.html"
cmp "$tmp/base-scope.html" "$tmp/preview-scope.html"
test "$(grep -c 'class="update-item" href=' "$tmp/preview.html")" -eq 3
cat > "$tmp/escape.json" <<'JSON'
{"limit":1,"articles":[{"id":1,"published":"2026-12-14T01:00:00Z","source":"writing","url":"https://blog.ox0.uk/f?a=1&b=\"quoted\"","title":"<script>escaped</script>"}]}
JSON
"$exe" preview "$tmp/escape.json" "$shell" > "$tmp/escape.html"
grep -Fq '&lt;script&gt;escaped&lt;/script&gt;' "$tmp/escape.html"
grep -Fq 'a=1&amp;b=&quot;quoted&quot;' "$tmp/escape.html"
sed 's#"https://blog.ox0.uk/f#"https://blog.ox0.uk.invalid/f#' "$tmp/escape.json" > "$tmp/bad.json"
if "$exe" preview "$tmp/bad.json" "$shell" > "$tmp/bad.html"; then
  echo 'foreign origin should fail' >&2
  exit 1
fi
test ! -s "$tmp/bad.html"
echo "PASS: renderer scope, card count, escaping and fail-closed output"
