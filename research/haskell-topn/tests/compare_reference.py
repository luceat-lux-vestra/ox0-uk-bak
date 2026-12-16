"""Offline test harness only; the candidate never calls Python."""
import itertools
import json
import random
import subprocess
import sys
import tempfile
from html.parser import HTMLParser
from pathlib import Path

CANDIDATE = Path(sys.argv[1]).resolve()
TEMPLATE = Path(sys.argv[2]).resolve()
REFERENCE = Path(sys.argv[3]).resolve()
sys.path.insert(0, str(REFERENCE / "scripts"))
from curation_rank import latest_rank  # noqa: E402

DOMAINS = ("https://ek.ox0.uk/", "https://r2a.ox0.uk/", "https://blog.ox0.uk/")
SOURCES = ("knowledge", "research", "writing")
START = '<section class="section side-section" aria-labelledby="updates-title">'
END = "</section>"


def item(ident, time, source, link):
    return dict(id=ident, published=time, source=SOURCES[source],
                url=DOMAINS[link % 3] + f"fixture/{link}", title=f"Fixture {ident}")


def launch(mode, feed):
    with tempfile.TemporaryDirectory() as folder:
        path = Path(folder) / "fixture.json"
        path.write_text(json.dumps(feed), encoding="utf-8")
        args = [str(CANDIDATE), mode, str(path)]
        if mode == "preview":
            args.append(str(TEMPLATE))
        return subprocess.run(args, text=True, capture_output=True, timeout=5)


def rank_case(rows, n, expected=None):
    if expected is None:
        expected = [row["id"] for row in latest_rank(rows, n)]
    result = launch("ids", {"limit": n, "articles": rows})
    assert result.returncode == 0, result.stderr
    actual = json.loads(result.stdout)
    assert actual == expected, (rows, n, actual, expected)
    assert len(actual) <= n
    picked = {row["id"]: row for row in rows}
    assert set(actual).issubset(picked)
    assert len({picked[i]["source"] for i in actual}) == len(actual)
    assert len({picked[i]["url"] for i in actual}) == len(actual)


def reject(feed, reason):
    for mode in ("ids", "preview"):
        result = launch(mode, feed)
        assert result.returncode != 0 and reason in result.stderr, result
        assert not result.stdout, "invalid fixture must not emit partial preview"


class Cards(HTMLParser):
    def __init__(self, html):
        super().__init__(convert_charrefs=True)
        self.links = []
        self.bad = []
        self.feed(html)

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if tag == "a" and attrs.get("class") == "update-item":
            self.links.append(attrs["href"])
        if tag == "script" or any(a.startswith("on") for a in attrs):
            self.bad.append((tag, attrs))


def main():
    cases = [([], 1)]
    base = [item(1, "2026-06-01T00:00:00Z", 0, 2), item(2, "2026-06-02T00:00:00Z", 0, 3),
            item(3, "2026-06-02T00:00:00Z", 1, 3), item(4, "2026-06-02T00:00:00Z", 1, 1)]
    cases += [(list(p), n) for p in itertools.permutations(base) for n in (1, 2, 4)]
    equal = [base[0], {**base[0], "id": 5}]
    cases += [(p, 2) for p in (equal, equal[::-1])]
    precise = [
        item(1, "2026-01-01T00:00:00.000001Z", 0, 2),
        item(2, "2026-01-01T09:00:00.000002+09:00", 1, 1),
        item(3, "2025-12-31T23:00:00.000002-01:00", 0, 3),
        {**item(4, "2020-01-01T00:00:00Z", 2, 4), "sort_at": "2026-01-01T00:00:00.000003Z"},
    ]
    cases += [(list(p), n) for p in itertools.permutations(precise) for n in (1, 2, 4)]
    rng = random.Random(909)
    for _ in range(128):
        rows = [item(i + 1, f"2026-01-0{rng.randint(1, 5)}T00:00:00Z",
                     rng.randrange(3), rng.randrange(5)) for i in range(rng.randrange(24))]
        cases.append((rows, rng.randint(1, 5)))
    for rows, n in cases:
        rank_case(rows, n)
    print(f"PYTHON_REFERENCE_PARITY={len(cases)}")

    # Zero has explicit semantics in this PoC; the Python oracle only supports
    # positive configured slots and is intentionally not called for this case.
    rank_case(base, 0, [])
    original = TEMPLATE.read_text(encoding="utf-8")
    title = '</strong><script>unexpected</script> & "quote"'
    fixture = {**base[0], "title": title,
               "url": 'https://ek.ox0.uk/fixture?a=1&b="quoted"'}
    result = launch("preview", {"limit": 2, "articles": [fixture, *base[1:]]})
    assert result.returncode == 0, result.stderr
    marker = "<main id=\"main\""
    assert marker in result.stdout
    expected = [r["url"] for r in latest_rank([fixture, *base[1:]], 2)]
    before, block = result.stdout.split(START, 1)
    section, after = block.split(END, 1)
    old_before, old_block = original.split(START, 1)
    _, old_after = old_block.split(END, 1)
    assert (before, after) == (old_before, old_after)
    cards = Cards(section)
    assert cards.links == expected and not cards.bad, (cards.links, cards.bad, expected)
    isolated = launch("preview", {"limit": 1, "articles": [fixture]})
    assert isolated.returncode == 0, isolated.stderr
    assert "&lt;script&gt;unexpected&lt;/script&gt;" in isolated.stdout
    assert "a=1&amp;b=&quot;quoted&quot;" in isolated.stdout
    assert not Cards(isolated.stdout.split(START, 1)[1].split(END, 1)[0]).bad
    empty = launch("preview", {"limit": 0, "articles": base})
    assert empty.returncode == 0 and "No updates selected." in empty.stdout
    bad = [
        ({"limit": -1, "articles": base}, "limit"),
        ({"limit": 1, "articles": [base[0], base[0]]}, "duplicate article ID"),
        ({"limit": 1, "articles": [{**base[0], "url": "javascript:alert(1)"}]}, "HTTPS allowlist"),
        ({"limit": 1, "articles": [{**base[0], "url": "https://ek.ox0.uk.evil.invalid/page"}]}, "HTTPS allowlist"),
        ({"limit": 1, "articles": [{**base[0], "published": "2026-02-30T00:00:00Z"}]}, "invalid"),
        ({"limit": 1, "articles": [{**base[0], "published": "2026-02-01T00:00:00.0000001Z"}]}, "microsecond"),
        ({"limit": 1, "articles": [{**base[0], "title": ""}]}, "invalid article title"),
    ]
    for feed, message in bad:
        reject(feed, message)
    print(f"PREVIEW_RUNTIME=PASS FAIL_CLOSED_CASES={len(bad)}")


if __name__ == "__main__":
    main()
