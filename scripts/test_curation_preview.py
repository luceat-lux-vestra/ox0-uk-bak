"""Independent snapshot/renderer tests; no live network access."""
from copy import deepcopy
from datetime import datetime, timedelta, timezone
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

from curation_test_fixtures import publication_sources
import advanced_curation as ac
import curation_preview as cp
import curation_core as core
import validate_site as vs


NOW = datetime(2026, 12, 10, 9, tzinfo=timezone.utc)
STAMP = NOW.isoformat()


def snapshot_test_policy():
    """Real policy schema with synthetic projects, independent of catalogue eligibility."""
    p = deepcopy(ac.load())
    p["owner"] = "fixture-owner"
    p["projects"] = [
        {"id": identity, "family": identity, "role": "product", "name": name,
         "display_name": label, "description": "Synthetic test product.",
         "focus": True, "featured": True, **marketplace}
        for identity, name, label, marketplace in (
            (101, "fixture-editor", "Fixture Editor", {"marketplace_id": 123, "marketplace_xml_id": "com.example.fixture"}),
            (102, "fixture-engine", "Fixture Engine", {}),
        )
    ]
    p["publication"]["max_state_bytes"] = 65536
    p["focus"].update(slots=2, lookback_days=30, recent_days=14)
    p["advanced"]["portfolio"].update(slots=2, max_name_chars=240, max_description_chars=240)
    p["advanced"]["publications"].update(max_items=3, sources=publication_sources(),
                                         max_title_chars=240, max_feed_bytes=4096,
                                         max_page_bytes=4096, max_items_per_feed=10,
                                         max_sitemap_urls=10, max_origin_seconds=120,
                                         refresh_pre_origin_reserve_seconds=600,
                                         refresh_post_origin_reserve_seconds=600)
    p["advanced"]["impact"].update(report_slots=3, outcome_slots=1, max_title_chars=240,
                                   recent_fix_days=180)
    return p


def fixture(p):
    labels = {row["host"]: row["name"] for row in p["advanced"]["publications"]["sources"]}
    ident = 101
    sections = {
        "focus": [{**cp.project_card(p, ident, "focus"), "completed": 5, "active_days": 3}],
        "featured": [{**cp.project_card(p, ident, "featured"), "channels": ["JetBrains Marketplace"]}],
        "latest": [
            {"source": labels["ek.ox0.uk"], "title": "Backlog depth vs age", "url": "https://ek.ox0.uk/concepts/backlog-depth-vs-age",
             "language": "ko", "published": None, "date_source": "feed_order_only",
             "url_evidence": "og_url_and_public_sitemap"},
            {"source": labels["blog.ox0.uk"], "title": "Rust & reliability", "url": "https://blog.ox0.uk/article-en/",
             "language": "en", "published": STAMP, "date_source": "page_publication_metadata",
             "url_evidence": "canonical"},
        ],
        "notable": [{"repo": "upstream/project", "number": 12, "kind": "upstream_fix",
                     "title": "Fix resource cleanup & lifecycle", "url": "https://github.com/upstream/project/issues/12",
                     "created": "2026-11-01T00:00:00Z", "outcome_at": STAMP,
                     "fix_url": "https://github.com/upstream/project/pull/30"}],
    }
    return {"schema": 1, "policy_sha256": cp.digest(p), "as_of": STAMP,
            "selection": {"selected": [ident], "challenge": None, "date": NOW.date().isoformat()},
            "sections": sections, "content_sha256": cp.digest(sections)}


def rehash(s):
    s["content_sha256"] = cp.digest(s["sections"])
    return s


class SnapshotTest(unittest.TestCase):
    def setUp(self):
        self.p = snapshot_test_policy()
        self.s = fixture(self.p)
        self.template = cp.TEMPLATE.read_text(encoding="utf-8")

    def test_snapshot_age_policy_rejects_unrepresentable_duration_before_collection(self):
        for key, limit in (("state_max_age_days", timedelta.max.days + 1),
                           ("render_max_age_hours", (timedelta.max.days + 1) * 24)):
            p = deepcopy(self.p)
            p["snapshot"][key] = limit
            with self.subTest(key=key), tempfile.TemporaryDirectory() as tmp, \
                 patch.object(cp, "collect") as collect, self.assertRaisesRegex(
                     core.CollectionError, "invalid snapshot policy"):
                cp.build(p, None, None, NOW, Path(tmp) / "output")
            collect.assert_not_called()
            p["snapshot"][key] = limit - 1
            self.assertEqual(cp.snapshot_policy(p), p["snapshot"])

    def test_deterministic_render_and_escaped_text(self):
        # Exercise actual collector -> public projection -> renderer, not just
        # the already-projected fixture.
        row = deepcopy(self.s["sections"]["notable"][0])
        row["fix"] = {"fix_url": row.pop("fix_url"), "merged": row["outcome_at"]}
        self.s["sections"]["notable"] = cp.notable_cards([row])
        first = cp.render(self.p, rehash(self.s), NOW, self.template)
        self.assertEqual(first, cp.render(self.p, self.s, NOW + timedelta(minutes=1), self.template))
        self.assertIn("Rust &amp; reliability", first)
        self.assertIn("Article in Korean", first)
        self.assertIn("Verified upstream fix", first)
        self.assertIn('href="https://github.com/upstream/project/pull/30"', first)
        self.assertIn("Latest Updates", first)
        self.assertNotIn("<!-- CURATION:", first)
        self.assertNotIn("feed_order_only", first)

    def test_featured_without_distribution_rejected_even_with_valid_digest(self):
        self.s["sections"]["featured"][0]["channels"] = []
        with self.assertRaisesRegex(core.CollectionError, "invalid channel"):
            cp.render(self.p, rehash(self.s), NOW, self.template)

    def test_title_normalization_only_for_slug_shaped_quartz_titles(self):
        self.assertEqual(cp.display_title("backlog-depth-vs-age", "ek.ox0.uk"), "Backlog depth vs age")
        self.assertEqual(cp.display_title("Rust & Reliability", "blog.ox0.uk"), "Rust & Reliability")
        self.assertEqual(cp.display_title("end-to-end-slo", "blog.ox0.uk"), "end-to-end-slo")

    def test_renamed_sources_preserve_origin_behavior_and_render(self):
        labels = {row["host"]: row for row in self.p["advanced"]["publications"]["sources"]}
        labels["ek.ox0.uk"]["name"] = "Notes"
        labels["blog.ox0.uk"]["name"] = "Articles"
        self.p["advanced"]["publications"]["sources"].reverse()
        with patch.object(core, "policy_load", return_value=self.p):
            self.assertEqual(ac.load(), self.p)
        self.s["policy_sha256"] = cp.digest(self.p)
        rows = self.s["sections"]["latest"]
        rows[0].update(source="Notes", title="backlog-depth-vs-age")
        rows[1].update(source="Articles", title="end-to-end-slo")
        self.s["sections"]["latest"] = cp.latest_cards(self.p, rows)
        html = cp.render(self.p, rehash(self.s), NOW, self.template)
        self.assertIn('aria-hidden="true">▱</span>', html)
        self.assertIn('aria-hidden="true">✎</span>', html)
        self.assertIn("<small>Notes</small> <strong>Backlog depth vs age</strong>", html)
        self.assertIn("<small>Articles</small> <strong>end-to-end-slo</strong>", html)

    def test_invalid_source_display_name_rejected_in_policy_and_snapshot(self):
        source = next(row for row in self.p["advanced"]["publications"]["sources"]
                      if row["host"] == "ek.ox0.uk")
        for name in ("", " Notes ", "한국어", "<b>Notes</b>", "stats.ox0.uk"):
            with self.subTest(name=name):
                source["name"] = name
                with patch.object(core, "policy_load", return_value=self.p), \
                     self.assertRaisesRegex(core.CollectionError, "invalid publication display name"):
                    ac.load()
                self.s["policy_sha256"] = cp.digest(self.p)
                self.s["sections"]["latest"][0]["source"] = name
                with self.assertRaises(core.CollectionError):
                    cp.validate_snapshot(self.p, rehash(self.s), NOW)

    def test_marketplace_identity_requires_both_ids_or_neither(self):
        for removed in (("marketplace_id",), ("marketplace_xml_id",),
                        ("marketplace_id", "marketplace_xml_id"), ()):
            p = deepcopy(self.p)
            row = cp.catalogue(p)[101]
            for key in removed:
                del row[key]
            with self.subTest(removed=removed), patch.object(core, "policy_load", return_value=p):
                if len(removed) == 1:
                    with self.assertRaisesRegex(core.CollectionError, "incomplete Marketplace plugin identity"):
                        ac.load()
                else:
                    self.assertEqual(ac.load(), p)

    def test_policy_and_projection_share_exact_editorial_contract(self):
        for key in ("display_name", "description"):
            for value in (" Notes ", "Two  spaces", "Release notes\u3130", "Bad\ud800"):
                for featured in (False, True):
                    p = deepcopy(self.p)
                    row = cp.catalogue(p)[101]
                    row["featured"], row[key] = featured, value
                    with self.subTest(key=key, value=repr(value), featured=featured), \
                         patch.object(core, "policy_load", return_value=p):
                        with self.assertRaisesRegex(core.CollectionError, "invalid project editorial text"):
                            ac.load()
                        with self.assertRaisesRegex(core.CollectionError, "invalid public display text"):
                            cp.project_card(p, row["id"], "focus")
        self.assertEqual(cp.project_card(self.p, self.s["selection"]["selected"][0], "focus")["name"],
                         "Fixture Editor")

    def test_adjacent_display_fields_do_not_synthesize_operations_host(self):
        row = self.s["sections"]["notable"][0]
        row.update(repo="acme/npm.ox0", title=".uk release notes",
                   url="https://github.com/acme/npm.ox0/issues/12",
                   fix_url="https://github.com/acme/npm.ox0/pull/30")
        html = cp.render(self.p, rehash(self.s), NOW, self.template)
        self.assertIn("acme/npm.ox0</small> <a", html)
        row["title"] = "See npm.ox0.uk release notes"
        with self.assertRaisesRegex(core.CollectionError, "operations host"):
            cp.render(self.p, rehash(self.s), NOW, self.template)

    def test_snapshot_tamper_digest_and_unknown_fields(self):
        bad = deepcopy(self.s)
        bad["sections"]["focus"][0]["completed"] = 10
        with self.assertRaisesRegex(core.CollectionError, "digest mismatch"):
            cp.validate_snapshot(self.p, bad, NOW)
        bad = deepcopy(self.s)
        bad["sections"]["latest"][0]["body"] = "not allowed"
        with self.assertRaisesRegex(core.CollectionError, "unexpected snapshot fields"):
            cp.validate_snapshot(self.p, rehash(bad), NOW)

    def test_untrusted_text_and_links_even_with_recomputed_hash(self):
        for key, value in (("title", "<script>alert(1)</script>"),
                           ("url", "https://ek.ox0.uk@evil.example/x"),
                           ("url", "https://stats.ox0.uk/secret"),
                           ("title", "한국어")):
            bad = deepcopy(self.s)
            bad["sections"]["latest"][0][key] = value
            with self.subTest(key=key, value=value), self.assertRaises(core.CollectionError):
                cp.render(self.p, rehash(bad), NOW, self.template)

    def test_unverified_publication_date_rejected(self):
        bad = deepcopy(self.s)
        bad["sections"]["latest"][0]["published"] = STAMP
        with self.assertRaisesRegex(core.CollectionError, "invalid publication date"):
            cp.validate_snapshot(self.p, rehash(bad), NOW)

    def test_singular_focus_labels_and_bounded_language(self):
        s = deepcopy(self.s)
        s["sections"]["focus"][0].update(completed=1, active_days=1)
        html = cp.render(self.p, rehash(s), NOW, cp.TEMPLATE.read_text(encoding="utf-8"))
        self.assertIn("1 completed activity</span>", html)
        self.assertIn("1 active day</span>", html)
        s["sections"]["latest"][0]["language"] = "ko-" + "a-" * 40 + "KR"
        with self.assertRaisesRegex(core.CollectionError, "invalid publication language"):
            cp.validate_snapshot(self.p, rehash(s), NOW)

    def test_blog_requires_english_and_canonical(self):
        for key, value in (("language", "ko"), ("url_evidence", "og_url_and_public_sitemap")):
            bad = deepcopy(self.s)
            bad["sections"]["latest"][1][key] = value
            with self.assertRaises(core.CollectionError):
                cp.validate_snapshot(self.p, rehash(bad), NOW)

    def test_project_editorial_limits_independent_of_publication_title(self):
        self.p["advanced"]["publications"]["max_title_chars"] = 10
        self.p["advanced"]["portfolio"]["max_description_chars"] = 150
        row = next(row for row in self.p["projects"] if row["id"] == 101)
        row["description"] = "A" * 150
        self.assertEqual(cp.project_card(self.p, 101, "focus")["description"], row["description"])
        self.p["advanced"]["portfolio"]["max_description_chars"] = 100
        with self.assertRaisesRegex(core.CollectionError, "invalid public display text"):
            cp.project_card(self.p, 101, "focus")

    def test_notable_title_uses_impact_limit_independently(self):
        self.p["advanced"]["impact"]["max_title_chars"] = 200
        self.p["advanced"]["publications"]["max_title_chars"] = 100
        s = fixture(self.p)
        s["sections"]["notable"][0]["title"] = "A" * 150
        cp.validate_snapshot(self.p, rehash(s), NOW)
        s["sections"]["latest"][0]["title"] = "A" * 150
        with self.assertRaisesRegex(core.CollectionError, "invalid public display text"):
            cp.validate_snapshot(self.p, rehash(s), NOW)
        s = fixture(self.p)
        s["sections"]["notable"][0]["title"] = "A" * 201
        with self.assertRaisesRegex(core.CollectionError, "invalid public display text"):
            cp.validate_snapshot(self.p, rehash(s), NOW)

    def test_upstream_fix_must_be_same_repository(self):
        bad = deepcopy(self.s)
        bad["sections"]["notable"][0]["fix_url"] = "https://github.com/another/project/pull/30"
        with self.assertRaisesRegex(core.CollectionError, "invalid upstream fix link"):
            cp.validate_snapshot(self.p, rehash(bad), NOW)

    def test_restored_challenge_requires_full_selection(self):
        self.p["focus"]["confirm_days"] = 2
        third = dict(self.p["projects"][1], id=103, family=103, name="fixture-third")
        self.p["projects"].append(third)
        self.s["policy_sha256"] = cp.digest(self.p)
        selection = self.s["selection"]
        self.assertEqual(cp.previous_selection(self.p, self.s, NOW), selection)
        selection["challenge"] = {"challenger": 103, "incumbent": 101, "count": 1}
        with self.assertRaisesRegex(core.CollectionError, "invalid challenger"):
            cp.previous_selection(self.p, self.s, NOW)
        with self.assertRaisesRegex(core.CollectionError, "invalid challenger"):
            cp.validate_selection(self.p, selection, NOW)
        selection["selected"].append(102)
        cp.validate_selection(self.p, selection, NOW)

    def test_previous_only_for_fresh_compatible_selection(self):
        self.p["snapshot"].update(state_max_age_days=7, render_max_age_hours=24)
        self.s = fixture(self.p)
        self.assertEqual(cp.previous_selection(self.p, self.s, NOW), self.s["selection"])
        boundary = NOW + timedelta(days=self.p["snapshot"]["state_max_age_days"])
        self.assertEqual(cp.previous_selection(self.p, self.s, boundary), self.s["selection"])
        self.assertIsNone(cp.previous_selection(self.p, self.s, boundary + timedelta(seconds=1)))
        changed = deepcopy(self.p)
        changed["focus"]["daily_cap"] += 1
        self.assertIsNone(cp.previous_selection(changed, self.s, NOW))
        boundary = NOW + timedelta(hours=self.p["snapshot"]["render_max_age_hours"])
        cp.render(self.p, self.s, boundary, self.template)
        with self.assertRaisesRegex(core.CollectionError, "too old"):
            cp.render(self.p, self.s, boundary + timedelta(seconds=1), self.template)

    def test_previous_cli_rejects_deep_input_before_old_schema_reset(self):
        with tempfile.TemporaryDirectory() as root:
            previous = Path(root) / "previous.json"
            output = Path(root) / "preview"
            argv = ["curation_preview.py", "--output", str(output), "--previous", str(previous)]
            nested = '{"schema":0,"unused":' + "[" * core.MAX_JSON_DEPTH + "0" + "]" * core.MAX_JSON_DEPTH + "}"
            self.p["publication"]["max_state_bytes"] = 4096
            with patch("sys.argv", argv), patch.object(ac, "load", return_value=self.p):
                for value, message in ((nested, "invalid previous snapshot JSON"),
                                       ('{"schema":0,"unused":"' + "x" * 4096 + '"}', "previous snapshot size exceeded")):
                    previous.write_text(value, encoding="utf-8")
                    with self.subTest(message=message), patch.object(cp, "build") as build, \
                         self.assertRaisesRegex(core.CollectionError, message):
                        cp.main()
                    build.assert_not_called()
                    self.assertFalse(output.exists())
                for value in ("null", "[]", "42", '"text"'):
                    previous.write_text(value, encoding="utf-8")
                    with self.subTest(value=value), patch.object(cp, "build") as build, \
                         self.assertRaisesRegex(core.CollectionError, "invalid previous snapshot"):
                        cp.main()
                    build.assert_not_called()
                for value in ('{"schema":true}', '{"schema":1.0}'):
                    previous.write_text(value, encoding="utf-8")
                    with self.subTest(value=value), patch.object(cp, "collect") as collect, \
                         self.assertRaisesRegex(core.CollectionError, "invalid previous snapshot schema"):
                        cp.main()
                    collect.assert_not_called()
                    self.assertFalse(output.exists())
                previous.write_text('{"schema":0}', encoding="utf-8")
                with patch.object(cp, "build", return_value=self.s) as build:
                    cp.main()
                self.assertEqual(build.call_args.args[-1], {"schema": 0})
            self.assertIsNone(cp.previous_selection(self.p, {"schema": 0}, NOW))

    def test_encoded_hangul_in_static_template_is_rejected(self):
        template = self.template.replace("<!-- CURATION:FOCUS -->", "&#44032;<!-- CURATION:FOCUS -->")
        with self.assertRaisesRegex(core.CollectionError, "non-English or invalid site text"):
            cp.render(self.p, self.s, NOW, template)
        with tempfile.TemporaryDirectory() as root:
            target = Path(root) / "public"
            target.mkdir()
            for name in vs.PUBLIC:
                path = target / name
                if name == "index.html":
                    path.write_text(cp.render(self.p, self.s, NOW, self.template).replace(
                        "</main>", "&#xAC00;</main>"), encoding="utf-8")
                else:
                    path.write_bytes((cp.ROOT / name).read_bytes())
            with self.assertRaisesRegex(SystemExit, "invalid public text characters"):
                vs.validate(target)

    def test_extended_hangul_decoded_template_text_and_attributes(self):
        for char in ("&#xA960;", "&#xD7B0;", "&#xFFA1;", "&#x302E;", "&#x3200;", "&#x3260;"):
            for fragment in (char, '<span aria-label="' + char + '">English</span>'):
                template = self.template.replace("<!-- CURATION:FOCUS -->", fragment + "<!-- CURATION:FOCUS -->")
                with self.subTest(fragment=fragment), self.assertRaises((core.CollectionError, SystemExit)):
                    cp.render(self.p, self.s, NOW, template)

    def test_non_latin_decoded_display_and_structural_url(self):
        for char in ("&#x4E2D;", "&#x0416;", "&#x03B1;", "&#x3042;", "&#x0627;"):
            for fragment in (char, '<span title="' + char + '">English</span>'):
                template = self.template.replace("<!-- CURATION:FOCUS -->", fragment + "<!-- CURATION:FOCUS -->")
                with self.subTest(fragment=fragment), self.assertRaises((core.CollectionError, SystemExit)):
                    cp.render(self.p, self.s, NOW, template)
        template = self.template.replace("<!-- CURATION:FOCUS -->",
            '<a href="https://example.org/&#x4E2D;">Caf&#233; — notes</a><!-- CURATION:FOCUS -->')
        self.assertIn("Caf&#233;", cp.render(self.p, self.s, NOW, template))

    def test_empty_sections_without_invented_items(self):
        empty = deepcopy(self.s)
        empty["sections"] = {k: [] for k in cp.SECTIONS}
        empty["selection"]["selected"] = []
        html = cp.render(self.p, rehash(empty), NOW, self.template)
        self.assertEqual(html.count("No qualifying public items"), 4)

    def test_template_missing_or_duplicate_marker_fails(self):
        for t in (self.template.replace("<!-- CURATION:FOCUS -->", ""),
                  self.template + "<!-- CURATION:FOCUS -->"):
            with self.assertRaisesRegex(core.CollectionError, "template marker"):
                cp.render(self.p, self.s, NOW, t)

    def test_template_marker_requires_active_section(self):
        marker = "<!-- CURATION:FOCUS -->"
        for fragment in (f"<template>{marker}</template>", f"<noscript>{marker}</noscript>",
                         f"<textarea>{marker}</textarea>", f'<div hidden>{marker}</div>',
                         f'<div inert>{marker}</div>', f'<div aria-hidden="true">{marker}</div>',
                         f'<div style="display:none">{marker}</div>',
                         f'<span title="{marker}"></span>'):
            with self.subTest(fragment=fragment), self.assertRaisesRegex(core.CollectionError, "template marker"):
                cp.render(self.p, self.s, NOW, self.template.replace(marker, fragment))
        for template in (self.template.replace('class="focus-grid"', 'class="focus-grid" hidden'),
                         self.template.replace('aria-labelledby="focus-title"', 'aria-labelledby="updates-title"'),
                         self.template.replace('aria-labelledby="focus-title"', 'aria-labelledby="focus-title" popover'),
                         self.template.replace(marker, "").replace("<!-- CURATION:LATEST -->",
                                                                  marker + "<!-- CURATION:LATEST -->")):
            with self.subTest(template=template[:80]), self.assertRaisesRegex(core.CollectionError, "template marker"):
                cp.render(self.p, self.s, NOW, template)

    def test_template_slot_requires_heading_in_its_own_section(self):
        for heading, _ in cp.TemplateMarkers.SLOTS.values():
            for replacement in ('id="wrong-' + heading + '"', 'id="' + heading + '" hidden'):
                with self.subTest(heading=heading, replacement=replacement):
                    template = self.template.replace('id="' + heading + '"', replacement)
                    with self.assertRaisesRegex(core.CollectionError, "template marker accessible heading"):
                        cp.render(self.p, self.s, NOW, template)
        template = self.template.replace('id="focus-title"', 'id="wrong-focus"').replace(
            'id="explore-title"', 'id="focus-title"')
        with self.assertRaisesRegex(core.CollectionError, "template marker accessible heading"):
            cp.render(self.p, self.s, NOW, template)

    def test_curation_heading_cannot_be_inside_disclosure(self):
        original = '<h2 id="focus-title"><span class="bar" aria-hidden="true"></span>Current Focus</h2>'
        self.assertIn(original, self.template)
        for wrapper in ("<details><summary>More</summary>{}</details>",
                        "<details open><summary>More</summary>{}</details>",
                        "<dialog>{}</dialog>"):
            with self.subTest(wrapper=wrapper), self.assertRaisesRegex(
                    core.CollectionError, "template marker accessible heading"):
                cp.render(self.p, self.s, NOW, self.template.replace(original, wrapper.format(original)))

    def test_template_heading_requires_visible_text(self):
        for replacement in ("", "   ", '<span aria-hidden="true">Decoration</span>',
                            "<span hidden>Hidden</span>", "<script>not text</script>",
                            "<template>Inert text</template>"):
            with self.subTest(replacement=replacement):
                template = self.template.replace("Current Focus</h2>", replacement + "</h2>")
                with self.assertRaisesRegex(core.CollectionError, "template marker accessible heading"):
                    cp.render(self.p, self.s, NOW, template)
        for replacement in ("Current Focus", "<span>Current <strong>Focus</strong></span>",
                            '<abbr title="Current Focus">Focus</abbr>',
                            "<u>Focus</u>", "<samp>Focus</samp>", "<kbd>Focus</kbd>"):
            template = self.template.replace("Current Focus</h2>", replacement + "</h2>")
            self.assertIn(replacement, cp.render(self.p, self.s, NOW, template))

    def test_datalist_display_values_in_rendered_template(self):
        marker = "<!-- CURATION:FOCUS -->"
        for fragment in ('<input list="topics"><datalist id="topics"><option value="&#x4E2D;"></option></datalist>',
                         '<input list="topics"><datalist id="topics"><option value="Caf&#233;"></option></datalist>'):
            template = self.template.replace(marker, fragment + marker)
            if "&#x4E2D;" in fragment:
                with self.assertRaisesRegex(SystemExit, "invalid public attribute characters"):
                    cp.render(self.p, self.s, NOW, template)
            else:
                self.assertIn(fragment, cp.render(self.p, self.s, NOW, template))

    def test_template_marker_replacement_is_bound_to_exact_comment(self):
        for section in cp.SECTIONS:
            marker = "<!-- CURATION:" + section.upper() + " -->"
            for malformed in ("<! CURATION:" + section.upper() + " >",
                              "<!-- CURATION:" + section.upper() + " --!>"):
                with self.subTest(section=section, malformed=malformed):
                    template = self.template.replace(marker, malformed + "<template>" + marker + "</template>")
                    with self.assertRaisesRegex(core.CollectionError, "template marker"):
                        cp.render(self.p, self.s, NOW, template)
        # The parser uses newline-based source positions, not byte offsets.
        for newline in ("\n", "\r\n"):
            template = self.template.replace("Engineering Home</div>", "Engineering Home é</div>").replace("\n", newline)
            rendered = cp.render(self.p, self.s, NOW, template)
            self.assertIn("Engineering Home é</div>", rendered)
            self.assertNotIn("<!-- CURATION:", rendered)

    def test_template_accepts_balanced_foreign_decorations(self):
        hero = '<div class="sun"></div>'
        for decoration in ('<svg viewBox="0 0 10 10"><path d="M0 0L10 10"/></svg>',
                           '<svg/>', '<math><mspace/></math>', '<math/>'):
            with self.subTest(decoration=decoration):
                rendered = cp.render(self.p, self.s, NOW, self.template.replace(hero, decoration))
                self.assertIn(decoration, rendered)
        for decoration in ('<div/>', '<svg><foreignObject><div/></foreignObject></svg>',
                           '<math><mtext><div/></mtext></math>'):
            with self.subTest(decoration=decoration), self.assertRaisesRegex(core.CollectionError, "template marker"):
                cp.render(self.p, self.s, NOW, self.template.replace(hero, decoration))

    def test_foreign_breakout_before_marker_is_rejected(self):
        marker = "<!-- CURATION:FOCUS -->"
        for decoration in ('<svg><div hidden=""/></svg>', '<svg><div hidden></div></svg>',
                           '<math><p hidden/></math>', '<svg><font color="red"/></svg>'):
            with self.subTest(decoration=decoration), self.assertRaisesRegex(core.CollectionError, "foreign content breakout"):
                cp.render(self.p, self.s, NOW, self.template.replace(marker, decoration + marker))

    def test_invalid_publication_byte_limits_fail_before_collection(self):
        with tempfile.TemporaryDirectory() as root, patch.object(cp, "collect") as collect:
            target = Path(root) / "preview"
            for key in ("max_live_file_bytes", "max_state_bytes"):
                original = self.p["publication"][key]
                self.p["publication"][key] = sys.maxsize
                with self.subTest(key=key), self.assertRaisesRegex(
                        core.CollectionError, "invalid publication byte limit"):
                    cp.build(self.p, None, None, NOW, target)
                self.p["publication"][key] = original
            collect.assert_not_called()
            self.assertFalse(target.exists())

    def test_empty_snapshot_capacity_checked_before_collection(self):
        sections = {name: [] for name in cp.SECTIONS}
        empty = {"schema": cp.SCHEMA, "policy_sha256": cp.digest(self.p), "as_of": NOW.isoformat(),
                 "selection": {"selected": [], "challenge": None, "date": NOW.date().isoformat()},
                 "sections": sections, "content_sha256": cp.content_digest(sections)}
        cap = len(cp.snapshot_bytes(empty))
        self.p["publication"]["max_state_bytes"] = cap - 1
        with tempfile.TemporaryDirectory() as root, patch.object(cp, "collect") as collect:
            target = Path(root) / "preview"
            with self.assertRaisesRegex(cp.PreviewCommitError, "empty snapshot cannot fit"):
                cp.build(self.p, None, None, NOW, target)
            collect.assert_not_called()
            self.assertFalse(target.exists())
            self.p["publication"]["max_state_bytes"] = cap
            empty["policy_sha256"] = cp.digest(self.p)
            collect.return_value = (empty, {})
            cp.build(self.p, None, None, NOW, target)
            self.assertEqual((target / "snapshot.json").stat().st_size, cap)

    def test_build_stages_only_four_public_files(self):
        with tempfile.TemporaryDirectory() as root:
            target = Path(root) / "preview"
            with patch.object(cp, "collect", return_value=(self.s, {"fixture": True})):
                cp.build(self.p, None, None, NOW, target)
            self.assertEqual({x.name for x in (target / "public").iterdir()}, set(vs.PUBLIC))
            self.assertEqual({x.name for x in target.iterdir()}, {"public", "snapshot.json", "coverage.json"})
            self.assertEqual((target / "public" / "index.html").read_text(encoding="utf-8"),
                             cp.render(self.p, self.s, NOW, self.template))
            with self.assertRaisesRegex(core.CollectionError, "already exists"):
                cp.build(self.p, None, None, NOW, target)

    @unittest.skipUnless(cp.os.name == "posix", "POSIX mode semantics required")
    def test_missing_private_parents_need_no_pathname_chmod(self):
        with tempfile.TemporaryDirectory() as root:
            parent = Path(root)
            leaf = parent / "first" / "second"
            old = cp.os.umask(0o777)
            try:
                with patch.object(Path, "chmod", side_effect=AssertionError("pathname chmod")):
                    cp.ensure_private_parents(leaf)
                self.assertEqual(leaf.stat().st_mode & 0o777, 0o700)
                self.assertEqual(leaf.parent.stat().st_mode & 0o777, 0o700)
                with patch.object(Path, "mkdir", side_effect=PermissionError("denied")):
                    with self.assertRaises(PermissionError):
                        cp.ensure_private_parents(parent / "denied")
            finally:
                restored = cp.os.umask(old)
                self.assertEqual(restored, 0o777)

    @unittest.skipUnless(sys.platform.startswith("linux"), "Linux path length required")
    def test_deep_missing_parents_created_without_recursion(self):
        with tempfile.TemporaryDirectory() as root:
            parent = Path(root)
            mode = parent.stat().st_mode
            leaf = parent.joinpath(*(["d"] * 1050))
            try:
                cp.ensure_private_parents(leaf)
                self.assertTrue(leaf.is_dir())
                self.assertEqual(leaf.stat().st_mode & 0o777, 0o700)
                self.assertEqual(parent.stat().st_mode, mode)
            finally:
                # Avoid recursive cleanup in the test itself.
                current = leaf
                while current != parent:
                    try:
                        current.rmdir()
                    except FileNotFoundError:
                        pass
                    current = current.parent

    @unittest.skipUnless(sys.platform.startswith("linux"), "Linux mode semantics required")
    def test_empty_inaccessible_staging_removed_without_recursive_open(self):
        with tempfile.TemporaryDirectory() as root:
            target = Path(root) / "preview"
            with patch.object(cp.shutil, "rmtree", side_effect=PermissionError("cannot open staging")) as recursive:
                with self.assertRaises(cp.PreviewCommitError) as raised:
                    with cp.staged_directory(target) as staging:
                        staging.chmod(0)
                        raise PermissionError("original staging failure")
                recursive.assert_not_called()
                self.assertEqual(str(raised.exception.__cause__), "original staging failure")
                self.assertEqual(list(Path(root).iterdir()), [])

    def test_initial_staging_stat_failure_removes_empty_directory(self):
        with tempfile.TemporaryDirectory() as root:
            target = Path(root) / "preview"
            original_stat = Path.stat
            def fail_staging_stat(path, *args, **kwargs):
                if path.name.startswith(".curation-"):
                    raise OSError("initial staging stat failure")
                return original_stat(path, *args, **kwargs)
            with patch.object(Path, "stat", fail_staging_stat):
                with self.assertRaises(cp.PreviewCommitError) as raised:
                    with cp.staged_directory(target):
                        self.fail("staging must not yield")
            self.assertEqual(str(raised.exception.__cause__), "initial staging stat failure")
            self.assertEqual(list(Path(root).iterdir()), [])

    @unittest.skipUnless(sys.platform.startswith("linux"), "POSIX mode semantics required")
    def test_staging_directory_permissions_survive_restrictive_umask(self):
        with tempfile.TemporaryDirectory() as root:
            target = Path(root) / "preview"
            for mask in (0o400, 0o777):
                old = cp.os.umask(mask)
                try:
                    with self.subTest(mask=mask), self.assertRaises(cp.PreviewCommitError) as raised:
                        with cp.staged_directory(target) as staging:
                            public = staging / "public"
                            cp.make_public_directory(public)
                            self.assertEqual(staging.stat().st_mode & 0o777, 0o700)
                            self.assertEqual(public.stat().st_mode & 0o777, 0o700)
                            (public / "artifact").write_bytes(b"data")
                            raise PermissionError("original validation failure")
                    self.assertEqual(str(raised.exception.__cause__), "original validation failure")
                    self.assertEqual(list(Path(root).iterdir()), [])
                finally:
                    cp.os.umask(old)

    def test_staging_pins_parent_across_symlink_retarget(self):
        for fail in (False, True):
            with self.subTest(fail=fail), tempfile.TemporaryDirectory() as root:
                root = Path(root).resolve()
                first, second, alias = root / "first", root / "second", root / "alias"
                first.mkdir()
                second.mkdir()
                try:
                    alias.symlink_to(first, target_is_directory=True)
                except OSError as exc:
                    if getattr(exc, "winerror", None) != 1314:
                        raise
                    self.skipTest("Windows symlink privilege unavailable")
                def build():
                    with cp.staged_directory(alias / "preview") as staging:
                        self.assertTrue(staging.parent.samefile(first))
                        (staging / "artifact").write_text("content", encoding="utf-8")
                        alias.unlink()
                        alias.symlink_to(second, target_is_directory=True)
                        if fail:
                            (first / "preview").mkdir()
                if fail:
                    with self.assertRaises(cp.PreviewCommitError):
                        build()
                    self.assertEqual(list((first / "preview").iterdir()), [])
                else:
                    build()
                    self.assertEqual((first / "preview" / "artifact").read_text(encoding="utf-8"), "content")
                self.assertEqual(list(first.glob(".curation-*")), [])
                self.assertEqual(list(second.iterdir()), [])

    @unittest.skipUnless(sys.platform.startswith("linux") or
                         (sys.platform == "darwin" and sys.version_info >= (3, 11)),
                         "stable directory handle cleanup unavailable")
    def test_failed_staging_cleanup_follows_moved_parent(self):
        with tempfile.TemporaryDirectory() as root:
            root = Path(root).resolve()
            parent, moved = root / "parent", root / "moved"
            parent.mkdir()
            with self.assertRaises(cp.PreviewCommitError):
                with cp.staged_directory(parent / "preview") as staging:
                    (staging / "artifact").write_text("content", encoding="utf-8")
                    parent.rename(moved)
                    parent.mkdir()
                    unrelated = parent / staging.name
                    unrelated.mkdir()
                    (unrelated / "sentinel").write_text("untouched", encoding="utf-8")
            self.assertEqual(list(moved.iterdir()), [])
            self.assertFalse((parent / "preview").exists())
            self.assertEqual((unrelated / "sentinel").read_text(encoding="utf-8"), "untouched")

    @unittest.skipUnless(sys.platform.startswith("linux"), "Linux descriptor paths required")
    def test_staging_writes_stay_in_original_parent_after_move(self):
        with tempfile.TemporaryDirectory() as root:
            root = Path(root).resolve()
            parent, moved = root / "parent", root / "moved"
            parent.mkdir()
            with self.assertRaisesRegex(cp.PreviewCommitError, "staging parent moved"):
                with cp.staged_directory(parent / "preview") as staging:
                    parent.rename(moved)
                    parent.mkdir()
                    unrelated = parent / staging.name
                    unrelated.mkdir()
                    (unrelated / "artifact").write_text("untouched", encoding="utf-8")
                    (staging / "artifact").write_text("original staging", encoding="utf-8")
                    self.assertEqual((moved / staging.name / "artifact").read_text(encoding="utf-8"),
                                     "original staging")
            self.assertEqual(list(moved.iterdir()), [])
            self.assertEqual((unrelated / "artifact").read_text(encoding="utf-8"), "untouched")
            self.assertFalse((parent / "preview").exists())

    @unittest.skipUnless(sys.platform.startswith("linux"), "Linux descriptor paths required")
    def test_staging_rename_stays_in_original_parent_after_move(self):
        with tempfile.TemporaryDirectory() as root:
            root = Path(root).resolve()
            parent, moved = root / "parent", root / "moved"
            parent.mkdir()
            real_commit = cp.commit_directory
            def move_before_rename(source, destination):
                parent.rename(moved)
                parent.mkdir()
                unrelated = parent / source.name
                unrelated.mkdir()
                (unrelated / "artifact").write_text("untouched", encoding="utf-8")
                real_commit(source, destination)
            with patch.object(cp, "commit_directory", side_effect=move_before_rename):
                with self.assertRaisesRegex(cp.PreviewCommitError, "staging parent moved"):
                    with cp.staged_directory(parent / "preview") as staging:
                        (staging / "artifact").write_text("original staging", encoding="utf-8")
            self.assertEqual((moved / "preview" / "artifact").read_text(encoding="utf-8"), "original staging")
            self.assertEqual(list(moved.glob(".curation-*")), [])
            self.assertEqual((parent / staging.name / "artifact").read_text(encoding="utf-8"), "untouched")
            self.assertFalse((parent / "preview").exists())

    @unittest.skipUnless(sys.platform.startswith("linux") and hasattr(cp.os, "O_PATH"),
                         "Linux O_PATH required")
    def test_staging_parent_uses_search_only_open(self):
        with tempfile.TemporaryDirectory() as root:
            parent = Path(root).resolve()
            original = cp.os.open
            flags = []
            def observe(path, mode, *args, **kwargs):
                if path == parent:
                    flags.append(mode)
                return original(path, mode, *args, **kwargs)
            with patch.object(cp.os, "open", side_effect=observe):
                with cp.staged_directory(parent / "preview") as staging:
                    (staging / "artifact").write_text("content", encoding="utf-8")
            self.assertEqual(flags, [cp.os.O_PATH | cp.os.O_DIRECTORY])
            self.assertEqual((parent / "preview" / "artifact").read_text(encoding="utf-8"), "content")

    def test_successful_staging_commit_does_not_delete_reused_path(self):
        with tempfile.TemporaryDirectory() as root:
            target = Path(root) / "preview"
            original = cp.commit_directory

            def reuse(source, destination):
                original(source, destination)
                source.mkdir()
                (source / "sentinel").write_text("untouched", encoding="utf-8")

            with patch.object(cp, "commit_directory", side_effect=reuse):
                with cp.staged_directory(target) as staging:
                    original_path = staging.resolve()
                    (staging / "artifact").write_text("committed", encoding="utf-8")
            self.assertEqual((target / "artifact").read_text(encoding="utf-8"), "committed")
            self.assertEqual((original_path / "sentinel").read_text(encoding="utf-8"), "untouched")

    def test_commit_does_not_replace_concurrently_created_destination(self):
        for kind in ("empty", "nonempty", "file", "symlink"):
            with self.subTest(kind=kind), tempfile.TemporaryDirectory() as root:
                root = Path(root)
                target = root / "preview"
                unrelated = root / "unrelated"
                unrelated.mkdir()
                (unrelated / "sentinel").write_text("untouched", encoding="utf-8")
                if kind == "symlink":
                    probe = root / "symlink-probe"
                    try:
                        probe.symlink_to(unrelated, target_is_directory=True)
                    except OSError as exc:
                        if getattr(exc, "winerror", None) != 1314:
                            raise
                        self.skipTest("Windows symlink privilege unavailable")
                    probe.unlink()
                real_commit = cp.commit_directory

                def collide(source, destination):
                    if kind in ("empty", "nonempty"):
                        destination.mkdir()
                        if kind == "nonempty":
                            (destination / "sentinel").write_text("owned", encoding="utf-8")
                    elif kind == "file":
                        destination.write_text("owned", encoding="utf-8")
                    else:
                        destination.symlink_to(unrelated, target_is_directory=True)
                    identity = destination.lstat()
                    try:
                        real_commit(source, destination)
                    finally:
                        self.assertEqual(destination.lstat().st_ino, identity.st_ino)

                with patch.object(cp, "collect", return_value=(self.s, {})), \
                     patch.object(cp, "commit_directory", side_effect=collide), \
                     self.assertRaises(cp.PreviewCommitError):
                    cp.build(self.p, None, None, NOW, target)
                self.assertEqual(list(root.glob(".curation-*")), [])
                if kind == "empty":
                    self.assertEqual(list(target.iterdir()), [])
                elif kind == "nonempty":
                    self.assertEqual([x.name for x in target.iterdir()], ["sentinel"])
                    self.assertEqual((target / "sentinel").read_text(encoding="utf-8"), "owned")
                elif kind == "file":
                    self.assertEqual(target.read_text(encoding="utf-8"), "owned")
                else:
                    self.assertTrue(target.is_symlink())
                    self.assertEqual((unrelated / "sentinel").read_text(encoding="utf-8"), "untouched")

    def test_failed_collection_never_creates_preview(self):
        with tempfile.TemporaryDirectory() as root:
            target = Path(root) / "preview"
            with patch.object(cp, "collect", side_effect=core.CollectionError("source unavailable")):
                with self.assertRaises(core.CollectionError):
                    cp.build(self.p, None, None, NOW, target)
            self.assertFalse(target.exists())
            self.assertEqual(list(Path(root).iterdir()), [])


if __name__ == "__main__":
    unittest.main()
