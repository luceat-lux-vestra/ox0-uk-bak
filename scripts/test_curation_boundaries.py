"""Regression tests for source boundaries found in the third full review."""
from datetime import timedelta
from email.message import Message
from io import BytesIO
import json
from pathlib import Path
import shutil
import tempfile
import unittest
from unittest.mock import patch
from urllib.error import HTTPError

import advanced_curation as ac
import contribution_source as contributions
import publication_source as publications
import public_source as publics
import curation_preview as cp
import curation_core as core
import github_source as gh
import focus_curation as fc
import portfolio_source as portfolio
from test_advanced_curation import FixAPI, NOW, PAST
from test_curation_preview import fixture, snapshot_test_policy
import test_curation_remediation as fixtures


class BoundaryTest(unittest.TestCase):
    def setUp(self):
        self.p = ac.load()

    def test_github_decoder_normalizes_nested_json(self):
        depth = core.MAX_JSON_DEPTH + 1
        raw = b"[" * depth + b"0" + b"]" * depth
        self.p["collection"]["max_response_bytes"] = len(raw)
        api = gh.GitHub(self.p)
        response = BytesIO(raw)
        response.status = 200
        response.headers = Message()
        response.headers["Content-Length"] = str(len(raw))
        with patch.object(api.opener, "open", return_value=response), \
             self.assertRaisesRegex(core.CollectionError, "invalid GitHub JSON"):
            api.get("/test")
        self.assertEqual(core.decode_json(b'{"valid":[1,2]}', "fixture"), {"valid": [1, 2]})

    def test_github_evidence_rejects_duplicate_members(self):
        self.p["collection"]["max_response_bytes"] = 4096
        api = gh.GitHub(self.p)
        for raw, expected in (
                (b'{"private":true,"private":false}', None),
                (b'{"data":{"repository":{"visibility":"PRIVATE","visibility":"PUBLIC"}}}', None),
                (b'{"private":false,"visibility":"PUBLIC"}', {"private": False, "visibility": "PUBLIC"})):
            response = BytesIO(raw)
            response.status = 200
            response.headers = Message()
            response.headers["Content-Length"] = str(len(raw))
            with self.subTest(raw=raw), patch.object(api.opener, "open", return_value=response):
                if expected is None:
                    with self.assertRaisesRegex(core.CollectionError, "invalid GitHub JSON"):
                        api.get("/test")
                else:
                    self.assertEqual(api.get("/test"), expected)
        for raw, expected in (
                (b'{"errors":[{"type":"FORBIDDEN","type":"RATE_LIMITED"}]}', False),
                (b'{"errors":[{"type":"RATE_LIMITED"}]}', True)):
            with self.subTest(raw=raw):
                error = HTTPError(gh.API + "/graphql", 403, "Forbidden", Message(), BytesIO(raw))
                try:
                    self.assertEqual(gh.graphql_forbidden_throttled(error, 4096), expected)
                finally:
                    error.close()

    def test_json_depth_exact_boundary_and_predecoder_rejection(self):
        for opening, closing in (("[", "]"), ('{"x":', "}")):
            with self.subTest(opening=opening):
                boundary = opening * core.MAX_JSON_DEPTH + "0" + closing * core.MAX_JSON_DEPTH
                self.assertIsNotNone(core.decode_json(boundary, "fixture"))
                beyond = opening + boundary + closing
                with patch.object(core.json, "loads", side_effect=AssertionError("decoder must not run")) as decoder:
                    with self.assertRaisesRegex(core.CollectionError, "invalid fixture JSON"):
                        core.decode_json(beyond, "fixture")
                    decoder.assert_not_called()

    def test_json_depth_ignores_brackets_and_escaped_quotes_in_strings(self):
        value = {"nested": ['[{' * 200 + '\\"' + '}]' * 200,
                            "\\" * 3 + '"', "plain", "\u2603"]}
        encoded = json.dumps(value, ensure_ascii=False)
        self.assertEqual(core.decode_json(encoded, "fixture"), value)
        self.assertEqual(core.decode_json(encoded.encode("utf-8-sig"), "fixture"), value)
        self.assertEqual(core.decode_json(encoded.encode("utf-8"), "fixture"), value)
        for bad in (b"\xff", encoded.encode("utf-16"), encoded.encode("utf-32"),
                    '{"x":[}', ']', '"unterminated', '["bad\\q"]'):
            with self.subTest(bad_type=type(bad)), self.assertRaisesRegex(core.CollectionError, "invalid fixture JSON"):
                core.decode_json(bad, "fixture")

    def test_json_decoder_recursion_exception_is_normalized_independently(self):
        with patch.object(core.json, "loads", side_effect=RecursionError("private input")), \
             self.assertRaisesRegex(core.CollectionError, "^invalid fixture JSON$"):
            core.decode_json(b'{"valid":true}', "fixture")

    def test_utc_overflow_is_collection_error(self):
        for value in ("0001-01-01T00:00:00+01:00", "9999-12-31T23:59:59-01:00"):
            with self.assertRaisesRegex(core.CollectionError, "invalid timestamp"):
                core.utc(value)

    def test_search_budget_independent_of_file_budget(self):
        self.p["collection"].update(page_size=40, max_pages=20, max_pr_file_pages=76,
                                    max_search_results=1000, max_pr_files=3000)
        with tempfile.TemporaryDirectory() as root:
            path = Path(root) / "policy.json"
            path.write_text(json.dumps(self.p), encoding="utf-8")
            with self.assertRaisesRegex(core.CollectionError, "search pagination budget"):
                core.policy_load(path)
            self.p["collection"]["max_pages"] = 25
            path.write_text(json.dumps(self.p), encoding="utf-8")
            self.assertEqual(core.policy_load(path)["collection"]["max_pages"], 25)

    def test_http_error_closed_before_retry(self):
        self.p["collection"].update(max_retries=1, max_rate_wait_seconds=10)
        api = gh.GitHub(self.p)
        headers = Message()
        headers["Retry-After"] = "1"
        stream = BytesIO(b"not logged")
        error = HTTPError(gh.API + "/test", 429, "rate limited", headers, stream)
        def sleep(seconds):
            self.assertTrue(stream.closed)
        with patch.object(api.opener, "open", side_effect=[error, TimeoutError()]) as opener, \
             patch.object(gh.time, "sleep", side_effect=sleep) as wait, self.assertRaises(core.CollectionError):
            api.get("/test")
        wait.assert_called_once_with(1)
        self.assertEqual(opener.call_count, 2)

    def test_focus_identity_mismatch_is_visibility_error(self):
        row = {"id": 101, "name": "fixture-project"}
        data = {"id": row["id"], "full_name": self.p["owner"] + "/" + row["name"],
                "private": False, "visibility": "public", "fork": False,
                "archived": False, "default_branch": "main"}
        class API:
            def get(self, path):
                return data
        self.assertEqual(fc.metadata(API(), self.p, row), (True, "main"))
        for key, value in (("id", 1), ("full_name", None), ("full_name", "other/repo")):
            old = data[key]
            data[key] = value
            with self.subTest(key=key, value=value), self.assertRaises(core.VisibilityError):
                fc.metadata(API(), self.p, row)
            data[key] = old

    def test_inert_text_metadata_not_document_evidence(self):
        link = '<link rel="canonical" href="https://blog.ox0.uk/test/">'
        inert = '<link rel="canonical" href="https://blog.ox0.uk/inert/">'
        for tag in ("noscript", "title", "textarea", "xmp", "iframe", "noembed", "noframes"):
            for suffix in ("", "/"):
                with self.subTest(tag=tag, suffix=suffix):
                    parser = publications.PageMeta()
                    parser.feed('<html lang="en"><head><' + tag + suffix + '>' + inert +
                                '</' + tag + '>' + link + '</head></html>')
                    parser.close()
                    self.assertEqual(parser.canonicals, ["https://blog.ox0.uk/test/"])
        parser = publications.PageMeta()
        parser.feed('<html lang="en"><plaintext>' + link)
        self.assertEqual(parser.canonicals, [])

    def test_foreign_metadata_is_not_document_evidence(self):
        url = "https://blog.ox0.uk/test/"
        link = f'<link rel="canonical" href="{url}"/>'
        for foreign in ("<svg>" + link + "</svg>", "<math><svg>" + link + "</svg></math>",
                        "<svg><foreignObject>" + link + "</foreignObject></svg>"):
            with self.subTest(foreign=foreign):
                parser = publications.PageMeta()
                parser.feed('<html lang="en">' + foreign)
                parser.close()
                self.assertEqual(parser.canonicals, [])
                parser = publications.PageMeta()
                parser.feed('<html lang="en">' + foreign + "<head>" + link + "</head>")
                parser.close()
                self.assertEqual(parser.canonicals, [url])
                self.assertEqual(parser.ambiguous, "foreignObject" in foreign)
        parser = publications.PageMeta()
        parser.feed('<html lang="en"><svg/><head>' + link + "</head>")
        self.assertEqual(parser.canonicals, [url])

    def test_foreign_end_tag_can_expose_conflicting_metadata(self):
        parser = publications.PageMeta()
        parser.feed('<html lang="en"><div><svg></div><link rel="canonical" href="https://blog.ox0.uk/other"></svg>')
        self.assertTrue(parser.ambiguous)

    def test_publication_itemprop_tokens_and_property_are_independent(self):
        parser = publications.PageMeta()
        parser.feed('<meta property="og:type" itemprop="datePublished dateCreated" content="2026-12-09">'
                    '<time itemprop="dateCreated datePublished" datetime="invalid"></time>'
                    '<time itemprop="DatePublished" datetime="ignored"></time>')
        parser.close()
        self.assertEqual(parser.published, [("meta", "2026-12-09"), ("time", "invalid")])

    def test_boolean_ranking_policy_rejected(self):
        with tempfile.TemporaryDirectory() as root:
            path = Path(root) / "policy.json"
            for key in ("switch_margin", "active_day_weight"):
                p = json.loads(json.dumps(self.p))
                p["focus"][key] = True
                path.write_text(json.dumps(p), encoding="utf-8")
                with self.subTest(key=key), self.assertRaisesRegex(core.CollectionError, "invalid ranking margin"):
                    core.policy_load(path)

    def test_public_url_matches_navigation_scheme(self):
        self.assertIsNone(publics.public_url("HTTPS://ek.ox0.uk/notes/a", "ek.ox0.uk"))
        self.assertEqual(publics.public_url("https://ek.ox0.uk/notes/a", "ek.ox0.uk"),
                         "https://ek.ox0.uk/notes/a")

    def test_schema_version_rejects_boolean_and_float(self):
        with tempfile.TemporaryDirectory() as root:
            path = Path(root) / "policy.json"
            for schema in (True, 1.0, False, "1"):
                path.write_text(json.dumps(dict(self.p, schema=schema)), encoding="utf-8")
                with self.subTest(schema=schema), self.assertRaisesRegex(core.CollectionError, "unsupported policy"):
                    core.policy_load(path)
            path.write_text(json.dumps(self.p), encoding="utf-8")
            self.assertEqual(core.policy_load(path)["schema"], 1)

    def test_template_metadata_not_document_evidence(self):
        link = '<link rel="canonical" href="https://blog.ox0.uk/test/">'
        parser = publications.PageMeta()
        parser.feed('<html lang="en"><head><template><template>' + link +
                    '</template><meta property="og:url" content="https://blog.ox0.uk/test/"></template></head></html>')
        parser.close()
        self.assertEqual(parser.canonicals, [])
        self.assertEqual(parser.og_urls, [])
        parser = publications.PageMeta()
        parser.feed('<html lang="en"><head><template>' + link + '</template>' + link + '</head></html>')
        parser.close()
        self.assertEqual(parser.canonicals, ["https://blog.ox0.uk/test/"])

    def test_upstream_fix_merge_recency_not_only_closure(self):
        cfg = dict(self.p["advanced"]["impact"], recent_fix_days=180)
        issue = {"number": 12, "state": "closed", "state_reason": "completed",
                 "created_at": "2025-01-01T00:00:00Z", "closed_at": NOW.isoformat()}
        for seconds, accepted in ((0, True), (-1, False)):
            api = FixAPI(closure_date=issue["closed_at"],
                         merged_at=(NOW - timedelta(days=cfg["recent_fix_days"]) +
                                    timedelta(seconds=seconds)).isoformat())
            result = contributions.verified_fix(api, "upstream/product", issue, NOW, cfg)
            self.assertEqual(result is not None, accepted)

    def test_marketplace_absence_preserves_other_evidence(self):
        calls = []
        class Client:
            def get(self, url, host, limit, accept):
                calls.append(url)
                data = [dict(fixtures.MarketplaceTest.UPDATE, channel="eap")] if "/updates?" in url else fixtures.MarketplaceTest.META
                return json.dumps(data).encode()
        p = snapshot_test_policy()
        p["advanced"]["portfolio"].update(slots=1, min_score=6,
                                          weights={"documented": 2, "stable_release": 4, "adoption": 1})
        p["advanced"]["portfolio"]["marketplace"]["max_bytes"] = 4096
        row = p["projects"][0]
        row.update(marketplace_xml_id=fixtures.MarketplaceTest.ID, marketplace_id=123)
        p["projects"][1]["featured"] = False
        repo = p["owner"] + "/" + row["name"]
        class API:
            def get(self, path):
                if path == "/repos/" + repo + "/readme":
                    return {"size": 1}
                if path == "/repos/" + repo:
                    return {"id": row["id"], "full_name": repo, "private": False,
                            "visibility": "public", "fork": False, "archived": False,
                            "stargazers_count": 0}
                raise AssertionError(path)

            def pages(self, path):
                if path == "/repos/" + repo + "/releases":
                    return [{"id": 1, "draft": False, "prerelease": False,
                             "published_at": PAST, "tag_name": "v1"}]
                raise AssertionError(path)
        selected = portfolio.collect_featured(API(), p, NOW, marketplace_client=Client())
        self.assertEqual([x["id"] for x in selected], [row["id"]])
        self.assertEqual(cp.featured_cards(p, selected)[0]["channels"], ["GitHub Release"])
        self.assertIsNone(selected[0]["marketplace"])
        self.assertEqual(selected[0]["marketplace_downloads"], fixtures.MarketplaceTest.META["downloads"])
        self.assertEqual(len(calls), 3)
        self.assertEqual(calls[0], calls[-1])

    def test_preview_validates_staged_robots_and_sitemap_before_rename(self):
        self.p = snapshot_test_policy()
        s = fixture(self.p)
        for name, body in (("robots.txt", "Sitemap: https://wrong.example/sitemap.xml\n"),
                           ("sitemap.xml", '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"><url><loc>https://wrong.example/</loc></url></urlset>'),
                           ("sitemap.xml", (cp.ROOT / "sitemap.xml").read_text(encoding="utf-8").replace("</loc>", "<extra/>tail</loc>"))):
            with self.subTest(name=name), tempfile.TemporaryDirectory() as root:
                root = Path(root)
                source = root / "source"
                source.mkdir()
                for filename in ("robots.txt", "sitemap.xml", "styles.css"):
                    shutil.copyfile(cp.ROOT / filename, source / filename)
                (source / name).write_text(body, encoding="utf-8")
                target = root / "preview"
                with patch.object(cp, "ROOT", source), patch.object(cp, "collect", return_value=(s, {})), \
                     self.assertRaisesRegex(cp.PreviewCommitError, "local staged artifact validation"):
                    cp.build(self.p, None, None, core.utc(s["as_of"]), target)
                self.assertFalse(target.exists())
                self.assertEqual(list(root.glob(".curation-*")), [])


if __name__ == "__main__":
    unittest.main()
