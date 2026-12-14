"""Locale catalogue tests: public metadata is not publication authorization."""
import base64
import json
import unittest
from unittest.mock import Mock, patch

from curation_test_fixtures import publication_sources
import advanced_curation as ac
import publication_source as publications
import blog_locale as bl
import curation_core as core
from test_advanced_curation import NOW


class ManifestAPI:
    def __init__(self, policy, source):
        c = source["locale_catalogue"]
        root = "/repos/" + policy["owner"] + "/" + c["repo"]
        self.commit_path = root + "/commits/main"
        self.directory_path = root + "/contents/" + c["directory"]
        self.manifest_path = self.directory_path + "/article/" + c["manifest"]
        self.calls = []
        self.variants = [{"slug": "english", "locale": "en"},
                         {"slug": "korean", "locale": "ko-KR"}]

    def get(self, path, **query):
        self.calls.append((path, query))
        if path == self.commit_path:
            return {"sha": "a" * 40}
        if path == self.directory_path:
            return [{"type": "dir", "name": "article"}]
        if path == self.manifest_path:
            return {"encoding": "base64", "content": base64.b64encode(
                json.dumps({"variants": self.variants, "body": "not projected"}).encode()
            ).decode()}
        raise AssertionError(path)


class LocaleTest(unittest.TestCase):
    def setUp(self):
        self.p = ac.load()
        self.p["collection"]["max_response_bytes"] = 4096
        self.source = next(row for row in publication_sources()
                           if row["host"] == "blog.ox0.uk")
        self.api = ManifestAPI(self.p, self.source)
        self.checked = []

    def metadata(self, api, repo, identity):
        self.checked.append((repo, identity))
        return {"fork": False, "archived": False, "default_branch": "main"}

    def test_catalogue_ineligible_at_either_read_is_visibility_failure(self):
        for flag in ("fork", "archived"):
            for initial in (True, False):
                self.api.calls.clear()
                healthy = {"fork": False, "archived": False, "default_branch": "main"}
                unhealthy = dict(healthy, **{flag: True})
                reads = [unhealthy] if initial else [healthy, unhealthy]
                with self.subTest(flag=flag, initial=initial), patch.object(
                        self, "metadata", side_effect=reads), self.assertRaises(core.VisibilityError):
                    bl.collect_locales(self.api, self.p, self.source, self.metadata)
                self.assertEqual(bool(self.api.calls), not initial)

    def test_listing_rejects_unknown_entry_type(self):
        self.source["locale_catalogue"]["max_entries"] = 3
        original = self.api.get
        for entry, valid in (({"name": "README", "type": "file"}, True),
                             ({"name": "unknown"}, False),
                             ({"name": "unknown", "type": "future"}, False),
                             ({"type": []}, False)):
            def get(path, **query):
                data = original(path, **query)
                return data + [entry] if path == self.api.directory_path else data
            with self.subTest(entry=entry), patch.object(self.api, "get", side_effect=get):
                if valid:
                    self.assertEqual(bl.collect_locales(self.api, self.p, self.source, self.metadata),
                                     {"english": "en", "korean": "ko-KR"})
                else:
                    with self.assertRaisesRegex(core.CollectionError, "invalid Blog listing entry"):
                        bl.collect_locales(self.api, self.p, self.source, self.metadata)

    def test_catalogue_listing_at_cap_rejected(self):
        self.source["locale_catalogue"]["max_entries"] = 1
        with self.assertRaisesRegex(core.CollectionError, "listing unavailable or capped"):
            bl.collect_locales(self.api, self.p, self.source, self.metadata)

    def test_aggregate_locale_output_budget(self):
        variants = {"english": "en", "korean": "ko-KR"}
        cap = len(json.dumps(variants, ensure_ascii=True))
        self.p["collection"]["max_response_bytes"] = cap
        self.assertEqual(bl.collect_locales(self.api, self.p, self.source, self.metadata), variants)
        self.p["collection"]["max_response_bytes"] = cap - 1
        with self.assertRaisesRegex(core.CollectionError, "Blog locale output cap"):
            bl.collect_locales(self.api, self.p, self.source, self.metadata)

    def test_bounded_worker_preserves_visibility_error(self):
        import subprocess
        import github_source as gh
        api = gh.GitHub(self.p)
        cfg = self.p["advanced"]["publications"]
        cfg.update(sources=[self.source], max_origin_seconds=120)
        feed = Mock()
        feed.get.return_value = b"<rss><channel/></rss>"
        cfg["max_feed_bytes"] = len(feed.get.return_value)
        for code, error in ((3, core.VisibilityError), (2, core.CollectionError)):
            with self.subTest(code=code), patch.object(
                    publications.time, "monotonic", side_effect=[100, 101, 102, 103]), patch.object(
                    bl.subprocess, "run", return_value=subprocess.CompletedProcess([], code, b"", b"")) as worker:
                with self.assertRaises(error) as raised:
                    publications.collect_latest(feed, self.p, NOW, api)
                self.assertIs(type(raised.exception), error)
                worker.assert_called_once()
                self.assertEqual(worker.call_args.kwargs["timeout"], 117)
            feed.get.assert_called_with("https://blog.ox0.uk" + self.source["path"],
                                        "blog.ox0.uk", cfg["max_feed_bytes"],
                                        "application/rss+xml, application/xml")

    def test_worker_request_projects_only_required_fields(self):
        import subprocess
        import github_source as gh
        # The policy is valid at the decoder depth boundary but cannot be
        # embedded verbatim in another JSON object.
        unused = None
        for _ in range(core.MAX_JSON_DEPTH - 1):
            unused = [unused]
        self.p["unused"] = unused
        self.source["unused"] = unused
        # Standalone source at its own decoder depth boundary; copying its
        # entire catalogue into a worker envelope would add another level.
        self.source["locale_catalogue"]["unused"] = unused[0]
        core.decode_json(json.dumps(self.p), "policy")
        core.decode_json(json.dumps(self.source), "source")
        api = gh.GitHub(self.p, "fixture-token")
        with patch.object(bl.subprocess, "run", return_value=subprocess.CompletedProcess(
                [], 0, b'{"english":"en"}', b"")) as worker:
            self.assertEqual(bl.collect_locales_bounded(api, self.p, self.source, 5), {"english": "en"})
        payload = core.decode_json(worker.call_args.kwargs["input"], "worker request")
        self.assertEqual(set(payload["policy"]), {"owner", "collection"})
        self.assertEqual(set(payload["policy"]["collection"]),
                         {"max_response_bytes", "max_retries", "timeout_seconds",
                          "max_rate_wait_seconds", "secondary_backoff_seconds"})
        catalogue = payload["source"]["locale_catalogue"]
        self.assertEqual(set(payload["source"]), {"locale_catalogue"})
        self.assertEqual(set(catalogue), {"id", "repo", "directory", "manifest", "max_entries"})
        self.assertEqual(catalogue, {key: self.source["locale_catalogue"][key] for key in catalogue})
        self.assertEqual(payload["authorization"], "Bearer fixture-token")

    def test_worker_restores_authorization_before_read(self):
        from io import BytesIO
        import github_source as gh
        import subprocess
        api = gh.GitHub(self.p, "fixture-token")
        with patch.object(bl.subprocess, "run", return_value=subprocess.CompletedProcess(
                [], 0, b'{"english":"en"}', b"")) as worker:
            bl.collect_locales_bounded(api, self.p, self.source, 5)
        request = worker.call_args.kwargs["input"]
        output = BytesIO()
        catalogue = self.source["locale_catalogue"]
        repo = self.p["owner"] + "/" + catalogue["repo"]
        metadata_path = "/repos/" + repo
        reads = []

        def get(api, path, **query):
            self.assertEqual(api.headers.get("Authorization"), "Bearer fixture-token")
            reads.append(path)
            if path == metadata_path:
                return {"id": catalogue["id"], "full_name": repo, "private": False,
                        "visibility": "public", "fork": False, "archived": False,
                        "default_branch": "main"}
            return self.api.get(path, **query)

        with patch.object(gh.GitHub, "get", get):
            bl.worker_main(BytesIO(request), output)
        self.assertEqual(reads[0], metadata_path)
        self.assertEqual(reads[-1], metadata_path)
        self.assertEqual(reads.count(metadata_path), 2)
        self.assertEqual(json.loads(output.getvalue()), {"english": "en", "korean": "ko-KR"})

    def test_pinned_locale_projection(self):
        rows = bl.collect_locales(self.api, self.p, self.source, self.metadata)
        self.assertEqual(rows, {"english": "en", "korean": "ko-KR"})
        catalogue = self.source["locale_catalogue"]
        expected = (self.p["owner"] + "/" + catalogue["repo"], catalogue["id"])
        self.assertEqual(self.checked, [expected, expected])
        for path, query in self.api.calls[1:]:
            self.assertEqual(query, {"ref": "a" * 40})

    def test_incomplete_draft_and_trimmed_manifest_match_publication(self):
        self.p["owner"] = "article"
        self.api = ManifestAPI(self.p, self.source)
        self.source["locale_catalogue"]["max_entries"] = 3
        self.api.variants[0] = {"slug": " \ufeffenglish\u00a0", "locale": " en "}
        original = self.api.get
        draft = self.api.directory_path + "/draft/" + self.source["locale_catalogue"]["manifest"]

        def get(path, **query):
            if path == self.api.directory_path:
                return [{"type": "dir", "name": "draft"}, {"type": "dir", "name": "article"}]
            if path == draft:
                return {"encoding": "base64", "content": base64.b64encode(b'{"variants":[]}').decode()}
            return original(path, **query)

        cfg = self.p["advanced"]["publications"]
        cfg.update(max_title_chars=240, max_feed_bytes=4096, max_page_bytes=4096,
                   max_items_per_feed=10, max_origin_seconds=120,
                   sources=[self.source])
        url = "https://blog.ox0.uk/english/"
        feed_url = "https://blog.ox0.uk" + self.source["path"]

        class Feed:
            def get(self, link, host, limit, accept):
                if link == feed_url:
                    return (f"<rss><channel><item><title>English article</title><link>{url}</link>"
                            "<pubDate>Wed, 09 Dec 2026 10:00:00 GMT</pubDate></item></channel></rss>").encode()
                if link == url:
                    return f'<html lang="en"><link rel="canonical" href="{url}"></html>'.encode()
                raise AssertionError(link)

        with patch.object(self.api, "get", side_effect=get), patch.object(
                publications, "repo_meta", side_effect=self.metadata):
            rows, coverage = publications.collect_latest(Feed(), self.p, NOW, self.api)
        self.assertEqual([row["url"] for row in rows], [url])
        self.assertEqual(coverage[self.source["name"]]["status"], "complete")

    def test_duplicate_draft_directory_is_incomplete(self):
        self.source["locale_catalogue"]["max_entries"] = 3
        self.api.variants = []
        original = self.api.get
        def get(path, **query):
            data = original(path, **query)
            return data + data if path == self.api.directory_path else data
        with patch.object(self.api, "get", side_effect=get), self.assertRaisesRegex(
                core.CollectionError, "duplicate Blog article directory"):
            bl.collect_locales(self.api, self.p, self.source, self.metadata)

    def test_draft_only_catalogue_is_complete_but_authorizes_no_article(self):
        self.api.variants = []
        self.assertEqual(bl.collect_locales(self.api, self.p, self.source, self.metadata), {})
        self.assertEqual(len(self.checked), 2)
        cfg = self.p["advanced"]["publications"]
        cfg.update(sources=[self.source], max_feed_bytes=4096, max_page_bytes=4096,
                   max_title_chars=240, max_items_per_feed=10, max_origin_seconds=120)
        url = "https://blog.ox0.uk/english/"
        feed = Mock()
        for body in ("", f"<item><title>English article</title><link>{url}</link></item>"):
            feed.reset_mock()
            feed.get.return_value = f"<rss><channel>{body}</channel></rss>".encode()
            with patch.object(publications, "repo_meta", side_effect=self.metadata):
                rows, coverage = publications.collect_latest(feed, self.p, NOW, self.api)
            self.assertEqual(rows, [])
            self.assertEqual(coverage[self.source["name"]]["status"], "complete")
            self.assertEqual(feed.get.call_count, 1)

    def test_catalogue_rechecked_after_article_verification(self):
        self.p["advanced"]["publications"].update(
            sources=[self.source], max_items_per_feed=3, max_feed_bytes=4096,
            max_page_bytes=4096, max_title_chars=240, max_origin_seconds=120)
        url = "https://blog.ox0.uk/english/"
        feed_url = "https://blog.ox0.uk" + self.source["path"]
        reads = []
        clock = [0]

        class Feed:
            def get(self, link, host, limit, accept):
                reads.append(link)
                if link == url:
                    clock[0] += 17
                if link == feed_url:
                    return (f"<rss><channel><item><title>English article</title><link>{url}</link>"
                            "<pubDate>Wed, 09 Dec 2026 10:00:00 GMT</pubDate></item></channel></rss>").encode()
                if link == url:
                    return f'<html lang="en"><link rel="canonical" href="{url}"></html>'.encode()
                raise AssertionError(link)

        for revoked in (False, True):
            reads.clear()
            def metadata(*args):
                return {"fork": False, "archived": revoked and url in reads, "default_branch": "main"}
            with self.subTest(revoked=revoked), patch.object(
                    publications, "repo_meta", side_effect=metadata) as check:
                if revoked:
                    with self.assertRaises(core.VisibilityError):
                        publications.collect_latest(Feed(), self.p, NOW, self.api)
                else:
                    rows, _ = publications.collect_latest(Feed(), self.p, NOW, self.api)
                    self.assertEqual([row["url"] for row in rows], [url])
                self.assertEqual(check.call_count, 3)
                self.assertIn(url, reads)

        import github_source as gh
        import subprocess
        api = gh.GitHub(self.p)
        for revoked in (False, True):
            reads.clear()
            clock[0] = 0
            def run(*args, **kwargs):
                request = core.decode_json(kwargs["input"], "worker request")
                if request["eligibility_only"]:
                    self.assertIn(url, reads)
                    self.assertEqual(kwargs["timeout"], 103)
                    return subprocess.CompletedProcess([], 3 if revoked else 0, b'{}', b"")
                self.assertNotIn(url, reads)
                self.assertEqual(kwargs["timeout"], 120)
                return subprocess.CompletedProcess([], 0, b'{"english":"en"}', b"")

            with self.subTest(bounded=True, revoked=revoked), patch.object(
                    publications.time, "monotonic", side_effect=lambda: clock[0]), patch.object(
                    bl.subprocess, "run", side_effect=run) as worker:
                if revoked:
                    with self.assertRaises(core.VisibilityError) as raised:
                        publications.collect_latest(Feed(), self.p, NOW, api)
                    self.assertIs(type(raised.exception), core.VisibilityError)
                else:
                    rows, coverage = publications.collect_latest(Feed(), self.p, NOW, api)
                    self.assertEqual([row["url"] for row in rows], [url])
                    self.assertEqual(coverage[self.source["name"]]["status"], "complete")
                requests = [core.decode_json(call.kwargs["input"], "worker request")
                            for call in worker.call_args_list]
                self.assertEqual([request["eligibility_only"] for request in requests], [False, True])
                self.assertIn(url, reads)

    def test_eligibility_worker_reads_metadata_only(self):
        from io import BytesIO
        import github_source as gh
        import subprocess
        api = gh.GitHub(self.p, "fixture-token")
        with patch.object(bl.subprocess, "run", return_value=subprocess.CompletedProcess(
                [], 0, b'{}', b"")) as worker:
            bl.collect_locales_bounded(api, self.p, self.source, 5, eligibility_only=True)
        request = worker.call_args.kwargs["input"]
        catalogue = self.source["locale_catalogue"]
        repo = self.p["owner"] + "/" + catalogue["repo"]
        for revoked in (False, True):
            output = BytesIO()
            def get(api, path, **query):
                self.assertEqual(path, "/repos/" + repo)
                self.assertEqual(api.headers.get("Authorization"), "Bearer fixture-token")
                return {"id": catalogue["id"], "full_name": repo, "private": False,
                        "visibility": "public", "fork": False, "archived": revoked}
            with self.subTest(revoked=revoked), patch.object(gh.GitHub, "get", get):
                if revoked:
                    with self.assertRaises(SystemExit) as raised:
                        bl.worker_main(BytesIO(request), output)
                    self.assertEqual(raised.exception.code, 3)
                else:
                    bl.worker_main(BytesIO(request), output)
                    self.assertEqual(json.loads(output.getvalue()), {})

    def test_duplicate_slug_is_error(self):
        self.api.variants.append({"slug": " english ", "locale": "ko-KR"})
        with self.assertRaisesRegex(core.CollectionError, "duplicate Blog locale"):
            bl.collect_locales(self.api, self.p, self.source, self.metadata)

    def test_malformed_manifest_is_collection_failure(self):
        original = self.api.get
        depth = core.MAX_JSON_DEPTH + 1
        nested = b'{"variants":[{"slug":"english","locale":"en"}],"unused":' + b"[" * depth + b"0" + b"]" * depth + b"}"
        for payload in ("%%%", base64.b64encode(b"\xff").decode(),
                        base64.b64encode(nested).decode(),
                        base64.b64encode(b"{broken").decode(),
                        base64.b64encode(b"[]").decode(),
                        base64.b64encode(b'{"variants":[null]}').decode(),
                        base64.b64encode(b'{"variants":[{"slug":"english","locale":"ko-KR","locale":"en"}]}').decode(),
                        base64.b64encode(b'{"variants":[],"variants":[]}').decode()):
            def get(path, **query):
                if path == self.api.manifest_path:
                    return {"encoding": "base64", "content": payload}
                return original(path, **query)
            with self.subTest(payload_length=len(payload)), patch.object(self.api, "get", side_effect=get):
                with self.assertRaises(core.CollectionError):
                    bl.collect_locales(self.api, self.p, self.source, self.metadata)

    def test_malformed_api_shapes_fail_as_collection_error(self):
        original = self.api.get
        for path_part, payload in ((self.api.commit_path, []), (self.api.directory_path, [None]),
                                   (self.api.manifest_path, []), (self.api.manifest_path, None)):
            def get(path, **query):
                if path == path_part:
                    return payload
                return original(path, **query)
            with self.subTest(path_part=path_part, payload=payload), patch.object(self.api, "get", side_effect=get):
                with self.assertRaises(core.CollectionError):
                    bl.collect_locales(self.api, self.p, self.source, self.metadata)

    def test_publication_requires_locale_and_rss_intersection(self):
        self.p["advanced"]["publications"].update(max_items_per_feed=3, max_feed_bytes=4096,
                                                  max_title_chars=240, max_origin_seconds=120)
        self.p["advanced"]["publications"]["sources"] = [self.source]
        expected_feed = "https://" + self.source["host"] + self.source["path"]
        class Feed:
            def get(self, url, host, limit, accept):
                if url != expected_feed:
                    raise AssertionError("unexpected page request")
                return b"""<rss><channel>
                    <item><title>English article</title><link>https://blog.ox0.uk/english/</link>
                    <pubDate>Wed, 09 Dec 2026 10:00:00 GMT</pubDate></item>
                    <item><title>English title Korean body</title><link>https://blog.ox0.uk/korean/</link>
                    <pubDate>Wed, 09 Dec 2026 10:00:00 GMT</pubDate></item>
                    <item><title>RSS only</title><link>https://blog.ox0.uk/rss-only/</link>
                    <pubDate>Wed, 09 Dec 2026 10:00:00 GMT</pubDate></item>
                    </channel></rss>"""
        with patch.object(publications, "collect_locales", return_value={"english": "en",
                          "korean": "ko-KR", "unpublished": "en"}), \
             patch.object(publications, "repo_meta", side_effect=self.metadata), \
             patch.object(publications, "verify_publication", side_effect=lambda client, row, source, cfg, now:
                          ({**row, "published": row["feed_date"]}, None)) as verify:
            rows, coverage = publications.collect_latest(Feed(), self.p, NOW, self.api)
        self.assertEqual([x["url"] for x in rows], ["https://blog.ox0.uk/english/"])
        self.assertEqual(verify.call_count, 1)
        self.assertEqual(coverage[self.source["name"]]["rejections"], {"english_manifest_not_confirmed": 2})


if __name__ == "__main__":
    unittest.main()
