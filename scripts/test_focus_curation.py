"""Independent offline fixtures for public collection and ranking."""
from copy import deepcopy
from dataclasses import asdict
from datetime import datetime, timedelta, timezone
import json
import math
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

import curation_core as core
import github_source as gh
import curation_rank as ranking
import focus_curation as fc
import portfolio_source as portfolio
import repository_source as repositories


NOW = datetime(2026, 12, 10, 12, tzinfo=timezone.utc)


def fixture_policy():
    p = core.policy_load()
    p["owner"] = "example"
    # Synthetic cases deliberately do not depend on shipped editorial rules.
    p["classification"] = {
        "noise_title": r"^(?:ci|build|chore|governance)(?:\([^)]*\))?:|\((?:ci|deps|governance|qodana|codeql|workflow|security|release)[^)]*\):",
        "proof_title": r"\b(?:test|proof|verify|validation|validate|benchmark|probe|reproduc|correctness|recovery|conformance|contract|fixture)",
        "proof_noise_title": r"\b(?:warm|cache|shard|consolidat|deduplicat|share|reuse|bootstrap|setup|cadence|runner|retention|indexing)",
        "product_path": r"(?:^|/)(?:src/(?!test(?:s|Fixtures)?/|integrationTest/)|(?:app|apps|Sources|sources|lib|engine|runtime|extension|extensions|protocol)/)",
        "proof_path": r"(?:^|/)(?:tests?|integrationTest|testFixtures|e2e|benchmarks?|proof|fixtures)(?:/|$)|(?:^|/)(?:test_[^/]+|[^/]+_test)\.py$",
        "excluded_path": r"^(?:\.github/|docs/|scripts/|tools/|AGENTS\.md$|README(?:\.|$))|(?:^|/)(?:build|target|node_modules)(?:/|$)|(?:^|/)(?:Cargo\.lock|package-lock\.json|pnpm-lock\.yaml|gradle\.lockfile|build\.gradle(?:\.kts)?|Cargo\.toml|package\.json)$",
        "support_path": r"(?:^|/)(?:workloads?|benchmarks?|scenarios?|tests?|proof)(?:/|$)",
    }
    p["projects"] = [
        {"id": 101, "name": "alpha", "family": 101, "role": "product", "focus": True},
        {"id": 102, "name": "beta", "family": 102, "role": "product", "focus": True},
        {"id": 103, "name": "gamma", "family": 103, "role": "product", "focus": True},
        {"id": 104, "name": "alpha-proof", "family": 101, "role": "support", "focus": True},
        {"id": 105, "name": "paused", "family": 105, "role": "product", "focus": False},
    ]
    return p


def event(repo=101, number=1, days=0, kind="merged", family=None):
    name = {101: "alpha", 102: "beta", 103: "gamma", 104: "alpha-proof", 105: "paused"}[repo]
    source = "release" if kind == "release" else "pr"
    route = "releases/tag/v1" if source == "release" else "pull/" + str(number)
    return fc.Activity(repo, family or (101 if repo == 104 else repo), source, number,
                       kind, (NOW - timedelta(days=days)).isoformat(),
                       "https://github.com/example/" + name + "/" + route)


class Scripted(gh.GitHub):
    def __init__(self, responses):
        p = fixture_policy()
        p["collection"]["page_size"] = 2
        p["collection"]["max_pages"] = 2
        p["collection"]["max_search_results"] = 1000
        super().__init__(p)
        self.responses = list(responses)
        self.calls = []

    def get(self, path, **query):
        self.calls.append((path, query))
        if not self.responses:
            raise AssertionError("unexpected request")
        return self.responses.pop(0)


def search_page(count, *ids, incomplete=False):
    return {"total_count": count, "incomplete_results": incomplete,
            "items": [{"id": identity} for identity in ids]}


class PaginationTest(unittest.TestCase):
    def test_search_all_pages(self):
        api = Scripted([search_page(3, 1, 2), search_page(3, 3)])
        self.assertEqual([x["id"] for x in api.search("repo:example/alpha")], [1, 2, 3])
        self.assertEqual([q["page"] for _, q in api.calls], [1, 2])

    def test_complete_empty_search(self):
        self.assertEqual(Scripted([search_page(0)]).search("q"), [])

    def test_incomplete_search_fails(self):
        with self.assertRaisesRegex(core.CollectionError, "incomplete search response"):
            Scripted([search_page(1, 1, incomplete=True)]).search("q")

    def test_search_cap_fails(self):
        with self.assertRaisesRegex(core.CollectionError, "supported bounds"):
            Scripted([search_page(1001, 1, 2)]).search("q")

    def test_missing_search_page_fails(self):
        with self.assertRaisesRegex(core.CollectionError, "incomplete search page"):
            Scripted([search_page(3, 1, 2), search_page(3)]).search("q")

    def test_duplicate_search_result_fails(self):
        with self.assertRaisesRegex(core.CollectionError, "duplicate search result"):
            Scripted([search_page(3, 1, 2), search_page(3, 2)]).search("q")

    def test_changing_total_fails(self):
        with self.assertRaisesRegex(core.CollectionError, "search total changed"):
            Scripted([search_page(3, 1, 2), search_page(4, 3, 4)]).search("q")

    def test_search_rejects_malformed_members(self):
        for value in (None, [], "entry", 1, True):
            with self.subTest(value=value), self.assertRaisesRegex(core.CollectionError, "invalid search page"):
                Scripted([{"total_count": 1, "incomplete_results": False,
                           "items": [value]}]).search("q")

    def test_complete_file_pages(self):
        rows = [{"id": 1}, {"id": 2}, {"id": 3}]
        api = Scripted([rows[:2], rows[2:]])
        self.assertEqual(api.pages("/files", expected=3), rows)

    def test_malformed_list_entry_fails_at_transport_boundary(self):
        for value in (None, [], 1, "entry"):
            with self.subTest(value=value), self.assertRaisesRegex(core.CollectionError, "invalid list page"):
                Scripted([[value]]).pages("/files")

    def test_full_expected_page_requires_terminal_evidence(self):
        rows = [{"id": 1}, {"id": 2}]
        api = Scripted([rows, []])
        self.assertEqual(api.pages("/files", expected=2), rows)
        self.assertEqual(len(api.calls), 2)
        with self.assertRaisesRegex(core.CollectionError, "list total changed"):
            Scripted([rows, [{"id": 3}]]).pages("/files", expected=2)

    def test_incomplete_file_pages_fail(self):
        with self.assertRaisesRegex(core.CollectionError, "incomplete list"):
            Scripted([[{"id": 1}]]).pages("/files", expected=2)

    def test_unknown_list_end_fails_closed_at_cap(self):
        with self.assertRaisesRegex(core.CollectionError, "pagination cap"):
            Scripted([[{"id": 1}, {"id": 2}], [{"id": 3}, {"id": 4}]]).pages("/releases")


class PolicyTest(unittest.TestCase):
    def test_actual_policy_valid(self):
        self.assertEqual(core.policy_load()["schema"], 1)

    def test_policy_file_and_shape_errors_are_controlled(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "policy.json"
            for raw in (b"\xff", b"[]", b"{}", b'{"schema":1,"owner":1}',
                        b'{"schema":1,"owner":"example","focus":null,"collection":{}}',
                        b'{"schema":1,"schema":1}', b" " * (core.MAX_POLICY_BYTES + 1)):
                with self.subTest(raw=raw[:80]):
                    path.write_bytes(raw)
                    with self.assertRaises(core.CollectionError):
                        core.policy_load(path)
            for projects in (None, {}, "invalid", [None], [{}],
                             [dict(fixture_policy()["projects"][0], id=[])],
                             [dict(fixture_policy()["projects"][0], name=1)]):
                p = fixture_policy()
                p["projects"] = projects
                path.write_text(json.dumps(p), encoding="utf-8")
                with self.subTest(projects=projects), self.assertRaisesRegex(
                        core.CollectionError, "invalid project catalogue"):
                    core.policy_load(path)
            p = fixture_policy()
            p["classification"]["noise_title"] = "("
            path.write_text(json.dumps(p), encoding="utf-8")
            with self.assertRaisesRegex(core.CollectionError, "invalid Focus classification pattern"):
                core.policy_load(path)

    def test_policy_validates_socket_timeout_before_collection(self):
        p = core.policy_load()
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "policy.json"
            for value in (20, core.MAX_SOCKET_TIMEOUT_SECONDS, core.MAX_SOCKET_TIMEOUT_SECONDS + 1, 10**309):
                p["collection"]["timeout_seconds"] = value
                path.write_text(json.dumps(p), encoding="utf-8")
                with self.subTest(value=value):
                    if value <= core.MAX_SOCKET_TIMEOUT_SECONDS:
                        self.assertEqual(core.policy_load(path)["collection"]["timeout_seconds"], value)
                    else:
                        with patch("sys.argv", ["focus_curation.py", "--policy", str(path)]), \
                             patch.object(fc, "collect") as collect, \
                             self.assertRaisesRegex(SystemExit, "invalid collection socket timeout"):
                            fc.main()
                        collect.assert_not_called()

    def test_policy_rejects_unrepresentable_focus_scoring_values(self):
        for key in ("daily_cap", "merged"):
            p = core.policy_load()
            target = p["focus"] if key == "daily_cap" else p["focus"]["weights"]
            target[key] = 10 ** 309
            with self.subTest(key=key), tempfile.TemporaryDirectory() as tmp:
                path = Path(tmp) / "policy.json"
                path.write_text(json.dumps(p), encoding="utf-8")
                with self.assertRaisesRegex(core.CollectionError, "focus scoring setting out of range"):
                    core.policy_load(path)

    def test_current_catalogue_admits_only_product_activity(self):
        # Re-admission of supporting evidence requires a deliberate policy review.
        p = core.policy_load()
        self.assertTrue(all(row["role"] == "product" for row in p["projects"] if row["focus"]))

    def test_previous_cli_requires_exact_integer_schema(self):
        with tempfile.TemporaryDirectory() as tmp:
            previous = Path(tmp) / "previous.json"
            argv = ["focus_curation.py", "--previous", str(previous)]
            p = fixture_policy()
            p["collection"]["max_response_bytes"] = 4096
            for version in (True, 1.0, "1", None):
                previous.write_text(json.dumps({"schema": version, "selection": {}}), encoding="utf-8")
                with self.subTest(version=version), patch("sys.argv", argv), \
                     patch.object(fc, "policy_load", return_value=p), \
                     patch.object(fc, "collect") as collect, \
                     self.assertRaisesRegex(SystemExit, "prior snapshot schema mismatch"):
                    fc.main()
                collect.assert_not_called()
            for prior in ({"schema": 1, "as_of": "2026-01-01T00:00:00Z", "selection": {}},
                          {"schema": 1, "as_of": "2026-01-01T00:00:00Z", "selection": None},
                          {}, None, {"selected": None}):
                previous.write_text(json.dumps(prior), encoding="utf-8")
                with self.subTest(prior=prior), patch("sys.argv", argv), \
                     patch.object(fc, "policy_load", return_value=p), \
                     patch.object(fc, "collect") as collect, \
                     self.assertRaisesRegex(SystemExit, "invalid prior selection"):
                    fc.main()
                collect.assert_not_called()
            for prior in ({"schema": 1, "as_of": "2026-01-01T00:00:00Z", "selection": {"selected": [], "date": "2026-01-01"}}, {"selected": []}):
                previous.write_text(json.dumps(prior), encoding="utf-8")
                with patch("sys.argv", argv), patch.object(fc, "policy_load", return_value=p), \
                     patch.object(fc, "collect", side_effect=core.CollectionError("collection reached")), \
                     self.assertRaisesRegex(SystemExit, "collection reached"):
                    fc.main()

    def test_cli_rejects_empty_observation_time_before_collection(self):
        with patch("sys.argv", ["focus_curation.py", "--as-of", ""]), \
             patch.object(fc, "policy_load", return_value=fixture_policy()), \
             patch.object(fc, "collect") as collect, \
             self.assertRaisesRegex(SystemExit, "invalid timestamp"):
            fc.main()
        collect.assert_not_called()

    def test_cli_validates_observation_offset_before_collection(self):
        for stamp in ("2026-12-10T12:00:00+00:60", "2026-12-10T12:00:00-00:60",
                      "2026-12-10T12:00:00+01:00:60", "2026-12-10T12:00:00+24:00"):
            with self.subTest(stamp=stamp), patch("sys.argv", ["focus_curation.py", "--as-of", stamp]), \
                 patch.object(fc, "policy_load", return_value=fixture_policy()), \
                 patch.object(fc, "collect") as collect, \
                 self.assertRaisesRegex(SystemExit, "invalid timestamp"):
                fc.main()
            collect.assert_not_called()
        for stamp in ("2026-12-10T13:00:00+01:00", "2026-12-10T06:30:00-05:30",
                      "2026-12-10T12:00:00Z"):
            with self.subTest(stamp=stamp), patch("sys.argv", ["focus_curation.py", "--as-of", stamp]), \
                 patch.object(fc, "policy_load", return_value=fixture_policy()), \
                 patch.object(fc, "collect", side_effect=core.CollectionError("collection reached")) as collect, \
                 self.assertRaisesRegex(SystemExit, "collection reached"):
                fc.main()
            self.assertEqual(collect.call_args.args[2], NOW)

    def test_previous_cli_checks_full_observation_timestamp(self):
        with tempfile.TemporaryDirectory() as tmp:
            previous = Path(tmp) / "previous.json"
            argv = ["focus_curation.py", "--previous", str(previous), "--as-of", "2026-12-10T09:00:00Z"]
            p = fixture_policy()
            p["collection"]["max_response_bytes"] = 4096
            for stamp, expected in (("2026-12-10T18:00:00Z", "prior snapshot is after observation time"),
                                    (None, "invalid timestamp"),
                                    ("2026-12-10T09:00:00Z", "collection reached"),
                                    ("2026-12-10T08:00:00Z", "collection reached"),
                                    ("2026-12-11T00:00:00+16:00", "collection reached"),
                                    ("2026-12-09T08:00:00Z", "prior selection date differs")):
                previous.write_text(json.dumps({"schema": 1, "as_of": stamp,
                                                "selection": {"selected": [], "date": "2026-12-10"}}), encoding="utf-8")
                with self.subTest(stamp=stamp), patch("sys.argv", argv), \
                     patch.object(fc, "policy_load", return_value=p), \
                     patch.object(fc, "collect", side_effect=core.CollectionError("collection reached")) as collect, \
                     self.assertRaisesRegex(SystemExit, expected):
                    fc.main()
                self.assertEqual(collect.call_count, int(expected == "collection reached"))

    def test_previous_cli_rejects_degraded_wrapped_selection(self):
        with tempfile.TemporaryDirectory() as tmp:
            previous = Path(tmp) / "previous.json"
            argv = ["focus_curation.py", "--previous", str(previous), "--as-of", "2026-12-10T09:00:00Z"]
            p = fixture_policy()
            p["collection"]["max_response_bytes"] = 4096
            for field in ("unavailable", "partial_latest"):
                for value in (["latest"], None, []):
                    previous.write_text(json.dumps({"schema": 1, "as_of": "2026-12-10T08:00:00Z",
                        "selection": {"selected": [], "date": "2026-12-10"}, field: value}), encoding="utf-8")
                    expected = "collection reached" if value == [] else "degraded prior snapshot"
                    with self.subTest(field=field, value=value), patch("sys.argv", argv), \
                         patch.object(fc, "policy_load", return_value=p), \
                         patch.object(fc, "collect", side_effect=core.CollectionError("collection reached")) as collect, \
                         self.assertRaisesRegex(SystemExit, expected):
                        fc.main()
                    self.assertEqual(collect.call_count, int(value == []))

    def test_collection_byte_limit_validated_before_reading_previous(self):
        with tempfile.TemporaryDirectory() as tmp:
            policy = Path(tmp) / "policy.json"
            previous = Path(tmp) / "previous.json"
            previous.write_text('{"selected":[]}', encoding="utf-8")
            p = core.policy_load()
            for value in (sys.maxsize, sys.maxsize + 1):
                p["collection"]["max_response_bytes"] = value
                policy.write_text(json.dumps(p), encoding="utf-8")
                with self.subTest(value=value), patch("sys.argv", ["focus_curation.py",
                        "--policy", str(policy), "--previous", str(previous)]), \
                     patch.object(fc, "read_bounded_file") as read, patch.object(fc, "collect") as collect, \
                     self.assertRaisesRegex(SystemExit, "invalid collection byte limit"):
                    fc.main()
                read.assert_not_called()
                collect.assert_not_called()

    def test_large_valid_previous_cap_reads_small_file_without_overflow(self):
        with tempfile.TemporaryDirectory() as tmp:
            previous = Path(tmp) / "previous.json"
            previous.write_bytes(b'{"selected":[]}')
            p = fixture_policy()
            p["collection"]["max_response_bytes"] = sys.maxsize - 1
            argv = ["focus_curation.py", "--previous", str(previous)]
            with patch("sys.argv", argv), patch.object(fc, "policy_load", return_value=p), \
                 patch.object(fc, "collect", side_effect=core.CollectionError("collection reached")) as collect, \
                 self.assertRaisesRegex(SystemExit, "collection reached"):
                fc.main()
            collect.assert_called_once()
            with patch.object(core, "READ_BLOCK_BYTES", 4):
                self.assertEqual(core.read_bounded_file(previous, 15, "previous"), b'{"selected":[]}')
                with self.assertRaisesRegex(core.CollectionError, "size exceeded"):
                    core.read_bounded_file(previous, 14, "previous")

    def test_previous_cli_bounds_input_before_collection(self):
        with tempfile.TemporaryDirectory() as tmp:
            previous = Path(tmp) / "previous.json"
            argv = ["focus_curation.py", "--previous", str(previous)]
            p = fixture_policy()
            p["collection"]["max_response_bytes"] = 128
            previous.write_bytes(b" " * 129)
            with patch("sys.argv", argv), patch.object(fc, "policy_load", return_value=p), \
                 patch.object(fc, "collect") as collect, \
                 self.assertRaisesRegex(SystemExit, "previous selection size exceeded"):
                fc.main()
            collect.assert_not_called()

    def test_previous_cli_rejects_invalid_selection_before_collection(self):
        with tempfile.TemporaryDirectory() as tmp:
            previous = Path(tmp) / "previous.json"
            previous.write_text('{"selected":[true]}', encoding="utf-8")
            p = fixture_policy()
            p["collection"]["max_response_bytes"] = 4096
            with patch("sys.argv", ["focus_curation.py", "--previous", str(previous)]), patch.object(fc, "policy_load", return_value=p), patch.object(fc, "collect") as collect:
                with self.assertRaisesRegex(SystemExit, "invalid previous selection"):
                    fc.main()
                collect.assert_not_called()

    def test_policy_requires_all_classification_rules(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "policy.json"
            for key in fixture_policy()["classification"]:
                p = fixture_policy()
                del p["classification"][key]
                path.write_text(json.dumps(p), encoding="utf-8")
                with self.subTest(key=key), self.assertRaisesRegex(core.CollectionError,
                                                                  "missing Focus classification rules"):
                    core.policy_load(path)
            p = fixture_policy()
            p["classification"]["product_path"] = r"custom/.*"
            path.write_text(json.dumps(p), encoding="utf-8")
            self.assertEqual(core.policy_load(path)["classification"]["product_path"], r"custom/.*")

    def test_policy_family_requires_exact_positive_integer(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "policy.json"
            for family in (True, 1.0, 0, -1, 1):
                p = fixture_policy()
                p["projects"][0].update(id=1, family=1)
                p["projects"][3]["family"] = family
                path.write_text(json.dumps(p), encoding="utf-8")
                with self.subTest(family=family):
                    if type(family) is int and family == 1:
                        self.assertEqual(core.policy_load(path)["projects"][3]["family"], 1)
                    else:
                        with self.assertRaisesRegex(core.CollectionError, "invalid project catalogue"):
                            core.policy_load(path)

    def test_duplicate_identity_rejected(self):
        for duplicate in ({"name": "distinct-name"}, {"id": 999, "family": 999, "name": "ALPHA"}):
            p = fixture_policy()
            p["projects"].append(dict(p["projects"][0], **duplicate))
            with self.subTest(duplicate=duplicate), tempfile.TemporaryDirectory() as tmp:
                path = Path(tmp) / "policy.json"
                path.write_text(json.dumps(p), encoding="utf-8")
                with self.assertRaisesRegex(core.CollectionError, "duplicate project"):
                    core.policy_load(path)

    def test_lookback_underflow_is_cli_diagnostic_before_requests(self):
        p = fixture_policy()
        p["focus"].update(lookback_days=30, recent_days=14)
        with patch("sys.argv", ["focus_curation.py", "--as-of", "0001-01-01T00:00:00Z"]), \
             patch.object(fc, "policy_load", return_value=p), \
             patch.object(fc, "metadata") as metadata, \
             self.assertRaisesRegex(SystemExit, "Focus lookback window out of range"):
            fc.main()
        metadata.assert_not_called()
        with patch.object(fc, "metadata", return_value=(False, "main")) as metadata:
            eligible, events, _ = fc.collect(object(), p, datetime(2, 1, 1, tzinfo=timezone.utc))
        metadata.assert_called()
        self.assertEqual((eligible, events), (set(), []))

    def test_product_path(self):
        p = fixture_policy()
        self.assertEqual(fc.classify("feat(core): improve runtime",
                                    ["crates/core/src/lib.rs"], p, "product"), "merged")
        self.assertEqual(fc.classify("fix(parser): correct query",
                                    ["core/src/main/kotlin/Parser.kt"], p, "product"), "merged")

    def test_noise_and_unknown(self):
        p = fixture_policy()
        for title, paths in [
            ("fix(ci): warm cache", ["src/main/kotlin/Runtime.kt"]),
            ("feat: new documentation", ["docs/architecture.md", "README.md"]),
            ("fix: update dependencies", ["Cargo.lock", "Cargo.toml"]),
            ("fix: unclear work", ["misc/data.txt"]),
            ("test(e2e): consolidate host sessions", ["src/integrationTest/kotlin/Test.kt"]),
        ]:
            with self.subTest(title=title):
                self.assertIsNone(fc.classify(title, paths, p, "product"))

    def test_product_proof_and_support(self):
        p = fixture_policy()
        self.assertEqual(fc.classify("test(materialization): probe SQL correctness",
                                    ["src/test/kotlin/MaterializerTest.kt"], p, "product"), "proof")
        self.assertEqual(fc.classify("fix(benchmark): verify measured recovery",
                                    ["postgres/benchmark/four_way.py"], p, "support"), "proof")
        self.assertIsNone(fc.classify("feat: add unrelated feature",
                                     ["src/main.rs"], p, "support"))


class CollectorFixture:
    """Separate issue and PR IDs match GitHub's real REST contract."""
    def __init__(self, policy):
        self.policy = policy
        self.calls = []
        self.meta_count = 0
        self.private = False
        self.revoke = False
        self.archived = False
        self.wrong_pr = False
        self.draft = False
        self.open_only = False
        self.empty = False
        self.failure = False

    def get(self, path, **query):
        self.calls.append(path)
        if path == "/repos/example/alpha":
            if query:
                raise AssertionError("metadata must use the scoped collector transport")
            self.meta_count += 1
            private = self.private or (self.revoke and self.meta_count > 1)
            return {"id": 101, "full_name": "example/alpha",
                    "private": private, "visibility": "private" if private else "public",
                    "archived": self.archived, "fork": False, "default_branch": "main"}
        if path == "/repos/example/alpha/pulls/7":
            return {"id": 999, "number": 7, "user": {"login": "bot" if self.wrong_pr else "example"},
                    "base": {"repo": {"id": 101}, "ref": "main", "sha": "a" * 40},
                    "head": {"ref": "feature", "sha": "b" * 40},
                    "state": "open" if self.open_only else "closed",
                    "draft": self.draft, "merged": not self.open_only,
                    "created_at": NOW.isoformat(), "updated_at": NOW.isoformat(),
                    "merged_at": None if self.open_only else NOW.isoformat(),
                    "title": "feat: public product improvement",
                    "body": "RAW BODY MUST NOT BE PERSISTED",
                    "changed_files": 1}
        raise AssertionError(path)

    def search(self, query):
        self.calls.append(query)
        if self.failure:
            raise core.CollectionError("incomplete search response")
        if self.empty or (("is:open" in query) != self.open_only):
            return []
        return [{"id": 123, "number": 7, "repository_url": gh.API + "/repos/example/alpha",
                 "pull_request": {"url": gh.API + "/repos/example/alpha/pulls/7"}}]

    def pages(self, path, *, expected=None):
        self.calls.append(path)
        if path.endswith("/files"):
            if expected != 1:
                raise AssertionError("wrong expected file count")
            return [{"filename": "src/runtime.rs", "patch": "RAW PATCH"}]
        if path.endswith("/releases"):
            return [] if self.empty or self.open_only else [
                {"id": 22, "draft": False, "prerelease": False,
                 "published_at": NOW.isoformat(), "tag_name": "v1"},
                {"id": 23, "draft": True, "prerelease": False,
                 "published_at": None, "tag_name": "draft"},
            ]
        raise AssertionError(path)


class CollectorTest(unittest.TestCase):
    def setUp(self):
        self.p = fixture_policy()
        self.p["focus"].update(lookback_days=30, recent_days=14)
        self.p["projects"] = [self.p["projects"][0], self.p["projects"][-1]]
        self.api = CollectorFixture(self.p)

    def test_public_collection_and_safe_projection(self):
        eligible, events, coverage = fc.collect(self.api, self.p, NOW)
        self.assertEqual(eligible, {101})
        self.assertEqual({e.kind for e in events}, {"merged", "release"})
        self.assertEqual(coverage["101"]["classified"], 1)
        self.assertEqual(coverage["101"]["releases"], 1)
        self.assertEqual(self.api.meta_count, 2)
        self.assertNotIn("paused", str(self.api.calls))
        snapshot = json.dumps([asdict(e) for e in events])
        self.assertNotIn("RAW BODY", snapshot)
        self.assertNotIn("RAW PATCH", snapshot)
        self.assertNotIn("feat:", snapshot)

    def test_merged_pr_creation_timestamp_precedes_or_equals_merge(self):
        for delta in (-1, 0, 1):
            api = CollectorFixture(self.p)
            original = api.get
            def get(path, **query):
                value = original(path, **query)
                if path.endswith("/pulls/7"):
                    value["created_at"] = (NOW + timedelta(seconds=delta)).isoformat()
                return value
            with self.subTest(delta=delta), patch.object(api, "get", side_effect=get):
                if delta > 0:
                    with self.assertRaisesRegex(core.CollectionError, "merge precedes creation"):
                        fc.collect(api, self.p, NOW)
                    self.assertNotIn("/repos/example/alpha/pulls/7/files", api.calls)
                else:
                    self.assertIn("merged", {event.kind for event in fc.collect(api, self.p, NOW)[1]})

    def test_base_ref_must_be_confirmed_before_branch_filter(self):
        invalid = (None, "", 1, " ", "feature bad", "foo..bar", "foo//bar", ".hidden",
                   "foo/.hidden", "foo.lock/bar", "foo/bar.lock", "foo.", "foo/", "/foo",
                   "foo@{bar", "foo~bar", "foo^bar", "foo:bar", "foo?bar",
                   "foo*bar", "foo[bar", "foo\\bar", "foo\x7fbar", "foo\tbar")
        for ref in (*invalid, "-foo", "HEAD", "other", "feature/valid", "feature/한글", "@", "main"):
            api = CollectorFixture(self.p)
            original = api.get
            def get(path, **query):
                value = original(path, **query)
                if path.endswith("/pulls/7"):
                    value["base"]["ref"] = ref
                return value
            with self.subTest(ref=ref), patch.object(api, "get", side_effect=get):
                if ref in invalid:
                    with self.assertRaisesRegex(core.CollectionError, "invalid PR base ref"):
                        fc.collect(api, self.p, NOW)
                else:
                    kinds = {event.kind for event in fc.collect(api, self.p, NOW)[1]}
                    self.assertEqual("merged" in kinds, ref == "main")
                self.assertEqual("/repos/example/alpha/pulls/7/files" in api.calls, ref == "main")

    def test_literal_api_branch_names_are_not_cli_shorthand(self):
        for name in ("HEAD", "-dev"):
            with self.subTest(name=name):
                self.assertTrue(fc.branch_name_valid(name))
                api = CollectorFixture(self.p)
                original = api.get
                def get(path, **query):
                    value = original(path, **query)
                    if path.endswith("/pulls/7"):
                        value["head"]["ref"] = name
                    return value
                with patch.object(api, "get", side_effect=get):
                    self.assertIn("merged", {event.kind for event in fc.collect(api, self.p, NOW)[1]})

    def test_pr_identity_types_checked_on_both_detail_reads(self):
        for read, field, malformed in ((1, "number", True), (2, "number", True),
                                       (1, "number", 1.0), (2, "number", 1.0),
                                       (1, "id", 999.0), (2, "id", 999.0),
                                       (1, "repo", 101.0), (2, "repo", 101.0),
                                       (1, "user", None), (2, "user", None),
                                       (1, "user", [1]), (2, "user", [1]),
                                       (None, "number", None)):
            api = CollectorFixture(self.p)
            original_get, original_search = api.get, api.search
            reads = []
            def search(query):
                return [dict(item, number=1) for item in original_search(query)]
            def get(path, **query):
                if not path.endswith("/pulls/1"):
                    return original_get(path, **query)
                value = original_get(path.removesuffix("/1") + "/7", **query)
                value["number"] = 1
                reads.append(path)
                if len(reads) == read:
                    if field == "repo":
                        value["base"]["repo"]["id"] = malformed
                    else:
                        value[field] = malformed
                return value
            with self.subTest(read=read, field=field, malformed=malformed), \
                 patch.object(api, "get", side_effect=get), patch.object(api, "search", side_effect=search):
                if read is None:
                    events = fc.collect(api, self.p, NOW)[1]
                    self.assertEqual([event.number for event in events if event.kind == "merged"], [1])
                else:
                    with self.assertRaisesRegex(core.CollectionError, "PR identity mismatch"):
                        fc.collect(api, self.p, NOW)
                self.assertEqual(len(reads), 2 if read is None else read)
                self.assertEqual("/repos/example/alpha/pulls/1/files" in api.calls, read != 1)

    def test_release_tag_must_identify_literal_ref(self):
        original = self.api.pages
        for tag in ("..", ".", "v1..v2", "release//v1", "foo.lock", "a b", "x@{y",
                    "v1", "release/v1", "HEAD", "-v1", "@"):
            def pages(path, **query):
                rows = original(path, **query)
                if path.endswith("/releases"):
                    rows[0]["tag_name"] = tag
                return rows
            with self.subTest(tag=tag), patch.object(self.api, "pages", side_effect=pages):
                if tag in ("v1", "release/v1", "HEAD", "-v1", "@"):
                    release, = [e for e in fc.collect(self.api, self.p, NOW)[1] if e.kind == "release"]
                    self.assertEqual(release.url, "https://github.com/example/alpha/releases/tag/" +
                                     fc.quote(tag, safe=""))
                else:
                    with self.assertRaisesRegex(core.CollectionError, "invalid release tag"):
                        fc.collect(self.api, self.p, NOW)

    def test_release_observation_shared_by_real_focus_and_featured_collectors(self):
        row = self.p["projects"][0]
        row.update(featured=True, display_name="Alpha", description="Synthetic product.")
        self.p["projects"][1]["featured"] = False
        self.p["advanced"]["portfolio"].update(slots=1, min_score=6,
                                               weights={"documented": 2, "stable_release": 4, "adoption": 1})
        original = self.api.get
        def get(path, **query):
            if path.endswith("/readme"):
                self.api.calls.append(path)
                return {"size": 1}
            return original(path, **query)
        self.api.get = get
        evidence = repositories.ReleaseEvidence(self.api)
        _, events, _ = fc.collect(self.api, self.p, NOW, evidence)
        selected = portfolio.collect_featured(self.api, self.p, NOW, releases=evidence)
        self.assertEqual([r["id"] for r in selected], [101])
        self.assertTrue(any(e.kind == "release" for e in events))
        self.assertEqual(self.api.calls.count("/repos/example/alpha/releases"), 1)
        self.assertEqual(self.api.meta_count, 5)
        self.api.private = True
        with self.assertRaises(core.VisibilityError):
            portfolio.collect_featured(self.api, self.p, NOW, releases=evidence)
        self.assertEqual(self.api.calls.count("/repos/example/alpha/releases"), 1)
        self.api.private = False
        portfolio.collect_featured(self.api, self.p, NOW)
        self.assertEqual(self.api.calls.count("/repos/example/alpha/releases"), 2)

    def test_release_observation_does_not_cache_failed_or_partial_reads(self):
        evidence = repositories.ReleaseEvidence(self.api)
        original = self.api.pages
        valid = {"id": 22, "draft": False, "prerelease": False,
                 "published_at": NOW.isoformat(), "tag_name": "v1"}
        with patch.object(self.api, "pages", side_effect=[[valid, valid], [valid]]) as pages:
            with self.assertRaisesRegex(core.CollectionError, "duplicate release"):
                evidence.get(101, "example/alpha")
            rows = evidence.get(101, "example/alpha")
            self.assertEqual(rows[0].identity, 22)
            self.assertIs(evidence.get(101, "example/alpha"), rows)
            self.assertEqual(pages.call_count, 2)
        self.api.pages = original
        evidence.clear()
        self.assertEqual(evidence.get(101, "example/alpha")[0].identity, 22)
        self.assertEqual(self.api.calls.count("/repos/example/alpha/releases"), 1)

    def test_private_repo_rejected_before_activity_requests(self):
        self.api.private = True
        with self.assertRaises(core.VisibilityError):
            fc.collect(self.api, self.p, NOW)
        self.assertEqual(self.api.calls, ["/repos/example/alpha"])

    def test_visibility_revocation_discards_collection(self):
        self.api.revoke = True
        with self.assertRaises(core.VisibilityError):
            fc.collect(self.api, self.p, NOW)

    def test_evidence_failures_recheck_repository_visibility(self):
        for source in ("search", "detail", "files", "releases"):
            for revoked in (False, True):
                api = CollectorFixture(self.p)
                api.revoke = revoked
                failure = core.CollectionError("evidence unavailable")
                get_original, pages_original, search_original = api.get, api.pages, api.search

                def get(path, **query):
                    if source == "detail" and "/pulls/" in path:
                        raise failure
                    return get_original(path, **query)

                def pages(path, **query):
                    if path.endswith("/" + source):
                        raise failure
                    return pages_original(path, **query)

                def search(query):
                    if source == "search":
                        raise failure
                    return search_original(query)

                with self.subTest(source=source, revoked=revoked), \
                     patch.object(api, "get", side_effect=get), \
                     patch.object(api, "pages", side_effect=pages), \
                     patch.object(api, "search", side_effect=search):
                    with self.assertRaises(core.CollectionError) as raised:
                        fc.collect(api, self.p, NOW)
                    self.assertEqual(api.meta_count, 2)
                    if revoked:
                        self.assertIsInstance(raised.exception, core.VisibilityError)
                    else:
                        self.assertIs(raised.exception, failure)
        api = CollectorFixture(self.p)
        failure = core.VisibilityError("observed revocation")
        with patch.object(api, "search", side_effect=failure):
            with self.assertRaises(core.VisibilityError) as raised:
                fc.collect(api, self.p, NOW)
            self.assertIs(raised.exception, failure)
            self.assertEqual(api.meta_count, 1)

    def test_archived_excluded(self):
        self.api.archived = True
        eligible, events, coverage = fc.collect(self.api, self.p, NOW)
        self.assertEqual((eligible, events), (set(), []))
        self.assertEqual(coverage, {"101": {"eligible": False, "default_branch": "main"}})
        self.assertEqual(self.api.meta_count, 2)

    def test_focus_accepts_equivalent_github_identity_casing(self):
        original_get, original_search = self.api.get, self.api.search
        def get(path, **query):
            value = original_get(path, **query)
            if path.endswith("/pulls/7"):
                value["user"]["login"] = value["user"]["login"].upper()
            return value
        def search(query):
            return [dict(item, repository_url=fc.API + "/repos/" +
                         item["repository_url"].split("/repos/", 1)[1].upper())
                    for item in original_search(query)]
        with patch.object(self.api, "get", side_effect=get), patch.object(self.api, "search", side_effect=search):
            _, events, _ = fc.collect(self.api, self.p, NOW)
            self.assertTrue(any(e.source == "pr" and e.number == 7 and e.kind == "merged"
                                for e in events))

    def test_wrong_pr_author_rejected(self):
        self.api.wrong_pr = True
        with self.assertRaisesRegex(core.CollectionError, "PR identity mismatch"):
            fc.collect(self.api, self.p, NOW)

    def test_open_pr_and_draft_exclusion(self):
        self.api.open_only = True
        _, events, _ = fc.collect(self.api, self.p, NOW)
        self.assertEqual([e.kind for e in events], ["open"])
        self.api.draft = True
        _, events, _ = fc.collect(self.api, self.p, NOW)
        self.assertEqual(events, [])

    def test_open_pr_requires_confirmed_draft_state(self):
        self.api.open_only = True
        original = self.api.get
        for draft in (None, 0, "false", "missing"):
            def get(path, **query):
                row = original(path, **query)
                if path.endswith("/pulls/7"):
                    if draft == "missing":
                        row.pop("draft", None)
                    else:
                        row["draft"] = draft
                return row
            with self.subTest(draft=draft), patch.object(self.api, "get", side_effect=get), \
                    self.assertRaisesRegex(core.CollectionError, "unconfirmed PR draft state"):
                fc.collect(self.api, self.p, NOW)

    def test_open_pr_rejects_conflicting_merge_state(self):
        self.api.open_only = True
        original = self.api.get
        for field, value in (("merged", True), ("merged", None), ("merged_at", ""),
                             ("merged_at", None)):
            def get(path, **query):
                row = original(path, **query)
                if path.endswith("/pulls/7"):
                    if field == "merged_at" and value is None:
                        row.pop(field)
                    else:
                        row[field] = value
                return row
            with self.subTest(field=field, value=value), patch.object(
                    self.api, "get", side_effect=get), self.assertRaisesRegex(
                    core.CollectionError, "PR state changed"):
                fc.collect(self.api, self.p, NOW)

    def test_file_collection_rejects_changed_pr_revision_or_classification(self):
        self.api.open_only = True
        original = self.api.get
        for field, replacement in (
                ("head", {"ref": "feature", "sha": "c" * 40}),
                ("base", {"repo": {"id": 101}, "ref": "other", "sha": "a" * 40}),
                ("base", {"repo": {"id": 101}, "ref": "main", "sha": "c" * 40}),
                ("title", "docs: changed"), ("draft", True),
                ("state", "closed"), ("changed_files", 2),
                ("updated_at", (NOW + timedelta(seconds=1)).isoformat())):
            reads = []
            def get(path, **query):
                value = original(path, **query)
                if path.endswith("/pulls/7"):
                    reads.append(path)
                    if len(reads) == 2:
                        value[field] = replacement
                return value
            with self.subTest(field=field), patch.object(self.api, "get", side_effect=get), \
                 self.assertRaisesRegex(core.CollectionError, "PR revision changed"):
                fc.collect(self.api, self.p, NOW)
            self.assertEqual(len(reads), 2)
        self.assertEqual([e.kind for e in fc.collect(self.api, self.p, NOW)[1]], ["open"])

    def test_revision_comparison_preserves_classification_types_and_presence(self):
        for open_only, field, value in (
                (True, "changed_files", True), (True, "changed_files", 1.0),
                (False, "changed_files", True), (False, "changed_files", 1.0),
                (True, "merged", 0), (True, "merged", 0.0),
                (False, "merged", 1), (False, "merged", 1.0),
                (True, "draft", 0), (True, "draft", 0.0),
                (False, "draft", 0), (True, "merged_at", None)):
            api = CollectorFixture(self.p)
            api.open_only = open_only
            original = api.get
            reads = []
            def get(path, **query):
                row = original(path, **query)
                if path.endswith("/pulls/7"):
                    reads.append(path)
                    if len(reads) == 2:
                        if field == "merged_at":
                            row.pop(field)
                        else:
                            row[field] = value
                return row
            with self.subTest(open_only=open_only, field=field, value=value), \
                 patch.object(api, "get", side_effect=get), \
                 self.assertRaisesRegex(core.CollectionError, "PR revision changed"):
                fc.collect(api, self.p, NOW)
            self.assertEqual(len(reads), 2)
            self.assertIn("/repos/example/alpha/pulls/7/files", api.calls)
        for open_only in (True, False):
            api = CollectorFixture(self.p)
            api.open_only = open_only
            kinds = {event.kind for event in fc.collect(api, self.p, NOW)[1]}
            self.assertIn("open" if open_only else "merged", kinds)

    def test_genuine_empty_distinct_from_failure(self):
        self.api.empty = True
        self.assertEqual(fc.collect(self.api, self.p, NOW)[1], [])
        self.api.failure = True
        with self.assertRaises(core.CollectionError):
            fc.collect(self.api, self.p, NOW)


class RankingTest(unittest.TestCase):
    def setUp(self):
        self.p = fixture_policy()
        self.p["focus"].update(slots=2, lookback_days=30, half_life_days=10,
                               recent_days=14, minimum_completed=1, daily_cap=12,
                               active_day_weight=0.3, open_limit=2,
                               weights={"merged": 5, "proof": 3, "release": 8, "open": 1},
                               switch_margin=0.15, confirm_days=2)
        self.eligible = {101, 102, 103}

    def rank(self, events):
        return ranking.focus_rank(self.p, self.eligible, events, NOW)

    def test_independent_score_oracle_and_decay(self):
        current = self.rank([event()])[0]["score"]
        older = self.rank([event(days=10)])[0]["score"]
        self.assertAlmostEqual(current, math.log(6) + 0.3)
        self.assertAlmostEqual(older, (math.log(6) + 0.3) / 2)

    def test_daily_cap_and_sustained_activity(self):
        burst = self.rank([event(number=i) for i in range(1, 51)])[0]["score"]
        capped = math.log(13) + 0.3
        self.assertAlmostEqual(burst, capped)
        sustained = self.rank([event(number=i + 1, days=i) for i in range(3)])[0]["score"]
        self.assertGreater(sustained, burst)

    def test_group_support_without_independent_card(self):
        result = self.rank([event(104, kind="proof"), event(101, number=2)])
        self.assertEqual([row["family"] for row in result], [101])
        self.assertAlmostEqual(result[0]["score"], math.log(9) + 0.3)
        self.assertEqual(result[0]["completed"], 2)

    def test_open_only_cannot_qualify_and_cap(self):
        opens = [event(number=i + 2, kind="open") for i in range(9)]
        self.assertEqual(self.rank(opens), [])
        result = self.rank([event()] + opens)[0]
        self.assertEqual(len(result["evidence"]), 3)
        self.assertAlmostEqual(result["score"], math.log(8) + 0.3)

    def test_duplicates_deduplicated_conflicts_rejected(self):
        a = event()
        self.assertEqual(self.rank([a, a]), self.rank([a]))
        with self.assertRaisesRegex(core.CollectionError, "conflicting activity"):
            self.rank([a, event(kind="open")])

    def test_old_and_future_not_eligible(self):
        self.assertEqual(self.rank([event(days=15), event(number=2, days=-1)]), [])
        fresh = event()
        self.assertEqual(self.rank([fresh, event(number=2, days=31)]), self.rank([fresh]))

    def test_invalid_eligible_family_rejected(self):
        with self.assertRaisesRegex(core.CollectionError, "invalid eligible family"):
            ranking.focus_rank(self.p, {105}, [], NOW)

    def test_ineligible_project_never_ranked(self):
        with self.assertRaisesRegex(core.CollectionError, "invalid activity evidence"):
            self.rank([event(105)])

    def test_ties_and_input_order(self):
        a, b = event(102), event(101)
        self.assertEqual(self.rank([a, b]), self.rank([b, a]))
        self.assertEqual([row["family"] for row in self.rank([a, b])], [101, 102])

    def test_hysteresis_and_same_day_retry(self):
        ranked = [{"family": 103, "score": 9}, {"family": 101, "score": 8},
                  {"family": 102, "score": 5}]
        previous = {"selected": [101, 102], "challenge": None, "date": "2026-12-09"}
        first = ranking.focus_select(self.p, ranked, NOW, previous)
        self.assertEqual(first["selected"], [101, 102])
        self.assertEqual(first["challenge"]["count"], 1)
        self.assertEqual(ranking.focus_select(self.p, ranked, NOW, first), first)
        later = ranking.focus_select(self.p, ranked, NOW + timedelta(days=1), first)
        self.assertEqual(later["selected"], [103, 101])
        self.assertIsNone(later["challenge"])

    def test_challenge_requires_full_prior_selection_and_resets_on_vacancy(self):
        self.p["focus"].update(slots=2, switch_margin=0.15, confirm_days=3)
        ranked = [{"family": 102, "score": 10}, {"family": 103, "score": 9},
                  {"family": 101, "score": 2}]
        prior = {"selected": [101], "challenge": {"challenger": 103, "incumbent": 101, "count": 2},
                 "date": "2026-12-09"}
        with self.assertRaisesRegex(core.CollectionError, "invalid challenge state"):
            ranking.focus_select(self.p, ranked, NOW, prior)
        prior["selected"].append(105)
        result = ranking.focus_select(self.p, ranked, NOW, prior)
        self.assertEqual(result["selected"], [102, 101])
        self.assertEqual(result["challenge"], {"challenger": 103, "incumbent": 101, "count": 1})

    def test_changed_challenger_resets_count_with_unchanged_selection(self):
        self.p["focus"].update(slots=1, switch_margin=0.15, confirm_days=3)
        prior = {"selected": [101], "challenge": {"challenger": 102, "incumbent": 101, "count": 2},
                 "date": "2026-12-09"}
        ranked = [{"family": 103, "score": 10}, {"family": 102, "score": 9},
                  {"family": 101, "score": 2}]
        result = ranking.focus_select(self.p, ranked, NOW, prior)
        self.assertEqual(result["selected"], [101])
        self.assertEqual(result["challenge"], {"challenger": 103, "incumbent": 101, "count": 1})

    def test_changed_incumbent_resets_count_with_unchanged_selection(self):
        self.p["focus"].update(slots=2, switch_margin=0.15, confirm_days=3)
        prior = {"selected": [101, 102], "challenge": {"challenger": 103, "incumbent": 102, "count": 2},
                 "date": "2026-12-09"}
        ranked = [{"family": 103, "score": 10}, {"family": 102, "score": 9},
                  {"family": 101, "score": 2}]
        result = ranking.focus_select(self.p, ranked, NOW, prior)
        self.assertEqual(result["selected"], [102, 101])
        self.assertEqual(result["challenge"], {"challenger": 103, "incumbent": 101, "count": 1})

    def test_ineligible_incumbent_replaced_immediately(self):
        ranked = [{"family": 103, "score": 2}, {"family": 102, "score": 1}]
        old = {"selected": [101, 102], "challenge": None, "date": "2026-12-09"}
        self.assertEqual(ranking.focus_select(self.p, ranked, NOW, old)["selected"], [103, 102])

    def test_margin_prevents_churn(self):
        ranked = [{"family": 101, "score": 9}, {"family": 103, "score": 5.5},
                  {"family": 102, "score": 5}]
        old = {"selected": [101, 102], "challenge": None, "date": "2026-12-09"}
        result = ranking.focus_select(self.p, ranked, NOW, old)
        self.assertEqual(result["selected"], [101, 102])
        self.assertIsNone(result["challenge"])


if __name__ == "__main__":
    unittest.main()
