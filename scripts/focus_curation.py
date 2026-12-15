"""Public-only GitHub activity collection and deterministic Current Focus CLI.

Dry-run only. No renderer, write token, workflow, or publication side effect.
"""
from dataclasses import dataclass
from datetime import datetime, timedelta, timezone
import argparse
import json
import os
from pathlib import Path
import re
import sys
from urllib.parse import quote

from curation_core import (POLICY, CollectionError, VisibilityError, decode_json,
                           need, policy_load, positive, read_bounded_file, utc)
from github_source import API, GitHub, get_object, author_login, repository_url_matches
from curation_rank import focus_rank, focus_select, validate_previous_selection
from repository_source import ReleaseEvidence, repo_meta


@dataclass(frozen=True)
class Activity:
    repo: int
    family: int
    source: str
    number: int
    kind: str
    at: str
    url: str


def classify(title, paths, policy, role):
    c = policy["classification"]
    matches = lambda key, value: re.search(c[key], value, re.IGNORECASE) is not None
    if matches("noise_title", title):
        return None
    useful = [path for path in paths if not matches("excluded_path", path)]
    proof = {path for path in useful if matches("proof_path", path)}
    if role == "product" and any(matches("product_path", path) and path not in proof
                                 for path in useful):
        return "merged"
    if (proof or (role == "support" and any(matches("support_path", path) for path in useful))) \
            and matches("proof_title", title) and not matches("proof_noise_title", title):
        return "proof"
    return None


def ref_suffix_valid(value):
    """Validate the suffix of a literal refs/heads/ or refs/tags/ ref."""
    return (isinstance(value, str) and bool(value) and not value.endswith(".") and
            ".." not in value and "@{" not in value and
            not any(ord(c) <= 32 or ord(c) == 127 or c in "~^:?*[\\\\" for c in value) and
            all(part and not part.startswith(".") and not part.endswith(".lock")
                for part in value.split("/")))


def branch_name_valid(value):
    """Validate a literal API branch field, not a Git CLI branch shorthand."""
    return ref_suffix_valid(value)


def metadata(api, policy, row):
    # Same narrowly scoped public-read credential as the activity collector.
    # Explicit visibility and immutable identity, not anonymous transport, gate access.
    data = repo_meta(api, policy["owner"] + "/" + row["name"], row["id"])
    branch = data.get("default_branch")
    need(branch_name_valid(branch), "missing or invalid default branch")
    return (not data["archived"] and not data["fork"], branch)




def pr_identity(pr):
    base = pr.get("base")
    repo = base.get("repo") if isinstance(base, dict) else None
    identity = (pr.get("id"), pr.get("number"), repo.get("id") if isinstance(repo, dict) else None)
    need(all(positive(value) for value in identity), "PR identity mismatch")
    return identity


def pr_revision(pr):
    # The files endpoint has no revision selector. Bracket it with observations
    # of the head/base revisions and every field used for classification.
    revisions = []
    for side in ("head", "base"):
        ref = pr.get(side)
        need(isinstance(ref, dict) and isinstance(ref.get("sha"), str) and
             re.fullmatch(r"[0-9a-f]{40}", ref["sha"]) is not None and
             branch_name_valid(ref.get("ref")), "invalid PR revision")
        revisions.append((ref["sha"], ref["ref"]))
    # Preserve field presence and exact JSON scalar types: Python equality
    # otherwise equates True, 1 and 1.0 (and False, 0 and 0.0).
    fields = ("state", "merged", "draft", "created_at", "merged_at",
              "title", "changed_files", "updated_at")
    classification = tuple((key in pr, type(pr.get(key)), pr.get(key)) for key in fields)
    login = author_login(pr)
    need(login is not None, "PR identity mismatch")
    return (tuple(revisions), pr_identity(pr), login, classification)


def collect(api, policy, as_of, releases=None):
    if releases is None:
        releases = ReleaseEvidence(api)
    try:
        start = as_of - timedelta(days=policy["focus"]["lookback_days"])
    except OverflowError:
        raise CollectionError("Focus lookback window out of range") from None
    since = start.date().isoformat()
    owner = policy["owner"]
    rows = {row["id"]: row for row in policy["projects"] if row["focus"]}
    states = {identity: metadata(api, policy, row) for identity, row in rows.items()}
    eligible = {identity for identity, row in rows.items()
                if row["role"] == "product" and states[identity][0]}
    events, coverage = [], {str(identity): {"eligible": state[0], "default_branch": state[1]}
                            for identity, state in states.items()}
    for identity, row in sorted(rows.items()):
        if not states[identity][0] or row["family"] not in eligible:
            continue
        repo = owner + "/" + row["name"]
        root = "/repos/" + repo
        base = states[identity][1]
        seen = set()
        counts = {"merged_search": 0, "open_search": 0, "releases": 0, "classified": 0}
        try:
            for mode, query in (("merged", "is:merged merged:>=" + since),
                                ("open", "is:open created:>=" + since)):
                items = api.search("repo:" + repo + " is:pr is:public author:" + owner + " " + query)
                counts[mode + "_search"] = len(items)
                for item in items:
                    number = item.get("number")
                    need(positive(number) and number not in seen, "duplicate PR across queries")
                    seen.add(number)
                    need("pull_request" in item, "search returned non-PR")
                    pr = get_object(api, root + "/pulls/" + str(number))
                    need(repository_url_matches(item.get("repository_url"), repo) and
                         pr_identity(pr)[1:] == (number, identity) and
                         author_login(pr) == owner.casefold(), "PR identity mismatch")
                    stamp = pr.get("merged_at") if mode == "merged" else pr.get("created_at")
                    need(bool(stamp) and ((mode == "merged" and pr.get("state") == "closed" and
                         pr.get("merged") is True) or
                         (mode == "open" and pr.get("state") == "open" and
                          pr.get("merged") is False and "merged_at" in pr and pr["merged_at"] is None)),
                         "PR state changed during collection")
                    at = utc(stamp)
                    if mode == "merged":
                        need(utc(pr.get("created_at")) <= at, "PR merge precedes creation")
                    if not start <= at <= as_of:
                        continue
                    base_ref = pr["base"].get("ref")
                    need(branch_name_valid(base_ref), "invalid PR base ref")
                    if base_ref != base:
                        continue
                    if mode == "open":
                        need(type(pr.get("draft")) is bool, "unconfirmed PR draft state")
                        if pr["draft"]:
                            continue
                    title = pr.get("title")
                    need(isinstance(title, str), "missing PR title")
                    if re.search(policy["classification"]["noise_title"], title, re.IGNORECASE):
                        continue
                    count = pr.get("changed_files")
                    need(type(count) is int and 0 <= count <= policy["collection"]["max_pr_files"],
                         "PR file count outside supported bounds")
                    revision = pr_revision(pr)
                    files = api.pages(root + "/pulls/" + str(number) + "/files", expected=count)
                    final = get_object(api, root + "/pulls/" + str(number))
                    need(pr_revision(final) == revision, "PR revision changed during file collection")
                    paths = [file.get("filename") for file in files]
                    need(all(isinstance(path, str) and path for path in paths) and
                         len(set(paths)) == len(paths), "invalid PR file list")
                    kind = classify(title, paths, policy, row["role"])
                    if kind:
                        events.append(Activity(identity, row["family"], "pr", number,
                                               kind if mode == "merged" else "open",
                                               at.isoformat(), "https://github.com/" + repo +
                                               "/pull/" + str(number)))
                        counts["classified"] += 1
            if row["role"] == "product":
                for release in releases.get(identity, repo):
                    at = release.published
                    if start <= at <= as_of:
                        tag = release.tag
                        need(ref_suffix_valid(tag), "missing or invalid release tag")
                        events.append(Activity(identity, row["family"], "release", release.identity, "release",
                                               at.isoformat(), "https://github.com/" + repo +
                                               "/releases/tag/" + quote(tag, safe="")))
                        counts["releases"] += 1
        except VisibilityError:
            raise
        except CollectionError:
            if metadata(api, policy, row) != states[identity]:
                raise VisibilityError("repository eligibility changed during collection")
            raise
        coverage[str(identity)].update(counts)
    for identity, row in rows.items():
        if metadata(api, policy, row) != states[identity]:
            raise VisibilityError("repository eligibility changed during collection")
    return eligible, events, coverage


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--policy", type=Path, default=POLICY)
    parser.add_argument("--as-of", help="UTC observation time; defaults to now")
    parser.add_argument("--previous", type=Path, help="prior dry-run selection JSON")
    args = parser.parse_args()
    try:
        p = policy_load(args.policy)
        now = utc(args.as_of) if args.as_of is not None else datetime.now(timezone.utc)
        # The Focus diagnostic can include complete ranked evidence, so use
        # the larger configured response cap rather than the preview-state cap.
        limit = p["collection"]["max_response_bytes"]
        previous = (decode_json(read_bounded_file(args.previous, limit, "previous selection"),
                                "previous selection") if args.previous else None)
        if isinstance(previous, dict) and "selection" in previous:
            need(all(previous.get(key, []) == [] for key in ("unavailable", "partial_latest")),
                 "degraded prior snapshot")
            need(type(previous.get("schema")) is int and previous["schema"] == p["schema"],
                 "prior snapshot schema mismatch")
            observed = utc(previous.get("as_of"))
            need(observed <= now, "prior snapshot is after observation time")
            previous = previous["selection"]
            need(isinstance(previous, dict) and isinstance(previous.get("selected"), list),
                 "invalid prior selection")
            need(previous.get("date") == observed.date().isoformat(),
                 "prior selection date differs from observation date")
        if args.previous:
            need(isinstance(previous, dict) and isinstance(previous.get("selected"), list),
                 "invalid prior selection")
        validate_previous_selection(p, now, previous)
        eligible, events, coverage = collect(GitHub(p, os.getenv("GITHUB_TOKEN")), p, now)
        ranked = focus_rank(p, eligible, events, now)
        selection = focus_select(p, ranked, now, previous)
        output = json.dumps({"schema": p["schema"], "as_of": now.isoformat(),
                             "eligible_families": sorted(eligible), "coverage": coverage,
                             "ranked": ranked, "selection": selection},
                            indent=2, sort_keys=True, allow_nan=False, ensure_ascii=True)
        data = (output + "\n").encode("ascii")
        need(len(data) <= limit, "Focus diagnostic size exceeded")
        sys.stdout.buffer.write(data)
    except (CollectionError, ValueError, TypeError, KeyError, AttributeError, OSError, re.error) as exc:
        raise SystemExit("Curation dry-run failed: " + str(exc) if isinstance(exc, CollectionError)
                         else "Curation dry-run failed: invalid configuration or source data") from None


if __name__ == "__main__":
    main()
