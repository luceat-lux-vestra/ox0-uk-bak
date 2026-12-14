"""Public Blog locale catalogue; not an article publication authority."""
import base64
import json
from pathlib import Path
import re
import subprocess
import sys
from urllib.parse import quote

import curation_core as core
import github_source as gh


# ECMAScript String.trim whitespace, matching the ox0-blog producer.
MANIFEST_TRIM = "\t\n\v\f\r \u00a0\u1680\u2000\u2001\u2002\u2003\u2004\u2005\u2006\u2007\u2008\u2009\u200a\u2028\u2029\u202f\u205f\u3000\ufeff"


def catalogue_metadata(api, policy, source, repo_meta):
    c = source["locale_catalogue"]
    repo = policy["owner"] + "/" + c["repo"]
    meta = repo_meta(api, repo, c["id"])
    if meta["fork"] or meta["archived"]:
        raise core.VisibilityError("Blog locale source ineligible")
    return meta


def collect_locales(api, policy, source, repo_meta):
    c = source["locale_catalogue"]
    repo = policy["owner"] + "/" + c["repo"]
    meta = catalogue_metadata(api, policy, source, repo_meta)
    root = "/repos/" + repo
    branch = meta.get("default_branch")
    core.need(isinstance(branch, str) and branch, "Blog default branch unavailable")
    commit = gh.get_object(api, root + "/commits/" + quote(branch, safe=""))
    sha = commit.get("sha")
    core.need(isinstance(sha, str) and re.fullmatch(r"[0-9a-f]{40}", sha),
            "Blog locale source revision unavailable")
    entries = api.get(root + "/contents/" + c["directory"], ref=sha)
    core.need(isinstance(entries, list) and len(entries) < c["max_entries"],
            "Blog locale listing unavailable or capped")
    locales, directories = {}, set()
    output_bytes = 2  # JSON object delimiters
    for entry in entries:
        core.need(isinstance(entry, dict) and entry.get("type") in
                  ("dir", "file", "symlink", "submodule"), "invalid Blog listing entry")
        if entry.get("type") != "dir":
            continue
        name = entry.get("name")
        core.need(isinstance(name, str) and bool(name) and name not in {".", ".."} and "/" not in name,
                "invalid Blog article directory")
        core.need(name not in directories, "duplicate Blog article directory")
        directories.add(name)
        obj = gh.get_object(api, root + "/contents/" + c["directory"] + "/" +
                            quote(name, safe="") + "/" + c["manifest"], ref=sha)
        core.need(obj.get("encoding") == "base64" and isinstance(obj.get("content"), str),
                "Blog manifest unavailable")
        try:
            raw = base64.b64decode("".join(obj["content"].split()), validate=True)
        except (ValueError, UnicodeError):
            raise core.CollectionError("invalid Blog manifest encoding") from None
        manifest = core.decode_json(raw, "Blog manifest", reject_duplicate_members=True)
        core.need(isinstance(manifest, dict), "invalid Blog manifest object")
        variants = manifest.get("variants")
        core.need(isinstance(variants, list), "missing Blog locale variants")
        for variant in variants:
            core.need(isinstance(variant, dict), "invalid Blog locale variant")
            slug, locale = variant.get("slug"), variant.get("locale")
            core.need(isinstance(slug, str) and isinstance(locale, str),
                      "invalid Blog locale variant")
            slug, locale = slug.strip(MANIFEST_TRIM), locale.strip(MANIFEST_TRIM)
            core.need(core.SLUG.fullmatch(slug) and slug not in {".", ".."} and locale,
                      "invalid Blog locale variant")
            core.need(slug not in locales, "duplicate Blog locale slug")
            entry_bytes = len(json.dumps(slug, ensure_ascii=True)) + 2 + len(json.dumps(locale, ensure_ascii=True))
            output_bytes += entry_bytes + (2 if locales else 0)
            core.need(output_bytes <= policy["collection"]["max_response_bytes"], "Blog locale output cap")
            locales[slug] = locale
    core.need(output_bytes <= policy["collection"]["max_response_bytes"], "Blog locale output cap")
    catalogue_metadata(api, policy, source, repo_meta)
    return locales

def collect_locales_bounded(api, policy, source, timeout, *, eligibility_only=False):
    """Run the catalogue read or final eligibility check within the origin budget."""
    # Keep the credential out of the command line and never include worker output
    # in failure diagnostics. The worker uses the same read-only catalogue code.
    limits = ("max_response_bytes", "max_retries", "timeout_seconds",
              "max_rate_wait_seconds", "secondary_backoff_seconds")
    catalogue = ("id", "repo", "directory", "manifest", "max_entries")
    worker_policy = {"owner": policy["owner"],
                     "collection": {key: policy["collection"][key] for key in limits}}
    worker_source = {"locale_catalogue": {key: source["locale_catalogue"][key]
                                         for key in catalogue}}
    payload = json.dumps({"policy": worker_policy, "source": worker_source,
                          "authorization": api.headers.get("Authorization"),
                          "eligibility_only": eligibility_only}).encode("utf-8")
    try:
        result = subprocess.run([sys.executable, str(Path(__file__).resolve())],
                                input=payload, capture_output=True, timeout=timeout, check=False)
    except subprocess.TimeoutExpired:
        raise core.CollectionError("Blog locale deadline exceeded") from None
    except OSError:
        raise core.CollectionError("Blog locale worker unavailable") from None
    if result.returncode == 3:
        raise core.VisibilityError("Blog locale source eligibility not confirmed")
    core.need(result.returncode == 0 and
              len(result.stdout) <= policy["collection"]["max_response_bytes"],
              "Blog locale worker failed")
    decoded = core.decode_json(result.stdout, "Blog locale catalogue")
    if eligibility_only:
        core.need(decoded == {}, "invalid Blog eligibility response")
    return decoded


def worker_main(stdin, stdout):
    from repository_source import repo_meta
    try:
        payload = core.decode_json(stdin.read(), "Blog locale request")
        policy = payload["policy"]
        api = gh.GitHub(policy)
        if payload["authorization"]:
            api.headers["Authorization"] = payload["authorization"]
        if payload.get("eligibility_only", False):
            catalogue_metadata(api, policy, payload["source"], repo_meta)
            locales = {}
        else:
            locales = collect_locales(api, policy, payload["source"], repo_meta)
        data = json.dumps(locales, ensure_ascii=True).encode("utf-8")
        core.need(len(data) <= policy["collection"]["max_response_bytes"], "Blog locale output cap")
    except core.VisibilityError:
        raise SystemExit(3) from None
    except (core.CollectionError, OSError) + core.DATA_ERRORS:
        raise SystemExit(2) from None
    stdout.write(data)


if __name__ == "__main__":
    worker_main(sys.stdin.buffer, sys.stdout.buffer)
