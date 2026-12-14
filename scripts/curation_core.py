"""Shared curation data contracts, configuration and bounded JSON decoding."""
from datetime import datetime, timezone
import json
from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parents[1]
POLICY = ROOT / "config" / "curation.json"
SLUG = re.compile(r"[A-Za-z0-9_.-]+", re.ASCII)


class CollectionError(RuntimeError):
    """Incomplete or inconsistent source; do not publish."""


class VisibilityError(CollectionError):
    """Eligibility changed during collection; never reuse that content blindly."""


def need(condition, message):
    if not condition:
        raise CollectionError(message)


# Narrow external-data processing failures, not a catch-all for arbitrary
# programmer errors, interruption, or resource exhaustion.
DATA_ERRORS = (ValueError, TypeError, KeyError, AttributeError, OverflowError, RecursionError)


# Input format contract, not a ranking parameter or interpreter recursion limit.
# All consumed source schemas are shallow; 64 container levels allow ample
# schema evolution while bounding work before the JSON parser is entered.
MAX_JSON_DEPTH = 64


def check_json_depth(text):
    """Linear, string-aware container scan; json.loads owns syntax validation."""
    depth = 0
    in_string = escaped = False
    for char in text:
        if in_string:
            if escaped:
                escaped = False
            elif char == "\\":
                escaped = True
            elif char == '"':
                in_string = False
        elif char == '"':
            in_string = True
        elif char in "[{":
            depth += 1
            if depth > MAX_JSON_DEPTH:
                raise ValueError("JSON nesting limit exceeded")
        elif char in "]}":
            depth -= 1
            if depth < 0:
                raise ValueError("unmatched JSON container")


# Bound each blocking buffered read independently of the configured total cap.
READ_BLOCK_BYTES = 64 * 1024


def read_at_most(stream, size):
    """Read up to size bytes from a blocking buffered file or HTTP response."""
    data = bytearray()
    while len(data) < size:
        requested = min(READ_BLOCK_BYTES, size - len(data))
        block = stream.read(requested)
        data.extend(block)
        # Buffered blocking read(n) returns fewer than n bytes at EOF.
        if len(block) < requested:
            break
    return bytes(data)


def read_bounded_file(path, limit, context):
    """Bound actual bytes read rather than relying only on a prior stat."""
    need(bounded_byte_limit(limit) and path.is_file() and not path.is_symlink(),
         "invalid " + context + " file")
    with path.open("rb") as stream:
        data = read_at_most(stream, limit + 1)
    need(len(data) <= limit, context + " size exceeded")
    return data


def decode_json(raw, context, *, reject_duplicate_members=False):
    def unique_object(pairs):
        result = {}
        for key, value in pairs:
            if key in result:
                raise ValueError("duplicate JSON member")
            result[key] = value
        return result
    try:
        # Public network JSON and stored files use UTF-8. Retain optional
        # UTF-8 BOM handling for bytes; never guess an alternate wire encoding.
        text = raw.decode("utf-8-sig") if isinstance(raw, bytes) else raw
        check_json_depth(text)
        return json.loads(text, object_pairs_hook=unique_object if reject_duplicate_members else None)
    except (ValueError, UnicodeError, RecursionError):
        raise CollectionError("invalid " + context + " JSON") from None


def utc(value):
    try:
        normalized = value.replace("Z", "+00:00")
        result = datetime.fromisoformat(normalized)
        need(result.tzinfo is not None, "timezone required")
        # fromisoformat can normalize overflowing offset minutes/seconds.
        # Check the original components rather than the resulting timedelta.
        need(re.search(r"[+-](?:[01][0-9]|2[0-3])(?::?[0-5][0-9]){0,2}(?:[.,][0-9]+)?$",
                       normalized) is not None, "invalid timestamp")
        return result.astimezone(timezone.utc)
    except (AttributeError, ValueError, TypeError, OverflowError) as exc:
        raise CollectionError("invalid timestamp") from exc


def positive(value):
    return type(value) is int and value > 0


# Conservative portable socket timeout ceiling: signed 32-bit milliseconds.
MAX_SOCKET_TIMEOUT_SECONDS = (2**31 - 1) // 1000


def bounded_byte_limit(value):
    """Reserve one representable byte for oversize detection."""
    return positive(value) and value < sys.maxsize


# Policy is a small, local JSON document, independent of network byte limits.
MAX_POLICY_BYTES = 1024 * 1024


def policy_load(path=POLICY):
    try:
        p = decode_json(read_bounded_file(Path(path), MAX_POLICY_BYTES, "policy"), "policy",
                        reject_duplicate_members=True)
    except OSError:
        raise CollectionError("invalid policy file") from None
    need(isinstance(p, dict) and type(p.get("schema")) is int and p["schema"] == 1 and
         isinstance(p.get("owner"), str) and SLUG.fullmatch(p["owner"]) and
         p["owner"] not in {".", ".."}, "unsupported policy")
    f, c = p.get("focus"), p.get("collection")
    need(isinstance(f, dict) and isinstance(c, dict), "invalid policy sections")
    for key in ("slots", "lookback_days", "half_life_days", "recent_days",
                "minimum_completed", "daily_cap", "open_limit", "confirm_days"):
        need(positive(f.get(key)), "invalid focus setting: " + key)
    need(f["recent_days"] <= f["lookback_days"], "invalid recency window")
    need(type(f.get("switch_margin")) in (int, float) and
         type(f.get("active_day_weight")) in (int, float) and
         0 <= f["switch_margin"] < 1 and 0 <= f["active_day_weight"] <= 1,
         "invalid ranking margin")
    need(isinstance(f.get("weights"), dict) and
         set(f["weights"]) == {"merged", "proof", "release", "open"} and
         all(positive(v) for v in f["weights"].values()), "invalid activity weights")
    # log1p converts capped activity to a finite float; reject unsupported policy
    # values before collection rather than leaking an OverflowError from scoring.
    need(f["daily_cap"] <= sys.float_info.max and
         all(v <= sys.float_info.max for v in f["weights"].values()),
         "focus scoring setting out of range")
    for key in ("page_size", "max_pages", "max_search_results", "max_pr_files",
                "timeout_seconds", "max_response_bytes", "max_retries",
                "max_rate_wait_seconds", "secondary_backoff_seconds", "max_pr_file_pages",
                "max_history_queries"):
        need(positive(c.get(key)), "invalid collection setting: " + key)
    need(c["timeout_seconds"] <= MAX_SOCKET_TIMEOUT_SECONDS, "invalid collection socket timeout")
    need(bounded_byte_limit(c["max_response_bytes"]), "invalid collection byte limit")
    need(c["page_size"] <= 100 and c["max_search_results"] <= 1000 and
         c["max_pr_files"] <= 3000 and c["max_history_queries"] <= 128,
         "GitHub pagination bounds exceeded")
    need(c["max_pr_file_pages"] > c["max_pr_files"] // c["page_size"],
         "PR-file pagination budget too small")
    need(c["max_pages"] * c["page_size"] >= c["max_search_results"],
         "search pagination budget too small")
    classification = p.get("classification")
    required_rules = {"noise_title", "proof_title", "proof_noise_title", "product_path",
                      "proof_path", "excluded_path", "support_path"}
    need(isinstance(classification, dict) and required_rules <= classification.keys(),
         "missing Focus classification rules")
    for pattern in classification.values():
        need(isinstance(pattern, str), "invalid Focus classification pattern")
        try:
            re.compile(pattern, re.IGNORECASE)
        except (re.error, OverflowError, RecursionError):
            raise CollectionError("invalid Focus classification pattern") from None
    rows = p.get("projects")
    need(isinstance(rows, list), "invalid project catalogue")
    for row in rows:
        need(isinstance(row, dict) and positive(row.get("id")) and positive(row.get("family")) and
             isinstance(row.get("name"), str) and SLUG.fullmatch(row["name"]) and
             row["name"] not in {".", ".."} and type(row.get("focus")) is bool and
             row.get("role") in ("product", "support"), "invalid project catalogue")
    ids = {row["id"]: row for row in rows}
    need(len(ids) == len(rows) and
         len({row["name"].casefold() for row in rows}) == len(rows),
         "duplicate project identity")
    for row in rows:
        parent = ids.get(row["family"])
        need(parent and parent["role"] == "product" and parent["family"] == parent["id"],
             "invalid family parent")
        need((row["role"] == "product") == (row["id"] == row["family"]),
             "invalid project role")
    return p
