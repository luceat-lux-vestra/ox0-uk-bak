"""Build a fresh public snapshot and static HTML preview. No publication."""
from contextlib import contextmanager
from datetime import datetime, timedelta, timezone
from hashlib import sha256
from html import escape
from html.parser import HTMLParser
import argparse
import ctypes
import errno
import json
import os
from pathlib import Path
import re
import shutil
import sys
import tempfile
from urllib.parse import unquote
import xml.etree.ElementTree as ET

import advanced_curation as ac
import contribution_source as contributions
import portfolio_source as portfolio
import publication_source as publications
import public_source as publics
import repository_source as repositories
import curation_core as core
import github_source as gh
import curation_rank as ranking
import focus_curation as fc
import validate_site as vs

ROOT = core.ROOT
TEMPLATE = ROOT / "templates" / "index.html"
SCHEMA = 1
SECTIONS = ("focus", "featured", "latest", "notable")
SECTION_ERRORS = (core.CollectionError, ET.ParseError) + core.DATA_ERRORS


def snapshot_policy(p):
    cfg = p["snapshot"]
    core.need(set(cfg) == {"state_max_age_days", "render_max_age_hours"} and
            all(core.positive(v) for v in cfg.values()), "invalid snapshot policy")
    try:
        timedelta(days=cfg["state_max_age_days"])
        timedelta(hours=cfg["render_max_age_hours"])
    except OverflowError:
        raise core.CollectionError("invalid snapshot policy: age limit out of range") from None
    return cfg


def digest(value):
    return sha256(json.dumps(value, sort_keys=True, separators=(",", ":"),
                             ensure_ascii=True, allow_nan=False).encode()).hexdigest()


def catalogue(p):
    return {row["id"]: row for row in p["projects"] if row["role"] == "product"}


def plain(value, p, *, section="publications"):
    limit = p["advanced"][section]["max_title_chars"]
    core.need(publics.editorial_text_allowed(value, limit),
            "invalid public display text")
    return value


def display_title(value, host):
    # Source behavior follows the configured origin, not its display name.
    # Quartz publishes slugs as RSS titles. Preserve words without invention.
    if host in {"ek.ox0.uk", "r2a.ox0.uk"} and re.fullmatch(r"[a-z0-9]+(?:-[a-z0-9]+)+", value):
        words = value.replace("-", " ")
        return words[0].upper() + words[1:]
    return value


def project_card(p, identity, section):
    row = catalogue(p).get(identity)
    core.need(row and row[section], "project is not eligible for section")
    limits = p["advanced"]["portfolio"]
    core.need(publics.editorial_text_allowed(row["display_name"], limits["max_name_chars"]) and
              publics.editorial_text_allowed(row["description"], limits["max_description_chars"]),
              "invalid public display text")
    return {"id": identity, "name": row["display_name"],
            "description": row["description"],
            "url": "https://github.com/" + p["owner"] + "/" + row["name"]}


def focus_cards(p, ranked, selection):
    by_id = {row["family"]: row for row in ranked}
    result = []
    for identity in selection["selected"]:
        row = by_id[identity]
        core.need(core.positive(row["completed"]) and core.positive(row["active_days"]),
                "invalid completed activity evidence")
        result.append({**project_card(p, identity, "focus"),
                       "completed": row["completed"], "active_days": row["active_days"]})
    return result


def featured_cards(p, rows):
    result = []
    for row in rows:
        channels = []
        if row["stable_release"]:
            channels.append("GitHub Release")
        if row.get("marketplace"):
            channels.append("JetBrains Marketplace")
        result.append({**project_card(p, row["id"], "featured"),
                       "channels": channels})
    return result


def latest_cards(p, rows):
    sources = {source["name"]: source["host"] for source in p["advanced"]["publications"]["sources"]}
    return [{"source": row["source"], "title": display_title(row["title"], sources[row["source"]]),
             "url": row["url"], "language": row["language"],
             "published": row["published"], "date_source": row["date_source"],
             "url_evidence": row["url_evidence"]} for row in rows]


def validate_latest_origin(p, rows, now):
    validate_section(p, "latest", latest_cards(p, rows), now, None)


def notable_cards(rows):
    return [{"repo": row["repo"], "number": row["number"], "kind": row["kind"],
             "title": row["title"], "url": row["url"],
             "created": row["created"], "outcome_at": row.get("outcome_at"),
             "fix_url": (row.get("fix") or {}).get("fix_url")} for row in rows]


def content_digest(sections, unavailable=(), partial_latest=()):
    if partial_latest:
        return digest({"sections": sections, "unavailable": list(unavailable),
                       "partial_latest": list(partial_latest)})
    return digest({"sections": sections, "unavailable": list(unavailable)}) if unavailable else digest(sections)


def incomplete(snapshot):
    return bool(snapshot.get("unavailable") or snapshot.get("partial_latest"))


def recheck_projects(api, p, families, featured, focus_coverage=None):
    """Confirm selected project identities/eligibility at the end of collection."""
    families = set(families)
    selected = {row["id"] for row in featured}
    for row in p["projects"]:
        if row["id"] in selected or (row["focus"] and row["family"] in families):
            state = fc.metadata(api, p, row)
            if row["id"] in selected or row["role"] == "product" or focus_coverage is None:
                if not state[0]:
                    raise core.VisibilityError("selected project no longer eligible")
            if focus_coverage is not None and row["focus"] and row["family"] in families:
                initial = focus_coverage.get(str(row["id"]))
                if (not isinstance(initial, dict) or type(initial.get("eligible")) is not bool or
                        state != (initial["eligible"], initial.get("default_branch"))):
                    raise core.VisibilityError("selected Focus member eligibility changed")


def section_error_diagnostic(error):
    """Expose only normalized GitHub fields; never stringify external errors."""
    label = type(error).__name__
    cause, seen = error, set()
    while cause is not None and id(cause) not in seen:
        seen.add(id(cause))
        if isinstance(cause, gh.GitHubHTTPError):
            label += (f":status={cause.status} category={cause.category} resource={cause.resource}"
                      f" remaining={cause.remaining} reset={cause.reset} retry_after={cause.retry_after}")
            break
        cause = cause.__cause__
    return label


def collect(p, api, client, now, previous=None, *, isolate=False, publication_deadline=None):
    # Preview is strict; production can emit only fully collected fresh sections.
    sections = {name: [] for name in SECTIONS}
    coverage, errors = {}, {}
    release_evidence = repositories.ReleaseEvidence(api)
    selection = {"selected": [], "challenge": None, "date": now.date().isoformat()}

    def attempt(name, operation):
        nonlocal selection
        try:
            operation()
            validate_section(p, name, sections[name], now, selection)
        except SECTION_ERRORS as exc:
            # A section is complete only after projection AND validation.
            # Unexpected data-shape/decoder errors are unavailable, not empty
            # success; strict preview still raises, and degraded CI still fails.
            if not isolate:
                raise
            errors[name] = exc
            sections[name] = []
            coverage.pop(name, None)
            if name == "focus":
                # Do not share observations from an incomplete Focus section.
                release_evidence.clear()
                selection = {"selected": [], "challenge": None, "date": now.date().isoformat()}

    def focus():
        nonlocal selection
        eligible, events, report = fc.collect(api, p, now, release_evidence)
        ranked = ranking.focus_rank(p, eligible, events, now)
        chosen = ranking.focus_select(p, ranked, now, previous)
        cards = focus_cards(p, ranked, chosen)
        selection, sections["focus"], coverage["focus"] = chosen, cards, report

    def featured():
        rows = portfolio.collect_featured(api, p, now, selection["selected"], client, release_evidence)
        sections["featured"] = featured_cards(p, rows)

    def latest():
        def validate_origin(rows):
            validate_latest_origin(p, rows, now)

        rows, report = publications.collect_latest(client, p, now, api, isolate, validate_origin,
                                                   deadline=publication_deadline)
        sections["latest"], coverage["latest"] = latest_cards(p, rows), report

    def notable():
        rows, report = contributions.collect_impact(api, p, now)
        sections["notable"], coverage["notable"] = notable_cards(rows), report

    attempt("focus", focus)
    attempt("featured", featured)
    attempt("latest", latest)
    attempt("notable", notable)

    # All selected projects share a visibility boundary. Recheck after every
    # collector, even when collection succeeded; strict previews fail closed.
    project_names = ("focus", "featured")
    failure = next((errors[name] for name in project_names
                    if isinstance(errors.get(name), core.VisibilityError)), None)
    if failure is None:
        try:
            recheck_projects(api, p, selection["selected"], sections["featured"], coverage.get("focus"))
        except SECTION_ERRORS as exc:
            # Unconfirmed final eligibility is a visibility failure, so stale
            # retained project evidence cannot bypass the final gate either.
            failure = core.VisibilityError("final selected project eligibility not confirmed")
            failure.__cause__ = exc
    if failure is not None:
        if not isolate:
            raise failure
        for name in project_names:
            errors[name] = failure

    unavailable = [name for name in SECTIONS if name in errors]
    if unavailable:
        for name in unavailable:
            sections[name] = []
            coverage.pop(name, None)
            print("CURATION_SECTION_ERROR=" + name + ":" + section_error_diagnostic(errors[name]))
        if "focus" in errors:
            selection = {"selected": [], "challenge": None, "date": now.date().isoformat()}
        if len(unavailable) == len(SECTIONS):
            # Existing all-source failure policy decides retention or safe shell.
            if any(isinstance(exc, core.VisibilityError) for exc in errors.values()):
                raise core.VisibilityError("section visibility not confirmed")
            raise core.CollectionError("no section completed")
    partial_latest = [
        source["name"] for source in p["advanced"]["publications"]["sources"]
        if coverage.get("latest", {}).get(source["name"], {}).get("status") == "unavailable"
    ]
    if partial_latest:
        core.need(isolate, "strict preview requires every publication source")
        for name in partial_latest:
            print("CURATION_PUBLICATION_SOURCE_UNAVAILABLE=" +
                  name.encode("ascii", errors="backslashreplace").decode("ascii"))
    snapshot = {"schema": SCHEMA, "policy_sha256": digest(p), "as_of": now.isoformat(),
                "selection": selection, "sections": sections,
                "content_sha256": content_digest(sections, unavailable, partial_latest)}
    if unavailable:
        snapshot["unavailable"] = unavailable
    if partial_latest:
        snapshot["partial_latest"] = partial_latest
    validate_snapshot(p, snapshot, now)
    return snapshot, coverage


def keys(row, expected):
    core.need(isinstance(row, dict) and set(row) == set(expected.split()),
            "unexpected snapshot fields")


def validate_selection(p, selection, now):
    keys(selection, "selected challenge date")
    ids = selection["selected"]
    allowed = {i for i, row in catalogue(p).items() if row["focus"]}
    core.need(isinstance(ids, list) and all(type(x) is int and x in allowed for x in ids)
            and len(set(ids)) == len(ids) <= p["focus"]["slots"], "invalid selection IDs")
    date = selection["date"]
    core.need(isinstance(date, str) and date == now.date().isoformat(), "invalid selection date")
    challenge = selection["challenge"]
    if challenge is not None:
        keys(challenge, "challenger incumbent count")
        core.need(len(ids) == p["focus"]["slots"] and
                type(challenge["challenger"]) is int and challenge["challenger"] in allowed - set(ids)
                and type(challenge["incumbent"]) is int and challenge["incumbent"] in ids
                and core.positive(challenge["count"]) and challenge["count"] < p["focus"]["confirm_days"],
                "invalid challenger")


def validate_section(p, section, rows, stamp, selection):
    limits = {"focus": p["focus"]["slots"], "featured": p["advanced"]["portfolio"]["slots"],
              "latest": p["advanced"]["publications"]["max_items"],
              "notable": sum(p["advanced"]["impact"][k] for k in ("report_slots", "outcome_slots"))}
    core.need(isinstance(rows, list) and len(rows) <= limits[section], "section size invalid")
    seen = set()
    for row in rows:
        core.need(isinstance(row, dict) and isinstance(row.get("url"), str) and
                row["url"] not in seen, "invalid or duplicate card")
        seen.add(row["url"])
    # Same operations-host policy as the final Site parser; check serialized
    # card text and decoded navigation attributes before committing the section.
    for row in rows:
        for value in row.values():
            if isinstance(value, str):
                core.need(vs.public_text_allowed(value), "operations host in public card")
                core.need(vs.public_characters_allowed(value), "invalid public display text")
        for key in ("url", "fix_url"):
            if isinstance(row.get(key), str):
                core.need(vs.public_text_allowed(unquote(row[key])), "operations host in public card URL")
    if section in ("focus", "featured"):
        for row in rows:
            keys(row, "id name description url " + ("completed active_days" if section == "focus" else "channels"))
            core.need(type(row["id"]) is int, "invalid project ID")
            expected = project_card(p, row["id"], section)
            core.need(all(row[k] == v for k, v in expected.items()), "project projection mismatch")
            if section == "focus":
                core.need(core.positive(row["completed"]) and core.positive(row["active_days"]) and
                        row["active_days"] <= p["focus"]["lookback_days"] + 1 and
                        row["active_days"] <= row["completed"], "invalid focus counts")
            else:
                core.need(row["channels"] in (["GitHub Release"], ["JetBrains Marketplace"],
                                            ["GitHub Release", "JetBrains Marketplace"]), "invalid channel")
                if "JetBrains Marketplace" in row["channels"]:
                    core.need(catalogue(p)[row["id"]].get("marketplace_id"), "unconfigured channel")
    if section == "focus":
        validate_selection(p, selection, stamp)
        core.need([r["id"] for r in rows] == selection["selected"],
                "focus selection mismatch")
    if section == "latest":
        sources = {row["name"]: row for row in p["advanced"]["publications"]["sources"]}
        used = set()
        for row in rows:
            keys(row, "source title url language published date_source url_evidence")
            source = sources.get(row["source"])
            core.need(source and row["source"] not in used and publics.public_url(row["url"], source["host"]),
                    "invalid publication source")
            core.need(publications.date_authority_allowed(source), "invalid publication date authority")
            used.add(row["source"])
            plain(row["source"], p)
            plain(row["title"], p)
            core.need(publics.publication_language(row["language"], source["allowed_languages"]),
                    "invalid publication language")
            core.need(row["url_evidence"] == "canonical" or (
                    source["url_authority"] == "canonical_or_og_sitemap" and
                    row["url_evidence"] == "og_url_and_public_sitemap"), "invalid URL evidence")
            if row["published"] is None:
                core.need(source["date_authority"] == "page_or_feed_order" and
                        row["date_source"] == "feed_order_only", "unverified date policy")
            else:
                core.need(core.utc(row["published"]) <= stamp and
                        (row["date_source"] == "page_publication_metadata" or
                         (source["date_authority"] == "feed" and
                          row["date_source"] == "publisher_rss_pubdate")), "invalid publication date")
    if section == "notable":
        repos, outcomes, reports = set(), 0, 0
        for row in rows:
            keys(row, "repo number kind title url created outcome_at fix_url")
            repo = row["repo"]
            core.need(isinstance(repo, str) and repositories.REPO.fullmatch(repo) and
                    all(x not in {".", ".."} for x in repo.split("/")) and
                    repo.split("/")[0].casefold() != p["owner"].casefold() and
                    repo.casefold() not in repos and core.positive(row["number"]),
                    "invalid upstream identity")
            repos.add(repo.casefold())
            plain(row["title"], p, section="impact")
            kind = row["kind"]
            core.need(kind in {"report", "upstream_fix", "merged_pr"}, "invalid contribution kind")
            base = "https://github.com/" + repo
            core.need(row["url"] == base + ("/pull/" if kind == "merged_pr" else "/issues/") +
                    str(row["number"]), "invalid upstream URL")
            created = core.utc(row["created"])
            core.need(created <= stamp, "future contribution")
            if kind == "report":
                reports += 1
                core.need(row["fix_url"] is None and row["outcome_at"] is None, "invalid report outcome")
            else:
                outcomes += 1
                core.need(created <= core.utc(row["outcome_at"]) <= stamp, "invalid outcome date")
                if kind == "upstream_fix":
                    core.need(isinstance(row["fix_url"], str) and
                            re.fullmatch(re.escape(base) + r"/pull/[1-9][0-9]*", row["fix_url"]),
                            "invalid upstream fix link")
                else:
                    core.need(row["fix_url"] is None, "invalid authored PR fix link")
        impact = p["advanced"]["impact"]
        core.need(outcomes <= impact["outcome_slots"] and reports <= impact["report_slots"],
                "contribution slot mismatch")


def validate_snapshot(p, snapshot, now):
    snapshot_policy(p)
    keys(snapshot, "schema policy_sha256 as_of selection sections content_sha256" +
         (" unavailable" if "unavailable" in snapshot else "") +
         (" partial_latest" if "partial_latest" in snapshot else ""))
    core.need(type(snapshot["schema"]) is int and snapshot["schema"] == SCHEMA and
            snapshot["policy_sha256"] == digest(p), "snapshot schema or policy mismatch")
    stamp = core.utc(snapshot["as_of"])
    core.need(stamp <= now, "future snapshot")
    validate_selection(p, snapshot["selection"], stamp)
    sections = snapshot["sections"]
    keys(sections, "focus featured latest notable")
    unavailable = snapshot.get("unavailable", [])
    core.need(isinstance(unavailable, list) and unavailable == [name for name in SECTIONS if name in unavailable]
            and ("unavailable" not in snapshot or 0 < len(unavailable) < len(SECTIONS))
            and all(sections[name] == [] for name in unavailable), "invalid unavailable sections")
    if "focus" in unavailable:
        core.need(snapshot["selection"]["challenge"] is None, "unavailable focus challenge")
    for section in SECTIONS:
        validate_section(p, section, sections[section], stamp, snapshot["selection"])
    partial = snapshot.get("partial_latest", [])
    names = [source["name"] for source in p["advanced"]["publications"]["sources"]]
    core.need(isinstance(partial, list) and partial == [name for name in names if name in partial]
            and ("partial_latest" not in snapshot or 0 < len(partial) < len(names))
            and (not partial or "latest" not in unavailable)
            and all(row["source"] not in partial for row in sections["latest"]),
            "invalid unavailable publication sources")
    core.need(snapshot["content_sha256"] == content_digest(sections, unavailable, partial),
            "snapshot content digest mismatch")


def previous_selection(p, previous, now):
    if previous is None:
        return None
    # A different schema/policy deliberately resets selection state. Never use
    # previous data as publication authority or use old rows as fresh evidence.
    core.need(isinstance(previous, dict), "invalid previous snapshot")
    if type(previous.get("schema")) is not int:
        raise core.CollectionError("invalid previous snapshot schema")
    if previous["schema"] != SCHEMA or previous.get("policy_sha256") != digest(p):
        return None
    validate_snapshot(p, previous, now)
    if incomplete(previous):
        return None
    if now - core.utc(previous["as_of"]) > timedelta(days=p["snapshot"]["state_max_age_days"]):
        return None
    return previous["selection"]


def e(value):
    return escape(str(value), quote=True)


def empty():
    return '<p class="curation-empty">No qualifying public items at the latest refresh.</p>'


def unavailable_message():
    return '<p class="curation-empty">Automatic updates are temporarily unavailable.</p>'


class TemplateMarkers(HTMLParser):
    """Check slots in the explicit, static site template, not arbitrary HTML."""
    VOID = frozenset({"area", "base", "br", "col", "embed", "hr", "img", "input",
                      "link", "meta", "param", "source", "track", "wbr"})
    SLOTS = {"FOCUS": ("focus-title", "focus-grid"),
             "FEATURED": ("projects-title", "project-grid"),
             "LATEST": ("updates-title", "update-list"),
             "NOTABLE": ("notable-title", "update-list")}

    def __init__(self, template):
        super().__init__(convert_charrefs=True)
        self.template = template
        self.line_offsets = [0]
        self.line_offsets.extend(match.end() for match in re.finditer("\n", template))
        self.stack = []
        self.positions = {}
        self.heading_sections = {}
        self.heading_text = set()
        self.active_heading = None
        self.slot_sections = {}

    def foreign_content(self):
        # Support balanced SVG/MathML decorations outside the card slots.
        # HTML integration points use the ordinary HTML element rules.
        for tag, attrs in reversed(self.stack):
            if tag in {"foreignobject", "desc", "title", "mi", "mo", "mn", "ms", "mtext"}:
                return False
            if tag == "annotation-xml" and (attrs.get("encoding") or "").lower() in {
                    "text/html", "application/xhtml+xml"}:
                return False
            if tag in {"svg", "math"}:
                return True
        return False

    def require_no_foreign_breakout(self, tag, attrs):
        if self.foreign_content():
            core.need(tag not in publications.PageMeta.FOREIGN_BREAKOUT and
                      not (tag == "font" and any(key in {"color", "face", "size"}
                                                for key, _ in attrs)),
                      "template marker structure: foreign content breakout")

    def handle_starttag(self, tag, attrs):
        self.require_no_foreign_breakout(tag, attrs)
        if tag == "h2":
            heading = dict(attrs).get("id")
            if heading in {value[0] for value in self.SLOTS.values()}:
                section = next((owner for name, owner in reversed(self.stack)
                                if name == "section"), None)
                core.need(section is not None and heading not in self.heading_sections and
                          not self.foreign_content() and
                          all(name not in {"template", "noscript", "textarea", "svg", "math", "details", "dialog"}
                              and not ({"hidden", "inert", "popover", "style"} & owner.keys())
                              and (owner.get("aria-hidden") or "").strip().lower() != "true"
                              for name, owner in self.stack + [(tag, dict(attrs))]),
                          "template marker accessible heading")
                self.heading_sections[heading] = section
                # The authored template uses ordinary visible heading text;
                # alternate ARIA naming and roles are outside this contract.
                core.need(not ({"aria-label", "aria-labelledby", "role"} & dict(attrs).keys()),
                          "template marker accessible heading")
                self.active_heading = (heading, len(self.stack))
        if tag not in self.VOID or self.foreign_content():
            self.stack.append((tag, dict(attrs)))

    def handle_startendtag(self, tag, attrs):
        self.require_no_foreign_breakout(tag, attrs)
        core.need(tag in self.VOID or tag in {"svg", "math"} or self.foreign_content(),
                  "template marker structure: non-void self-closing tag")

    def handle_data(self, data):
        if self.active_heading is None or not data.strip():
            return
        heading, depth = self.active_heading
        # Ordinary text and visible inline formatting only.
        if all(tag in {"h2", "span", "em", "strong", "b", "i", "small", "mark", "code",
                       "abbr", "bdi", "bdo", "cite", "data", "dfn", "kbd", "q", "s",
                       "samp", "sub", "sup", "time", "u", "var"}
               and not ({"hidden", "inert", "popover", "style", "aria-label",
                         "aria-labelledby", "role"} & attrs.keys())
               and (attrs.get("aria-hidden") or "").strip().lower() != "true"
               for tag, attrs in self.stack[depth:]):
            self.heading_text.add(heading)

    def handle_endtag(self, tag):
        core.need(bool(self.stack) and self.stack[-1][0] == tag,
                  "template marker structure: unbalanced element")
        self.stack.pop()
        if self.active_heading is not None and len(self.stack) == self.active_heading[1]:
            self.active_heading = None

    def handle_comment(self, data):
        if not data.startswith(" CURATION:"):
            return
        name = data.removeprefix(" CURATION:").removesuffix(" ")
        core.need(name in self.SLOTS and name not in self.positions, "template marker mismatch")
        line, column = self.getpos()
        start = self.line_offsets[line - 1] + column
        marker = "<!-- CURATION:" + name + " -->"
        core.need(self.template.startswith(marker, start), "template marker spelling mismatch")
        tags = [tag for tag, _ in self.stack]
        heading, grid = self.SLOTS[name]
        # Each slot is a direct child of the known section's card container.
        # An explicit ancestry contract rejects inert, raw-text, foreign and
        # context-changing wrappers instead of attempting browser tree repair.
        core.need(tags == ["html", "body", "main", "div",
                          "aside" if name == "LATEST" else "div", "section", "div"],
                  "template marker outside active section")
        core.need(self.stack[-2][1].get("aria-labelledby") == heading and
                  grid in (self.stack[-1][1].get("class") or "").split() and
                  all(not ({"hidden", "inert", "popover", "style"} & attrs.keys()) and
                      (attrs.get("aria-hidden") or "").strip().lower() != "true"
                      for _, attrs in self.stack),
                  "template marker outside active section")
        self.slot_sections[name] = self.stack[-2][1]
        self.positions[name] = (start, start + len(marker))


def validate_template_markers(template):
    parser = TemplateMarkers(template)
    parser.feed(template)
    parser.close()
    core.need(not parser.stack and set(parser.positions) == set(parser.SLOTS),
              "template marker mismatch")
    core.need(all(parser.heading_sections.get(heading) is parser.slot_sections[name]
                  and heading in parser.heading_text
                  for name, (heading, _) in parser.SLOTS.items()),
              "template marker accessible heading")
    return parser.positions


def render(p, snapshot, now, template):
    positions = validate_template_markers(template)
    validate_snapshot(p, snapshot, now)
    core.need(now - core.utc(snapshot["as_of"]) <= timedelta(hours=p["snapshot"]["render_max_age_hours"]),
            "snapshot too old to render")
    sections = snapshot["sections"]
    blocks = {k: [] for k in SECTIONS}
    for row in sections["focus"]:
        activity = "activity" if row["completed"] == 1 else "activities"
        day = "day" if row["active_days"] == 1 else "days"
        blocks["focus"].append(
            f'<a class="feature-card" href="{e(row["url"])}"><div class="card-icon" aria-hidden="true">◇</div>'
            f'<div><h3>{e(row["name"])}</h3> <p>{e(row["description"])}</p> '
            f'<div class="tags"><span>{row["completed"]} completed {activity}</span>'
            f'<span>{row["active_days"]} active {day}</span></div></div>'
            '<span class="arrow" aria-hidden="true">→</span></a>')
    for row in sections["featured"]:
        tags = "".join(f"<span>{e(channel)}</span>" for channel in row["channels"])
        blocks["featured"].append(
            f'<a class="project-card" href="{e(row["url"])}"><h3>{e(row["name"])} '
            f'<small aria-hidden="true">↗</small></h3> <p>{e(row["description"])}</p> '
            f'<div class="tags">{tags}</div></a>')
    sources = {source["name"]: source["host"] for source in p["advanced"]["publications"]["sources"]}
    for row in sections["latest"]:
        details = []
        if row["language"].lower().split("-")[0] == "ko":
            details.append("Article in Korean")
        if row["published"]:
            details.append(core.utc(row["published"]).date().isoformat())
        icon = {"ek.ox0.uk": "▱", "r2a.ox0.uk": "△", "blog.ox0.uk": "✎"}.get(sources[row["source"]], "•")
        blocks["latest"].append(
            f'<a class="update-item" href="{e(row["url"])}"><span class="update-icon" aria-hidden="true">{icon}</span>'
            f'<span><small>{e(row["source"])}</small> <strong>{e(row["title"])}</strong> '
            + (f'<em>{e(" · ".join(details))}</em>' if details else "") + "</span></a>")
    if snapshot.get("partial_latest"):
        if not blocks["latest"]:
            blocks["latest"].append('<p class="curation-empty">No qualifying public items from available sources.</p>')
        names = ", ".join(snapshot["partial_latest"])
        blocks["latest"].append('<p class="curation-empty">Updates temporarily unavailable: ' +
                                e(names) + '.</p>')
    labels = {"report": "Technical report", "upstream_fix": "Verified upstream fix",
              "merged_pr": "Merged contribution"}
    for row in sections["notable"]:
        # Separate anchor for fix; never nest interactive links.
        date = core.utc(row["outcome_at"] or row["created"]).date().isoformat()
        fix = (f'<a class="text-link" href="{e(row["fix_url"])}">View upstream fix ↗</a>'
               if row["fix_url"] else "")
        blocks["notable"].append(
            '<article class="update-item"><span class="update-icon" aria-hidden="true">◇</span><div>'
            f'<small>{labels[row["kind"]]} · {e(row["repo"])}</small> '
            f'<a href="{e(row["url"])}"><strong>{e(row["title"])}</strong></a> '
            f'<em>{date}</em>{fix}</div></article>')
    # Replace only the validated source spans, from right to left so the
    # original offsets remain valid regardless of generated card length.
    for name, (start, end) in sorted(positions.items(), key=lambda item: item[1][0], reverse=True):
        section = name.lower()
        marker = "<!-- CURATION:" + name + " -->"
        core.need(template.count(marker) == 1, "template marker mismatch")
        fallback = unavailable_message() if section in snapshot.get("unavailable", []) else empty()
        template = template[:start] + ("\n            ".join(blocks[section]) or fallback) + template[end:]
    core.need("<!-- CURATION:" not in template, "unexpected template marker")
    parser = vs.Site()
    parser.feed(template)
    parser.close()
    vs.require(parser.canonicals == [vs.CANONICAL] and parser.stylesheets == ["./styles.css"]
               and parser.h1 == 1 and parser.main == 1 and parser.links >= vs.REQUIRED_LINKS
               and all(x[1:] in parser.ids for x in parser.links if x.startswith("#")),
               "rendered site contract")
    vs.check_public_text("".join(parser.text), "rendered HTML text")
    core.need(vs.public_characters_allowed(template) and
            vs.public_display_allowed("".join(parser.text)), "non-English or invalid site text")
    return template


class PreviewCommitError(core.CollectionError):
    """Local output conflict or unsupported atomic commit; never source failure."""


def require_new_destination(target):
    try:
        if target.exists() or target.is_symlink():
            raise PreviewCommitError("preview destination already exists")
    except OSError as exc:
        raise PreviewCommitError("local destination check failed") from exc


def pin_output_destination(target):
    """Resolve the parent once without following the absent destination leaf."""
    require_new_destination(target)
    try:
        pinned = target.parent.resolve() / target.name
    except (OSError, RuntimeError) as exc:
        raise PreviewCommitError("local output path resolution failed") from exc
    require_new_destination(pinned)
    return pinned


def commit_directory(source, target):
    """Atomically move a sibling directory without replacing any destination."""
    # POSIX rename alone replaces an existing empty directory. The named
    # constants below are the OS ABI flags, not configurable policy.
    try:
        if os.name == "nt":
            source.rename(target)  # Windows rename fails if destination exists.
            return
        libc = ctypes.CDLL(None, use_errno=True)
        if sys.platform.startswith("linux"):
            at_fdcwd, rename_noreplace = -100, 1
            rename = libc.renameat2
            rename.argtypes = (ctypes.c_int, ctypes.c_char_p, ctypes.c_int,
                               ctypes.c_char_p, ctypes.c_uint)
            args = (at_fdcwd, os.fsencode(source), at_fdcwd, os.fsencode(target), rename_noreplace)
        elif sys.platform == "darwin":
            rename_excl = 4
            rename = libc.renamex_np
            rename.argtypes = (ctypes.c_char_p, ctypes.c_char_p, ctypes.c_uint)
            args = (os.fsencode(source), os.fsencode(target), rename_excl)
        else:
            raise PreviewCommitError("atomic no-replace directory commit unsupported")
        rename.restype = ctypes.c_int
        if rename(*args) != 0:
            error = ctypes.get_errno()
            raise OSError(error, os.strerror(error))
    except (OSError, AttributeError) as exc:
        raise PreviewCommitError("atomic no-replace directory commit failed") from exc


def ensure_private_parents(path):
    """Create missing private parents in the synchronous, single-threaded CLI."""
    missing = []
    while not path.is_dir():
        missing.append(path)
        parent = path.parent
        if parent == path:
            break
        path = parent
    for directory in reversed(missing):
        # Set owner permissions at creation, not through a later pathname
        # lookup that could follow a replacement symlink. The preview/refresh
        # CLI performs directory setup synchronously, without other threads.
        mask = os.umask(0o077) if os.name == "posix" else None
        try:
            try:
                directory.mkdir(mode=0o700)
            except FileExistsError:
                if not directory.is_dir():
                    raise
        finally:
            if mask is not None:
                os.umask(mask)


def make_public_directory(path, *, parents=False):
    if parents:
        ensure_private_parents(path.parent)
    path.mkdir(mode=0o700)
    if os.name == "posix":
        # The owning process must be able to populate, validate and remove
        # this private tree regardless of the caller's restrictive umask.
        path.chmod(0o700)


def private_file(path):
    if os.name == "posix":
        path.chmod(0o600)


def write_staged_file(path, data):
    path.write_bytes(data)
    private_file(path)


def copy_staged_file(source, target):
    shutil.copyfile(source, target)
    private_file(target)


def remove_staging(path, **kwargs):
    """After identity verification, remove an empty tree without opening it."""
    try:
        os.rmdir(path, **kwargs)
    except OSError as exc:
        if exc.errno not in (errno.ENOTEMPTY, errno.EEXIST):
            raise
        shutil.rmtree(path, **kwargs)


@contextmanager
def staged_directory(target):
    """Build privately; commit only on successful exit, clean up on failure."""
    require_new_destination(target)
    try:
        ensure_private_parents(target.parent)
        # Pin the parent, not the destination leaf (which must not exist).
        parent = target.parent.resolve(strict=True)
        target = parent / target.name
        require_new_destination(target)
        parent_fd = None
        try:
            # On POSIX, keep the owning directory open for failure cleanup even
            # if its original pathname is moved or replaced.
            if os.name == "posix" and hasattr(os, "O_DIRECTORY"):
                access = getattr(os, "O_PATH", os.O_RDONLY) if sys.platform.startswith("linux") else os.O_RDONLY
                parent_fd = os.open(parent, access | os.O_DIRECTORY)
            # Linux procfs exposes the opened directory as a stable Path, so
            # all staging I/O and both rename operands use the same parent.
            anchored = parent_fd is not None and sys.platform.startswith("linux")
            work_parent = Path("/proc/self/fd") / str(parent_fd) if anchored else parent
            tmp = Path(tempfile.mkdtemp(prefix=".curation-", dir=work_parent))
            try:
                identity = tmp.stat()
            except OSError:
                # No staging writes have occurred and identity is unknown. Only
                # attempt an empty-directory removal; never recurse here.
                try:
                    if parent_fd is not None:
                        os.rmdir(tmp.name, dir_fd=parent_fd)
                    else:
                        tmp.rmdir()
                except OSError:
                    pass  # Keep the original allocation/stat failure.
                raise
            committed = False
            def require_original_parent():
                if parent_fd is not None and not os.path.samestat(parent.stat(), os.fstat(parent_fd)):
                    raise PreviewCommitError("staging parent moved")
            try:
                if os.name == "posix":
                    tmp.chmod(0o700)
                yield tmp
                require_original_parent()
                commit_directory(tmp, work_parent / target.name)
                committed = True
                # A move during rename must not authorize reading an unrelated
                # artifact at the original pathname or advance observation state.
                require_original_parent()
            except BaseException:
                if committed:
                    raise
                # Linux supports the descriptor path even on Python < 3.11.
                if parent_fd is not None and sys.platform.startswith("linux"):
                    cleanup = Path("/proc/self/fd") / str(parent_fd) / tmp.name
                    if cleanup.exists() and os.path.samestat(cleanup.lstat(), identity):
                        remove_staging(cleanup)
                elif parent_fd is not None and sys.version_info >= (3, 11) and shutil.rmtree.avoids_symlink_attacks:
                    try:
                        current = os.stat(tmp.name, dir_fd=parent_fd, follow_symlinks=False)
                    except FileNotFoundError:
                        pass
                    else:
                        if os.path.samestat(current, identity):
                            remove_staging(tmp.name, dir_fd=parent_fd)
                elif tmp.exists() and os.path.samestat(tmp.lstat(), identity):
                    remove_staging(tmp)
                raise
        finally:
            if parent_fd is not None:
                os.close(parent_fd)
    except OSError as exc:
        raise PreviewCommitError("local output staging failed") from exc


def require_live_readable(p, public):
    limit = p["publication"]["max_live_file_bytes"]
    try:
        if not core.positive(limit) or any((public / name).stat().st_size > limit for name in vs.PUBLIC):
            raise PreviewCommitError("public artifact exceeds live verification size cap")
    except OSError as exc:
        raise PreviewCommitError("local public artifact size check failed") from exc


def snapshot_bytes(snapshot):
    return (json.dumps(snapshot, indent=2, sort_keys=True,
                       ensure_ascii=True, allow_nan=False) + "\n").encode("utf-8")


def empty_snapshot(p, now):
    sections = {name: [] for name in SECTIONS}
    return {"schema": SCHEMA, "policy_sha256": digest(p), "as_of": now.isoformat(),
                      "selection": {"selected": [], "challenge": None, "date": now.date().isoformat()},
                      "sections": sections, "content_sha256": content_digest(sections)}


def require_publication_byte_limits(p):
    core.need(all(core.bounded_byte_limit(p["publication"][key])
                  for key in ("max_live_file_bytes", "max_state_bytes")),
              "invalid publication byte limit")


def require_snapshot_capacity(p, now):
    require_publication_byte_limits(p)
    if len(snapshot_bytes(empty_snapshot(p, now))) > p["publication"]["max_state_bytes"]:
        raise PreviewCommitError("snapshot state size exceeded: empty snapshot cannot fit")


def build(p, api, client, now, target, previous=None, *, isolate=False, before_commit=None,
          publication_deadline=None):
    require_new_destination(target)
    snapshot_policy(p)
    require_snapshot_capacity(p, now)
    state = previous_selection(p, previous, now)
    snapshot, coverage = collect(p, api, client, now, state, isolate=isolate,
                                 publication_deadline=publication_deadline)
    try:
        html = render(p, snapshot, now, TEMPLATE.read_text(encoding="utf-8"))
    except (SystemExit, OSError, core.CollectionError, ET.ParseError) + core.DATA_ERRORS as exc:
        raise PreviewCommitError("local template/render validation failed") from exc
    # Build into a sibling temporary directory; publish the preview only after
    # the selected sections and their explicit failure status validate. Never modify
    # the source tree or previous output.
    with staged_directory(target) as tmp:
        public = tmp / "public"
        make_public_directory(public)
        write_staged_file(public / "index.html", html.encode("utf-8"))
        for name in vs.PUBLIC:
            if name != "index.html":
                copy_staged_file(ROOT / name, public / name)
        try:
            core.need({path.name for path in public.iterdir()} == set(vs.PUBLIC),
                    "unexpected preview files")
            vs.validate(public)
        except (SystemExit, core.CollectionError, ET.ParseError) + core.DATA_ERRORS as exc:
            raise PreviewCommitError("local staged artifact validation failed") from exc
        require_live_readable(p, public)
        serialized = snapshot_bytes(snapshot)
        if len(serialized) > p["publication"]["max_state_bytes"]:
            raise PreviewCommitError("snapshot state size exceeded")
        write_staged_file(tmp / "snapshot.json", serialized)
        write_staged_file(tmp / "coverage.json", (json.dumps(coverage, indent=2, sort_keys=True,
                                      ensure_ascii=True, allow_nan=False) + "\n").encode("utf-8"))
        if before_commit is not None:
            before_commit(snapshot, public)
    return snapshot


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--previous", type=Path)
    args = parser.parse_args()
    p = ac.load()
    snapshot_policy(p)
    require_publication_byte_limits(p)
    now = datetime.now(timezone.utc)
    previous = (core.decode_json(
        core.read_bounded_file(args.previous, p["publication"]["max_state_bytes"], "previous snapshot"),
        "previous snapshot") if args.previous is not None else None)
    if args.previous is not None:
        core.need(isinstance(previous, dict), "invalid previous snapshot")
    snapshot = build(p, gh.GitHub(p, os.getenv("GITHUB_TOKEN")), publics.FeedClient(p), now,
                     args.output, previous)
    print("CURATION_PREVIEW_SHA256=" + snapshot["content_sha256"])


if __name__ == "__main__":
    main()
