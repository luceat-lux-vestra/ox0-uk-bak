"""RSS, sitemap and document-metadata evidence for public publications."""
from datetime import timezone
from email.utils import parsedate_to_datetime
from html import unescape
from html.entities import html5
from html_tree import HTML, HTMLTreeError, parse_html
import re
import time
from urllib.parse import unquote, urlsplit
import xml.etree.ElementTree as ET

import curation_core as core
import curation_rank as ranking
from public_source import (ArticleRepresentationError, FeedClient, english_title,
                           publication_language, public_url, utf8_label)
from repository_source import repo_meta
from blog_locale import catalogue_metadata, collect_locales, collect_locales_bounded
import github_source as gh


# Intentionally conservative subset of legacy pragma encoding declarations.
# Do not reinterpret contradictory declarations using browser precedence:
# a source must not claim an encoding incompatible with our UTF-8 parser.
META_CONTENT_TYPE = re.compile(
    r"""text/html[ \t\r\n\f]*;[ \t\r\n\f]*charset[ \t\r\n\f]*=[ \t\r\n\f]*(?:"([^"]+)"|'([^']+)'|([^ \t\r\n\f;]+))[ \t\r\n\f]*""",
    re.IGNORECASE | re.ASCII)


def compatible_meta_encoding(attrs):
    charsets = [value for key, value in attrs if key == "charset"]
    pragmas = [value for key, value in attrs if key == "http-equiv"]
    content_type = any((value or "").strip(" \t\r\n\f").lower() == "content-type"
                       for value in pragmas)
    if charsets and (len(charsets) != 1 or not utf8_label(charsets[0])):
        return False
    if content_type:
        contents = [value for key, value in attrs if key == "content"]
        if len(pragmas) != 1 or len(contents) != 1 or contents[0] is None:
            return False
        match = META_CONTENT_TYPE.fullmatch(contents[0].strip(" \t\r\n\f"))
        if not match or not utf8_label(next(value for value in match.groups() if value is not None)):
            return False
    return True


# Conservative byte-level encoding guard, independent of HTML tree metadata.
# Scan the entire already size-bounded response rather than assuming that all
# browsers stop their optional prescan after 1024 bytes.
RAW_MARKUP = re.compile(rb"<!--|</?[A-Za-z]|<[!?/]")
RAW_SPACE = b" \t\r\n\f"
RAW_UTF8_BOM = b"\xef\xbb\xbf"
# HTML-only prescan resource limit; not the XML feed parser or editorial policy.
MAX_LEADING_XML_DECLARATION_BYTES = 8192
RAW_ENCODING_FIELDS = frozenset((b"charset", b"http-equiv", b"content"))


def compatible_prescan_encoding(data):
    if data.startswith(RAW_UTF8_BOM):
        return True
    if data.startswith((b"<\0?\0x\0", b"\0<\0?\0x")):
        return False
    # HTML encoding sniffing may fall back to a leading XML declaration.
    if data.startswith(b"<?xml"):
        end = data.find(b">", 0, MAX_LEADING_XML_DECLARATION_BYTES)
        if end < 0:
            return False
        declaration = data[:end]
        # Consume complete quoted attributes in forward order. An unquoted
        # encoding-like substring inside a stylesheet href is URL data, not
        # a standalone declaration. Still check raw quoted labels inside href
        # conservatively, since the byte-level encoding sniff can see them.
        href_ranges = []
        if re.match(rb"<\?xml-stylesheet[ \t\r\n\f]", declaration):
            attributes = re.finditer(rb"""(?<![ \t\r\n\f])[ \t\r\n\f]+([A-Za-z_:][A-Za-z0-9_.:-]*)[ \t\r\n\f]*=[ \t\r\n\f]*(?:"([^"]*)"|'([^']*)')""",
                                     declaration)
            href_ranges = [attribute.span(2 if attribute.group(2) is not None else 3)
                           for attribute in attributes if attribute.group(1) == b"href"]
        ranges = iter(href_ranges)
        active = next(ranges, None)
        for assignment in re.finditer(rb"encoding[\x00-\x20]*=", declaration):
            while active is not None and active[1] <= assignment.start():
                active = next(ranges, None)
            if active is not None:
                lo, hi = active
                if lo <= assignment.start() and assignment.end() <= hi:
                    value = assignment.end()
                    while value < hi and declaration[value] <= 32:
                        value += 1
                    if value == hi:
                        # The closing href quote is also visible to the raw
                        # encoding sniffer. Exempt an empty URL value only
                        # when the quote ends an attribute normally.
                        if not re.compile(rb"""(?:[ \t\r\n\f]*\?$|[ \t\r\n\f]+[A-Za-z_:][A-Za-z0-9_.:-]*[ \t\r\n\f]*=[ \t\r\n\f]*["'])""").match(
                                declaration, hi + 1):
                            return False
                        continue
                    if declaration[value] not in (34, 39):
                        continue
            match = re.compile(rb"""encoding[ \t\r\n\f]*=[ \t\r\n\f]*(?:"([^"]*)"|'([^']*)')""").match(
                declaration, assignment.start())
            if not match or not utf8_label(next(value for value in match.groups()
                                               if value is not None).decode("utf-8")):
                return False
    pos, size = 0, len(data)
    while True:
        token = RAW_MARKUP.search(data, pos)
        if token is None:
            return True
        start, pos = token.span()
        if token.group() == b"<!--":
            end = data.find(b"-->", pos)
            if end < 0:
                return True
            pos = end + 3
            continue
        # Other declarations and processing instructions end at the next >.
        if token.group() in (b"<!", b"<?", b"</"):
            end = data.find(b">", pos)
            if end < 0:
                return True
            pos = end + 1
            continue
        is_meta = (data[start:start + 5].lower() == b"<meta" and
                   start + 5 < size and data[start + 5] in RAW_SPACE + b"/")
        if is_meta:
            pos = start + 5
        else:
            while pos < size and data[pos] not in RAW_SPACE + b">":
                pos += 1
        attrs = {}
        # Byte prescan skips quoted attribute values in ordinary tags, but
        # does not enter script/style/title/template content modes.
        while pos < size:
            while pos < size and data[pos] in RAW_SPACE + b"/":
                pos += 1
            if pos == size:
                break
            if data[pos] == ord(">"):
                pos += 1
                break
            begin = pos
            if data[pos] == ord("="):
                pos += 1
            while pos < size and data[pos] not in RAW_SPACE + b"=/>":
                pos += 1
            name = data[begin:pos]
            while pos < size and data[pos] in RAW_SPACE:
                pos += 1
            value = b""
            if pos < size and data[pos] == ord("="):
                pos += 1
                while pos < size and data[pos] in RAW_SPACE:
                    pos += 1
                if pos < size and data[pos] in b"\"'":
                    quote = data[pos:pos + 1]
                    end = data.find(quote, pos + 1)
                    if end < 0:
                        return not is_meta
                    value, pos = data[pos + 1:end], end + 1
                else:
                    begin = pos
                    while pos < size and data[pos] not in RAW_SPACE + b">":
                        pos += 1
                    value = data[begin:pos]
            if is_meta and name.lower() in RAW_ENCODING_FIELDS:
                key = name.lower()
                # Retain at most one value per encoding-relevant field.
                # Duplicate declarations are outside the conservative subset.
                if key in attrs:
                    return False
                attrs[key] = value
        if is_meta:
            try:
                relevant = [(key.decode("ascii"), unescape(attrs[key].decode("utf-8")))
                            for key in (b"charset", b"http-equiv") if key in attrs]
                if (b"content" in attrs and any(
                        key == "http-equiv" and value.strip(" \t\r\n\f").lower() == "content-type"
                        for key, value in relevant)):
                    relevant.append(("content", unescape(attrs[b"content"].decode("utf-8"))))
            except ValueError:
                # A malformed numeric reference can exceed the interpreter's
                # integer conversion limit. Reject this article, not its origin.
                return False
            if not compatible_meta_encoding(relevant):
                return False


# Generic HTMLParser unescape differs from the attribute-context rule for
# legacy named references without a semicolon followed by ASCII alnum or '='.
NAMED_REFERENCE = re.compile(r"&([A-Za-z][A-Za-z0-9]{0,31})")
NUMERIC_REFERENCE = re.compile(r"&#(?:[xX]([0-9A-Fa-f]+)|([0-9]+));?")


def ambiguous_numeric_reference(raw):
    # HTMLParser/html.unescape can drop invalid controls and noncharacters,
    # whereas browser decoding may retain or replace them. Check the raw
    # numeric references before trusting decoded evidence.
    for match in NUMERIC_REFERENCE.finditer(raw):
        digits = (match[1] or match[2]).lstrip("0") or "0"
        base = 16 if match[1] is not None else 10
        if len(digits) > (6 if base == 16 else 7):
            return True
        point = int(digits, base)
        if ((point < 32 and point not in (9, 10, 12, 13)) or
                127 <= point <= 159 or point > 0x10FFFF or
                0xD800 <= point <= 0xDFFF or unescape(match[0]) != chr(point)):
            return True
    return False


def ambiguous_attribute_reference(raw):
    if ambiguous_numeric_reference(raw):
        return True
    for match in NAMED_REFERENCE.finditer(raw):
        name = match[1]
        for length in range(len(name), 0, -1):
            key = name[:length]
            following = raw[match.start(1) + length:match.start(1) + length + 1]
            if following == ";" and key + ";" in html5:
                break
            if key in html5:
                if following and (following == "=" or following.isascii() and following.isalnum()):
                    return True
                break
    return False


# Attribute tokenization is deliberately restricted to the same ordinary
# quoted/unquoted syntax accepted for publication evidence. Ambiguous
# tokenizer recovery is not a basis for establishing public metadata.
RAW_ATTR = re.compile(
    r"""[ \t\r\n\f/]*([^ \t\r\n\f/=<>]+)(?:[ \t\r\n\f]*=[ \t\r\n\f]*(?:"([^"]*)"|'([^']*)'|([^ \t\r\n\f>]+)))?""")
RAW_ATTR_END = re.compile(r"[ \t\r\n\f/]*>\Z")


def raw_evidence_attributes(raw, tag, attrs):
    """Return raw values aligned to parser callbacks, or None on disagreement."""
    start = re.match(r"<" + re.escape(tag) + r"(?=[ \t\r\n\f/>])", raw, re.I | re.ASCII)
    if start is None:
        return None
    pos = start.end()
    values = []
    while pos < len(raw):
        if RAW_ATTR_END.match(raw, pos):
            break
        match = RAW_ATTR.match(raw, pos)
        if match is None:
            return None
        key = match[1].lower()
        value = next((v for v in match.groups()[1:] if v is not None), None)
        values.append((key, value, match[4] is not None))
        pos = match.end()
    else:
        return None
    # Never assume this subset can repair HTMLParser's recovery semantics.
    if [k for k, _, _ in values] != [k for k, _ in attrs]:
        return None
    return values


def refresh_directive(tag, attrs):
    return tag == "meta" and any(key == "http-equiv" and
            (value or "").strip(" \t\r\n\f").lower() == "refresh" for key, value in attrs)


class PageMeta:
    """Extract publication evidence from a parsed HTML5 document.

    Ownership is inherited from actual parent nodes, not tokenizer stacks.
    Retain the conservative evidence-value policy independently of parsing.
    """
    def __init__(self, *, utf8_bom=False, scripting=True, article_url=None):
        self.article_url = article_url
        self.utf8_bom = utf8_bom
        self.scripting = scripting
        self.langs, self.canonicals, self.published, self.og_urls = [], [], [], []
        self.ambiguous = self.incompatible_encoding = self.active_refresh = False
        self.parts = []

    def feed(self, data):
        self.parts.append(data)

    def close(self):
        source = "".join(self.parts)
        tree = parse_html(source, scripting=self.scripting)
        nodes = tree["nodes"]
        children = [[] for _ in nodes]
        for i, node in enumerate(nodes):
            if node["parent"] >= 0:
                children[node["parent"]].append(i)

        # Character-reference diagnostics are evaluated only where values
        # supply evidence. Other parser recovery is conservatively rejected,
        # except for omitted doctype in otherwise usable source documents.
        reference_errors = {"control-character-reference", "noncharacter-character-reference",
                            "null-character-reference", "character-reference-outside-unicode-range",
                            "surrogate-character-reference", "missing-semicolon-after-character-reference",
                            "unknown-named-character-reference"}
        errors = set(tree["errors"]) - reference_errors - {"missing-doctype"}
        if errors:
            self.ambiguous = True

        item_scope, subject_scope = [], []
        microdata, microdata_ambiguous, has_itemref = [], False, False

        def bad_value(raw_values, key):
            for name, value, unquoted in raw_values:
                if name == key and value is not None:
                    if ambiguous_attribute_reference(value) or (unquoted and value.startswith("=")):
                        return True
            return False

        for i, node in enumerate(nodes):
            tag, parent = node["name"], node["parent"]
            attrs = dict(node["attrs"])
            active = not node["inert"] and node["ns"] == HTML
            scoped = parent >= 0 and item_scope[parent]
            subject = parent >= 0 and subject_scope[parent]
            if active:
                scoped = scoped or "itemscope" in attrs
                subjects = {key: value for key, value in attrs.items()
                            if key in {"about", "resource", "typeof", "rel", "rev", "href", "src"}}
                # RDFa subject ownership for ancestor elements. A link's own
                # href/rel is not used as RDFa publication evidence.
                subject = subject or bool(subjects and not
                    (tag == "html" and self.article_url and subjects == {"about": self.article_url}))
            item_scope.append(scoped)
            subject_scope.append(subject)
            if node["ns"] == HTML and tag == "meta" and not (
                    node["inert"] and self.utf8_bom):
                if not compatible_meta_encoding(node["attrs"]):
                    self.incompatible_encoding = True
            if not active:
                continue
            if refresh_directive(tag, node["attrs"]):
                self.active_refresh = True
            if not self.scripting:
                continue
            if tag == "frameset":
                self.ambiguous = True
            if "itemscope" in attrs and (attrs.get("itemref") or "").strip(" \t\r\n\f"):
                has_itemref = True
            if tag not in {"html", "link", "meta", "time"}:
                continue

            start = node["start"]
            # Implied nodes cannot supply source-authored evidence. A root
            # with merged attributes is also not an authenticated declaration.
            if start is None:
                if attrs:
                    self.ambiguous = True
                continue
            raw = raw_evidence_attributes(source[start[0]:start[1]], tag, node["attrs"])
            if raw is None:
                self.ambiguous = True
                continue
            selectors = {"html": {"lang", "about"}, "link": {"rel"},
                         "meta": {"property", "itemprop"}, "time": {"itemprop"}}[tag]
            if any(bad_value(raw, key) for key in selectors):
                self.ambiguous = True
                continue
            if tag == "html":
                self.langs.append(attrs.get("lang") or "")
            elif tag == "link" and "canonical" in re.split(
                    r"[ \t\r\n\f]+", (attrs.get("rel") or "").lower()):
                if bad_value(raw, "href"):
                    self.ambiguous = True
                self.canonicals.append(attrs.get("href"))
            prop = attrs.get("property")
            props = re.split(r"[ \t\r\n\f]+", attrs.get("itemprop") or "")
            if tag == "meta" and not subject and (
                    prop in {"og:url", "article:published_time"} or
                    (not scoped and prop == "datePublished")):
                if bad_value(raw, "content"):
                    self.ambiguous = True
                if prop == "og:url":
                    self.og_urls.append(attrs.get("content"))
                else:
                    self.published.append(("meta", attrs.get("content")))
            elif not scoped and tag == "meta" and any(
                    key in {"article:published_time", "datePublished"} for key in props):
                microdata_ambiguous |= bad_value(raw, "content")
                microdata.append(("meta", attrs.get("content")))
            elif not scoped and tag == "time" and "datePublished" in props:
                value = attrs.get("datetime")
                if "datetime" in attrs:
                    microdata_ambiguous |= bad_value(raw, "datetime")
                elif node["end"] is not None and all(
                        nodes[j]["name"] in {"#text", "#comment"} for j in children[i]):
                    parts = []
                    for j in children[i]:
                        child = nodes[j]
                        if child["name"] != "#text":
                            continue
                        span = child["span"]
                        if span is None or ambiguous_numeric_reference(source[span[0]:span[1]]):
                            microdata_ambiguous = True
                        parts.append(child["text"] or "")
                    value = "".join(parts).strip(" \t\r\n\f")
                microdata.append(("time", value))
        if not has_itemref:
            self.ambiguous |= microdata_ambiguous
            self.published.extend(microdata)


def decode_public_text(data, encoding):
    try:
        return data.decode(encoding)
    except UnicodeError:
        raise core.CollectionError("invalid public source encoding") from None


class NoDTDTreeBuilder(ET.TreeBuilder):
    """Abort at the DOCTYPE callback before processing DTD/entity contents."""
    def doctype(self, name, pubid, system):
        raise core.CollectionError("unsafe XML declaration")


def parse_public_xml(data, limit):
    core.need(len(data) <= limit and b"\x00" not in data,
              "invalid public XML encoding or size")
    text = decode_public_text(data, "utf-8-sig")
    # XML has its own encoding declaration; never silently reinterpret a
    # differently declared document through the UTF-8 text decoder.
    # A single required whitespace character avoids overlapping quantifiers.
    declaration = re.match(r"<\?xml[ \t\r\n][^?]*\?>", text)
    if declaration:
        encoding = re.search(r"""[ \t\r\n]encoding[ \t\r\n]*=[ \t\r\n]*(?:"([^"]*)"|'([^']*)')""",
                             declaration[0])
        if encoding:
            core.need(next(value for value in encoding.groups() if value is not None).lower() == "utf-8",
                      "incompatible public XML encoding")
    # Parser-level detection permits literal declaration-like text in comments,
    # CDATA and processing instructions but never processes an actual DTD.
    return ET.fromstring(text, parser=ET.XMLParser(target=NoDTDTreeBuilder()))


def scalar_rss_field(item, name):
    fields = item.findall(name)
    return fields[0].text if len(fields) == 1 and len(fields[0]) == 0 else None


def parse_feed(data, source, cfg, now):
    root = parse_public_xml(data, cfg["max_feed_bytes"])
    channels = root.findall("channel")
    core.need(root.tag == "rss" and len(channels) == 1 and
              xml_element_only_content(root) and
              all(child.tag == "channel" or
                  (child.tag.startswith("{") and next(child.iterfind(".//item"), None) is None)
                  for child in root),
              "unexpected RSS structure")
    channel = channels[0]
    # RSS 2.0 core channel fields; qualified extensions remain independent.
    fields = {"title", "link", "description", "language", "copyright", "managingEditor",
              "webMaster", "pubDate", "lastBuildDate", "category", "generator", "docs",
              "cloud", "ttl", "image", "rating", "textInput", "skipHours", "skipDays", "item"}
    core.need(xml_element_only_content(channel) and
              all(child.tag == "item" or
                  ((child.tag.startswith("{") or child.tag in fields) and
                   next(child.iterfind(".//item"), None) is None)
                  for child in channel), "unexpected RSS structure")
    items = channel.findall("item")
    core.need(len(items) <= cfg["max_items_per_feed"], "feed item cap")
    core.need(all(next(item.iterfind(".//item"), None) is None for item in items),
              "unexpected RSS structure")
    result, seen = [], {}
    for item in items:
        title = english_title(scalar_rss_field(item, "title"), cfg["max_title_chars"])
        link = public_url((scalar_rss_field(item, "link") or "").strip(" \t\r\n"), source["host"])
        if not title or not link:
            continue
        try:
            # A missing or ambiguous date cannot supply publisher evidence.
            raw_date = scalar_rss_field(item, "pubDate") or ""
            # Bind clock and timezone to the same RFC-style date prefix.
            # A trailing comment cannot supply a different clock or timezone.
            match = re.fullmatch(
                r"[ \t\r\n]*(?P<prefix>(?:(?P<weekday>[A-Za-z]{3}),[ \t]+)?[0-9]{1,2}[ \t]+"
                r"[A-Za-z]{3}[ \t]+)(?P<year>[0-9]{4}|[0-9]{2})"
                r"(?P<clock>[ \t]+[0-9]{1,2}:[0-9]{2}(?::[0-9]{2})?[ \t]+)"
                r"(?P<zone>[+-][0-9]{4}|[A-Za-z]+)(?:[ \t]+\([^()\r\n]*\))?[ \t\r\n]*",
                raw_date)
            core.need(match is not None, "invalid RSS date or timezone")
            offset = match["zone"]
            if offset[0] in "+-0123456789":
                core.need(re.fullmatch(r"[+-][0-9]{4}", offset) is not None and
                          int(offset[1:3]) < 24 and int(offset[3:]) < 60,
                          "invalid numeric RSS timezone")
            else:
                core.need(re.fullmatch(r"[A-Za-z]+", offset) is not None,
                          "invalid RSS timezone")
            # RSS 2.0 permits two-digit years. Interpret them explicitly
            # per RFC 5322 §4.3, not email.utils' different century pivot.
            year = match["year"]
            if len(year) == 2:
                number = int(year)
                year = str(number + (2000 if number < 50 else 1900))
            date = parsedate_to_datetime(match["prefix"] + year + match["clock"] + offset)
            # Do not let email.utils reinterpret a literal four-digit
            # year such as 0026 as a modern publication date.
            core.need(date.year == int(year), "invalid RSS year")
            # RFC weekday names are English, independent of the runner locale.
            # Compare before UTC normalization, which may cross midnight.
            weekday = match["weekday"]
            if weekday is not None:
                core.need(weekday.lower() == ("mon", "tue", "wed", "thu", "fri", "sat", "sun")[date.weekday()],
                          "invalid RSS weekday")
            if date.tzinfo is None and offset == "-0000":
                date = date.replace(tzinfo=timezone.utc)
            core.need(date.tzinfo is not None, "timezone required in RSS item date")
            feed_date = date.astimezone(timezone.utc).isoformat()
        except (ValueError, TypeError, OverflowError, core.CollectionError):
            feed_date = None
        row = {"source": source["name"], "title": title, "url": link, "feed_date": feed_date}
        if link in seen:
            core.need(seen[link] == row, "conflicting duplicate feed item URL")
            continue
        seen[link] = row
        result.append(row)
    return result


def xml_element_only_content(element):
    """Allow XML whitespace between children, but not mixed character data."""
    return all(not (text or "").strip(" \t\r\n")
               for text in (element.text, *(child.tail for child in element)))


def parse_sitemap(data, host, cfg):
    root = parse_public_xml(data, cfg["max_feed_bytes"])
    ns = "{http://www.sitemaps.org/schemas/sitemap/0.9}"
    core.need(root.tag == ns + "urlset", "unexpected sitemap structure")
    def extension(element):
        return (element.tag.startswith("{") and not element.tag.startswith(ns) and
                all(not child.tag.startswith(ns) for child in element.iter()))

    core.need(xml_element_only_content(root) and
              all(child.tag == ns + "url" or extension(child) for child in root),
              "invalid sitemap root child")
    items = list(root.findall(ns + "url"))
    core.need(len(items) <= cfg["max_sitemap_urls"], "sitemap URL cap")
    urls = set()
    allowed = {ns + name for name in ("loc", "lastmod", "changefreq", "priority")}
    for item in items:
        core.need(xml_element_only_content(item) and
                  all(child.tag in allowed or extension(child) for child in item),
                  "invalid sitemap entry child")
        for tag in allowed - {ns + "loc"}:
            fields = item.findall(tag)
            core.need(len(fields) <= 1 and all(not len(field) for field in fields),
                      "invalid sitemap metadata structure")
        locs = item.findall(ns + "loc")
        core.need(len(locs) == 1 and not len(locs[0]) and locs[0].text is not None,
                  "invalid sitemap entry")
        url = public_url(locs[0].text.strip(" \t\r\n"), host, root=True)
        core.need(url and url not in urls, "invalid or duplicate sitemap URL")
        urls.add(url)
    return urls


def date_authority_allowed(source):
    authority = source["date_authority"]
    return (authority in {"page", "page_or_feed_order"} or
            (source["host"] == "blog.ox0.uk" and authority == "feed"))


# HTML time requires offset minutes; ISO 8601 metadata may omit them.
# Only admit instants representable exactly by datetime (microseconds).
PAGE_DATE = re.compile(
    r"(?P<clock>[0-9]{4}-[0-9]{2}-[0-9]{2}[T ][0-9]{2}:[0-9]{2}"
    r"(?::[0-9]{2}(?:\.(?P<fraction>[0-9]+))?)?)"
    r"(?:Z|(?P<sign>[+-])(?P<hours>[0-9]{2})(?::?(?P<minutes>[0-9]{2}))?)"
)


def page_date(kind, value):
    match = PAGE_DATE.fullmatch(value) if isinstance(value, str) else None
    core.need(match is not None and kind in {"meta", "time"},
              "invalid page publication date")
    fraction = match["fraction"] or ""
    core.need(kind != "time" or len(fraction) <= 3, "invalid HTML time precision")
    core.need(not fraction[6:].strip("0"), "unsupported page date precision")
    zone = "+00:00"
    if match["hours"] is not None:
        minutes = match["minutes"]
        core.need(minutes is not None or kind == "meta", "invalid page publication timezone")
        minutes = minutes or "00"
        core.need(int(match["hours"]) < 24 and int(minutes) < 60,
                  "invalid page publication timezone")
        zone = match["sign"] + match["hours"] + ":" + minutes
    clock = match["clock"]
    if fraction:
        # Normalize to six digits for runtimes with narrower ISO parsers.
        clock = clock[:-len(fraction)] + fraction[:6].ljust(6, "0")
    return core.utc(clock + zone)


def verify_publication(client, row, source, cfg, now, sitemap=None):
    core.need(date_authority_allowed(source), "invalid publication date authority")
    try:
        data = client.get(row["url"], source["host"], cfg["max_page_bytes"], "text/html")
    except ArticleRepresentationError:
        return None, "invalid_article_representation"
    text = decode_public_text(data, "utf-8-sig")
    if not compatible_prescan_encoding(data):
        return None, "invalid_article_representation"
    meta = PageMeta(utf8_bom=data.startswith(RAW_UTF8_BOM), article_url=row["url"])
    # Retain conservative rejection of unsupported authored source syntax
    # until the exact HTML5 behavioral regression matrix is reconciled.
    if "<![" in text or re.search(r"<!--(?:>|->)|--!>|--[ \t\r\n\f]+>", text):
        return None, "ambiguous_page_metadata"
    try:
        meta.feed(text)
        meta.close()
        alternate = None
        # Parse the full document under both scripting modes when noscript
        # tokens might be present, including malformed template boundaries.
        if "noscript" in text.lower():
            alternate = PageMeta(utf8_bom=meta.utf8_bom, scripting=False)
            alternate.feed(text)
            alternate.close()
    except HTMLTreeError as exc:
        # Missing runtime or resource-limited parse is not proof of article
        # absence. Preserve the typed collection failure.
        raise core.CollectionError("HTML5 parser failed") from exc
    except ValueError:
        return None, "ambiguous_page_metadata"
    if (meta.incompatible_encoding or meta.active_refresh or
            (alternate is not None and alternate.active_refresh)):
        return None, "invalid_article_representation"
    if meta.ambiguous or (alternate is not None and alternate.ambiguous):
        return None, "ambiguous_page_metadata"
    if len(meta.langs) != 1 or not publication_language(meta.langs[0], ("en", "ko")):
        return None, "page_language_not_confirmed"
    lang = meta.langs[0].split("-")[0].lower()
    if lang not in source["allowed_languages"]:
        return None, "page_language_not_allowed"
    host, url = source["host"], row["url"]
    # A contradictory explicit canonical is never overridden by fallback evidence.
    if meta.canonicals:
        if len(meta.canonicals) != 1 or public_url(meta.canonicals[0], host) != url:
            return None, "canonical_not_confirmed"
        url_evidence = "canonical"
    elif (source["url_authority"] == "canonical_or_og_sitemap" and
          len(meta.og_urls) == 1 and public_url(meta.og_urls[0], host) == url):
        url_evidence = "og_url_and_public_sitemap"
    else:
        return None, "canonical_not_confirmed"
    try:
        dates = {page_date(kind, value) for kind, value in meta.published}
    except core.CollectionError:
        return None, "invalid_publication_date"
    if len(dates) > 1:
        return None, "conflicting_publication_date"
    if dates:
        published = dates.pop()
        date_source = "page_publication_metadata"
    elif source["date_authority"] == "feed" and row.get("feed_date") is not None:
        published = core.utc(row["feed_date"])
        date_source = "publisher_rss_pubdate"
    elif source["date_authority"] == "page_or_feed_order" and row.get("feed_date") is not None:
        published = None
        date_source = "feed_order_only"
    else:
        return None, "publication_date_not_confirmed"
    sort_at = published or core.utc(row["feed_date"])
    if sort_at > now:
        return None, "future_publication"
    # Only otherwise eligible OG candidates require network-backed proof.
    if url_evidence == "og_url_and_public_sitemap":
        urls = sitemap() if callable(sitemap) else sitemap
        if urls is None or url not in urls:
            return None, "canonical_not_confirmed"
    return {**row, "published": published.isoformat() if published else None,
            "sort_at": sort_at.isoformat(), "date_source": date_source, "url_evidence": url_evidence,
            "language": meta.langs[0], "language_label": "Article in Korean" if lang == "ko" else None}, None




class OriginBudget:
    """One monotonic deadline, shared by all requests for a single origin."""
    def __init__(self, client, seconds, *, deadline=None):
        self.client = client
        self.deadline = time.monotonic() + seconds
        if deadline is not None:
            self.deadline = min(self.deadline, deadline)

    def remaining(self):
        remaining = self.deadline - time.monotonic()
        core.need(remaining > 0, "publication origin deadline exceeded")
        return remaining

    def get(self, url, host, limit, accept):
        timeout = self.remaining()
        if isinstance(self.client, FeedClient):
            data = self.client.get(url, host, limit, accept, timeout=timeout)
        else:
            data = self.client.get(url, host, limit, accept)
        self.remaining()
        return data


def collect_publication_source(client, source, cfg, now, api, p):
    """Return evidence from one origin only after its entire collection completes."""
    if not isinstance(client, OriginBudget):
        client = OriginBudget(client, cfg["max_origin_seconds"])
    verified = []
    host = source["host"]
    data = client.get("https://" + host + source["path"], host,
                      cfg["max_feed_bytes"], "application/rss+xml, application/xml")
    candidates = parse_feed(data, source, cfg, now)
    sitemap = None

    def load_sitemap():
        nonlocal sitemap
        if sitemap is None:
            sitemap = parse_sitemap(client.get("https://" + host + source["sitemap_path"], host,
                                               cfg["max_feed_bytes"], "application/xml"), host, cfg)
        return sitemap

    sitemap_reader = load_sitemap if source["url_authority"] == "canonical_or_og_sitemap" else None
    core.need(("locale_catalogue" in source) == (host == "blog.ox0.uk"),
            "Writing requires public locale catalogue")
    locales = None
    if "locale_catalogue" in source:
        if isinstance(api, gh.GitHub):
            locales = collect_locales_bounded(api, p, source, client.remaining())
        else:
            locales = collect_locales(api, p, source, repo_meta)
        client.remaining()
    reasons, admitted = {}, 0
    for row in candidates:
        client.remaining()
        if locales is not None:
            slug = unquote(urlsplit(row["url"]).path.rstrip("/").rsplit("/", 1)[-1])
            if locales.get(slug) != "en":
                reasons["english_manifest_not_confirmed"] = reasons.get("english_manifest_not_confirmed", 0) + 1
                continue
        if sitemap_reader is not None:
            result, reason = verify_publication(client, row, source, cfg, now, sitemap_reader)
        else:
            result, reason = verify_publication(client, row, source, cfg, now)
        if result:
            verified.append(result)
            admitted += 1
        else:
            reasons[reason] = reasons.get(reason, 0) + 1
    if locales is not None:
        remaining = client.remaining()
        if isinstance(api, gh.GitHub):
            collect_locales_bounded(api, p, source, remaining, eligibility_only=True)
        else:
            catalogue_metadata(api, p, source, repo_meta)
    client.remaining()
    return verified, {"status": "complete", "feed_candidates": len(candidates),
                      "verified": admitted, "rejections": reasons}


def collect_latest(client, p, now, api=None, isolate=False, validate=None, *, deadline=None):
    """Strict by default; production can isolate a failed publication origin."""
    cfg = p["advanced"]["publications"]
    verified, coverage, failures = [], {}, []
    for source in cfg["sources"]:
        name = source["name"]
        try:
            budget = OriginBudget(client, cfg["max_origin_seconds"], deadline=deadline)
            if deadline is not None:
                budget.remaining()
            rows, report = collect_publication_source(budget, source, cfg, now, api, p)
            # Validate the origin's potential card before it participates in
            # cross-origin selection. A later source failure cannot leak an
            # earlier, partially collected card from that same origin.
            if validate is not None:
                validate(ranking.latest_rank(rows, 1))
            budget.remaining()
        except (core.CollectionError, ET.ParseError) + core.DATA_ERRORS as exc:
            if not isolate:
                raise
            failures.append(exc)
            coverage[name] = {"status": "unavailable", "error": type(exc).__name__}
            continue
        verified.extend(rows)
        coverage[name] = report
    if failures and len(failures) == len(cfg["sources"]):
        # Preserve visibility errors so the all-section retention gate cannot
        # reuse an unconfirmed public snapshot.
        raise next((exc for exc in failures if isinstance(exc, core.VisibilityError)),
                   core.CollectionError("no publication source completed"))
    return ranking.latest_rank(verified, cfg["max_items"]), coverage
