"""RSS, sitemap and document-metadata evidence for public publications."""
from datetime import timezone
from email.utils import parsedate_to_datetime
from html import unescape
from html.entities import html5
from html.parser import HTMLParser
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


class PageMeta(HTMLParser):
    # Treat scripting-enabled noscript and other text-only elements as
    # opaque, including fake nested tags in their literal text.
    CDATA_CONTENT_ELEMENTS = HTMLParser.CDATA_CONTENT_ELEMENTS + (
        "noscript", "title", "textarea", "xmp", "iframe", "noembed", "noframes")

    # HTML foreign-content parsing can pop SVG/MathML on these tokens.
    # This tokenizer is not an HTML5 tree builder: reject the transition
    # rather than risk treating hidden HTML metadata as absent.
    FOREIGN_BREAKOUT = frozenset(
        "b big blockquote body br center code dd div dl dt em embed h1 h2 h3 h4 h5 h6 "
        "head hr i img li listing menu meta nobr ol p pre ruby s small span strong strike "
        "sub sup table tt u ul var".split())
    FOREIGN_INTEGRATION = frozenset(
        ("foreignobject", "desc", "title", "mi", "mo", "mn", "ms", "mtext", "annotation-xml"))
    # Active formatting elements may be reconstructed by the HTML tree
    # builder after a stack pop. A tokenizer cannot prove their new owners.
    RECONSTRUCTABLE = frozenset(
        "a b big code em font i nobr s small strike strong tt u".split())
    PARAGRAPH_BARRIERS = frozenset(
        "button table template html td th caption applet marquee object".split())
    # Special elements stop the generic HTML end-tag algorithm.
    SPECIAL = frozenset(
        "address applet area article aside base basefont bgsound blockquote body br button "
        "caption center col colgroup dd details dir div dl dt embed fieldset figcaption figure "
        "footer form frame frameset h1 h2 h3 h4 h5 h6 head header hgroup hr html iframe img "
        "input li link listing main marquee menu meta nav noembed noframes noscript object ol "
        "p param plaintext pre script search section select source style summary table tbody "
        "td template textarea tfoot th thead title tr track ul wbr xmp".split())
    HEAD_TOKENS = frozenset(
        "html head base basefont bgsound link meta title noscript noframes style script template".split())

    def __init__(self, *, utf8_bom=False, scripting=True, article_url=None):
        super().__init__(convert_charrefs=True)
        self.article_url = article_url
        self.utf8_bom = utf8_bom
        self.scripting = scripting
        self.has_noscript = False
        if not scripting:
            self.CDATA_CONTENT_ELEMENTS = tuple(tag for tag in self.CDATA_CONTENT_ELEMENTS
                                                if tag != "noscript")
        self.langs, self.canonicals, self.published, self.og_urls = [], [], [], []
        self.ambiguous = False
        self.incompatible_encoding = False
        self.active_refresh = False
        self.template_depth = 0
        self.foreign_contexts = []
        self.foreign_counts = {}
        self.html_ancestors = []
        self.html_positions = {}
        self.scope_positions = []
        self.subject_positions = []
        self.has_itemref = False
        self.microdata_dates = []
        self.microdata_ambiguous = False
        self.foreign_integration = 0
        self.plaintext = False
        self.time_text = None
        # No doctype means quirks; unsupported early declarations have
        # unknown mode, not a proven quirks mode.
        self.initial_mode_open = True
        self.nonquirks = False
        self.uncertain_microdata_scope = False
        self.uncertain_subject_scope = False
        # A formatting element may survive a tokenizer stack pop in the
        # browser's active formatting list even without ownership attributes.
        # Bound the remembered names by RECONSTRUCTABLE, not page depth.
        self.detached_formatting = set()
        # After-head meta tokens may still belong to the original head.
        self.after_head_item = False
        self.after_head_subject = False
        self.head_finished = False
        self.head_seen = False
        # Unlike reconstructed formatting, an otherwise uncomplicated
        # paragraph/table transition has a known possible owner.
        self.uncertain_table_items = set()
        self.uncertain_table_subjects = set()
        # Structural foster-parenting uncertainty belongs to an active table,
        # unlike detached formatting which may be reconstructed later.
        self.foster_table_items = set()
        self.foster_table_subjects = set()
        # Keep the bounded original document for evidence text callbacks,
        # which HTMLParser otherwise supplies only after entity decoding.
        self.document = ""
        self.raw_line = 1
        self.raw_line_start = 0

    def feed(self, data):
        self.document += data
        super().feed(data)

    def raw_data_fragment(self):
        line, column = self.getpos()
        # Callback positions are monotonic. Walk each newline at most once;
        # do not rescan the whole page for each time element.
        while self.raw_line < line:
            newline = self.document.find("\n", self.raw_line_start)
            if newline < 0:
                return None
            self.raw_line_start = newline + 1
            self.raw_line += 1
        start = self.raw_line_start + column
        end = self.document.find("<", start)
        return self.document[start:] if end < 0 else self.document[start:end]

    def push_foreign_context(self, tag):
        self.foreign_contexts.append(tag)
        self.foreign_counts[tag] = self.foreign_counts.get(tag, 0) + 1

    def handle_decl(self, decl):
        if self.initial_mode_open:
            flags = re.IGNORECASE | re.ASCII
            if re.fullmatch(
                    r"""doctype[ \t\r\n\f]+html(?:[ \t\r\n\f]+system[ \t\r\n\f]+(?:"about:legacy-compat"|'about:legacy-compat'))?[ \t\r\n\f]*""",
                    decl, flags):
                self.nonquirks = True
            elif re.fullmatch(
                    r"""doctype[ \t\r\n\f]+html[ \t\r\n\f]+public[ \t\r\n\f]+(?:"-//W3C//DTD HTML 3\.2 Final//EN"|'-//W3C//DTD HTML 3\.2 Final//EN')[ \t\r\n\f]*""",
                    decl, flags):
                self.nonquirks = False
            else:
                self.nonquirks = None
        self.initial_mode_open = False

    def handle_data(self, data):
        if self.plaintext:
            return
        if data.strip(" \t\r\n\f"):
            self.initial_mode_open = False
            if not self.cdata_elem and not self.foreign_contexts and not self.template_depth:
                self.after_head_item = self.after_head_subject = False
                self.head_finished = True
                self.close_implied({"head"}, {"template", "noscript", "html"})
        if self.time_text is not None:
            raw = self.raw_data_fragment()
            if (not raw or ambiguous_numeric_reference(raw) or unescape(raw) != data):
                self.microdata_ambiguous = True
                self.time_text = None
            else:
                self.time_text[1].append(data)
        # HTMLParser does not consistently implement HTML5 script escaped/
        # double-escaped states. A script comment opener is unsupported.
        if self.cdata_elem == "script" and "<!--" in data:
            self.ambiguous = True

    def set_cdata_mode(self, tag, *args, **kwargs):
        # Foreign title/desc etc. are not HTML RCDATA. Do not hide tokens
        # that could switch namespace or supply conflicting metadata.
        if not self.foreign_contexts and (not self.plaintext or tag == "plaintext"):
            super().set_cdata_mode(tag, *args, **kwargs)

    def pop_html_ancestors(self, index, *, explicit=False):
        adoption = (explicit and self.html_ancestors[index] in self.RECONSTRUCTABLE
                    and index < len(self.html_ancestors) - 1)
        # Only a directly matched paragraph end can safely discharge the
        # localized mode uncertainty. Other removals remain conservative.
        closes_possible_paragraph = (explicit and index == len(self.html_ancestors) - 1
                                     and self.html_ancestors[index] == "p")
        # A tokenizer pop across an unconfirmed table boundary loses the
        # insertion mode, not merely the owners in the popped suffix.
        # Later tokens can affect any surviving ancestor or new evidence.
        # Reject the representation instead of attempting tree repair.
        tables = self.html_positions.get("table", ())
        if (not self.template_depth and tables and tables[-1] >= index
                and not (explicit and tables[-1] == index)):
            self.ambiguous = True
        while len(self.html_ancestors) > index:
            position = len(self.html_ancestors) - 1
            closed = self.html_ancestors.pop()
            if closed == "table":
                self.foster_table_items.discard(position)
                self.foster_table_subjects.discard(position)
            may_reconstruct = (not self.template_depth and
                               (adoption or (closed in self.RECONSTRUCTABLE
                                             and (not explicit or position != index))))
            if (not self.template_depth and closed in self.RECONSTRUCTABLE
                    and (not explicit or position != index)):
                self.detached_formatting.add(closed)
            if position in self.uncertain_table_items:
                self.uncertain_table_items.remove(position)
                self.uncertain_microdata_scope |= not closes_possible_paragraph
            if position in self.uncertain_table_subjects:
                self.uncertain_table_subjects.remove(position)
                self.uncertain_subject_scope |= not closes_possible_paragraph
            if self.scope_positions and self.scope_positions[-1] == position:
                self.scope_positions.pop()
                self.uncertain_microdata_scope |= may_reconstruct
            if self.subject_positions and self.subject_positions[-1] == position:
                self.subject_positions.pop()
                self.uncertain_subject_scope |= may_reconstruct
            positions = self.html_positions[closed]
            positions.pop()
            if not positions:
                del self.html_positions[closed]

    def close_implied(self, names, barriers, *, uncertain=False):
        # Indexed nearest positions; stack entries are popped at most once.
        nearest = max((self.html_positions[tag][-1] for tag in names
                       if tag in self.html_positions), default=-1)
        barrier = max((self.html_positions[tag][-1] for tag in barriers
                       if tag in self.html_positions), default=-1)
        if nearest > barrier:
            if uncertain:
                # A table in an unknown document mode may or may not close
                # the paragraph. Do not silently hide conflicting evidence.
                if nearest == len(self.html_ancestors) - 1:
                    if self.scope_positions and self.scope_positions[-1] == nearest:
                        self.uncertain_table_items.add(nearest)
                    if self.subject_positions and self.subject_positions[-1] == nearest:
                        self.uncertain_table_subjects.add(nearest)
                else:
                    self.uncertain_microdata_scope |= bool(
                        self.scope_positions and self.scope_positions[-1] >= nearest)
                    self.uncertain_subject_scope |= bool(
                        self.subject_positions and self.subject_positions[-1] >= nearest)
            else:
                self.pop_html_ancestors(nearest)

    def handle_endtag(self, tag):
        self.initial_mode_open = False
        if self.plaintext:
            return
        if not self.foreign_contexts and not self.template_depth:
            if tag == "head" and "head" not in self.html_positions:
                # Close an implicit head, or ignore a repeated close.
                self.head_seen = self.head_finished = True
                return
            if tag in {"body", "html", "br"}:
                # These end tokens can start an implicit body after head.
                self.after_head_item = self.after_head_subject = False
                self.head_seen = self.head_finished = True
                self.close_implied({"head"}, {"template", "noscript", "html"})
        if self.time_text is not None:
            index, chunks = self.time_text
            self.time_text = None
            if tag == "time":
                self.microdata_dates[index] = ("time", "".join(chunks).strip(" \t\r\n\f"))
        if self.foreign_contexts:
            # A foreign end token may fall through to HTML parsing,
            # including a formatting element reconstructed after a stack
            # pop. Neither current stack membership nor the scoped-owner
            # flags alone can prove that the foreign boundary survives.
            if (tag in {"p", "br"} or
                    ((tag in self.html_positions or tag in self.detached_formatting)
                     and tag not in self.foreign_counts)):
                self.ambiguous = True
            if tag == self.foreign_contexts[-1]:
                self.foreign_contexts.pop()
                self.foreign_counts[tag] -= 1
                if not self.foreign_counts[tag]:
                    del self.foreign_counts[tag]
                if tag in self.FOREIGN_INTEGRATION:
                    self.foreign_integration -= 1
            elif tag in {"svg", "math"} or tag in self.FOREIGN_INTEGRATION:
                self.ambiguous = True
            return
        # Body/root end tags change insertion mode rather than removing
        # the active document owners. A later token can still belong to them.
        if tag in {"body", "html"} and not self.template_depth:
            return
        if tag in self.detached_formatting and not self.template_depth:
            # Repair can affect owners added after the original stack pop,
            # including blocks with no formatting attributes of their own.
            self.uncertain_microdata_scope |= bool(self.scope_positions)
            self.uncertain_subject_scope |= bool(self.subject_positions)
        if tag in self.html_positions:
            index = self.html_positions[tag][-1]
            if (self.template_depth and tag != "template" and
                    index < self.html_positions["template"][-1]):
                return
            if not self.template_depth:
                if tag == "head":
                    self.head_finished = True
                    self.after_head_item = index in self.scope_positions
                    self.after_head_subject = index in self.subject_positions
                elif tag not in self.SPECIAL and tag not in self.RECONSTRUCTABLE:
                    # An ignored generic close can invalidate later ownership.
                    if any(self.html_positions[name][-1] > index
                           for name in self.SPECIAL if name in self.html_positions):
                        self.ambiguous = True
            # Each tracked element is removed at most once, including
            # mismatched closes that implicitly discard intervening tags.
            self.pop_html_ancestors(index, explicit=True)
        if tag == "template" and self.template_depth:
            self.template_depth -= 1

    def handle_startendtag(self, tag, attrs):
        if self.plaintext:
            return
        # HTML non-void elements are not closed by a trailing slash.
        self.handle_starttag(tag, attrs)
        if self.foreign_contexts and self.foreign_contexts[-1] == tag:
            self.handle_endtag(tag)
        if tag in self.CDATA_CONTENT_ELEMENTS and not self.foreign_contexts:
            self.set_cdata_mode(tag)

    def has_unverified_subject(self, tag, attrs):
        # Only a document-root explicit absolute article subject is supported.
        # Do not interpret arbitrary RDFa graphs, prefixes or relative subjects.
        subjects = [(key, value) for key, value in attrs
                    if key in {"about", "resource", "typeof", "rel", "rev", "href", "src"}]
        if not subjects:
            return False
        if tag == "html" and self.article_url and subjects == [("about", self.article_url)]:
            raw = raw_evidence_attributes(self.get_starttag_text() or "", tag, attrs)
            if raw is not None and all(value is not None and
                    not ambiguous_attribute_reference(value) and unescape(value) == parsed
                    for (key, value, _), (_, parsed) in zip(raw, attrs) if key == "about"):
                return False
        return True

    def handle_starttag(self, tag, attrs):
        self.initial_mode_open = False
        if self.plaintext:
            return
        # Encoding prescan precedes template/tree processing. An explicit
        # UTF-8 BOM fixes browser decoding, but absent that proof even inert
        # declarations can influence encoding; reject conservatively.
        if (tag == "meta" and not (self.template_depth and self.utf8_bom) and
                not compatible_meta_encoding(attrs)):
            self.incompatible_encoding = True
        # Ignore repeated/late head tokens before touching time evidence.
        if not self.foreign_contexts and not self.template_depth:
            if tag == "head" and (self.head_seen or self.head_finished):
                return
            if tag != "html":
                # The first non-html start token opens either an explicit
                # head or an implicit head (possibly immediately closed).
                self.head_seen = True
        # A time element without datetime must not have element descendants.
        # Leave its reserved publication value invalid on malformed markup.
        self.time_text = None
        # Ignore ordinary foreign content; fail closed on unsupported
        # namespace transitions or possible HTML metadata at integration
        # points. Track nested root/integration contexts, not ordinary
        # foreign elements; a mismatched context close is ambiguous.
        # A body-content start token implicitly ends head, even when both
        # head end and body start tags are omitted. Preserve actual head
        # tokens, inert template content and noscript boundaries.
        if not self.foreign_contexts and not self.template_depth:
            if tag not in self.HEAD_TOKENS or (tag == "noscript" and self.head_finished):
                self.after_head_item = self.after_head_subject = False
                self.head_finished = True
                self.close_implied({"head"}, {"template", "noscript", "html"})
        if tag in {"svg", "math"}:
            self.push_foreign_context(tag)
            return
        if self.foreign_contexts:
            # A meta token can leave foreign content or enter HTML at an
            # integration point. Do not miss a possible redirect there.
            if not self.template_depth and refresh_directive(tag, attrs):
                self.active_refresh = True
            if (tag in self.FOREIGN_BREAKOUT or
                    (tag == "font" and any(key in {"color", "face", "size"} for key, _ in attrs)) or
                    (self.foreign_integration and tag in {"html", "link", "meta", "time", "template",
                                                         "plaintext", "script", "style", "textarea",
                                                         "xmp", "iframe", "noembed", "noframes", "noscript"})):
                self.ambiguous = True
            if tag in self.FOREIGN_INTEGRATION:
                # Nested integration names may themselves be HTML tokens.
                # Reject that unsupported transition rather than guess.
                if self.foreign_integration:
                    self.ambiguous = True
                self.push_foreign_context(tag)
                self.foreign_integration += 1
            return
        # A repeated active anchor (or nobr) can invoke formatting repair,
        # not ordinary nesting. Preserve uncertainty about all owners in
        # the affected suffix instead of silently dropping conflicting dates.
        if tag in {"a", "nobr"} and not self.template_depth:
            if tag in self.detached_formatting:
                # A reconstructed anchor can precede every currently
                # tracked owner; the tokenizer has no reliable suffix.
                self.uncertain_microdata_scope |= bool(self.scope_positions)
                self.uncertain_subject_scope |= bool(self.subject_positions)
            positions = self.html_positions.get(tag, ())
            if positions:
                nearest = positions[-1]
                marker = max((self.html_positions[name][-1] for name in
                              {"td", "th", "caption", "applet", "marquee", "object", "html"}
                              if name in self.html_positions), default=-1)
                if nearest > marker:
                    self.uncertain_microdata_scope |= bool(
                        self.scope_positions and self.scope_positions[-1] >= nearest)
                    self.uncertain_subject_scope |= bool(
                        self.subject_positions and self.subject_positions[-1] >= nearest)
        # Close common optional-end-tag scopes before attributing dates.
        # Never infer a closure across a nested list, table or template.
        if tag == "li":
            self.close_implied({"li"}, {"ul", "ol", "menu", "table", "template", "html"})
        if tag in {"dt", "dd"}:
            self.close_implied({"dt", "dd"}, {"dl", "table", "template", "html"})
        if (tag in {"address", "article", "aside", "blockquote", "center", "details", "dialog",
                    "dir", "div", "dl", "fieldset", "figcaption", "figure", "footer", "form",
                    "h1", "h2", "h3", "h4", "h5", "h6", "header", "hgroup", "hr", "listing",
                    "main", "menu", "nav", "ol", "p", "pre", "search", "section", "summary",
                    "ul", "li", "dt", "dd", "xmp"} or
                (tag == "table" and self.nonquirks is True)):
            self.close_implied({"p"}, self.PARAGRAPH_BARRIERS)
        elif tag == "table" and self.nonquirks is None and not self.template_depth:
            self.close_implied({"p"}, self.PARAGRAPH_BARRIERS, uncertain=True)
        if tag in {"caption", "colgroup", "thead", "tbody", "tfoot", "tr"}:
            self.close_implied({"colgroup", "caption"}, {"table", "template", "html"})
        if tag in {"td", "th", "tr", "thead", "tbody", "tfoot"}:
            self.close_implied({"td", "th"}, {"table", "template", "html"})
        if tag in {"tr", "thead", "tbody", "tfoot"}:
            self.close_implied({"tr"}, {"table", "template", "html"})
        if tag in {"thead", "tbody", "tfoot"}:
            self.close_implied({"thead", "tbody", "tfoot"}, {"table", "template", "html"})
        if not self.template_depth and tag in {"caption", "colgroup", "thead", "tbody", "tfoot", "tr", "td", "th"}:
            # A structural table token may pop foster-parented wrappers before
            # entering a row/cell. Preserve uncertainty across the transition,
            # rather than letting the new cell mask the table-mode ambiguity.
            table = self.html_positions.get("table", ())
            boundary = max((self.html_positions[name][-1] for name in
                            ("td", "th", "caption", "template")
                            if name in self.html_positions), default=-1)
            if table and table[-1] > boundary:
                structural = {"table", "thead", "tbody", "tfoot", "tr", "colgroup"}
                if (self.scope_positions and self.scope_positions[-1] > table[-1]
                        and self.html_ancestors[self.scope_positions[-1]] not in structural):
                    self.foster_table_items.add(table[-1])
                if (self.subject_positions and self.subject_positions[-1] > table[-1]
                        and self.html_ancestors[self.subject_positions[-1]] not in structural):
                    self.foster_table_subjects.add(table[-1])
        if tag not in {"area", "base", "br", "col", "embed", "hr", "img", "input", "link",
                       "meta", "param", "source", "track", "wbr"}:
            if any(key == "itemscope" for key, _ in attrs):
                self.scope_positions.append(len(self.html_ancestors))
            if self.has_unverified_subject(tag, attrs):
                self.subject_positions.append(len(self.html_ancestors))
            self.html_positions.setdefault(tag, []).append(len(self.html_ancestors))
            self.html_ancestors.append(tag)
        if tag == "plaintext":
            self.plaintext = True
        if self.plaintext:
            return
        if tag == "template":
            self.template_depth += 1
        if tag == "noscript":
            self.has_noscript = True
        if self.template_depth:
            return
        if refresh_directive(tag, attrs):
            self.active_refresh = True
        # Frameset insertion modes are outside the supported metadata subset.
        # Do not treat tokens discarded by the HTML tree builder as evidence.
        if tag == "frameset":
            self.ambiguous = True
            return
        # The alternate scripting-disabled pass is only a redirect guard;
        # never use fallback markup as publication evidence.
        if not self.scripting:
            return
        relevant = {"html": {"lang"}, "link": {"rel", "href"},
                    "meta": {"property", "itemprop", "content"}, "time": {"itemprop", "datetime"}}
        # Check evidence selectors before using their decoded values, and
        # then only the fields actually supplying publication evidence. Reject
        # a leading extra equals in unquoted evidence across parser versions.
        raw = self.get_starttag_text() or ""
        if tag in relevant:
            raw_attrs = raw_evidence_attributes(raw, tag, attrs)
            if raw_attrs is None:
                self.ambiguous = True
                return
            selectors = {"html": {"lang"}, "link": {"rel"},
                         "meta": {"property", "itemprop"}, "time": {"itemprop"}}[tag]
            selected = dict(attrs)
            fields = set(selectors)
            if tag == "link" and "canonical" in re.split(r"[ \t\r\n\f]+", (selected.get("rel") or "").lower()):
                fields.add("href")
            properties = re.split(r"[ \t\r\n\f]+", selected.get("itemprop") or "")
            document_date = (not self.scope_positions and "itemscope" not in selected
                             and not (tag == "meta" and self.after_head_item))
            rdfa_document = (not self.subject_positions and not self.has_unverified_subject(tag, attrs)
                             and not (tag == "meta" and self.after_head_subject))
            deferred_fields = set()
            if tag == "meta":
                if rdfa_document and (selected.get("property") in {"og:url", "article:published_time"} or
                                      (document_date and selected.get("property") == "datePublished")):
                    fields.add("content")
                elif document_date and any(prop in {"article:published_time", "datePublished"}
                                           for prop in properties):
                    deferred_fields.add("content")
            if tag == "time" and document_date and "datePublished" in properties:
                deferred_fields.add("datetime")
            for (key, value, unquoted), (_, parsed) in zip(raw_attrs, attrs):
                if key not in fields and key not in deferred_fields:
                    continue
                if ((value is not None and (ambiguous_attribute_reference(value) or
                                             (unquoted and value.startswith("=")))) or
                        (unescape(value) if value is not None else None) != parsed):
                    if key in fields:
                        self.ambiguous = True
                        return
                    # itemref can appear later in the page and invalidate
                    # ownership of every Microdata candidate.
                    self.microdata_ambiguous = True
        names = [key for key, _ in attrs if key in relevant.get(tag, set())]
        if len(names) != len(set(names)):
            self.ambiguous = True
            return
        data = dict(attrs)
        if tag == "html":
            self.langs.append(data.get("lang") or "")
        if tag == "link" and "canonical" in re.split(r"[ \t\r\n\f]+", (data.get("rel") or "").lower()):
            self.canonicals.append(data.get("href"))
        rdfa_document = (not self.subject_positions and not self.has_unverified_subject(tag, attrs)
                         and not (tag == "meta" and self.after_head_subject))
        if tag == "meta" and rdfa_document and data.get("property") == "og:url":
            self.og_urls.append(data.get("content"))
        properties = re.split(r"[ \t\r\n\f]+", data.get("itemprop") or "")
        # A potentially reconstructed item/subject or uncertain table
        # transition must not promote OR hide a later publication candidate.
        # Keep independent Open Graph evidence usable when only Microdata
        # ownership is uncertain and no affected candidate is encountered.
        prop = data.get("property")
        uncertain_item = (self.uncertain_microdata_scope or bool(self.uncertain_table_items)
                          or bool(self.foster_table_items))
        uncertain_subject = (self.uncertain_subject_scope or bool(self.uncertain_table_subjects)
                             or bool(self.foster_table_subjects))
        # Metadata in table insertion modes outside a cell or caption may
        # be foster-parented before the table. A scoped suffix is therefore
        # not reliable evidence for either presence or absence of a date.
        table = self.html_positions.get("table", ())
        if table:
            boundary = max((self.html_positions[name][-1] for name in
                            ("td", "th", "caption", "template")
                            if name in self.html_positions), default=-1)
            if table[-1] > boundary:
                uncertain_item |= bool(self.scope_positions and self.scope_positions[-1] >= table[-1])
                uncertain_subject |= bool(self.subject_positions and self.subject_positions[-1] >= table[-1])
        if tag == "meta" and (
                (uncertain_subject and prop in {"og:url", "article:published_time", "datePublished"})
                or (uncertain_item and prop == "datePublished")):
            self.ambiguous = True
        if uncertain_item and (
                (tag == "meta" and any(p in {"article:published_time", "datePublished"} for p in properties))
                or (tag == "time" and "datePublished" in properties)):
            self.microdata_ambiguous = True
        # Without a verified mapping from a Microdata item to the candidate
        # URL, its dates are not document-level publication evidence.
        # Fall back to the origin's existing date authority instead.
        document_date = (not self.scope_positions and "itemscope" not in data
                         and not (tag == "meta" and self.after_head_item))
        # itemref can attach a distant subtree (including a forward reference)
        # to another item. Without a browser-grade ownership graph, do not use
        # Microdata dates from such a document. Open Graph is independent.
        if "itemscope" in data and any(key == "itemref" and (value or "").strip(" \t\r\n\f")
                                       for key, value in attrs):
            self.has_itemref = True
        # Open Graph is independent of Microdata, but an explicit RDFa
        # subject or a scoped generic property is not document evidence.
        if tag == "meta" and rdfa_document and (
                data.get("property") == "article:published_time" or
                (document_date and data.get("property") == "datePublished")):
            self.published.append(("meta", data.get("content")))
        elif document_date and tag == "meta" and any(
                prop in {"article:published_time", "datePublished"} for prop in properties):
            self.microdata_dates.append(("meta", data.get("content")))
        if document_date and tag == "time" and "datePublished" in properties:
            if "datetime" not in data:
                self.time_text = (len(self.microdata_dates), [])
            self.microdata_dates.append(("time", data.get("datetime")))

    def close(self):
        super().close()
        if not self.has_itemref:
            self.ambiguous |= self.microdata_ambiguous
            self.published.extend(self.microdata_dates)
        self.microdata_dates.clear()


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
    # Marked sections are context-dependent in HTML5 and not handled
    # consistently by HTMLParser across versions. Reject unsupported syntax
    # before tokenization, even in otherwise inert markup.
    # HTMLParser differs from HTML5 on abruptly closed comments. Reject
    # unsupported delimiters conservatively, even in inert text.
    if "<![" in text or re.search(r"<!--(?:>|->)|--!>|--[ \t\r\n\f]+>", text):
        return None, "ambiguous_page_metadata"
    try:
        meta.feed(text)
        meta.close()
        alternate = None
        if meta.has_noscript:
            alternate = PageMeta(utf8_bom=meta.utf8_bom, scripting=False)
            alternate.feed(text)
            alternate.close()
    except ValueError:
        # Malformed character references in active markup cannot establish
        # trustworthy metadata, but must not discard healthy sibling articles.
        return None, "ambiguous_page_metadata"
    if (meta.incompatible_encoding or meta.active_refresh or
            (alternate is not None and alternate.active_refresh)):
        return None, "invalid_article_representation"
    if alternate is not None and (alternate.ambiguous or alternate.foreign_contexts or
            alternate.template_depth or alternate.cdata_elem not in (None, "plaintext")):
        return None, "ambiguous_page_metadata"
    if (meta.ambiguous or meta.foreign_contexts or meta.template_depth or
            meta.cdata_elem not in (None, "plaintext")):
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
