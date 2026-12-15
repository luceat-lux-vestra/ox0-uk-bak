"""Validate the public contract and optionally stage an explicit Pages artifact."""
import argparse
from html_tree import HTML, HTMLTreeError, parse_html
from pathlib import Path
import re
import shutil
import unicodedata
from urllib.parse import unquote
import xml.etree.ElementTree as ET

ROOT = Path(__file__).resolve().parents[1]
PUBLIC = ("index.html", "styles.css", "robots.txt", "sitemap.xml")
CANONICAL = "https://ox0.uk/"
REQUIRED_LINKS = {
    "#main", "#projects", "#about", "./",
    "https://ek.ox0.uk/", "https://r2a.ox0.uk/", "https://blog.ox0.uk/",
    "https://github.com/luceat-lux-vestra",
}
FORBIDDEN = ("npm.ox0.uk", "stats.ox0.uk", "syncthing.ox0.uk")
# Explicit output contract, independent of the runtime Unicode database.
# Surrogates are not UTF-8 encodable Unicode scalar values.
DISALLOWED_PUBLIC_CHARACTERS = re.compile(
    r"[\u1100-\u11ff\u302e-\u302f\u3130-\u318f\u3200-\u321e\u3260-\u327f"
    r"\ua960-\ua97f\uac00-\ud7a3\ud7b0-\ud7ff\ud800-\udfff\uffa0-\uffdc]")


def require(condition, message):
    if not condition:
        raise SystemExit(f"FAIL: {message}")


def public_text_allowed(value):
    return not any(host in value.casefold() for host in FORBIDDEN)


def public_characters_allowed(value):
    return DISALLOWED_PUBLIC_CHARACTERS.search(value) is None


def public_display_allowed(value):
    """English display-text subset: Latin letters, punctuation and symbols."""
    return public_characters_allowed(value) and all(
        unicodedata.category(c) != "Cf" and
        (not c.isalpha() or "LATIN" in unicodedata.name(c, "")) for c in value)


DISPLAY_ATTRIBUTES = frozenset({"alt", "title", "aria-label", "aria-description",
                                "aria-valuetext", "aria-roledescription", "aria-placeholder",
                                "aria-braillelabel", "aria-brailleroledescription",
                                "placeholder", "label", "summary"})
NON_DISPLAY_INPUT_TYPES = frozenset({"hidden", "checkbox", "radio", "file", "image", "range", "color"})
SOCIAL_DISPLAY_METADATA = frozenset({"og:title", "og:description", "og:site_name",
                                     "og:image:alt", "twitter:title",
                                     "twitter:description", "twitter:image:alt"})
DISPLAY_META_NAMES = SOCIAL_DISPLAY_METADATA | {"description", "author", "keywords", "application-name"}


def navigation_allowed(value):
    return isinstance(value, str) and (value.startswith(("#", "https://")) or value == "./")


def check_public_text(value, context):
    require(public_text_allowed(value), f"operations host in {context}")


class Site:
    """Validate authored-site policy on the HTML5 tree, not tokenizer state."""
    FOREIGN_DECORATION = frozenset(
        "svg math g path rect circle ellipse line polyline polygon title desc defs "
        "lineargradient radialgradient stop clippath mask text tspan "
        "mrow mi mn mo ms mtext mspace mfrac msqrt mroot msub msup msubsup "
        "mover munder munderover mtable mtr mtd".split())
    FOREIGN_TEXT = frozenset({"title", "desc", "mi", "mn", "mo", "ms", "mtext"})
    TEXT_ONLY = frozenset({"title", "textarea", "xmp", "noembed", "noframes"})

    def __init__(self):
        self.ids = set()
        self.document_ids = set()
        self.links = set()
        self.canonicals = []
        self.stylesheets = []
        self.h1 = 0
        self.main = 0
        self.text = []
        self.parts = []

    def feed(self, data):
        self.parts.append(data)

    def close(self):
        source = "".join(self.parts)
        try:
            tree = parse_html(source)
        except HTMLTreeError as exc:
            raise SystemExit("FAIL: HTML parser unavailable or failed") from exc
        nodes = tree["nodes"]
        require("duplicate-attribute" not in tree["errors"], "duplicate attribute")
        foreign_context = []
        datalist_context = []
        has_foreign = False
        for node in nodes:
            parent = node["parent"]
            tag = node["name"].lower()
            foreign = node["ns"] is not None and node["ns"] != HTML
            inherited_foreign = parent >= 0 and foreign_context[parent]
            foreign_context.append(foreign or inherited_foreign)
            has_foreign |= foreign
            datalist = (parent >= 0 and node["name"] != "#document-fragment"
                        and datalist_context[parent])
            datalist_context.append(datalist or (tag == "datalist" and not foreign))
            if tag == "#text":
                data = node["text"]
                check_public_text(data, "HTML text")
                self.text.append(data)
                continue
            if node["ns"] is None:
                continue
            attrs = dict(node["attrs"])
            if foreign or inherited_foreign:
                require(foreign and tag in self.FOREIGN_DECORATION and
                        not (inherited_foreign and nodes[parent]["name"].lower() in self.FOREIGN_TEXT),
                        "unsupported foreign decoration")
                start = node["start"]
                require(start is not None and (node["end"] is not None or
                        source[start[0]:start[1]].endswith("/>")),
                        "unsupported foreign decoration: unclosed context")
            elif tag in self.TEXT_ONLY:
                require(node["end"] is not None, "unclosed foreign or text-only context")
            self.check_element(tag, attrs, node, foreign_context[-1], datalist)
        # An authored site must not rely on error recovery; bare fragments
        # used by the validator API may omit the document type.
        errors = set(tree["errors"]) - {"missing-doctype"}
        require(not errors, "unsupported foreign decoration or invalid HTML structure"
                if has_foreign else "invalid HTML structure")

    def check_element(self, tag, attrs, node, foreign, datalist):
        input_type = attrs.get("type") or "text"
        non_display_input = input_type.isascii() and input_type.lower() in NON_DISPLAY_INPUT_TYPES
        for key, value in attrs.items():
            check_public_text(unquote(value), f"HTML attribute on {tag}")
            require(public_characters_allowed(value), f"invalid public attribute characters: {key}")
            display = key in DISPLAY_ATTRIBUTES or (key == "abbr" and tag == "th") or (
                key == "value" and tag == "input" and not non_display_input) or (
                key == "value" and tag == "option" and datalist) or (
                key == "content" and tag == "meta" and
                ((attrs.get("name") or "").lower() in DISPLAY_META_NAMES or
                 (attrs.get("property") or "").lower() in SOCIAL_DISPLAY_METADATA))
            if display:
                require(public_display_allowed(value), f"invalid public attribute characters: {key}")
        require(tag not in {"script", "iframe", "object", "embed", "noscript", "plaintext"},
                f"runtime content: {tag}")
        require(not any(key.startswith("on") for key in attrs), f"inline event handler on {tag}")
        active = not node["inert"]
        active_html = active and not foreign and tag != "template"
        if "id" in attrs:
            ident = attrs["id"]
            require(ident, "duplicate or empty id")
            if active:
                require(ident not in self.document_ids, f"duplicate or empty id: {ident}")
                self.document_ids.add(ident)
            if active_html:
                self.ids.add(ident)
        if active_html and tag == "html" and node["start"] is not None:
            require(attrs.get("lang"), "missing document language")
        if active_html and tag == "h1":
            self.h1 += 1
        if active_html and tag == "main":
            self.main += 1
        if tag == "a":
            href = attrs.get("href") or ""
            require(navigation_allowed(href), f"unsupported navigation: {href}")
            if active_html:
                self.links.add(href)
        if active_html and tag == "link" and attrs.get("rel") == "canonical":
            self.canonicals.append(attrs.get("href"))
        if active_html and tag == "link" and attrs.get("rel") == "stylesheet":
            self.stylesheets.append(attrs.get("href"))


def validate(root=None):
    root = ROOT if root is None else root
    for name in PUBLIC:
        path = root / name
        require(path.is_file() and not path.is_symlink() and path.stat().st_size,
                f"missing, empty or symlinked public file: {name}")
        check_public_text(path.read_text(encoding="utf-8"), name)

    html = (root / "index.html").read_text(encoding="utf-8")
    require(public_characters_allowed(html), "invalid public HTML characters")
    site = Site()
    site.feed(html)
    site.close()
    check_public_text("".join(site.text), "HTML text")
    require(public_display_allowed("".join(site.text)), "invalid public text characters")
    require(site.canonicals == [CANONICAL], "canonical mismatch")
    require(site.stylesheets == ["./styles.css"], "stylesheet contract mismatch")
    require(site.h1 == 1 and site.main == 1, "expected one h1 and one main")
    require(site.links >= REQUIRED_LINKS, f"missing links: {REQUIRED_LINKS - site.links}")
    require(all(link[1:] in site.ids for link in site.links if link.startswith("#")),
            "broken fragment link")
    ns = {"s": "http://www.sitemaps.org/schemas/sitemap/0.9"}
    xml = (root / "sitemap.xml").read_text(encoding="utf-8")
    # This fixed-format sitemap never needs a DTD or entity declarations.
    require("<!DOCTYPE" not in xml and "<!ENTITY" not in xml, "sitemap DTD or entity declaration")
    sitemap = ET.fromstring(xml)
    require(sitemap.tag == "{" + ns["s"] + "}urlset", "invalid sitemap root")
    entries = sitemap.findall("s:url", ns)
    require(len(entries) == 1 and len(sitemap) == 1, "sitemap mismatch")
    locs = entries[0].findall("s:loc", ns)
    require(len(entries[0]) == 1 and len(locs) == 1 and not len(locs[0]) and
            locs[0].text == CANONICAL and not entries[0].attrib and not locs[0].attrib and
            not (entries[0].text or "").strip(" \t\r\n") and not (locs[0].tail or "").strip(" \t\r\n") and
            not (sitemap.text or "").strip(" \t\r\n") and not (entries[0].tail or "").strip(" \t\r\n"),
            "sitemap mismatch")
    robots = (root / "robots.txt").read_text(encoding="utf-8").splitlines()
    require([line for line in robots if line.startswith("Sitemap:")] ==
            [f"Sitemap: {CANONICAL}sitemap.xml"], "robots sitemap mismatch")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--stage", type=Path)
    args = parser.parse_args()
    validate()
    if args.stage:
        # Refuse pre-existing directories rather than accidentally publishing extra files.
        args.stage.mkdir(parents=True, exist_ok=False)
        for name in PUBLIC:
            shutil.copyfile(ROOT / name, args.stage / name)
        require({path.name for path in args.stage.iterdir()} == set(PUBLIC),
                "unexpected artifact contents")
    print("PASS: public site contract")


if __name__ == "__main__":
    main()
