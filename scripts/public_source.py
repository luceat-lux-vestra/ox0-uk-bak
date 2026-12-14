"""Public web source contract: editorial text, URL admission and bounded transport."""
from http.client import HTTPException
from pathlib import Path
import re
import subprocess
import sys
import unicodedata
from urllib.error import HTTPError, URLError
from urllib.parse import unquote, urlsplit
from urllib.request import Request, build_opener

import curation_core as core
import curation_http as transport
import validate_site as vs
from marketplace import update_url_allowed


def english_title(value, limit):
    if not isinstance(value, str):
        return None
    title = " ".join(value.split())
    if (not title or len(title) > limit or not vs.public_text_allowed(title) or
            not vs.public_display_allowed(title)):
        return None
    if any(unicodedata.category(c) in {"Cc", "Cf"} or c in "<>" for c in title):
        return None
    letters = [c for c in title if c.isalpha()]
    if not letters:
        return None
    return title


def editorial_text_allowed(value, limit):
    """Policy and projected editorial strings must already be normalized."""
    return isinstance(value, str) and english_title(value, limit) == value


def publication_language(value, allowed):
    """Bound the accepted application subset of language tags."""
    if not (isinstance(value, str) and len(value) <= 63 and
            re.fullmatch(r"[A-Za-z]{2}(?:-[A-Za-z0-9]{1,8})*", value) is not None):
        return False
    primary, *subtags = value.lower().split("-")
    if primary not in allowed:
        return False
    return language_tag_tail(subtags)


def language_tag_tail(subtags):
    """Optional script/region, distinct variants/extensions, and private use."""
    index = 0
    if index < len(subtags) and re.fullmatch(r"[a-z]{4}", subtags[index]):
        index += 1
    if index < len(subtags) and re.fullmatch(r"(?:[a-z]{2}|[0-9]{3})", subtags[index]):
        index += 1
    variants = set()
    while index < len(subtags) and re.fullmatch(r"(?:[a-z0-9]{5,8}|[0-9][a-z0-9]{3})", subtags[index]):
        if subtags[index] in variants:
            return False
        variants.add(subtags[index])
        index += 1
    used = set()
    while index < len(subtags):
        singleton = subtags[index]
        if len(singleton) != 1 or singleton in used:
            return False
        index += 1
        if singleton == "x":
            return index < len(subtags)
        used.add(singleton)
        start = index
        while index < len(subtags) and len(subtags[index]) >= 2:
            index += 1
        if start == index:
            return False
    return True


# HTTP request-target interoperability bound, below native worker argv limits.
MAX_PUBLIC_URL_BYTES = 8192


def public_url(value, host, *, root=False):
    try:
        if (not isinstance(value, str) or len(value) > MAX_PUBLIC_URL_BYTES or
                not value.isascii() or any(ord(c) <= 32 or ord(c) == 127 for c in value)):
            return None
        u = urlsplit(value)
        # RFC 3986 path syntax: require percent-encoding for raw characters
        # outside pchar, so the browser and HTTP worker use the same spelling.
        if re.fullmatch(r"(?:[A-Za-z0-9._~!$&'()*+,;=:@/-]|%[0-9A-Fa-f]{2})+", u.path) is None:
            return None
        path = unquote(u.path, errors="strict")
        valid = (value.startswith("https://") and vs.navigation_allowed(value) and
                 u.scheme == "https" and u.netloc == host and
                 "?" not in value and "#" not in value and
                 not u.query and not u.fragment and u.path.startswith("/") and
                 vs.public_text_allowed(value) and vs.public_text_allowed(path) and
                 (root or u.path != "/") and "%" not in path and
                 not any(c in path for c in "\\<>\r\n\t?#") and
                 not any(part in {".", ".."} for part in path.split("/")) and
                 not any(ord(c) < 32 or ord(c) == 127 for c in path))
        return value if valid else None
    except (ValueError, TypeError, UnicodeError, AttributeError):
        return None


# Strict HTTP parameter subset: ASCII tokens and quoted strings with HTTP
# quoted-pair escapes. Reject ambiguous/malformed syntax rather than allowing
# an email MIME parser to hide a later browser-visible charset.
HTTP_PARAMETER = re.compile(
    r"""[ \t]*;[ \t]*([!#$%&'*+\-.^_\x60|~0-9A-Za-z]+)="""
    r"""(?:([!#$%&'*+\-.^_\x60|~0-9A-Za-z]+)|"((?:[\t\x20-\x21\x23-\x5b\x5d-\x7e]|\\[\t\x20-\x7e])*)")[ \t]*"""
)


HTTP_TOKEN = r"[!#$%&'*+\-.^_`|~0-9A-Za-z]+"
HTTP_MEDIA_TYPE = re.compile(HTTP_TOKEN + "/" + HTTP_TOKEN)
HTTP_DISPOSITION = re.compile(HTTP_TOKEN)
# RFC 6266 inherits optional whitespace around "="; media parameters do not.
DISPOSITION_PARAMETER = re.compile(HTTP_PARAMETER.pattern.replace(")=", r")[ \t]*=[ \t]*", 1))
EMPTY_MEDIA_PARAMETER = re.compile(r"[ \t]*;[ \t]*(?=;|$)")
EXTENDED_DISPOSITION_VALUE = re.compile(
    r"(?:UTF-8|ISO-8859-1)'([A-Za-z0-9-]*)'"
    r"(?:[A-Za-z0-9!#$&+\-.^_`|~]|%[0-9A-Fa-f]{2})*", re.IGNORECASE | re.ASCII)

# Fixed grandfathered tags from RFC 5646 section 2.1, not a mutable registry.
GRANDFATHERED_LANGUAGE_TAGS = frozenset((
    "en-gb-oed", "i-ami", "i-bnn", "i-default", "i-enochian", "i-hak",
    "i-klingon", "i-lux", "i-mingo", "i-navajo", "i-pwn", "i-tao",
    "i-tay", "i-tsu", "sgn-be-fr", "sgn-be-nl", "sgn-ch-de",
    "art-lojban", "cel-gaulish", "no-bok", "no-nyn", "zh-guoyu",
    "zh-hakka", "zh-min", "zh-min-nan", "zh-xiang",
))


def extended_disposition_valid(token):
    """Check RFC 8187 syntax, including RFC 5646 structural language tags."""
    match = EXTENDED_DISPOSITION_VALUE.fullmatch(token)
    if match is None:
        return False
    language = match.group(1).lower()
    if not language or language in GRANDFATHERED_LANGUAGE_TAGS:
        return True
    primary, *subtags = language.split("-")
    if any(re.fullmatch(r"[a-z0-9]{1,8}", part) is None for part in subtags):
        return False
    if primary == "x":
        return bool(subtags)
    if re.fullmatch(r"[a-z]{2,8}", primary) is None:
        return False
    if len(primary) <= 3:
        # Up to three extlang subtags may precede script and region.
        index = 0
        while index < min(3, len(subtags)) and re.fullmatch(r"[a-z]{3}", subtags[index]):
            index += 1
        subtags = subtags[index:]
    return language_tag_tail(subtags)


def unambiguous_header(values, primary_pattern):
    """Return a single concrete header kind only after its full syntax validates."""
    if len(values) != 1:
        return None
    primary, separator, suffix = values[0].partition(";")
    kind = primary.strip(" \t").lower()
    if primary_pattern.fullmatch(kind) is None or "*" in kind.split("/"):
        return None
    parameters = separator + suffix
    disposition = primary_pattern is HTTP_DISPOSITION
    parameter_pattern = DISPOSITION_PARAMETER if disposition else HTTP_PARAMETER
    offset, seen = 0, set()
    while offset < len(parameters):
        match = parameter_pattern.match(parameters, offset)
        if match is None:
            empty = None if disposition else EMPTY_MEDIA_PARAMETER.match(parameters, offset)
            if empty is None:
                return None
            offset = empty.end()
            continue
        name, token, _ = match.groups()
        name = name.lower()
        if name in seen:
            return None
        if disposition and name.endswith("*") and (
                token is None or not extended_disposition_valid(token)):
            return None
        seen.add(name)
        offset = match.end()
    return kind


UTF8_LABELS = frozenset({"utf-8", "utf8", "unicode-1-1-utf-8", "unicode11utf8",
                         "unicode20utf8", "x-unicode20utf8"})


def utf8_label(value):
    return isinstance(value, str) and value.strip(" \t\r\n\f").lower() in UTF8_LABELS


class ArticleRepresentationError(core.CollectionError):
    """A returned article representation is definitively ineligible."""


def require_representation(condition, message, *, live):
    if not condition:
        error = core.CollectionError if live else ArticleRepresentationError
        raise error(message)


def live_text_charset(content_type, *, live=True, context=None):
    parameter_context = context or ("live" if live else "public article")
    context = context or ("live artifact" if live else "public article")
    _, separator, suffix = content_type.partition(";")
    remaining = separator + suffix
    offset, charsets = 0, []
    while offset < len(remaining):
        match = HTTP_PARAMETER.match(remaining, offset)
        if match is None:
            empty = EMPTY_MEDIA_PARAMETER.match(remaining, offset)
            if empty is not None:
                offset = empty.end()
                continue
        require_representation(match is not None, "invalid " + parameter_context + " Content-Type parameters", live=live)
        name, token, quoted = match.groups()
        if name.lower() == "charset":
            value = token if token is not None else re.sub(r"\\(.)", r"\1", quoted)
            charsets.append(value.strip(" \t").lower())
        offset = match.end()
    require_representation(not charsets or (len(charsets) == 1 and charsets[0] in UTF8_LABELS),
                           context + " requires UTF-8 charset", live=live)


def xml_response_charset(content_type, *, context):
    # The body, not an XML MIME label, establishes evidence. An explicit
    # nonempty field must nevertheless identify one unambiguous media type.
    if not content_type.strip(" \t"):
        return
    media = content_type.partition(";")[0].strip(" \t")
    core.need(HTTP_MEDIA_TYPE.fullmatch(media) is not None and "*" not in media.split("/"),
              "invalid " + context + " Content-Type media type")
    live_text_charset(content_type, context=context)


def request_public(opener, url, host, limit, accept, timeout, *, live=False):
    """Worker-side bounded HTTP request; no redirects or credentials."""
    headers = {"User-Agent": "ox0-public-curation", "Accept": accept, "Accept-Encoding": "identity"}
    if live:
        headers.update({"User-Agent": "ox0-public-verification",
                        "Cache-Control": "no-cache", "Accept-Encoding": "identity"})
    document_candidate = True
    try:
        with opener.open(Request(url, headers=headers), timeout=timeout) as response:
            core.need(response.geturl() == url, "publication redirect rejected")
            core.need(response.status == 200 and "Content-Range" not in response.headers,
                      "public source requires full HTTP 200 response")
            codings = response.headers.get_all("Content-Encoding") or []
            core.need(not codings or all(part.strip(" \t").lower() == "identity"
                      for coding in codings for part in coding.split(",")),
                      "public source requires identity content encoding")
            expected_type = {vs.CANONICAL: "text/html",
                             vs.CANONICAL + "styles.css": "text/css",
                             vs.CANONICAL + "robots.txt": "text/plain"}.get(url) if live else None
            # Accept is a request preference, not proof of the representation.
            # HTML evidence must be a document; feed/XML/JSON remain body-validated.
            article = not live and accept == "text/html"
            if article:
                # A transport failure is never definitive article ineligibility.
                body = transport.read_bounded(response, limit)
                expected_type = "text/html"
            if expected_type is not None:
                media_types = response.headers.get_all("Content-Type") or []
                if article:
                    # A confirmed non-document has no UTF-8 article contract.
                    # Framing was already checked; retain origin failures for
                    # malformed bytes in actual or ambiguous HTML responses.
                    media = unambiguous_header(media_types, HTTP_MEDIA_TYPE)
                    dispositions = response.headers.get_all("Content-Disposition") or []
                    disposition = unambiguous_header(dispositions, HTTP_DISPOSITION)
                    document_candidate = not (
                        (not media_types or media is not None) and
                        (not dispositions or disposition is not None) and
                        ((media is not None and media != "text/html") or
                         disposition == "attachment"))
                require_representation(
                    len(media_types) == 1 and
                    media_types[0].split(";", 1)[0].strip(" \t").lower() == expected_type,
                    ("live artifact" if live else "public article") +
                    " requires " + expected_type + " content type", live=live)
                # Do not accept bytes which browsers would decode using a
                # conflicting HTTP charset. Both text contracts require UTF-8.
                live_text_charset(media_types[0], live=live)
                if expected_type == "text/html":
                    require_representation(
                        "Refresh" not in response.headers,
                        ("live homepage" if live else "public article") +
                        " must not redirect via Refresh", live=live)
                    dispositions = response.headers.get_all("Content-Disposition") or []
                    require_representation(
                        not dispositions or
                        unambiguous_header(dispositions, HTTP_DISPOSITION) == "inline",
                        ("live homepage" if live else "public article") +
                        " requires inline content disposition", live=live)
            if live and url == vs.CANONICAL + "sitemap.xml":
                # XML media types are not restricted here, but a declared HTTP
                # charset must agree with the staged UTF-8 XML representation.
                media_types = response.headers.get_all("Content-Type") or []
                require_representation(len(media_types) <= 1,
                                       "ambiguous live sitemap Content-Type", live=True)
                if media_types:
                    xml_response_charset(media_types[0], context="live sitemap")
            if not live and accept in {"application/rss+xml, application/xml", "application/xml"}:
                # Feed and sitemap evidence is parsed as UTF-8. A MIME label
                # is not required, but an explicit charset must agree.
                media_types = response.headers.get_all("Content-Type") or []
                core.need(len(media_types) <= 1, "ambiguous public XML Content-Type")
                if media_types:
                    xml_response_charset(media_types[0], context="public XML")
            return body if article else transport.read_bounded(response, limit)
    except ArticleRepresentationError:
        # Header rejection happens only after the bounded article body is read.
        # Accepted articles are decoded by the verifier instead. A complete
        # non-document or attachment must not invalidate its healthy siblings.
        if not document_candidate:
            raise
        try:
            body.decode("utf-8-sig")
        except UnicodeError:
            raise core.CollectionError("invalid public source encoding") from None
        raise
    except HTTPError as exc:
        code = exc.code
        exc.close()
        raise core.CollectionError("public source HTTP " + str(code) + ": " + host + urlsplit(url).path) from None
    except (URLError, OSError, TimeoutError, HTTPException):
        raise core.CollectionError("public source transport unavailable: " + host + urlsplit(url).path) from None


def run_public_worker(command, timeout, limit):
    """Stop slow requests even during DNS, header or body reads."""
    try:
        result = subprocess.run(command, capture_output=True, timeout=timeout, check=False)
    except subprocess.TimeoutExpired:
        # subprocess.run kills and reaps the worker before raising.
        raise core.CollectionError("public source deadline exceeded") from None
    except OSError:
        raise core.CollectionError("public source worker unavailable") from None
    if result.returncode in (2, 3):
        error = ArticleRepresentationError if result.returncode == 3 else core.CollectionError
        raise error(result.stderr.decode("utf-8", errors="replace")[:512])
    core.need(result.returncode == 0, "public source worker failed")
    core.need(len(result.stdout) <= limit, "response too large")
    return result.stdout


def fetch_live_file(name, limit, timeout):
    """Read only a canonical public artifact under the shared hard request deadline."""
    core.need(name in vs.PUBLIC and timeout > 0, "invalid live verification request")
    url = vs.CANONICAL + ("" if name == "index.html" else name)
    return run_public_worker([sys.executable, str(Path(__file__).resolve()), url,
                              urlsplit(url).netloc, str(limit), "*/*", str(timeout), "live"],
                             timeout, limit)


class FeedClient:
    def __init__(self, p):
        self.timeout = p["collection"]["timeout_seconds"]
        self.marketplace = p["advanced"]["portfolio"]["marketplace"]

    def get(self, url, host, limit, accept, *, timeout=None):
        timeout = self.timeout if timeout is None else min(self.timeout, timeout)
        core.need(timeout > 0, "public source deadline exceeded")
        core.need(isinstance(url, str) and len(url) <= MAX_PUBLIC_URL_BYTES and url.isascii() and
                  (public_url(url, host) or (host == self.marketplace["host"] and
                   update_url_allowed(url, self.marketplace))), "invalid publication source URL")
        return run_public_worker([sys.executable, str(Path(__file__).resolve()), url, host,
                                  str(limit), accept, str(timeout)], timeout, limit)


if __name__ == "__main__":
    # Only the validated, public request arguments cross the worker boundary.
    url, host, limit, accept, timeout, *mode = sys.argv[1:]
    try:
        core.need(mode in ([], ["live"]), "invalid public worker mode")
        data = request_public(build_opener(transport.NoRedirect()), url, host,
                              int(limit), accept, float(timeout), live=bool(mode))
    except core.CollectionError as exc:
        sys.stderr.buffer.write(str(exc).encode("utf-8"))
        raise SystemExit(3 if isinstance(exc, ArticleRepresentationError) else 2) from None
    sys.stdout.buffer.write(data)
