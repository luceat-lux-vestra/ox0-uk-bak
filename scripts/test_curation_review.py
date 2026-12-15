"""Regression fixtures for final review findings, using no network."""
from email.message import Message
from http.client import HTTPResponse, IncompleteRead
from io import BytesIO
import json
import sys
from urllib.error import HTTPError
from hashlib import sha256
from datetime import datetime, timezone
from copy import deepcopy
import unittest
from unittest.mock import patch, MagicMock

import curation_core as core
import github_source as gh
import curation_http as transport
from curation_test_fixtures import publication_sources
import advanced_curation as ac
import portfolio_source as portfolio
import public_source as publics
import publication_source as publications
import repository_source as repositories
import curation_publish as pub
from test_focus_curation import Scripted
import validate_site as vs

NOW = datetime(2026, 12, 10, tzinfo=timezone.utc)


def response(data=b"{}", length=None, error=None, url="https://ek.ox0.uk/test"):
    res = MagicMock()
    res.__enter__.return_value = res
    res.headers = Message()
    res.status = 200
    if length is not None:
        res.headers["Content-Length"] = str(length)
    res.geturl.return_value = url
    res.read.return_value = data
    if error is not None:
        res.read.side_effect = error
    return res


class TransportTest(unittest.TestCase):
    def setUp(self):
        self.p = ac.load()

    def test_bounded_read_requires_complete_declared_length(self):
        self.assertEqual(transport.read_bounded(response(length=2), 10), b"{}")
        self.assertEqual(transport.read_bounded(response(), 10), b"{}")
        for res in (response(length=3), response(length=11), response(length="invalid"),
                    response(data=b"01234567890")):
            with self.assertRaises(core.CollectionError):
                transport.read_bounded(res, 10)

    def test_large_valid_cap_and_chunk_size_use_bounded_reads(self):
        class BoundedStream(BytesIO):
            def read(self, size=-1):
                if not 0 <= size <= core.READ_BLOCK_BYTES:
                    raise AssertionError("unbounded individual read")
                return super().read(size)

        class Socket:
            def __init__(self, wire):
                self.wire = wire

            def makefile(self, *args):
                return BoundedStream(self.wire)

        cap = sys.maxsize - 1
        for fields, wire in (
                (b"", b"abcdef"),
                (b"Content-Length: 6\r\n", b"abcdef"),
                (b"Transfer-Encoding: chunked\r\n", b"6\r\nabcdef\r\n0\r\n\r\n")):
            with self.subTest(fields=fields), patch.object(core, "READ_BLOCK_BYTES", 4):
                for limit in (6, cap):
                    with HTTPResponse(Socket(b"HTTP/1.1 200 OK\r\n" + fields + b"\r\n" + wire)) as res:
                        res.begin()
                        self.assertEqual(transport.read_bounded(res, limit), b"abcdef")
                with HTTPResponse(Socket(b"HTTP/1.1 200 OK\r\n" + fields + b"\r\n" + wire)) as res:
                    res.begin()
                    with self.assertRaisesRegex(core.CollectionError, "response too large"):
                        transport.read_bounded(res, 5)

    def test_feed_incomplete_chunk_and_length_route_to_collection_error(self):
        url = "https://ek.ox0.uk/test"
        for res in (response(error=IncompleteRead(b"{}")), response(length=3)):
            opener = MagicMock()
            opener.open.return_value = res
            with self.assertRaises(core.CollectionError):
                publics.request_public(opener, url, "ek.ox0.uk", 10, "application/json", 1)
        opener = MagicMock()
        opener.open.return_value = response(length=2)
        self.assertEqual(publics.request_public(opener, url, "ek.ox0.uk", 10, "application/json", 1), b"{}")

    def test_public_request_requires_full_representation(self):
        url = "https://ek.ox0.uk/test"
        for status, content_range in ((206, None), (200, "bytes 0-1/10"), (200, ""), (204, None)):
            res = response(length=2)
            res.status = status
            if content_range is not None:
                res.headers["Content-Range"] = content_range
            opener = MagicMock()
            opener.open.return_value = res
            with self.assertRaisesRegex(core.CollectionError, "full HTTP 200"):
                publics.request_public(opener, url, "ek.ox0.uk", 10, "application/json", 1)
            res.read.assert_not_called()
        self.assertIsNone(publics.public_url("https://ek.ox0.uk/caf\u00e9", "ek.ox0.uk"))
        self.assertEqual(publics.public_url("https://ek.ox0.uk/caf%C3%A9", "ek.ox0.uk"),
                         "https://ek.ox0.uk/caf%C3%A9")

    def test_live_verification_requires_identity_content_encoding(self):
        url = "https://ek.ox0.uk/test"
        for headers in (["gzip"], [""], ["identity", "br"], ["identity, gzip"]):
            res = response(length=2)
            for value in headers:
                res.headers["Content-Encoding"] = value
            opener = MagicMock()
            opener.open.return_value = res
            with self.subTest(headers=headers), self.assertRaisesRegex(core.CollectionError, "identity content encoding"):
                publics.request_public(opener, url, "ek.ox0.uk", 10, "application/json", 1, live=True)
            res.read.assert_not_called()
        for headers in ([], ["Identity"]):
            res = response(length=2)
            for value in headers:
                res.headers["Content-Encoding"] = value
            opener = MagicMock()
            opener.open.return_value = res
            self.assertEqual(publics.request_public(opener, url, "ek.ox0.uk", 10, "application/json", 1, live=True), b"{}")

    def test_article_transport_requires_html_representation(self):
        url = "https://ek.ox0.uk/test"
        opener = MagicMock()
        for types, disposition in (([], None), (["text/plain"], None),
                                   (["application/xhtml+xml"], None),
                                   (["text/html", "text/html"], None),
                                   (["text/html; charset=windows-1252"], None),
                                   (["text/html"], "attachment")):
            with self.subTest(types=types, disposition=disposition):
                res = response(length=2)
                for value in types:
                    res.headers["Content-Type"] = value
                if disposition:
                    res.headers["Content-Disposition"] = disposition
                opener.open.return_value = res
                with self.assertRaisesRegex(publics.ArticleRepresentationError, "public article"):
                    publics.request_public(opener, url, "ek.ox0.uk", 10, "text/html", 1)
                res.read.assert_called()
        for media in ("text/html", "Text/HTML; charset=utf-8"):
            res = response(length=2)
            res.headers["Content-Type"] = media
            opener.open.return_value = res
            self.assertEqual(publics.request_public(opener, url, "ek.ox0.uk", 10, "text/html", 1), b"{}")
        for accept in ("application/rss+xml, application/xml", "application/xml", "application/json"):
            res = response(length=2)
            res.headers["Content-Type"] = "text/plain"
            opener.open.return_value = res
            self.assertEqual(publics.request_public(opener, url, "ek.ox0.uk", 10, accept, 1), b"{}")

    def test_article_representation_rejection_requires_complete_framing(self):
        opener = MagicMock()
        for media in ("text/plain", "text/html; charset=windows-1252", "text/html"):
            for length, expected in ((2, None), (3, core.CollectionError)):
                res = response(length=length)
                res.headers["Content-Type"] = media
                opener.open.return_value = res
                if expected is not None:
                    with self.assertRaisesRegex(expected, "incomplete response body") as raised:
                        publics.request_public(opener, "https://ek.ox0.uk/test", "ek.ox0.uk",
                                               10, "text/html", 1)
                    self.assertIs(type(raised.exception), core.CollectionError)
                elif media != "text/html":
                    with self.assertRaises(publics.ArticleRepresentationError):
                        publics.request_public(opener, "https://ek.ox0.uk/test", "ek.ox0.uk",
                                               10, "text/html", 1)
                else:
                    self.assertEqual(publics.request_public(opener, "https://ek.ox0.uk/test",
                                                           "ek.ox0.uk", 10, "text/html", 1), b"{}")

    def test_invalid_article_utf8_is_origin_failure_with_html_or_ambiguous_headers(self):
        opener = MagicMock()
        for media in (None, "text/html; charset=windows-1252"):
            res = response(data=b"\xff", length=1)
            if media is not None:
                res.headers["Content-Type"] = media
            opener.open.return_value = res
            with self.subTest(media=media), self.assertRaisesRegex(
                    core.CollectionError, "invalid public source encoding") as raised:
                publics.request_public(opener, "https://ek.ox0.uk/test", "ek.ox0.uk", 10, "text/html", 1)
            self.assertIs(type(raised.exception), core.CollectionError)

    def test_ambiguous_representation_headers_do_not_exempt_invalid_utf8(self):
        opener = MagicMock()
        for types, dispositions in (
                (["text/plain; charset=utf-8, text/html"], []),
                (["text/*"], []), (["*/plain"], []), (["*/*"], []),
                (["text/plain", "text/html"], []),
                (["text/plain; charset=utf-8; Charset=utf-8"], []),
                (["text/plain; broken"], []),
                (["text/html"], ["attachment; filename=a, inline"]),
                (["text/html"], ["attachment", "inline"]),
                (["text/html"], ["attachment; filename=a; FILENAME=b"]),
                (["text/html"], ["attachment; filename*=report.pdf"]),
                (["text/html"], ["attachment; filename*=UTF-8''bad%XZ"]),
                (["text/html"], ['attachment; filename*="UTF-8\'\'report.pdf"']),
                (["text/html"], ["attachment; filename*=UTF-8''bad*name"]),
                (["text/html"], ["attachment; filename*=UTF-8'x'report.pdf"]),
                (["text/html"], ["attachment; filename*=UTF-8'e'report.pdf"]),
                (["text/html"], ["attachment; filename*=UTF-8'en-x'report.pdf"]),
                (["text/html"], ["attachment; filename*=UTF-8'en-US-US'report.pdf"]),
                (["text/html"], ["attachment; filename*=UTF-8'en-u-ca-u-nu'report.pdf"]),
                (["text/html"], ["attachment; filename*=UTF-8'en-1901-1901'report.pdf"]),
                (["application/octet-stream"], ["attachment; broken"]),
                (["text/plain; broken"], ["attachment"])):
            with self.subTest(types=types, dispositions=dispositions):
                res = response(data=b"\xff", length=1)
                for value in types:
                    res.headers["Content-Type"] = value
                for value in dispositions:
                    res.headers["Content-Disposition"] = value
                opener.open.return_value = res
                with self.assertRaisesRegex(core.CollectionError, "invalid public source encoding") as raised:
                    publics.request_public(opener, "https://ek.ox0.uk/test", "ek.ox0.uk",
                                           10, "text/html", 1)
                self.assertIs(type(raised.exception), core.CollectionError)

    def test_extended_disposition_language_grammar(self):
        for tag in ("", "en", "ko-KR", "zh-cmn-Hans-CN", "es-419",
                    "de-CH-1901", "en-u-ca-gregory-x-local", "x-example",
                    "i-klingon", "en-GB-oed", "sgn-BE-FR"):
            with self.subTest(tag=tag):
                value = "UTF-8'" + tag + "'report%20name.pdf"
                self.assertTrue(publics.extended_disposition_valid(value))
                self.assertEqual(publics.unambiguous_header(
                    ["inline; filename*=" + value], publics.HTTP_DISPOSITION), "inline")
        for tag in ("x", "i", "e", "en-", "en--US", "en-x", "en-1234-1234",
                    "en-US-US", "en-u", "en-u-ca-u-nu", "en-abcdefghi",
                    "en-cmn-hak-nan-yue"):
            with self.subTest(tag=tag):
                value = "UTF-8'" + tag + "'report.pdf"
                self.assertFalse(publics.extended_disposition_valid(value))
                self.assertIsNone(publics.unambiguous_header(
                    ["inline; filename*=" + value], publics.HTTP_DISPOSITION))

    def test_complete_non_document_preserves_healthy_article(self):
        source = publication_sources()[0]
        cfg = self.p["advanced"]["publications"]
        cfg.update(sources=[source], max_feed_bytes=4096, max_page_bytes=4096,
                   max_items_per_feed=10, max_items=10, max_title_chars=240,
                   max_origin_seconds=120)
        good, bad = "https://ek.ox0.uk/concepts/good", "https://ek.ox0.uk/concepts/bad"
        feed_url = "https://ek.ox0.uk" + source["path"]
        feed = ("<rss><channel>" + "".join(
            f"<item><title>Public article</title><link>{url}</link></item>"
            for url in (bad, good)) + "</channel></rss>").encode()
        html = (f'<html lang="en"><head><link rel="canonical" href="{good}">'
                '<meta property="article:published_time" content="2026-12-09T10:00:00Z">'
                '</head></html>').encode()

        for media, disposition in (("application/octet-stream", None), ("text/plain", None),
                                   ('application/octet-stream; name="a,b.bin"', None),
                                   ("application/octet-stream;", None),
                                   ("application/octet-stream;; name=report; ", None),
                                   ("text/html", "attachment"),
                                   ("text/html", 'attachment; filename="a,b.bin"'),
                                   ("text/html", 'attachment; filename = "a,b.bin"'),
                                   ("text/html", "attachment; filename*=UTF-8'en'report%20name.pdf")):
            for complete in (True, False):
                with self.subTest(media=media, disposition=disposition, complete=complete):
                    opener = MagicMock()
                    def open_response(request, **kwargs):
                        url = request.full_url
                        if url == feed_url:
                            body, kind = feed, "application/rss+xml"
                        elif url == good:
                            body, kind = html, "text/html"
                        else:
                            self.assertEqual(url, bad)
                            body, kind = b"\xff", media
                        res = response(data=body, length=len(body) + int(url == bad and not complete), url=url)
                        res.headers["Content-Type"] = kind
                        if url == bad and disposition:
                            res.headers["Content-Disposition"] = disposition
                        return res
                    opener.open.side_effect = open_response

                    class Source:
                        def get(self, url, host, limit, accept):
                            return publics.request_public(opener, url, host, limit, accept, 1)

                    if complete:
                        rows, coverage = publications.collect_latest(Source(), self.p, NOW)
                        self.assertEqual([row["url"] for row in rows], [good])
                        self.assertEqual(coverage[source["name"]]["status"], "complete")
                        self.assertEqual(coverage[source["name"]]["rejections"],
                                         {"invalid_article_representation": 1})
                    else:
                        with self.assertRaisesRegex(core.CollectionError, "incomplete response body") as raised:
                            publications.collect_latest(Source(), self.p, NOW)
                        self.assertIs(type(raised.exception), core.CollectionError)

    def test_accepted_article_bytes_are_validated_by_verifier(self):
        url = "https://ek.ox0.uk/test"
        opener = MagicMock()
        res = response(data=b"\xff", length=1)
        res.headers["Content-Type"] = "text/html"
        opener.open.return_value = res
        raw = publics.request_public(opener, url, "ek.ox0.uk", 10, "text/html", 1)
        self.assertEqual(raw, b"\xff")
        cfg = self.p["advanced"]["publications"]
        source = next(source for source in cfg["sources"] if source["host"] == "ek.ox0.uk")
        client = MagicMock()
        client.get.return_value = raw
        with self.assertRaisesRegex(core.CollectionError, "invalid public source encoding"):
            publications.verify_publication(client, {"url": url}, source, cfg, NOW)

    def test_html_refresh_header_rejected_after_article_transport(self):
        opener = MagicMock()
        for live in (False, True):
            url = vs.CANONICAL if live else "https://ek.ox0.uk/test"
            host = "ox0.uk" if live else "ek.ox0.uk"
            for raw in (b"{}", b"\xff"):
                res = response(data=raw, length=len(raw), url=url)
                res.headers["Content-Type"] = "text/html"
                res.headers["Refresh"] = "0;url=/"
                opener.open.return_value = res
                expected = core.CollectionError if live or raw == b"\xff" else publics.ArticleRepresentationError
                with self.subTest(live=live, raw=raw), self.assertRaises(expected) as raised:
                    publics.request_public(opener, url, host, 10, "text/html", 1, live=live)
                self.assertIs(type(raised.exception), expected)
                if not live:
                    res.read.assert_called()

    def test_github_requires_complete_http_response(self):
        self.p["collection"]["max_response_bytes"] = 2
        api = gh.GitHub(self.p)
        for status, content_range in ((206, None), (200, "bytes 0-1/3"), (200, None)):
            res = response(data=b"[]", length=2)
            res.status = status
            if content_range is not None:
                res.headers["Content-Range"] = content_range
            with self.subTest(status=status, content_range=content_range), patch.object(
                    api.opener, "open", return_value=res):
                if status == 200 and content_range is None:
                    self.assertEqual(api.get("/repos/example/project/releases"), [])
                else:
                    with self.assertRaisesRegex(core.CollectionError, "full HTTP 200"):
                        api.get("/repos/example/project/releases")
                    res.read.assert_not_called()

    def test_article_worker_preserves_rejection_type(self):
        import subprocess
        for code, error in ((2, core.CollectionError), (3, publics.ArticleRepresentationError)):
            with self.subTest(code=code), patch.object(
                    publics.subprocess, "run", return_value=subprocess.CompletedProcess(
                        [], code, b"", b"public article rejected")):
                with self.assertRaisesRegex(error, "public article rejected") as raised:
                    publics.run_public_worker([], 1, 10)
                self.assertIs(type(raised.exception), error)

    def test_live_homepage_requires_html_media_type(self):
        url = vs.CANONICAL
        opener = MagicMock()
        for headers in ([], ["text/plain; charset=utf-8"], ["application/xhtml+xml"],
                        ["text/html", "text/plain"], [""]):
            res = response(length=2, url=url)
            for value in headers:
                res.headers["Content-Type"] = value
            opener.open.return_value = res
            with self.subTest(headers=headers), self.assertRaisesRegex(
                    core.CollectionError, "text/html content type"):
                publics.request_public(opener, url, "ox0.uk", 10, "*/*", 1, live=True)
            res.read.assert_not_called()
        for value in ("text/html", "Text/HTML; charset=utf-8"):
            res = response(length=2, url=url)
            res.headers["Content-Type"] = value
            opener.open.return_value = res
            self.assertEqual(publics.request_public(opener, url, "ox0.uk", 10, "*/*", 1, live=True), b"{}")
        res = response(length=2, url=url)
        res.headers["Content-Type"] = "text/plain"
        opener.open.return_value = res
        self.assertEqual(publics.request_public(opener, url, "ox0.uk", 10, "*/*", 1), b"{}")

    def test_live_robots_requires_plain_text_media_type(self):
        url = vs.CANONICAL + "robots.txt"
        opener = MagicMock()
        for values in ([], ["text/html"], ["text/plain", "text/html"]):
            res = response(length=2, url=url)
            for value in values:
                res.headers["Content-Type"] = value
            opener.open.return_value = res
            with self.subTest(values=values), self.assertRaisesRegex(core.CollectionError, "text/plain content type"):
                publics.request_public(opener, url, "ox0.uk", 10, "*/*", 1, live=True)
            res.read.assert_not_called()
        for value in ("text/plain", "Text/Plain; charset=utf-8"):
            res = response(length=2, url=url)
            res.headers["Content-Type"] = value
            opener.open.return_value = res
            self.assertEqual(publics.request_public(opener, url, "ox0.uk", 10, "*/*", 1, live=True), b"{}")

    def test_live_homepage_requires_inline_disposition(self):
        url = vs.CANONICAL
        opener = MagicMock()
        for dispositions, allowed in (([], True), (["Inline; filename=site.html"], True),
                                      (['inline; filename = "index.html"'], True),
                                      (["inline; filename*=UTF-8''index.html"], True),
                                      (["inline; filename*=index.html"], False),
                                      (["attachment"], False), (["ATTACHMENT; filename=site.html"], False),
                                      (["inline", "attachment"], False), (["unknown"], False)):
            with self.subTest(dispositions=dispositions):
                res = response(length=2, url=url)
                res.headers["Content-Type"] = "text/html; charset=utf-8"
                for value in dispositions:
                    res.headers["Content-Disposition"] = value
                opener.open.return_value = res
                if allowed:
                    self.assertEqual(publics.request_public(opener, url, "ox0.uk", 10, "*/*", 1, live=True), b"{}")
                else:
                    with self.assertRaisesRegex(core.CollectionError, "inline content disposition"):
                        publics.request_public(opener, url, "ox0.uk", 10, "*/*", 1, live=True)
                    res.read.assert_not_called()
                self.assertEqual(publics.request_public(opener, url, "ox0.uk", 10, "*/*", 1), b"{}")

    def test_live_text_artifacts_require_compatible_charset(self):
        opener = MagicMock()
        for url, media in ((vs.CANONICAL, "text/html"),
                           (vs.CANONICAL + "styles.css", "text/css")):
            for suffix in ("; charset=windows-1252", "; charset=iso-8859-1",
                           "; charset=utf-8; charset=windows-1252",
                           r'; x="foo\\"; charset=windows-1252'):
                res = response(length=2, url=url)
                res.headers["Content-Type"] = media + suffix
                opener.open.return_value = res
                with self.subTest(url=url, suffix=suffix), self.assertRaisesRegex(
                        core.CollectionError, "UTF-8 charset"):
                    publics.request_public(opener, url, "ox0.uk", 10, "*/*", 1, live=True)
                res.read.assert_not_called()
            for suffix in ("", "; charset=UTF-8", '; charset="utf-8"', "; charset=utf8",
                           r'; x="foo\\"; charset=utf-8', '; x="a;b"; charset=utf-8',
                           r'; charset="utf\-8"'):

                res = response(length=2, url=url)
                res.headers["Content-Type"] = media + suffix
                opener.open.return_value = res
                self.assertEqual(publics.request_public(
                    opener, url, "ox0.uk", 10, "*/*", 1, live=True), b"{}")
            for suffix in ("; charset=", "; charset", "; x=\"unterminated",
                           "; charset =utf-8", "; x=abc, text/html; charset=utf-8"):
                malformed = response(length=2, url=url)
                malformed.headers["Content-Type"] = media + suffix
                opener.open.return_value = malformed
                with self.subTest(suffix=suffix), self.assertRaisesRegex(
                        core.CollectionError, "invalid live Content-Type parameters"):
                    publics.request_public(opener, url, "ox0.uk", 10, "*/*", 1, live=True)
                malformed.read.assert_not_called()
            opener.open.return_value = res
            res.headers.replace_header("Content-Type", media + "; charset=windows-1252")
            self.assertEqual(publics.request_public(opener, url, "ox0.uk", 10, "*/*", 1), b"{}")

    def test_live_sitemap_and_external_xml_require_compatible_charset(self):
        url = vs.CANONICAL + "sitemap.xml"
        opener = MagicMock()
        for media, accepted in ((None, True), ("application/xml", True),
                                ("text/xml; charset=UTF-8", True),
                                ("application/xml; charset=utf-16le", False)):
            res = response(length=2, url=url)
            if media:
                res.headers["Content-Type"] = media
            opener.open.return_value = res
            with self.subTest(media=media):
                if accepted:
                    self.assertEqual(publics.request_public(
                        opener, url, "ox0.uk", 10, "*/*", 1, live=True), b"{}")
                    self.assertEqual(publics.request_public(
                        opener, url, "ox0.uk", 10, "application/xml", 1), b"{}")
                else:
                    with self.assertRaisesRegex(core.CollectionError, "UTF-8 charset"):
                        publics.request_public(opener, url, "ox0.uk", 10, "*/*", 1, live=True)
                    with self.assertRaisesRegex(core.CollectionError, "UTF-8 charset"):
                        publics.request_public(opener, url, "ox0.uk", 10, "application/xml", 1)
                    res.read.assert_not_called()

    def test_feed_charset_and_ambiguous_content_type(self):
        url = "https://ek.ox0.uk/test"
        opener = MagicMock()
        for media, accepted in (([], True), ([""], True), (["text/plain"], True),
                                (["application/rss+xml; charset=UTF-8"], True),
                                (["application/xml; charset=iso-8859-1"], False),
                                (["text/plain; charset=windows-1252"], False),
                                (["application/xml", "application/xml"], False)):
            res = response(length=2, url=url)
            for value in media:
                res.headers["Content-Type"] = value
            opener.open.return_value = res
            with self.subTest(media=media):
                if accepted:
                    self.assertEqual(publics.request_public(
                        opener, url, "ek.ox0.uk", 10, "application/rss+xml, application/xml", 1), b"{}")
                else:
                    with self.assertRaises(core.CollectionError) as raised:
                        publics.request_public(
                            opener, url, "ek.ox0.uk", 10, "application/rss+xml, application/xml", 1)
                    self.assertIs(type(raised.exception), core.CollectionError)
                    res.read.assert_not_called()

    def test_xml_content_type_rejects_combined_or_malformed_media(self):
        opener = MagicMock()
        for url, accept, live in ((vs.CANONICAL + "sitemap.xml", "*/*", True),
                                  ("https://ek.ox0.uk/test", "application/xml", False),
                                  ("https://ek.ox0.uk/test", "application/rss+xml, application/xml", False)):
            for media, valid in (("text/plain", True), ("", True), (" \t", True),
                                 ("\u00a0", False), ("\u2003", False),
                                 ('application/xml; note="a,b"; charset=utf-8', True),
                                 ("text/plain, application/xml; charset=utf-8", False),
                                 ("application/xml, text/plain", False),
                                 ("application", False), ("application /xml", False),
                                 ("application/*", False), ("*/xml", False), ("*/*", False),
                                 ("application/*+xml", False), ("app*lication/xml", False),
                                 ("application/rss+xml", True),
                                 (" Application/* ; charset=UTF-8", False)):
                with self.subTest(url=url, accept=accept, media=media):
                    res = response(length=2, url=url)
                    res.headers["Content-Type"] = media
                    opener.open.return_value = res
                    host = "ox0.uk" if live else "ek.ox0.uk"
                    if valid:
                        self.assertEqual(publics.request_public(opener, url, host, 10, accept, 1, live=live), b"{}")
                    else:
                        with self.assertRaisesRegex(core.CollectionError, "Content-Type media type"):
                            publics.request_public(opener, url, host, 10, accept, 1, live=live)
                        res.read.assert_not_called()

    def test_advanced_and_publication_byte_limits_reject_overflow(self):
        for key in ("max_feed_bytes", "max_page_bytes", "max_bytes"):
            p = ac.load()
            target = (p["advanced"]["portfolio"]["marketplace"] if key == "max_bytes"
                      else p["advanced"]["publications"])
            for value in (sys.maxsize - 1, sys.maxsize, sys.maxsize + 1):
                target[key] = value
                with self.subTest(key=key, value=value), patch.object(core, "policy_load", return_value=p):
                    if value < sys.maxsize:
                        self.assertIs(ac.load(), p)
                    else:
                        with self.assertRaises(core.CollectionError):
                            ac.load()
        for key in ("max_live_file_bytes", "max_state_bytes"):
            p = ac.load()
            p["publication"][key] = sys.maxsize
            with self.subTest(key=key), self.assertRaisesRegex(core.CollectionError, "publication byte limit"):
                pub.settings(p)
        res = response()
        with self.assertRaisesRegex(core.CollectionError, "response byte limit"):
            transport.read_bounded(res, sys.maxsize)
        res.read.assert_not_called()

    def test_impact_regex_compilation_errors_are_policy_errors(self):
        p = ac.load()
        signal = {"pattern": "a{5}", "points": 1}
        p["advanced"]["impact"]["signals"] = {"fixture": signal}
        for pattern in ("a{4294967295}", "[", 123, "a{5}"):
            signal["pattern"] = pattern
            with self.subTest(pattern=pattern), patch.object(core, "policy_load", return_value=p):
                if pattern == "a{5}":
                    self.assertIs(ac.load(), p)
                else:
                    with self.assertRaisesRegex(core.CollectionError, "invalid impact signal pattern"):
                        ac.load()

    def test_advanced_policy_rejects_invalid_budget_and_maturity_threshold(self):
        p = ac.load()
        cfg = p["advanced"]["publications"]
        original = cfg["max_origin_seconds"]
        maximum = (ac.REFRESH_JOB_SECONDS - cfg["refresh_pre_origin_reserve_seconds"] -
                   cfg["refresh_post_origin_reserve_seconds"]) // len(cfg["sources"])
        for budget in (maximum, maximum + 1, 1800, 10 ** 309):
            cfg["max_origin_seconds"] = budget
            with self.subTest(budget=budget), patch.object(core, "policy_load", return_value=p):
                if budget == maximum:
                    self.assertIs(ac.load(), p)
                else:
                    with self.assertRaisesRegex(core.CollectionError, "invalid publication origin budget"):
                        ac.load()
        cfg["max_origin_seconds"] = original
        for key in ("refresh_pre_origin_reserve_seconds", "refresh_post_origin_reserve_seconds"):
            reserve = cfg[key]
            cfg[key] = ac.REFRESH_JOB_SECONDS
            with patch.object(core, "policy_load", return_value=p), self.assertRaisesRegex(
                    core.CollectionError, "invalid publication origin budget"):
                ac.load()
            cfg[key] = reserve
        portfolio = p["advanced"]["portfolio"]
        maturity = portfolio["weights"]["documented"] + portfolio["weights"]["stable_release"]
        for minimum in (maturity, maturity + 1):
            portfolio["min_score"] = minimum
            with self.subTest(minimum=minimum), patch.object(core, "policy_load", return_value=p):
                if minimum == maturity:
                    self.assertIs(ac.load(), p)
                else:
                    with self.assertRaisesRegex(core.CollectionError, "portfolio minimum exceeds"):
                        ac.load()

    def test_live_stylesheet_requires_css_media_type(self):
        url = vs.CANONICAL + "styles.css"
        opener = MagicMock()
        for headers in ([], ["text/plain"], ["text/html"], ["text/css", "text/plain"]):
            res = response(length=2, url=url)
            for value in headers:
                res.headers["Content-Type"] = value
            opener.open.return_value = res
            with self.subTest(headers=headers), self.assertRaisesRegex(core.CollectionError, "text/css content type"):
                publics.request_public(opener, url, "ox0.uk", 10, "*/*", 1, live=True)
            res.read.assert_not_called()
        for value in ("text/css", "Text/CSS; charset=utf-8"):
            res = response(length=2, url=url)
            res.headers["Content-Type"] = value
            opener.open.return_value = res
            self.assertEqual(publics.request_public(opener, url, "ox0.uk", 10, "*/*", 1, live=True), b"{}")
        res.headers.replace_header("Content-Type", "text/plain")
        self.assertEqual(publics.request_public(opener, url, "ox0.uk", 10, "*/*", 1), b"{}")

    def test_nonlive_source_rejects_nonidentity_encoding(self):
        res = response(length=2)
        res.headers["Content-Encoding"] = "gzip"
        opener = MagicMock()
        opener.open.return_value = res
        with self.assertRaisesRegex(core.CollectionError, "identity content encoding"):
            publics.request_public(opener, "https://ek.ox0.uk/test", "ek.ox0.uk", 10, "application/json", 1)
        res.read.assert_not_called()

    def test_chunk_framing_budget_counts_extensions(self):
        wire = BytesIO(b"1;extension\r\na\r\n" * 4 + b"0\r\n\r\n")
        with patch.object(transport, "MAX_CHUNK_FRAMING_BYTES", 32):
            with self.assertRaisesRegex(core.CollectionError, "framing budget"):
                transport.read_chunked(wire, 10)

    def test_chunked_wire_framing_requires_complete_terminator(self):
        class Socket:
            def __init__(self, data):
                self.data = data

            def makefile(self, *args):
                return BytesIO(self.data)

        header = b"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n"
        for body, good in (
            (b"3\r\nabc\r\n0\r\n\r\n", True),
            (b"3;name=value\r\nabc\r\n0\r\nX-Check: yes\r\n\r\n", True),
            (b"3\r\nabc\r\n0\r\n", False),
            (b"3\r\nabc\r\n0\r\nX-Check: yes\r\n", False),
            (b"3\r\nabc\n0\r\n\r\n", False),
            (b"4\r\nabc", False),
            (b"+3\r\nabc\r\n0\r\n\r\n", False),
            (b"4\r\nabcd\r\n0\r\n\r\n", False),
        ):
            with self.subTest(body=body), HTTPResponse(Socket(header + body)) as res:
                res.begin()
                if good:
                    self.assertEqual(transport.read_bounded(res, 3), b"abc")
                else:
                    with self.assertRaises(core.CollectionError):
                        transport.read_bounded(res, 3)
        with HTTPResponse(Socket(header.replace(b"chunked\r\n", b"chunked \t\r\n") +
                                 b"3\r\nabc\r\n0\r\n\r\n")) as res:
            res.begin()
            self.assertEqual(transport.read_bounded(res, 3), b"abc")
        for fields in (b"Content-Length: 3\r\n", b"Transfer-Encoding: chunked\r\n"):
            with HTTPResponse(Socket(header[:-2] + fields + b"\r\n0\r\n\r\n")) as res:
                res.begin()
                with self.assertRaisesRegex(core.CollectionError, "invalid response framing"):
                    transport.read_bounded(res, 3)

    def test_url_worker_boundary(self):
        prefix = "https://ek.ox0.uk/"
        url = prefix + "a" * (publics.MAX_PUBLIC_URL_BYTES - len(prefix))
        self.assertEqual(publics.public_url(url, "ek.ox0.uk"), url)
        self.assertIsNone(publics.public_url(url + "a", "ek.ox0.uk"))
        client = publics.FeedClient(self.p)
        with patch.object(publics, "run_public_worker") as worker:
            with self.assertRaises(core.CollectionError):
                client.get(url + "a", "ek.ox0.uk", 10, "text/html")
            worker.assert_not_called()

    def test_malformed_release_flags_never_cached(self):
        class API:
            def pages(self, path):
                return [dict(id=1, draft=False, prerelease="false")]
        api = API()
        evidence = repositories.ReleaseEvidence(api)
        with self.assertRaisesRegex(core.CollectionError, "invalid release flags"):
            evidence.get(101, "example/project")
        api.pages = MagicMock(return_value=[dict(id=2, draft=False, prerelease=False,
                                                 published_at=NOW.isoformat(), tag_name="v2")])
        self.assertEqual([row.identity for row in evidence.get(101, "example/project")], [2])
        api.pages.assert_called_once_with("/repos/example/project/releases")

    def test_public_worker_has_hard_deadline(self):
        with self.assertRaisesRegex(core.CollectionError, "deadline exceeded"):
            publics.run_public_worker([sys.executable, "-c", "import time; time.sleep(10)"], 0.2, 10)
        self.assertEqual(publics.run_public_worker(
            [sys.executable, "-c", "import sys; sys.stdout.buffer.write(b'{}')"], 5, 10), b"{}")

    def test_public_client_admission_precedes_worker(self):
        client = publics.FeedClient(self.p)
        with patch.object(publics, "run_public_worker", return_value=b"{}") as run:
            with self.assertRaises(core.CollectionError):
                client.get("https://evil.example/test", "ek.ox0.uk", 10, "application/json")
            run.assert_not_called()
            self.assertEqual(client.get("https://ek.ox0.uk/test", "ek.ox0.uk", 10, "application/json"), b"{}")
            args = run.call_args.args
            self.assertEqual(args[1:], (client.timeout, 10))
            self.assertIn("https://ek.ox0.uk/test", args[0])

    def test_live_matches_incomplete_response_is_false(self):
        self.p["publication"]["max_live_file_bytes"] = 10
        self.p["collection"]["timeout_seconds"] = 5
        files = {name: sha256(b"{}").hexdigest() for name in vs.PUBLIC}
        opener = MagicMock()

        def worker(command, timeout, limit):
            url, host, declared_limit, accept, declared_timeout, mode = command[2:]
            self.assertEqual(mode, "live")
            self.assertEqual((timeout, limit), (5, 10))
            self.assertEqual((float(declared_timeout), int(declared_limit)), (timeout, limit))
            return publics.request_public(opener, url, host, limit, accept, timeout, live=True)

        def live_response(req, media_type="text/html; charset=utf-8", css_type="text/css",
                          robots_type="text/plain; charset=utf-8", **kwargs):
            res = response(url=req.full_url, **kwargs)
            if req.full_url == vs.CANONICAL:
                res.headers["Content-Type"] = media_type
            elif req.full_url == vs.CANONICAL + "styles.css":
                res.headers["Content-Type"] = css_type
            elif req.full_url == vs.CANONICAL + "robots.txt":
                res.headers["Content-Type"] = robots_type
            return res

        with patch.object(publics, "run_public_worker", side_effect=worker) as run:
            for kwargs in ({"error": IncompleteRead(b"{}")}, {"length": 3}):
                with self.subTest(kwargs=kwargs):
                    opener.open.side_effect = lambda req, **kw: live_response(req, **kwargs)
                    self.assertFalse(pub.live_matches(self.p, files))
            opener.open.side_effect = lambda req, **kw: live_response(req, length=2, media_type="text/plain")
            self.assertFalse(pub.live_matches(self.p, files))
            opener.open.side_effect = lambda req, **kw: live_response(req, length=2, css_type="text/plain")
            self.assertFalse(pub.live_matches(self.p, files))
            opener.open.side_effect = lambda req, **kw: live_response(req, length=2, robots_type="text/html")
            self.assertFalse(pub.live_matches(self.p, files))
            opener.open.side_effect = lambda req, **kw: live_response(req, length=2)
            run.reset_mock()
            opener.open.reset_mock()
            self.assertTrue(pub.live_matches(self.p, files))
            self.assertEqual(run.call_count, len(vs.PUBLIC))
            self.assertEqual({call.args[0][2] for call in run.call_args_list},
                             {vs.CANONICAL + ("" if name == "index.html" else name) for name in vs.PUBLIC})
            self.assertEqual(opener.open.call_count, len(vs.PUBLIC))
            self.assertEqual({call.args[0].full_url for call in opener.open.call_args_list},
                             {vs.CANONICAL + ("" if name == "index.html" else name) for name in vs.PUBLIC})
            for call in opener.open.call_args_list:
                request = call.args[0]
                self.assertEqual(request.get_header("Cache-control"), "no-cache")
                self.assertEqual(request.get_header("Accept-encoding"), "identity")
                self.assertEqual(request.get_header("User-agent"), "ox0-public-verification")

    def test_live_matches_hard_deadline(self):
        self.p["collection"]["timeout_seconds"] = 1
        self.p["publication"].update(max_live_file_bytes=10, verification_attempts=2,
                                     verification_interval_seconds=1)
        files = {name: sha256(b"{}").hexdigest() for name in vs.PUBLIC}
        run = publics.run_public_worker

        def slow_worker(command, timeout, limit):
            # The eventual body is valid and matches the digest; only lateness
            # can make this worker fail.
            self.assertEqual((timeout, limit), (1, 10))
            return run([sys.executable, "-c",
                        "import sys,time; sys.stdout.buffer.write(b'{'); sys.stdout.flush(); time.sleep(2); sys.stdout.buffer.write(b'}')"],
                       timeout, limit)

        with patch.object(publics, "run_public_worker", side_effect=slow_worker) as worker:
            self.assertFalse(pub.live_matches(self.p, files))
            worker.assert_called_once()

    def test_verification_retry_after_worker_deadline(self):
        self.p["collection"]["timeout_seconds"] = 1
        self.p["publication"].update(max_live_file_bytes=10, verification_attempts=2,
                                     verification_interval_seconds=1)
        files = {name: sha256(b"{}").hexdigest() for name in vs.PUBLIC}
        with patch.object(publics, "run_public_worker",
                          side_effect=[core.CollectionError("public source deadline exceeded")] +
                                      [b"{}"] * len(vs.PUBLIC)) as worker, \
             patch.object(pub.time, "sleep") as sleep:
            pub.verify(self.p, files, budget_seconds=30)
            sleep.assert_called_once_with(1)
            self.assertEqual(worker.call_count, len(vs.PUBLIC) + 1)

    def test_live_match_uses_remaining_deadline_and_rejects_late_result(self):
        self.p["collection"]["timeout_seconds"] = 40
        self.p["publication"]["max_live_file_bytes"] = 10
        files = {name: sha256(b"{}").hexdigest() for name in vs.PUBLIC}
        with patch.object(pub.time, "monotonic", side_effect=[0, 36, 36, 48]), \
             patch.object(publics, "fetch_live_file", return_value=b"{}") as fetch:
            self.assertFalse(pub.live_matches(self.p, files, deadline=45))
            self.assertEqual([call.args[2] for call in fetch.call_args_list], [40, 9])
        with patch.object(pub.time, "monotonic", return_value=45), \
             patch.object(publics, "fetch_live_file") as fetch:
            self.assertFalse(pub.live_matches(self.p, files, deadline=45))
            fetch.assert_not_called()

    def test_retry_transport_and_rate_limit_share_budget(self):
        self.p["collection"].update(max_retries=2, max_rate_wait_seconds=10)
        api = gh.GitHub(self.p)
        headers = Message()
        headers["Retry-After"] = str(self.p["collection"]["max_rate_wait_seconds"])
        error = HTTPError(gh.API + "/test", 429, "rate limited", headers, BytesIO(b""))
        with patch.object(api.opener, "open", side_effect=[error, TimeoutError()]) as opened, \
             patch.object(gh.time, "sleep") as sleep, self.assertRaises(core.CollectionError):
            api.get("/test")
        sleep.assert_called_once_with(self.p["collection"]["max_rate_wait_seconds"])
        self.assertEqual(opened.call_count, 2)

    def test_closure_transport_fixed_read_query_and_partial_error_rejection(self):
        self.p["collection"]["max_response_bytes"] = 4096
        api = gh.GitHub(self.p, "fixture-token")
        result = {"nameWithOwner": "upstream/product"}
        data = {"data": {"repository": result}}
        with patch.object(api.opener, "open", return_value=response(
                data=json.dumps(data).encode("utf-8"))) as opened:
            self.assertEqual(api.issue_closure("upstream/product", 12), result)
            request = opened.call_args.args[0]
            self.assertEqual(request.full_url, gh.API + "/graphql")
            self.assertEqual(request.get_method(), "POST")
            payload = json.loads(request.data)
            self.assertEqual(payload["variables"],
                             {"owner": "upstream", "name": "product", "number": 12})
            query = " ".join(payload["query"].split())
            repository_fields = query.split("repository(owner: $owner, name: $name) {", 1)[1].split("issue(", 1)[0]
            self.assertTrue({"nameWithOwner", "isPrivate", "visibility"} <= set(repository_fields.split()))
            # Bind assertions to the issue selection, not similarly named closer fields.
            issue_fields = query.split("issue(number: $number) {", 1)[1].split("timelineItems(", 1)[0]
            self.assertTrue({"number", "url", "createdAt", "closedAt", "state", "stateReason"}
                            <= set(issue_fields.split()))
            timeline = "timelineItems(last: 1, itemTypes: [CLOSED_EVENT, REOPENED_EVENT]) { nodes {"
            self.assertIn(timeline, query)
            node_fields = query.split(timeline, 1)[1].split("... on ClosedEvent", 1)[0]
            self.assertIn("__typename", node_fields.split())
            self.assertIn("... on ClosedEvent { createdAt closer { __typename ... on PullRequest {", query)
            closer_fields = query.split("... on PullRequest {", 1)[1].split("repository {", 1)[0]
            self.assertTrue({"number", "url", "createdAt", "merged", "mergedAt"}
                            <= set(closer_fields.split()))
            self.assertIn("repository { nameWithOwner isPrivate visibility } mergeCommit { oid }", query)
            self.assertEqual(request.get_header("Content-type"), "application/json")
        for bad in ({"data": data["data"], "errors": [{"message": "partial"}]},
                    {"data": None}, {"errors": [{"message": "denied"}]}):
            with self.subTest(bad=bad), patch.object(api.opener, "open", return_value=response(
                    data=json.dumps(bad).encode("utf-8"))), self.assertRaises(core.CollectionError):
                api.issue_closure("upstream/product", 12)
        with patch.object(api.opener, "open", return_value=response(
                data=json.dumps({"data": {"repository": None}}).encode("utf-8"))), \
             self.assertRaises(core.VisibilityError):
            api.issue_closure("upstream/product", 12)
        no_token = gh.GitHub(self.p)
        with patch.object(no_token.opener, "open") as opened, self.assertRaises(core.CollectionError):
            no_token.issue_closure("upstream/product", 12)
        opened.assert_not_called()

    def test_graphql_http_200_throttling_uses_shared_retry_budget(self):
        self.p["collection"].update(max_retries=2, max_rate_wait_seconds=10,
                                    max_response_bytes=4096, secondary_backoff_seconds=60)
        api = gh.GitHub(self.p, "fixture-token")
        result = {"nameWithOwner": "upstream/product"}
        good = {"data": {"repository": result}}

        def reply(payload, **headers):
            res = response(data=json.dumps(payload).encode("utf-8"))
            for key, value in headers.items():
                res.headers[key.replace("_", "-")] = str(value)
            return res

        throttled = {"errors": [{"type": "RATE_LIMITED"}], "data": good["data"]}
        app_throttled = {"errors": [{"type": "RATE_LIMIT", "code": "graphql_rate_limit",
                                    "message": "API rate limit already exceeded for installation."}],
                         "data": {"repository": {"nameWithOwner": "partial/ignored"}}}
        for payload, headers, delay in (
                (throttled, {"X_RateLimit_Remaining": 0, "X_RateLimit_Reset": 1003}, 4),
                (throttled, {"Retry_After": 2}, 2),
                (app_throttled, {"X_RateLimit_Remaining": 0, "X_RateLimit_Reset": 1003}, 4)):
            with self.subTest(payload=payload, headers=headers), patch.object(gh.time, "time", return_value=1000), \
                 patch.object(gh.time, "sleep") as sleep, patch.object(
                     api.opener, "open", side_effect=[reply(payload, **headers), reply(good)]) as opened:
                self.assertEqual(api.issue_closure("upstream/product", 12), result)
                self.assertEqual(opened.call_count, 2)
                sleep.assert_called_once_with(delay)
        for payload, headers in ((throttled, {"Retry_After": 11}), (throttled, {}),
                                 ({"errors": [{"type": "NOT_FOUND"}], "data": good["data"]},
                                  {"X_RateLimit_Remaining": 0}),
                                 (app_throttled, {"X_RateLimit_Remaining": 0, "X_RateLimit_Reset": 1011}),
                                 ({"errors": [{"type": "RATE_LIMIT", "code": "other"}]}, {"Retry_After": 1}),
                                 ({"errors": [{"type": "FORBIDDEN", "code": "graphql_rate_limit"}]}, {"Retry_After": 1}),
                                 ({"errors": app_throttled["errors"] + [{"type": "FORBIDDEN"}]}, {"Retry_After": 1}),
                                 ({"errors": [{"type": "RATE_LIMITED"}, {"type": "FORBIDDEN"}]}, {"Retry_After": 1})):
            with self.subTest(payload=payload, headers=headers), patch.object(gh.time, "time", return_value=1000), \
                 patch.object(gh.time, "sleep") as sleep, patch.object(api.opener, "open",
                    return_value=reply(payload, **headers)) as opened, self.assertRaises(core.CollectionError):
                api.issue_closure("upstream/product", 12)
            opened.assert_called_once()
            sleep.assert_not_called()

    def test_graphql_http_403_explicit_throttling_and_unknown_forbidden(self):
        self.p["collection"].update(max_retries=2, max_rate_wait_seconds=60,
                                    max_response_bytes=4096, secondary_backoff_seconds=60)
        api = gh.GitHub(self.p, "fixture-token")
        result = {"nameWithOwner": "upstream/product"}
        good = {"data": {"repository": result}}
        secondary = "You have exceeded a secondary rate limit. Please wait."
        headers = Message()
        headers["X-RateLimit-Remaining"] = "42"
        headers["X-RateLimit-Resource"] = "graphql"

        def forbidden(raw):
            stream = BytesIO(raw)
            error = HTTPError(gh.API + "/graphql", 403, "Forbidden", headers, stream)
            return error, stream

        for payload in ({"message": secondary},
                        {"errors": [{"type": "RATE_LIMITED"}], "data": good["data"]}):
            error, stream = forbidden(json.dumps(payload).encode("utf-8"))
            def check_closed(seconds):
                self.assertTrue(stream.closed)
            with self.subTest(payload=payload), patch.object(gh.time, "sleep", side_effect=check_closed) as sleep, \
                 patch.object(api.opener, "open", side_effect=[
                     error, response(data=json.dumps(good).encode("utf-8"))]) as opened:
                self.assertEqual(api.issue_closure("upstream/product", 12), result)
                sleep.assert_called_once_with(60)
                self.assertEqual(opened.call_count, 2)
                self.assertTrue(stream.closed)

        for raw in (b'{"message":"secret forbidden body"}', b'not JSON',
                    b'{"errors":[{"type":"RATE_LIMITED"},{"type":"FORBIDDEN"}]}',
                    b'{"message":"You have exceeded a secondary rate limit.","errors":[]}',
                    b'{"message":"You have exceeded a secondary rate limit.","data":{}}',
                    json.dumps({"message": secondary + "x" * 4096}).encode("utf-8")):
            error, stream = forbidden(raw)
            with self.subTest(raw=raw[:80]), patch.object(gh.time, "sleep") as sleep, \
                 patch.object(api.opener, "open", side_effect=error) as opened, \
                 self.assertRaises(gh.GitHubHTTPError) as caught:
                api.issue_closure("upstream/product", 12)
            self.assertEqual(caught.exception.category, "forbidden_unknown")
            self.assertNotIn("secret forbidden body", str(caught.exception))
            opened.assert_called_once()
            sleep.assert_not_called()
            self.assertTrue(stream.closed)

    def test_pr_file_budget_separate_and_covers_configured_limit(self):
        limits = self.p["collection"]
        self.assertGreater(limits["max_pr_file_pages"], limits["max_pr_files"] // limits["page_size"])
        api = Scripted([[{"id": i}, {"id": i+1}] for i in range(0, 60, 2)])
        api.limits["max_pr_file_pages"] = 30
        with self.assertRaisesRegex(core.CollectionError, "pagination cap"):
            api.pages("/repos/example/product/pulls/7/files", expected=60)
        self.assertEqual(len(api.calls), 30)
        api = Scripted([[{"id": i}, {"id": i+1}] for i in range(0, 60, 2)] + [[]])
        api.limits["max_pr_file_pages"] = 31
        self.assertEqual(len(api.pages("/repos/example/product/pulls/7/files", expected=60)), 60)
        self.assertEqual(len(api.calls), 31)
        with self.assertRaisesRegex(core.CollectionError, "pagination cap"):
            Scripted([[{"id": 1}, {"id": 2}], [{"id": 3}, {"id": 4}], [{"id": 5}]]).pages("/repos/example/product/releases")


class SourcePolicyTest(unittest.TestCase):
    def test_missing_publication_sources_rejected(self):
        p = ac.load()
        p["advanced"]["publications"]["sources"] = []
        with patch.object(core, "policy_load", return_value=p), self.assertRaisesRegex(core.CollectionError, "incomplete publication sources"):
            ac.load()

    def test_writing_locale_cap_must_admit_at_least_one_entry(self):
        p = ac.load()
        writing = next(x for x in p["advanced"]["publications"]["sources"] if x["host"] == "blog.ox0.uk")
        for cap in (1, 2, 1000, 1001):
            writing["locale_catalogue"]["max_entries"] = cap
            with self.subTest(cap=cap), patch.object(core, "policy_load", return_value=p):
                if 2 <= cap <= 1000:
                    self.assertIs(ac.load(), p)
                else:
                    with self.assertRaisesRegex(core.CollectionError, "invalid public locale catalogue"):
                        ac.load()

    def test_writing_locale_cannot_be_removed(self):
        p = ac.load()
        p["advanced"]["publications"].update(sources=publication_sources(), max_title_chars=240)
        writing = next(x for x in p["advanced"]["publications"]["sources"] if x["host"] == "blog.ox0.uk")
        locale = writing.pop("locale_catalogue")
        with patch.object(core, "policy_load", return_value=p), \
             self.assertRaisesRegex(core.CollectionError, "requires public locale"):
            ac.load()
        writing["locale_catalogue"] = locale
        next(x for x in p["advanced"]["publications"]["sources"] if x["host"] != "blog.ox0.uk")["locale_catalogue"] = locale
        with patch.object(core, "policy_load", return_value=p), \
             self.assertRaisesRegex(core.CollectionError, "requires public locale"):
            ac.load()

    def test_empty_readme_excludes_only_confirmed_empty_candidate(self):
        p = ac.load()
        p["advanced"]["portfolio"].update(slots=2, min_score=6,
                                         weights={"documented": 2, "stable_release": 4, "adoption": 1})
        p["projects"] = [{"id": identity, "name": name, "featured": True,
                          "display_name": name, "description": "Synthetic product."}
                         for identity, name in ((101, "empty"), (102, "documented"))]

        class API:
            size = 0
            def get(self, path):
                return {"size": self.size if "/empty/" in path else 1}
            def pages(self, path):
                if "/empty/" in path:
                    raise AssertionError("excluded candidate requested releases")
                return [{"id": 1, "draft": False, "prerelease": False,
                         "published_at": NOW.isoformat()}]

        def meta(api, repo, expected):
            return {"id": expected, "fork": False, "archived": False, "stargazers_count": 0}

        api = API()
        with patch.object(repositories, "repo_meta", side_effect=meta):
            self.assertEqual([row["id"] for row in portfolio.collect_featured(api, p, NOW)], [102])
            with patch.object(repositories, "repo_meta", side_effect=[
                    meta(api, "empty", 101), core.VisibilityError("revoked")]) as metadata:
                with self.assertRaisesRegex(core.VisibilityError, "revoked"):
                    portfolio.collect_featured(api, p, NOW)
                self.assertEqual(metadata.call_count, 2)
            for stars in (None, "unknown", float("inf"), -1, True, 0, 42):
                def star_meta(api, repo, expected):
                    return dict(meta(api, repo, expected), stargazers_count=stars)
                with self.subTest(stars=stars), patch.object(repositories, "repo_meta", side_effect=star_meta):
                    selected, = portfolio.collect_featured(api, p, NOW)
                    self.assertEqual(selected["stars"], stars if type(stars) is int and stars >= 0 else None)
            for invalid in (None, False, -1, "0", 0.0):
                with self.subTest(size=invalid), self.assertRaises(core.CollectionError):
                    api.size = invalid
                    portfolio.collect_featured(api, p, NOW)

    def test_featured_evidence_failure_rechecks_visibility(self):
        p = ac.load()
        p["projects"] = [{"id": 101, "name": "fixture", "featured": True,
                          "marketplace_xml_id": "fixture.plugin", "marketplace_id": 1}]
        initial = {"id": 101, "fork": False, "archived": False}
        for source in ("readme", "release", "marketplace"):
            for revoked in (False, True):
                failure = core.CollectionError("evidence failed")
                with self.subTest(source=source, revoked=revoked), \
                     patch.object(repositories, "repo_meta", side_effect=[
                         initial, core.VisibilityError("revoked") if revoked else initial]) as meta, \
                     patch.object(portfolio.gh, "get_object",
                                  side_effect=failure if source == "readme" else None,
                                  return_value={"size": 1}), \
                     patch.object(repositories.ReleaseEvidence, "get",
                                  side_effect=failure if source == "release" else None,
                                  return_value=[]), \
                     patch.object(portfolio, "collect_marketplace", side_effect=failure):
                    with self.assertRaises(core.CollectionError) as raised:
                        portfolio.collect_featured(None, p, NOW)
                    self.assertEqual(meta.call_count, 2)
                    if revoked:
                        self.assertIsInstance(raised.exception, core.VisibilityError)
                    else:
                        self.assertIs(raised.exception, failure)

    def test_featured_preserves_observed_visibility_error(self):
        p = ac.load()
        p["projects"] = [{"id": 101, "name": "fixture", "featured": True,
                          "marketplace_xml_id": "fixture.plugin", "marketplace_id": 1}]
        initial = {"id": 101, "fork": False, "archived": False}
        revoked = core.VisibilityError("plugin revoked")
        with patch.object(repositories, "repo_meta", side_effect=[
                initial, core.CollectionError("GitHub timeout")]) as meta, \
             patch.object(portfolio.gh, "get_object", return_value={"size": 1}), \
             patch.object(repositories.ReleaseEvidence, "get", return_value=[]), \
             patch.object(portfolio, "collect_marketplace", side_effect=revoked):
            with self.assertRaises(core.VisibilityError) as raised:
                portfolio.collect_featured(None, p, NOW)
            self.assertIs(raised.exception, revoked)
            self.assertEqual(meta.call_count, 1)

    def test_selected_featured_rechecked_after_other_candidates(self):
        p = ac.load()
        p["advanced"]["portfolio"].update(slots=2, min_score=6,
                                         weights={"documented": 2, "stable_release": 4, "adoption": 1})
        rows = [{"id": identity, "name": "fixture-" + str(identity), "featured": True,
                 "display_name": "Fixture " + str(identity), "description": "Synthetic product."}
                for identity in (101, 102)]
        p["projects"] = rows
        calls = []
        ids = {p["owner"] + "/" + row["name"]: row["id"] for row in rows}
        class API:
            def get(self, path):
                return {"size": 1}
            def pages(self, path):
                return [{"id": 1, "draft": False, "prerelease": False,
                         "published_at": NOW.isoformat()}]
        def meta(api, repo, expected):
            calls.append(repo)
            return {"id": ids[repo], "fork": False, "archived": False, "stargazers_count": 1}
        with patch.object(repositories, "repo_meta", side_effect=meta):
            selected = portfolio.collect_featured(API(), p, NOW)
        self.assertEqual(len(selected), 2)
        self.assertEqual(calls[:4], [repo for repo in ids for _ in range(2)])
        self.assertCountEqual(calls[4:], list(ids))
        def revoked(api, repo, expected):
            value = meta(api, repo, expected)
            if len(calls) > 4:
                value["archived"] = True
            return value
        calls.clear()
        with patch.object(repositories, "repo_meta", side_effect=revoked), \
             self.assertRaises(core.VisibilityError):
            portfolio.collect_featured(API(), p, NOW)


if __name__ == "__main__":
    unittest.main()
