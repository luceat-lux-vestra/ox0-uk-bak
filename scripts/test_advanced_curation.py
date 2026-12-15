"""Offline independent tests for advanced public curation."""
from datetime import datetime, timedelta, timezone
from pathlib import Path
import subprocess
import sys
import unittest
from unittest.mock import patch

from curation_test_fixtures import publication_sources
import advanced_curation as ac
import contribution_source as contributions
import publication_source as publications
import public_source as publics
import curation_core as core
import curation_rank as ranking


NOW = datetime(2026, 12, 10, 12, tzinfo=timezone.utc)
PAST = "2026-12-09T10:00:00Z"


class Client:
    def __init__(self, html):
        self.html = html

    def get(self, url, host, limit, accept):
        if not publics.public_url(url, host):
            raise AssertionError("unsafe URL requested")
        return self.html.encode("utf-8")


class PublicationTest(unittest.TestCase):
    def setUp(self):
        self.p = ac.load()
        self.cfg = self.p["advanced"]["publications"]
        self.cfg.update(max_feed_bytes=4096, max_page_bytes=4096,
                        max_items_per_feed=10, max_sitemap_urls=10,
                        max_title_chars=240, max_origin_seconds=120,
                        refresh_pre_origin_reserve_seconds=600,
                        refresh_post_origin_reserve_seconds=600,
                        sources=publication_sources())
        self.source = next(row for row in self.cfg["sources"] if row["host"] == "ek.ox0.uk")
        self.blog = next(row for row in self.cfg["sources"] if row["host"] == "blog.ox0.uk")
        self.url = "https://ek.ox0.uk/concepts/test"
        self.row = {"source": self.source["name"], "title": "Concurrency", "url": self.url,
                    "feed_date": PAST}

    def html(self, lang="en", canonical=None, date=PAST):
        return ('<html lang="' + lang + '"><head><link rel="canonical" href="' +
                (canonical or self.url) + '">' +
                ('<meta property="article:published_time" content="' + date + '">' if date else "") +
                '</head></html>')

    def test_url_boundary(self):
        for url in (
            "http://ek.ox0.uk/x", "https://ek.ox0.uk.evil.example/x",
            "https://ek.ox0.uk@evil.example/x", "https://ek.ox0.uk:443/x",
            "https://ek.ox0.uk/%2e%2e/secret", "https://ek.ox0.uk/%252e%252e/secret",
            "https://ek.ox0.uk/x%5cy", "https://ek.ox0.uk/x?redirect=elsewhere",
            "https://ek.ox0.uk/x#frag", "https://ek.ox0.uk/%0a",
            "https://ek.ox0.uk/x?", "https://ek.ox0.uk/x#",
        ):
            with self.subTest(url=url):
                self.assertIsNone(publics.public_url(url, "ek.ox0.uk"))
        self.assertEqual(publics.public_url(self.url, "ek.ox0.uk"), self.url)

    def test_raw_path_requires_interoperable_percent_encoding(self):
        for raw, encoded in (('"', "%22"), ("`", "%60"), ("{", "%7B"),
                             ("}", "%7D"), ("^", "%5E"), ("|", "%7C")):
            with self.subTest(raw=raw):
                self.assertIsNone(publics.public_url(self.url + "/a" + raw + "b", "ek.ox0.uk"))
                url = self.url + "/a" + encoded + "b"
                self.assertEqual(publics.public_url(url, "ek.ox0.uk"), url)

    def test_title_policy(self):
        for text in ("한글 제목", "English 한글", "<script>hello</script>",
                     "stats.ox0.uk", "no\u202eevil"):
            self.assertIsNone(publics.english_title(text, 100))
        self.assertEqual(publics.english_title("  Rust — reliability  ", 100), "Rust — reliability")

    def test_rss_plain_projection(self):
        self.cfg["max_items_per_feed"] = 3
        xml = b"""<rss version="2.0"><channel>
            <item><title>Concurrency</title><link>https://ek.ox0.uk/concepts/test</link>
            <pubDate>Wed, 09 Dec 2026 10:00:00 GMT</pubDate>
            <description>RAW BODY</description></item>
            <item><title>Foreign source</title><link>https://evil.example/a</link>
            <pubDate>Wed, 09 Dec 2026 10:00:00 GMT</pubDate></item>
            <item><title>Undated</title><link>https://ek.ox0.uk/undated</link></item>
            </channel></rss>"""
        rows = publications.parse_feed(xml, self.source, self.cfg, NOW)
        self.assertEqual(len(rows), 2)
        self.assertEqual(rows[0]["title"], "Concurrency")
        self.assertIsNone(rows[1]["feed_date"])
        self.assertNotIn("RAW BODY", str(rows))

    def test_rss_url_trims_only_xml_whitespace(self):
        for whitespace, valid in ((" \t\r\n", True), ("&#160;", False), ("&#x2003;", False)):
            with self.subTest(whitespace=whitespace):
                xml = (f"<rss><channel><item><title>Concurrency</title>"
                       f"<link>{whitespace}{self.url}{whitespace}</link></item></channel></rss>").encode()
                rows = publications.parse_feed(xml, self.source, self.cfg, NOW)
                self.assertEqual([row["url"] for row in rows], [self.url] if valid else [])

    def test_rss_numeric_zone_is_validated_before_normalization(self):
        for zone, expected in (("+0060", None), ("-1260", None), ("+2400", None),
                               ("+100", None), ("0100", None), ("0000", None),
                               ("+0100junk", None), ("", None), ("GMT", "10:00:00"),
                               ("-0000", "10:00:00"), ("+0100", "09:00:00"),
                               ("-0130", "11:30:00")):
            with self.subTest(zone=zone):
                xml = (f"<rss><channel><item><title>Concurrency</title><link>{self.url}</link>"
                       f"<pubDate>Wed, 09 Dec 2026 10:00:00 {zone}</pubDate></item></channel></rss>").encode()
                row, = publications.parse_feed(xml, self.source, self.cfg, NOW)
                self.assertEqual(row["feed_date"], "2026-12-09T" + expected + "+00:00" if expected else None)

    def test_rss_weekday_matches_local_calendar_date(self):
        for weekday, expected in (("Wed, ", True), ("wED, ", True), ("Tue, ", False),
                                  ("Xyz, ", False), ("", True)):
            with self.subTest(weekday=weekday):
                xml = (f"<rss><channel><item><title>Concurrency</title><link>{self.url}</link>"
                       f"<pubDate>{weekday}09 Dec 2026 00:30:00 +0200</pubDate></item></channel></rss>").encode()
                row, = publications.parse_feed(xml, self.source, self.cfg, NOW)
                self.assertEqual(row["feed_date"], "2026-12-08T22:30:00+00:00" if expected else None)
                if not expected:
                    result, reason = publications.verify_publication(
                        Client(self.html()), row, self.source, self.cfg, NOW)
                    self.assertIsNone(reason)
                    self.assertEqual(result["published"], "2026-12-09T10:00:00+00:00")

    def test_rss_year_width_and_century_are_validated(self):
        for year, expected in (("26", "2026"), ("2026", "2026"),
                               ("49", "2049"), ("50", "1950"), ("68", "1968"),
                               ("99", "1999"), ("026", None), ("0026", None),
                               ("0000", None), ("20260", None)):
            with self.subTest(year=year):
                url = "https://blog.ox0.uk/real-english/"
                xml = (f"<rss><channel><item><title>Concurrency</title><link>{url}</link>"
                       f"<pubDate>09 Dec {year} 10:00:00 GMT</pubDate></item></channel></rss>").encode()
                row, = publications.parse_feed(xml, self.blog, self.cfg, NOW)
                self.assertEqual(row["feed_date"],
                                 expected + "-12-09T10:00:00+00:00" if expected else None)
                if year == "26":
                    result, reason = publications.verify_publication(
                        Client(self.html(canonical=url, date=None)), row, self.blog, self.cfg, NOW)
                    self.assertIsNone(reason)
                    self.assertEqual(result["date_source"], "publisher_rss_pubdate")
                    self.assertEqual(result["published"], row["feed_date"])

    def test_rss_date_comment_cannot_supply_a_different_timezone(self):
        for stamp, expected in (("10.00.00 +0060 (11:00 GMT )", None),
                                ("10:00:00 +0060 (11:00 GMT)", None),
                                ("10:00:00 +0100 (11:00 GMT)", "2026-12-09T09:00:00+00:00"),
                                ("10:00:00 GMT (11:00 +0100)", "2026-12-09T10:00:00+00:00")):
            with self.subTest(stamp=stamp):
                xml = (f"<rss><channel><item><title>Concurrency</title><link>{self.url}</link>"
                       f"<pubDate>Wed, 09 Dec 2026 {stamp}</pubDate></item></channel></rss>").encode()
                row, = publications.parse_feed(xml, self.source, self.cfg, NOW)
                self.assertEqual(row["feed_date"], expected)

    def test_frameset_metadata_is_not_document_evidence(self):
        html = ('<html lang="en"><head></head><frameset><link rel="canonical" href="' +
                self.url + '"></frameset></html>')
        result, reason = publications.verify_publication(Client(html), self.row, self.source, self.cfg, NOW)
        self.assertIsNone(result)
        self.assertEqual(reason, "ambiguous_page_metadata")
        result, reason = publications.verify_publication(Client(self.html()), self.row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["url_evidence"], "canonical")

    def test_invalid_rss_zone_does_not_override_verified_page_date(self):
        xml = (f"<rss><channel><item><title>Concurrency</title><link>{self.url}</link>"
               "<pubDate>Wed, 09 Dec 2026 10:00:00 0100</pubDate></item></channel></rss>").encode()
        row, = publications.parse_feed(xml, self.source, self.cfg, NOW)
        self.assertIsNone(row["feed_date"])
        result, reason = publications.verify_publication(Client(self.html()), row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["published"], "2026-12-09T10:00:00+00:00")

    def test_ambiguous_rss_dates_require_verified_page_date(self):
        url = "https://blog.ox0.uk/real-english/"
        valid = "<pubDate>Wed, 09 Dec 2026 10:00:00 GMT</pubDate>"
        for fields in (valid + "<pubDate>Tue, 08 Dec 2026 10:00:00 GMT</pubDate>",
                       valid + valid, valid + "<pubDate/>",
                       "<pubDate>Wed, 09 Dec 2026 10:00:00 GMT<x/></pubDate>"):
            with self.subTest(fields=fields):
                xml = (f"<rss><channel><item><title>Concurrency</title><link>{url}</link>"
                       f"{fields}</item></channel></rss>").encode()
                row, = publications.parse_feed(xml, self.blog, self.cfg, NOW)
                self.assertIsNone(row["feed_date"])
                result, reason = publications.verify_publication(
                    Client(self.html(canonical=url, date=None)), row, self.blog, self.cfg, NOW)
                self.assertIsNone(result)
                self.assertEqual(reason, "publication_date_not_confirmed")
                result, reason = publications.verify_publication(
                    Client(self.html(canonical=url)), row, self.blog, self.cfg, NOW)
                self.assertIsNone(reason)
                self.assertEqual(result["date_source"], "page_publication_metadata")

    def test_page_date_offset_validation_precedes_normalization(self):
        url = "https://blog.ox0.uk/real-english/"
        row = dict(self.row, source=self.blog["name"], url=url)
        prefix = "2026-12-09T10:00:00"
        for zone, expected in (("+00:60", None), ("-00:60", None), ("+0060", None),
                               ("+24:00", None), ("+01:00:00", None),
                               ("+01:00.5", None), ("+01", None), ("", None),
                               ("Z", "10:00:00"), ("+01:00", "09:00:00"),
                               ("+0100", "09:00:00"), ("-01:30", "11:30:00")):
            for field in ("meta", "time"):
                with self.subTest(zone=zone, field=field):
                    expected_clock = "09:00:00" if zone == "+01" and field == "meta" else expected
                    html = self.html(canonical=url, date=prefix + zone)
                    if field == "time":
                        html = self.html(canonical=url, date=None).replace(
                            "</html>", f'<body><time itemprop="datePublished" datetime="{prefix + zone}"></time></body></html>')
                    result, reason = publications.verify_publication(
                        Client(html), row, self.blog, self.cfg, NOW)
                    if expected_clock is None:
                        self.assertIsNone(result)
                        self.assertEqual(reason, "invalid_publication_date")
                    else:
                        self.assertIsNone(reason)
                        self.assertEqual(result["published"], "2026-12-09T" + expected_clock + "+00:00")

    def test_page_date_fraction_must_be_exact_and_equivalent_offsets_agree(self):
        for fraction, expected in ((".1234561", None), (".1234569", None),
                                   (".1234560", ".123456"), (".123456", ".123456"),
                                   (".1", ".100000"), (".12", ".120000"),
                                   (".123", ".123000"), (".1234", ".123400"),
                                   (".12345", ".123450")):
            with self.subTest(fraction=fraction):
                html = self.html(date="2026-12-09T10:00:00" + fraction + "Z")
                result, reason = publications.verify_publication(
                    Client(html), self.row, self.source, self.cfg, NOW)
                if expected is None:
                    self.assertIsNone(result)
                    self.assertEqual(reason, "invalid_publication_date")
                else:
                    self.assertIsNone(reason)
                    self.assertEqual(result["published"], "2026-12-09T10:00:00" + expected + "+00:00")
        for second, expected in (("2026-12-09T11:00:00.1234560+01", None),
                                 ("2026-12-09T11:00:00.1234569+01", "invalid_publication_date"),
                                 ("2026-12-09T11:00:00.123455+01", "conflicting_publication_date")):
            html = self.html(date="2026-12-09T10:00:00.123456Z").replace(
                "</head>", f'<meta property="article:published_time" content="{second}"></head>')
            result, reason = publications.verify_publication(
                Client(html), self.row, self.source, self.cfg, NOW)
            self.assertEqual(reason, expected)
            self.assertEqual(result is not None, expected is None)

    def test_html_time_fraction_syntax_is_stricter_than_metadata(self):
        for fraction, accepted in ((".1", True), (".12", True), (".123", True),
                                   (".1230", False), (".123456", False), (".0000", False)):
            date = "2026-12-09T10:00:00" + fraction + "Z"
            for fragment in (f'<time itemprop="datePublished" datetime="{date}"></time>',
                             f'<time itemprop="datePublished">{date}</time>'):
                with self.subTest(fraction=fraction, fragment=fragment):
                    html = self.html(date=None).replace("</html>", "<body>" + fragment + "</body></html>")
                    result, reason = publications.verify_publication(
                        Client(html), self.row, self.source, self.cfg, NOW)
                    self.assertEqual(result is not None, accepted)
                    self.assertEqual(reason, None if accepted else "invalid_publication_date")

    def test_article_encoding_declarations_are_compatible_with_utf8(self):
        cases = (
            ('<meta charset="UTF-8">', True),
            ('<meta http-equiv="Content-Type" content="text/html; charset=UTF-8">', True),
            ('<meta http-equiv="Content-Type" content="text/html;\n charset=UTF-8">', True),
            ('<meta content="text/html; charset=&quot;utf-8&quot;" http-equiv="content-type">', True),
            ('<meta charset="windows-1252">', False),
            ('<meta charset="utf-16le">', False),
            ('<meta charset="utf-8" charset="windows-1252">', False),
            ('<meta charset>', False),
            ('<meta charset="utf-8"><meta charset="windows-1252">', False),
            ('<meta http-equiv="content-type" content="text/html; charset=windows-1252">', False),
            ('<meta http-equiv="content-type" content="text/html; charset=utf-8; charset=windows-1252">', False),
            ('<meta http-equiv="content-type" content="text/html">', False),
            ('<meta charset="utf-8" http-equiv="content-type" content="text/html; charset=windows-1252">', False),
            ('<!-- <meta charset="windows-1252"> -->', True),
            ('<template><meta charset="utf-8"></template><meta charset="windows-1252">', False),
            ('<meta name="description" content="charset=windows-1252">', True),
        )
        for declaration, accepted in cases:
            for bom in ("", "\ufeff"):
                with self.subTest(declaration=declaration, bom=bool(bom)):
                    html = bom + self.html().replace("<head>", "<head>" + declaration + "<title>Caf\u00e9</title>")
                    result, reason = publications.verify_publication(
                        Client(html), self.row, self.source, self.cfg, NOW)
                    self.assertEqual(result is not None, accepted)
                    self.assertEqual(reason, None if accepted else "invalid_article_representation")

    def test_stylesheet_filename_is_not_encoding_declaration(self):
        for filename in ("encoding.css", "theme.css", "theme.css?encoding=light", "theme.css?encoding=",
                         "theme.css?v=1&amp;encoding=light", "theme.css?v=1&#38;encoding=light",
                         "theme.css?v=1&#x26;encoding=", "theme.css&#63;encoding=light",
                         "theme.css&#x3F;encoding=light",
                         "theme.css?output_encoding=light",
                         "theme.css?v=1&amp;output_encoding=light",
                         "theme.css?output_encoding=",
                         "theme.css?option=output_encoding=light",
                         "encoding=light/theme.css",
                         "theme.css?encoding=light&amp;output_encoding=light"):
            html = '<?xml-stylesheet type="text/css" href="' + filename + '"?>' + self.html()
            with self.subTest(filename=filename):
                result, reason = publications.verify_publication(
                    Client(html), self.row, self.source, self.cfg, NOW)
                self.assertIsNotNone(result)
                self.assertIsNone(reason)

    def test_html_prescan_bounds_leading_xml_declaration(self):
        prefix = '<?xml-stylesheet href="theme.css?'
        suffix = '"?>'
        limit = publications.MAX_LEADING_XML_DECLARATION_BYTES
        filler = "encoding=light&" * (limit // len("encoding=light&"))
        exact = prefix + filler[:limit - len(prefix) - len(suffix)] + suffix
        self.assertEqual(len(exact), limit)
        for declaration, accepted in ((exact, True), (exact[:-3] + "x" + suffix, False),
                                      (prefix + "encoding=light&" * limit + suffix, False)):
            with self.subTest(size=len(declaration)):
                html = declaration + self.html()
                cfg = dict(self.cfg, max_page_bytes=len(html.encode("utf-8")))
                result, reason = publications.verify_publication(
                    Client(html), self.row, self.source, cfg, NOW)
                self.assertEqual(result is not None, accepted)
                self.assertEqual(reason, None if accepted else "invalid_article_representation")

    def test_xml_stylesheet_empty_encoding_href_boundary(self):
        for declaration, accepted in (
                ('<?xml-stylesheet href="theme.css?output_encoding="?>', True),
                ('<?xml-stylesheet href="theme.css?output_encoding=" type="text/css"?>', True),
                ("<?xml-stylesheet href='theme.css?encoding=' type='text/css'?>", True),
                ('<?xml-stylesheet href="theme.css?encoding= " ?>', True),
                ('<?xml-stylesheet href="theme.css?output_encoding="windows-1252"?>', False),
                ('<?xml-stylesheet href="theme.css?output_encoding=" windows-1252"?>', False),
                ("<?xml-stylesheet href='theme.css?encoding='windows-1252'?>", False),
                ('<?xml-stylesheet href="theme.css?encoding= "windows-1252"?>', False)):
            with self.subTest(declaration=declaration):
                result, reason = publications.verify_publication(
                    Client(declaration + self.html()), self.row, self.source, self.cfg, NOW)
                self.assertEqual(result is not None, accepted)
                self.assertEqual(reason, None if accepted else "invalid_article_representation")

    def test_xml_stylesheet_quoted_incompatible_encoding_still_rejected(self):
        for declaration in ('<?xml-stylesheet encoding="windows-1252" href="theme.css"?>',
                            '<?xml-stylesheet href="theme.css?encoding=" encoding="windows-1252"?>',
                            '<?xml-stylesheet href="theme.css?v=1&amp;encoding=light" encoding="windows-1252"?>',
                            '<?xml-stylesheet href="theme.css?output_encoding=light" encoding="windows-1252"?>',
                            """<?xml-stylesheet href='theme.css?encoding="windows-1252"'?>""",
                            """<?xml-stylesheet href='theme.css?output_encoding="windows-1252"'?>""",
                            '<?xml version="1.0" encoding=windows-1252?>'):
            with self.subTest(declaration=declaration):
                result, reason = publications.verify_publication(
                    Client(declaration + self.html()), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(result)
                self.assertEqual(reason, "invalid_article_representation")

    def test_xml_prescan_control_byte_assignment(self):
        for control in ("\x00", "\x0b", "\x1f"):
            with self.subTest(control=repr(control)):
                html = '<?xml version="1.0" encoding' + control + '="windows-1252"?>' + self.html()
                result, reason = publications.verify_publication(
                    Client(html), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(result)
                self.assertEqual(reason, "invalid_article_representation")

    def test_template_encoding_is_independent_of_publication_metadata(self):
        for declaration in ('<meta charset="windows-1252">',
                            '<meta http-equiv="content-type" content="text/html; charset=windows-1252">'):
            for wrapper in ("<template>{}</template>", "<template><template>{}</template></template>"):
                for bom in ("", "\ufeff"):
                    with self.subTest(declaration=declaration, wrapper=wrapper, bom=bool(bom)):
                        html = bom + self.html().replace(
                            "<head>", "<head>" + wrapper.format(declaration) + "<title>Caf\u00e9</title>")
                        result, reason = publications.verify_publication(
                            Client(html), self.row, self.source, self.cfg, NOW)
                        self.assertEqual(result is not None, bool(bom))
                        self.assertEqual(reason, None if bom else "invalid_article_representation")

    def test_prescan_encoding_separate_from_active_metadata(self):
        incompatible = '<meta charset="windows-1252">'
        legacy = '<meta http-equiv="content-type" content="text/html; charset=windows-1252">'
        for fragment in (
            "<script>const example = '" + incompatible + "';</script>",
            "<style>/* " + legacy + " */</style>",
            "<title>" + incompatible + "</title>",
            '<div data-value="<!--"></div><script>' + incompatible + "</script>",
            "<script>" + (" " * 1100) + incompatible + "</script>",
        ):
            for bom in ("", "\ufeff"):
                with self.subTest(fragment=fragment, bom=bool(bom)):
                    html = bom + self.html().replace("<head>", "<head>" + fragment)
                    result, reason = publications.verify_publication(
                        Client(html), self.row, self.source, self.cfg, NOW)
                    self.assertEqual(result is not None, bool(bom))
                    self.assertEqual(reason, None if bom else "invalid_article_representation")
        for encoding, accepted in (("UTF-8", True), ("windows-1252", False)):
            for bom in ("", "\ufeff"):
                with self.subTest(encoding=encoding, bom=bool(bom)):
                    html = bom + '<?xml version="1.0" encoding="' + encoding + '"?>' + self.html()
                    result, reason = publications.verify_publication(
                        Client(html), self.row, self.source, self.cfg, NOW)
                    self.assertEqual(result is not None, accepted or bool(bom))
                    self.assertEqual(reason, None if accepted or bom else "invalid_article_representation")
        for fragment in ('<script>const example = "<meta charset=utf-8>";</script>',
                         '<div title=\'<meta charset="windows-1252">\'></div>',
                         '<!-- ' + incompatible + ' -->'):
            with self.subTest(control=fragment):
                result, reason = publications.verify_publication(
                    Client(self.html().replace("<head>", "<head>" + fragment)),
                    self.row, self.source, self.cfg, NOW)
                self.assertIsNotNone(result)
                self.assertIsNone(reason)

    def test_prescan_ignores_irrelevant_references_and_bounds_attributes(self):
        reference = "&#" + "9" * 5000 + ";"
        self.cfg["max_page_bytes"] = 16384
        for attrs, accepted in (
            ('data-example="' + reference + '" charset="utf-8"', True),
            ('name="description" content="' + reference + '"', True),
            ('charset="' + reference + '"', False),
            ('http-equiv="content-type" content="' + reference + '"', False),
            ('charset="utf-8" charset="windows-1252"', False),
            ('http-equiv="content-type" content="text/html; charset=utf-8"', True),
        ):
            with self.subTest(accepted=accepted, field=attrs[:30]):
                html = self.html().replace("<head>", "<head><script>'<meta " +
                                           attrs + ">'</script>")
                result, reason = publications.verify_publication(
                    Client(html), self.row, self.source, self.cfg, NOW)
                self.assertEqual(result is not None, accepted)
                self.assertEqual(reason, None if accepted else "invalid_article_representation")

    def test_parser_value_error_is_article_local(self):
        from unittest.mock import patch
        with patch.object(publications.PageMeta, "feed", side_effect=ValueError("invalid reference")):
            result, reason = publications.verify_publication(
                Client(self.html()), self.row, self.source, self.cfg, NOW)
        self.assertIsNone(result)
        self.assertEqual(reason, "ambiguous_page_metadata")

    def test_invalid_article_utf8_preserves_collection_failure(self):
        class InvalidBytes:
            def get(self, *args):
                return b"\xff"
        with self.assertRaisesRegex(core.CollectionError, "invalid public source encoding"):
            publications.verify_publication(InvalidBytes(), self.row, self.source, self.cfg, NOW)

    def test_feed_requires_scalar_title_and_link(self):
        for title, link in (("<title>A</title><title>B</title>", f"<link>{self.url}</link>"),
                            ("<title>A<b>B</b></title>", f"<link>{self.url}</link>"),
                            ("<title>A</title>", f"<link>{self.url}</link><link>{self.url}-two</link>"),
                            ("<title>A</title>", f"<link>{self.url}<x/></link>"),
                            ("", f"<link>{self.url}</link>"), ("<title>A</title>", "")):
            with self.subTest(title=title, link=link):
                xml = (f"<rss><channel><item>{title}{link}</item>"
                       f"<item><title>Valid</title><link>{self.url}-ok</link></item>"
                       "</channel></rss>").encode()
                row, = publications.parse_feed(xml, self.source, self.cfg, NOW)
                self.assertEqual(row["url"], self.url + "-ok")
                self.assertEqual(row["title"], "Valid")

    def test_article_representation_failure_does_not_hide_healthy_feed(self):
        good, bad = self.url, self.url + "-bad"
        self.cfg["sources"] = [self.source]
        feed = ("<rss><channel>" + "".join(
            f"<item><title>Public article</title><link>{url}</link></item>"
            for url in (bad, good)) + "</channel></rss>").encode()
        html = self.html()
        source = self.source

        class Source:
            def __init__(self, error):
                self.error = error

            def get(self, url, host, limit, accept):
                if url == "https://" + host + source["path"]:
                    return feed
                if url == bad:
                    raise self.error
                return html.encode()

        rows, report = publications.collect_latest(
            Source(publics.ArticleRepresentationError("not HTML")), self.p, NOW)
        self.assertEqual([row["url"] for row in rows], [good])
        self.assertEqual(report[source["name"]]["status"], "complete")
        self.assertEqual(report[source["name"]]["rejections"], {"invalid_article_representation": 1})
        with self.assertRaisesRegex(core.CollectionError, "transport unavailable"):
            publications.collect_latest(Source(core.CollectionError("transport unavailable")), self.p, NOW)

    def test_feed_deduplicates_identical_rows_but_rejects_conflicts(self):
        item = f"<item><title>Concurrency</title><link>{self.url}</link></item>"
        xml = f"<rss><channel>{item}{item}</channel></rss>".encode()
        rows = publications.parse_feed(xml, self.source, self.cfg, NOW)
        self.assertEqual(len(rows), 1)
        conflicting = item.replace("Concurrency", "Different title")
        xml = f"<rss><channel>{item}{conflicting}</channel></rss>".encode()
        with self.assertRaisesRegex(core.CollectionError, "conflicting duplicate"):
            publications.parse_feed(xml, self.source, self.cfg, NOW)

    def test_future_feed_date_uses_verified_page_authority(self):
        xml = (f"<rss><channel><item><title>Concurrency</title><link>{self.url}</link>"
               "<pubDate>Fri, 11 Dec 2026 10:00:00 GMT</pubDate></item></channel></rss>").encode()
        self.cfg["max_items_per_feed"] = 1
        row, = publications.parse_feed(xml, self.source, self.cfg, NOW)
        result, reason = publications.verify_publication(Client(self.html()), row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["published"], "2026-12-09T10:00:00+00:00")
        result, reason = publications.verify_publication(Client(self.html(date=None)), row, self.source, self.cfg, NOW)
        self.assertIsNone(result)
        self.assertEqual(reason, "future_publication")

    def test_missing_feed_date_requires_page_evidence(self):
        row = dict(self.row, feed_date=None)
        result, reason = publications.verify_publication(Client(self.html()), row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["published"], "2026-12-09T10:00:00+00:00")
        result, reason = publications.verify_publication(Client(self.html(date=None)), row, self.source, self.cfg, NOW)
        self.assertIsNone(result)
        self.assertEqual(reason, "publication_date_not_confirmed")

    def test_language_and_unclosed_foreign_metadata_rejected(self):
        for tag in ("en-" + "a-" * 40 + "US", "en-abcdefghi"):
            result, reason = publications.verify_publication(Client(self.html(lang=tag)), self.row, self.source, self.cfg, NOW)
            self.assertIsNone(result)
            self.assertEqual(reason, "page_language_not_confirmed")
        html = ('<html lang="en"><meta property="og:url" content="' + self.url +
                '"><svg><title>unclosed<link rel="canonical" href="https://ek.ox0.uk/other">')
        result, reason = publications.verify_publication(Client(html), self.row, self.source, self.cfg, NOW, {self.url})
        self.assertIsNone(result)
        self.assertEqual(reason, "ambiguous_page_metadata")

    def test_foreign_breakout_never_establishes_canonical_absence(self):
        prefix = '<html lang="en"><meta property="og:url" content="' + self.url + '">'
        link = '<link rel="canonical" href="https://ek.ox0.uk/other">'
        for foreign in (
            "<svg><p></p>" + link + "</svg>",
            "<math><div></div>" + link + "</math>",
            '<svg><font color="red">' + link + "</font></svg>",
            "<svg></p>" + link + "</svg>",
            "<svg></br>" + link + "</svg>",
            "<svg><title>" + link + "</title></svg>",
            "<svg><foreignObject>" + link + "</foreignObject></svg>",
            "<math><mtext>" + link + "</mtext></math>",
            '<math><annotation-xml encoding="text/html">' + link + "</annotation-xml></math>",
            "<svg><math></svg></math></svg>",
        ):
            with self.subTest(foreign=foreign):
                def sitemap():
                    self.fail("ambiguous metadata must not request sitemap")
                result, reason = publications.verify_publication(
                    Client(prefix + foreign), self.row, self.source, self.cfg, NOW, sitemap)
                self.assertIsNone(result)
                self.assertEqual(reason, "ambiguous_page_metadata")
        # Ordinary foreign markup and a fully parsed page with no HTML
        # canonical still permit matching OG/sitemap evidence.
        for foreign in ("", "<svg>" + link + "</svg>",
                        "<svg><title>Diagram</title><path d='M0 0'/></svg>",
                        "<math><mi>x</mi></math>"):
            with self.subTest(control=foreign):
                result, reason = publications.verify_publication(
                    Client(prefix + foreign), self.row, self.source, self.cfg, NOW, {self.url})
                self.assertIsNone(reason)
                self.assertEqual(result["url_evidence"], "og_url_and_public_sitemap")

    def test_foreign_end_cannot_repair_detached_html_formatting(self):
        prefix = self.html().replace("</html>", "<body>")
        date = '<time itemprop="datePublished" datetime="2026-12-08T10:00:00Z"></time>'
        for formatting in ("b", "a", "nobr", "em"):
            for foreign in ("svg", "math"):
                with self.subTest(formatting=formatting, foreign=foreign):
                    fragment = (f'<p><{formatting}>first</p><span itemscope>'
                                f'<{foreign}></{formatting}></{foreign}>' + date + "</span>")
                    result, reason = publications.verify_publication(
                        Client(prefix + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
                    self.assertIsNone(result)
                    self.assertEqual(reason, "ambiguous_page_metadata")
        # Ordinary matched foreign contexts remain admissible even when
        # earlier malformed formatting has left a detached HTML name.
        for foreign in ("<svg><title>Diagram</title><path d='M0 0'/></svg>",
                        "<math><mi>x</mi></math>"):
            result, reason = publications.verify_publication(
                Client(prefix + '<p><b>first</p><span itemscope>' + foreign +
                       date + "</span></body></html>"), self.row, self.source, self.cfg, NOW)
            self.assertIsNone(reason)
            self.assertEqual(result["date_source"], "page_publication_metadata")

    def test_foreign_integration_scope_ends_at_matching_close(self):
        prefix = self.html().replace("</head></html>", "</head>")
        for foreign in ("<svg><title>Diagram</title><style>path { fill: red; }</style></svg>",
                        "<svg><title/><style>path { fill: red; }</style></svg>",
                        "<math><mi>x</mi><mrow><mn>1</mn><mo>+</mo><mn>2</mn></mrow></math>"):
            with self.subTest(control=foreign):
                result, reason = publications.verify_publication(
                    Client(prefix + foreign + "</html>"), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(reason)
                self.assertEqual(result["url_evidence"], "canonical")
        for foreign in ('<svg><title><link rel="canonical" href="https://ek.ox0.uk/other"></title></svg>',
                        "<svg><title></svg></title>", "<svg><title><math></title></math></svg>"):
            with self.subTest(ambiguous=foreign):
                result, reason = publications.verify_publication(
                    Client(prefix + foreign + "</html>"), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(result)
                self.assertEqual(reason, "ambiguous_page_metadata")

    def test_unsupported_html_marked_sections_and_script_escape(self):
        prefix = '<html lang="en"><meta property="og:url" content="' + self.url + '">'
        matching = '<link rel="canonical" href="' + self.url + '">'
        conflicting = '<link rel="canonical" href="https://ek.ox0.uk/other">'
        for fragment in ("<![CDATA[example>" + conflicting + "]]>",
                         "<script><!--<script></script>" + matching + "</script>",
                         "<script><!--<script></script>" + conflicting + "</script>"):
            with self.subTest(fragment=fragment):
                result, reason = publications.verify_publication(
                    Client(prefix + fragment), self.row, self.source, self.cfg, NOW, {self.url})
                self.assertIsNone(result)
                self.assertEqual(reason, "ambiguous_page_metadata")
        for fragment, evidence in (("<script>const x = 1;</script>" + matching, "canonical"),
                                   ("<script>const x = 1;</script>", "og_url_and_public_sitemap"),
                                   ("<!-- ordinary comment -->" + matching, "canonical")):
            with self.subTest(control=fragment):
                result, reason = publications.verify_publication(
                    Client(prefix + fragment), self.row, self.source, self.cfg, NOW, {self.url})
                self.assertIsNone(reason)
                self.assertEqual(result["url_evidence"], evidence)

    def test_origin_budget_passes_remaining_timeout_and_rejects_late_result(self):
        from unittest.mock import patch
        client = publics.FeedClient(self.p)
        with patch.object(publications.time, "monotonic", side_effect=[0, 3, 11]), \
             patch.object(client, "get", return_value=b"{}") as get:
            budget = publications.OriginBudget(client, 10)
            with self.assertRaisesRegex(core.CollectionError, "origin deadline"):
                budget.get(self.url, self.source["host"], 10, "text/html")
            self.assertEqual(get.call_args.kwargs["timeout"], 7)

    def test_shared_publication_deadline_limits_later_origins(self):
        from unittest.mock import patch
        self.cfg["sources"] = [self.source, dict(self.source, name="Second")]
        self.cfg["max_origin_seconds"] = 120
        clock = [100]
        seen = []
        def collect(budget, source, *args):
            seen.append((source["name"], budget.remaining()))
            clock[0] = 105
            return [], {"status": "complete"}
        with patch.object(publications.time, "monotonic", side_effect=lambda: clock[0]), \
             patch.object(publications, "collect_publication_source", side_effect=collect):
            rows, report = publications.collect_latest(None, self.p, NOW, isolate=True, deadline=106)
        self.assertEqual(rows, [])
        self.assertEqual(seen, [(self.source["name"], 6), ("Second", 1)])
        self.assertEqual(report["Second"]["status"], "complete")
        clock[0] = 106
        with patch.object(publications.time, "monotonic", return_value=106), \
             patch.object(publications, "collect_publication_source") as collect, \
             self.assertRaisesRegex(core.CollectionError, "no publication source completed"):
            publications.collect_latest(None, self.p, NOW, isolate=True, deadline=106)
        collect.assert_not_called()

    def test_origin_deadline_includes_card_validation(self):
        from unittest.mock import patch

        self.cfg["sources"] = [self.source]
        self.cfg["max_origin_seconds"] = 10
        row, _ = publications.verify_publication(Client(self.html()), self.row, self.source, self.cfg, NOW)
        for elapsed in (9, 10):
            clock = [0]
            def collect(budget, *args):
                self.assertEqual(budget.remaining(), 10)
                return [row], {"status": "complete"}

            def validate(cards):
                self.assertEqual(cards, [row])
                clock[0] = elapsed

            with self.subTest(elapsed=elapsed), patch.object(
                    publications.time, "monotonic", side_effect=lambda: clock[0]), patch.object(
                    publications, "collect_publication_source", side_effect=collect):
                if elapsed == 10:
                    with self.assertRaisesRegex(core.CollectionError, "origin deadline"):
                        publications.collect_latest(None, self.p, NOW, validate=validate)
                else:
                    rows, coverage = publications.collect_latest(None, self.p, NOW, validate=validate)
                    self.assertEqual(rows, [row])
                    self.assertEqual(coverage[self.source["name"]]["status"], "complete")

    def test_isolated_origin_expiry_discards_only_its_own_rows(self):
        first, second = self.source["name"], "Second"
        self.cfg.update(sources=[self.source, dict(self.source, name=second)],
                        max_origin_seconds=10, max_items=2)
        row, _ = publications.verify_publication(Client(self.html()), self.row, self.source, self.cfg, NOW)
        other = dict(row, source=second, url=row["url"] + "-two")
        for isolate in (False, True):
            clock = [0]
            def collect(budget, source, *args):
                return ([row] if source["name"] == first else [other]), {"status": "complete"}
            def validate(cards):
                if cards == [other]:
                    clock[0] = 10
            with self.subTest(isolate=isolate), patch.object(
                    publications.time, "monotonic", side_effect=lambda: clock[0]), patch.object(
                    publications, "collect_publication_source", side_effect=collect):
                if isolate:
                    rows, coverage = publications.collect_latest(None, self.p, NOW, isolate=True, validate=validate)
                    self.assertEqual(rows, [row])
                    self.assertEqual(coverage[first]["status"], "complete")
                    self.assertEqual(coverage[second]["status"], "unavailable")
                else:
                    with self.assertRaisesRegex(core.CollectionError, "origin deadline"):
                        publications.collect_latest(None, self.p, NOW, validate=validate)

    def test_sitemap_requested_only_for_matching_og_fallback(self):
        source, cfg, url, html = self.source, self.cfg, self.url, self.html()
        cfg["max_items_per_feed"] = 2
        second = url + "-two"
        feed = ("<rss><channel>" + "".join(
            f"<item><title>Public article</title><link>{link}</link>"
            "<pubDate>Wed, 09 Dec 2026 10:00:00 GMT</pubDate></item>"
            for link in (url, second)) + "</channel></rss>").encode()
        calls = []

        class Source:
            def get(self, link, host, limit, accept):
                if link == "https://" + host + source["path"]:
                    return feed
                if link == "https://" + host + source["sitemap_path"]:
                    calls.append(link)
                    raise core.CollectionError("sitemap outage")
                return html.replace(url, link).encode()

        rows, report = publications.collect_publication_source(Source(), source, cfg, NOW, None, self.p)
        self.assertEqual(len(rows), 2)
        self.assertEqual(report["status"], "complete")
        self.assertEqual(calls, [])
        # A fixed different OG URL must never trigger the sitemap callback.
        def unexpected_sitemap():
            self.fail("nonmatching OG must not fetch sitemap")
        mismatch = '<html lang="en"><meta property="og:url" content="' + second + '"></html>'
        result, reason = publications.verify_publication(
            Client(mismatch), self.row, source, cfg, NOW, unexpected_sitemap)
        self.assertIsNone(result)
        self.assertEqual(reason, "canonical_not_confirmed")
        self.assertEqual(calls, [])
        html = '<html lang="en"><meta property="og:url" content="' + url + '"></html>'
        with self.assertRaisesRegex(core.CollectionError, "sitemap outage"):
            publications.collect_publication_source(Source(), source, cfg, NOW, None, self.p)
        self.assertEqual(len(calls), 1)

    def test_dtd_rejected(self):
        xml = b'<!DOCTYPE rss [<!ENTITY x SYSTEM "file:///etc/passwd">]><rss><channel/></rss>'
        with self.assertRaisesRegex(core.CollectionError, "unsafe XML"):
            publications.parse_feed(xml, self.source, self.cfg, NOW)

    def test_xml_encoding_declaration_matches_utf8_decoder(self):
        feed = (f"<rss><channel><item><title>Caf\u00e9</title><link>{self.url}</link>"
                "</item></channel></rss>").encode()
        for encoding in (None, "UTF-8", "utf-8", "windows-1252", "UTF-16LE"):
            for bom in (b"", b"\xef\xbb\xbf"):
                declaration = (f'<?xml version="1.0" encoding="{encoding}"?>'.encode()
                               if encoding else b"")
                with self.subTest(encoding=encoding, bom=bool(bom)):
                    if encoding in (None, "UTF-8", "utf-8"):
                        row, = publications.parse_feed(bom + declaration + feed, self.source, self.cfg, NOW)
                        self.assertEqual(row["title"], "Caf\u00e9")
                    else:
                        with self.assertRaisesRegex(core.CollectionError, "incompatible public XML encoding"):
                            publications.parse_feed(bom + declaration + feed, self.source, self.cfg, NOW)

    def test_attribute_context_rejects_ambiguous_canonical_and_og(self):
        url = self.url + "/a&b"
        row = dict(self.row, url=url)
        for suffix, accepted in (("/a&amp;b", True), ("/a&ampb", False)):
            for kind in ("canonical", "og"):
                href = self.url + suffix
                html = (self.html(canonical=href) if kind == "canonical" else
                        '<html lang="en"><meta property="og:url" content="' + href + '">' +
                        '<meta property="article:published_time" content="' + PAST + '"></html>')
                with self.subTest(suffix=suffix, kind=kind):
                    result, reason = publications.verify_publication(
                        Client(html), row, self.source, self.cfg, NOW, {url})
                    self.assertEqual(result is not None, accepted)
                    self.assertEqual(reason, None if accepted else "ambiguous_page_metadata")

    def test_numeric_reference_cannot_change_url_identity(self):
        url = self.url + "/ab"
        row = dict(self.row, url=url)
        for reference in ("&#11;", "&#xB;", "&#00011;", "&#127;", "&#xFDD0;",
                          "&#0;", "&#x110000;", "&#xD800;"):
            href = self.url + "/a" + reference + "b"
            for kind in ("canonical", "og"):
                html = (self.html(canonical=href) if kind == "canonical" else
                        '<html lang="en"><meta property="og:url" content="' + href + '"></html>')
                with self.subTest(reference=reference, kind=kind):
                    result, reason = publications.verify_publication(
                        Client(html), row, self.source, self.cfg, NOW, {url})
                    self.assertIsNone(result)
                    self.assertEqual(reason, "ambiguous_page_metadata")
        for reference in ("&#98;", "&#x62;", "b"):
            result, reason = publications.verify_publication(
                Client(self.html(canonical=self.url + "/a" + reference)),
                row, self.source, self.cfg, NOW)
            self.assertIsNotNone(result)
            self.assertIsNone(reason)

    def test_raw_selectors_reject_parser_recovery_without_references(self):
        for fragment in (
                '<link rel==canonical href="' + self.url + '">',
                '<link rel==alternate href="' + self.url + '">',
                '<meta property==og:url content="' + self.url + '">',
                '<time itemprop==datePublished datetime="' + PAST + '"></time>'):
            with self.subTest(fragment=fragment):
                parser = publications.PageMeta()
                parser.feed('<html lang="en"><head>' + fragment + '</head></html>')
                parser.close()
                self.assertTrue(parser.ambiguous)
        # Quoted values may start with '=' and are not tokenizer recovery.
        parser = publications.PageMeta()
        parser.feed('<link rel="=canonical" href="' + self.url + '">')
        parser.close()
        self.assertFalse(parser.ambiguous)
        self.assertEqual(parser.canonicals, [])
        result, reason = publications.verify_publication(
            Client(self.html()), self.row, self.source, self.cfg, NOW)
        self.assertIsNotNone(result)
        self.assertIsNone(reason)

    def test_ambiguous_references_in_unrelated_fields_do_not_hide_article(self):
        for fragment in (
                '<link rel="stylesheet" href="/style.css?x=1&copy=1">',
                '<meta name="description" content="&copy=1">',
                '<time datetime="&copy=1"></time>',
                '<meta property="og:image" content="/image?x=1&copy=1">',
                '<link rel="canonical" href="' + self.url + '" data-example="&copy=1">'):
            with self.subTest(fragment=fragment):
                html = self.html().replace("<head>", "<head>" + fragment)
                if 'rel="canonical"' in fragment:
                    html = html.replace('<link rel="canonical" href="' + self.url + '">', "")
                result, reason = publications.verify_publication(
                    Client(html), self.row, self.source, self.cfg, NOW)
                self.assertIsNotNone(result, reason)
                self.assertIsNone(reason)

    def test_xml_declaration_with_long_whitespace_without_encoding(self):
        for xml in (b'<?xml version="1.0"' + b' ' * 200000 + b'?><rss/>',
                    b'<?xml' + b' ' * 200000 + b'version="1.0" encoding="UTF-8"?><rss/>'):
            with self.subTest(size=len(xml)):
                self.assertEqual(publications.parse_public_xml(xml, len(xml)).tag, "rss")

    def test_unterminated_xml_declaration_has_bounded_parse_time(self):
        # Isolate the parse so a quadratic regression fails with a timeout
        # instead of hanging the offline suite.
        script = """
import xml.etree.ElementTree as ET
from publication_source import parse_public_xml
data = b'<?xml' + b' ' * 1000000
try:
    parse_public_xml(data, len(data))
except ET.ParseError:
    pass
else:
    raise AssertionError('unterminated declaration accepted')
"""
        subprocess.run([sys.executable, "-c", script], cwd=Path(__file__).resolve().parent,
                       check=True, timeout=10)

    def test_literal_xml_declaration_text_is_not_a_dtd(self):
        feed = (f"<rss><channel><item><title>Concurrency</title><link>{self.url}</link>"
                "<description><![CDATA[Example: <!DOCTYPE html> <!ENTITY x>]]></description>"
                "</item></channel></rss>").encode()
        row, = publications.parse_feed(feed, self.source, self.cfg, NOW)
        self.assertEqual(row["url"], self.url)
        sitemap = ('<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">'
                   '<!-- Example: <!DOCTYPE html> <!ENTITY x> -->'
                   f"<url><loc>{self.url}</loc></url></urlset>").encode()
        self.assertEqual(publications.parse_sitemap(sitemap, self.source["host"], self.cfg), {self.url})
        for declaration in (b"<!DOCTYPE urlset>", b'<!DOCTYPE urlset SYSTEM "https://example.invalid/dtd">',
                            b'<!DOCTYPE urlset [<!ENTITY x "expanded">]>'):
            with self.subTest(declaration=declaration), self.assertRaisesRegex(core.CollectionError, "unsafe XML"):
                publications.parse_sitemap(declaration + sitemap, self.source["host"], self.cfg)

    def test_language_extensions_require_complete_sequences(self):
        for tag in ("en", "ko-KR", "en-x-a", "en-u-ca-gregory", "en-a-abc-x-a"):
            with self.subTest(valid=tag):
                self.assertTrue(publics.publication_language(tag, ["en", "ko"]))
        for tag in ("en-x", "en-u", "en-u-a", "en-a-b-abc", "en-u-ca-u-nu", "en-a-abc-x",
                    "en-1a", "en-US-US", "en-Latn-Latn", "en-1901-1901"):
            with self.subTest(invalid=tag):
                self.assertFalse(publics.publication_language(tag, ["en", "ko"]))
                result, reason = publications.verify_publication(Client(self.html(lang=tag)),
                                                                self.row, self.source, self.cfg, NOW)
                self.assertIsNone(result)
                self.assertEqual(reason, "page_language_not_confirmed")

    def test_unknown_feed_structure_fails(self):
        with self.assertRaisesRegex(core.CollectionError, "unexpected RSS"):
            publications.parse_feed(b"<html/>", self.source, self.cfg, NOW)

    def test_feed_structure_and_exact_byte_limit(self):
        data = b"<rss><channel/></rss>"
        self.cfg["max_feed_bytes"] = len(data)
        self.assertEqual(publications.parse_feed(data, self.source, self.cfg, NOW), [])
        with self.assertRaisesRegex(core.CollectionError, "invalid public XML encoding or size"):
            publications.parse_feed(data + b" ", self.source, self.cfg, NOW)
        self.cfg["max_feed_bytes"] = 4096
        for malformed in (b"<rss/>", b"<rss><channel/><channel/></rss>",
                          b"<rss><channel/><item><title>Misplaced</title></item></rss>"):
            with self.assertRaisesRegex(core.CollectionError, "unexpected RSS structure"):
                publications.parse_feed(malformed, self.source, self.cfg, NOW)

    def test_rss_malformed_envelope_is_not_empty_feed(self):
        for xml in ("<rss>stray<channel/></rss>",
                    "<rss><channel/>stray</rss>",
                    "<rss><channel>temporarily unavailable</channel></rss>",
                    "<rss><channel><title>Title</title>stray</channel></rss>",
                    "<rss><channel/><wrapper><item/></wrapper></rss>",
                    "<rss><channel><items><item/></items></channel></rss>",
                    "<rss><channel><image><item/></image></channel></rss>",
                    "<rss><channel><item><item/></item></channel></rss>",
                    '<rss xmlns:x="urn:example"><channel/><x:wrapper><item/></x:wrapper></rss>',
                    '<rss xmlns:x="urn:example"><channel><x:wrapper><item/></x:wrapper></channel></rss>',
                    '<rss xmlns:x="urn:example"><channel><x:wrapper><x:inner><item/></x:inner></x:wrapper></channel></rss>',
                    "<rss><channel><item><item><title>Article</title><link>https://ek.ox0.uk/article</link></item></item></channel></rss>"):
            with self.subTest(xml=xml), self.assertRaisesRegex(core.CollectionError, "unexpected RSS structure"):
                publications.parse_feed(xml.encode(), self.source, self.cfg, NOW)
        valid = b'<rss xmlns:ext="urn:example"><channel>\n<title>Feed</title><image><title>Logo</title></image><ext:items><ext:item/></ext:items></channel><ext:item/></rss>'
        self.assertEqual(publications.parse_feed(valid, self.source, self.cfg, NOW), [])

    def test_empty_feed_is_not_parse_error(self):
        for data in (b"<rss><channel/></rss>",
                     b'<rss xmlns:ext="urn:example"><channel/><ext:item/></rss>'):
            self.assertEqual(publications.parse_feed(data, self.source, self.cfg, NOW), [])

    def test_active_meta_refresh_rejects_only_article(self):
        base = self.html()
        directive = '<meta http-equiv="refresh" content="0;url=/">'
        for fragment, valid in ((directive, False),
                                ('<meta http-equiv=" ReFrEsH " content="5">', False),
                                ("<template>" + directive + "</template>", True),
                                ("<script>var text = '" + directive + "';</script>", True),
                                ("<!--" + directive + "-->", True)):
            with self.subTest(fragment=fragment):
                result, reason = publications.verify_publication(
                    Client(base.replace("</html>", fragment + "</html>")),
                    self.row, self.source, self.cfg, NOW)
                self.assertEqual(result is not None, valid)
                self.assertEqual(reason, None if valid else "invalid_article_representation")

    def test_noscript_refresh_does_not_supply_metadata(self):
        directive = '<meta http-equiv="refresh" content="0;url=/">'
        for fragment, valid in (("<noscript>" + directive + "</noscript>", False),
                                ("<noscript><!--" + directive + "--></noscript>", True),
                                ("<template><noscript>" + directive + "</noscript></template>", True),
                                ('<noscript><link rel="canonical" href="https://example.com/"></noscript>', True)):
            with self.subTest(fragment=fragment):
                result, reason = publications.verify_publication(
                    Client(self.html().replace("<head>", "<head>" + fragment)),
                    self.row, self.source, self.cfg, NOW)
                self.assertEqual(result is not None, valid)
                self.assertEqual(reason, None if valid else "invalid_article_representation")

    def test_noscript_refresh_preserves_document_and_foreign_context(self):
        directive = '<meta http-equiv="refresh" content="0;url=/">'
        for fragment, valid in (
                ("<noscript><!--</noscript><template>-->" + directive + "</template></noscript>", False),
                ("<noscript><svg><title>" + directive + "</title></svg></noscript>", False),
                ("<template><noscript></template>" + directive + "</noscript></template>", False),
                ("<template><noscript>" + directive + "</noscript></template>", True),
                ("<noscript><title>" + directive + "</title></noscript>", True),
                ("<noscript><template>" + directive + "</template></noscript>", True),
                ("<noscript><svg><title>Illustration</title></svg></noscript>", True)):
            with self.subTest(fragment=fragment):
                html = self.html().replace("</html>", "<body>" + fragment + "</body></html>")
                result, reason = publications.verify_publication(
                    Client(html), self.row, self.source, self.cfg, NOW)
                self.assertEqual(result is not None, valid)
                self.assertEqual(reason, None if valid else "invalid_article_representation")

    def test_page_publication_evidence(self):
        row, reason = publications.verify_publication(Client(self.html()), self.row,
                                            self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(row["published"], "2026-12-09T10:00:00+00:00")
        self.assertEqual(row["date_source"], "page_publication_metadata")

    def test_unbound_microdata_dates_use_origin_fallback(self):
        prefix = self.html(date=None).replace("</html>", "<body>")
        for date in (f'<time itemprop="datePublished" datetime="{PAST}"></time>',
                     f'<time itemprop="datePublished">{PAST}</time>',
                     f'<meta itemprop="datePublished" content="{PAST}">'):
            for scope in (f'<aside itemscope>{date}</aside>',
                          f'<article itemscope><div itemscope>{date}</div></article>',
                          f'<aside itemscope>{date.replace(PAST, "invalid")}</aside>'):
                with self.subTest(scope=scope):
                    result, reason = publications.verify_publication(
                        Client(prefix + scope + "</body></html>"), self.row, self.source, self.cfg, NOW)
                    self.assertIsNone(reason)
                    self.assertIsNone(result["published"])
                    self.assertEqual(result["date_source"], "feed_order_only")
                    result, reason = publications.verify_publication(
                        Client(prefix + scope + date + "</body></html>"), self.row, self.source, self.cfg, NOW)
                    self.assertIsNone(reason)
                    self.assertEqual(result["date_source"], "page_publication_metadata")

    def test_open_graph_date_independent_of_microdata_scope(self):
        html = self.html().replace('<html lang="en">', '<html lang="en" itemscope itemref="related">')
        result, reason = publications.verify_publication(Client(html), self.row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["published"], "2026-12-09T10:00:00+00:00")

    def test_itemref_prevents_unverified_microdata_date_ownership(self):
        prefix = self.html(date=None).replace("</html>", "<body>")
        owner = '<aside itemscope itemref="related"></aside>'
        for date in (f'<time id="related" itemprop="datePublished" datetime="{PAST}"></time>',
                     f'<div id="related"><meta itemprop="datePublished" content="{PAST}"></div>'):
            for fragment in (owner + date, date + owner,
                             owner.replace('itemref="related"', 'itemref="related" itemref=""') + date):
                with self.subTest(fragment=fragment):
                    result, reason = publications.verify_publication(
                        Client(prefix + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
                    self.assertIsNone(reason)
                    self.assertEqual(result["date_source"], "feed_order_only")
                    self.assertIsNone(result["published"])

    def test_implied_end_tags_close_local_microdata_scopes(self):
        prefix = self.html(date=None).replace("</html>", "<body>")
        date = f'<time itemprop="datePublished" datetime="{PAST}"></time>'
        for fragment in (f'<ul><li itemscope>Related<li>{date}</ul>',
                         f'<p itemscope>Related<div>{date}</div>',
                         f'<dl><dt itemscope>Related<dd>{date}</dl>',
                         f'<table><tr><td itemscope>Related<td>{date}</tr></table>',
                         f'<table><tr itemscope><td>Related<tr><td>{date}</table>',
                         f'<table><tbody itemscope><tr><td>Related<tbody><tr><td>{date}</table>'):
            with self.subTest(fragment=fragment):
                result, reason = publications.verify_publication(
                    Client(prefix + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(reason)
                self.assertEqual(result["date_source"], "page_publication_metadata")
        fragment = f'<ul><li itemscope>Related<ul><li>{date}</li></ul></li></ul>'
        result, reason = publications.verify_publication(
            Client(prefix + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["date_source"], "feed_order_only")

    def test_table_and_head_scope_closures_match_explicit_end_tags(self):
        date = f'<time itemprop="datePublished" datetime="{PAST}"></time>'
        for close in ("", "</colgroup>"):
            html = self.html(date=None).replace("</html>", "<body>")
            fragment = f'<table><colgroup itemscope><col>{close}<tbody><tr><td>{date}</td></tr></tbody></table>'
            result, reason = publications.verify_publication(
                Client(html + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
            self.assertIsNone(reason)
            self.assertEqual(result["date_source"], "page_publication_metadata")
        for close in ("", "</caption>"):
            html = self.html(date=None).replace("</html>", "<body>")
            fragment = f'<table><caption itemscope>Related{close}<tbody><tr><td>{date}</td></tr></tbody></table>'
            result, reason = publications.verify_publication(
                Client(html + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
            self.assertIsNone(reason)
            self.assertEqual(result["date_source"], "page_publication_metadata")
        for close in ("", "</head>"):
            html = f'<html lang="en"><head itemscope><link rel="canonical" href="{self.url}">{close}<body>{date}</body></html>'
            result, reason = publications.verify_publication(Client(html), self.row, self.source, self.cfg, NOW)
            self.assertIsNone(reason)
            self.assertEqual(result["date_source"], "page_publication_metadata")

    def test_implicit_body_transition_ends_head_scope(self):
        date = f'<time itemprop="datePublished" datetime="{PAST}"></time>'
        for transition in ("</head><body>", "<body>", ""):
            with self.subTest(transition=transition):
                html = (f'<html lang="en"><head itemscope><link rel="canonical" href="{self.url}">'
                        '<meta itemprop="datePublished" content="invalid">'
                        '<template><main></main></template>'
                        f'<meta itemprop="datePublished" content="invalid">{transition}'
                        f'<main>{date}</main></html>')
                result, reason = publications.verify_publication(Client(html), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(reason)
                self.assertEqual(result["date_source"], "page_publication_metadata")
        html = (f'<html lang="en"><head itemscope><link rel="canonical" href="{self.url}">'
                f'<meta itemprop="datePublished" content="{PAST}"></head></html>')
        result, reason = publications.verify_publication(Client(html), self.row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["date_source"], "feed_order_only")

    def test_after_head_metadata_retains_original_owner(self):
        for owner, evidence in (
                ("itemscope", f'<meta itemprop="datePublished" content="{PAST}">'),
                ('about="/related"', f'<meta property="article:published_time" content="{PAST}">')):
            head = f'<html lang="en"><head {owner}><link rel="canonical" href="{self.url}"></head>'
            for gap in ("", " \n<!-- comment -->", "<template><div>Inert</div></template>",
                        "<head></head>", "<head></head><head></head>"):
                with self.subTest(owner=owner, gap=gap):
                    result, reason = publications.verify_publication(
                        Client(head + gap + evidence + "</html>"), self.row, self.source, self.cfg, NOW)
                    self.assertIsNone(reason)
                    self.assertEqual(result["date_source"], "feed_order_only")
            for body in ("<body>", "<main>", "Article text", "<noscript></noscript>",
                         "<noscript>Fallback</noscript>", "<body><head></head>",
                         "</br>", "</body>", "</html>"):
                result, reason = publications.verify_publication(
                    Client(head + body + evidence + "</html>"), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(reason)
                self.assertEqual(result["date_source"], "page_publication_metadata")

    def test_ignored_head_tokens_do_not_change_ownership_or_time_text(self):
        for owner, evidence in (
                ("itemscope", f'<meta itemprop="datePublished" content="{PAST}">'),
                ('about="/related"', f'<meta property="article:published_time" content="{PAST}">')):
            prefix = f'<html lang="en"><link rel="canonical" href="{self.url}">'
            for stray in (f"<head {owner}>", f"<head {owner}></head>"):
                with self.subTest(stray=stray):
                    result, reason = publications.verify_publication(
                        Client(prefix + stray + evidence + "</html>"),
                        self.row, self.source, self.cfg, NOW)
                    self.assertIsNone(reason)
                    self.assertEqual(result["date_source"], "page_publication_metadata")
        prefix = self.html(date=None).replace("</html>", "<body>")
        for stray in ("<head>", "</head>", "<head></head>"):
            fragment = f'<time itemprop="datePublished">{PAST}{stray}</time>'
            result, reason = publications.verify_publication(
                Client(prefix + fragment + "</body></html>"),
                self.row, self.source, self.cfg, NOW)
            self.assertIsNone(reason)
            self.assertEqual(result["date_source"], "page_publication_metadata")

    def test_body_and_root_end_tags_preserve_metadata_owners(self):
        for owner, evidence in (
                ("itemscope", f'<meta itemprop="datePublished" content="{PAST}">'),
                ('about="/related"', f'<meta property="article:published_time" content="{PAST}">')):
            for root in ("html", "body"):
                prefix = (f'<html lang="en" {owner if root == "html" else ""}>'
                          f'<head><link rel="canonical" href="{self.url}"></head>'
                          f'<body {owner if root == "body" else ""}>')
                for transition in ("", "</body>", "</body></html>", "</html>"):
                    with self.subTest(owner=owner, root=root, transition=transition):
                        result, reason = publications.verify_publication(
                            Client(prefix + transition + evidence), self.row, self.source, self.cfg, NOW)
                        self.assertIsNone(reason)
                        self.assertEqual(result["date_source"], "feed_order_only")

    def test_generic_end_tag_cannot_cross_special_element(self):
        prefix = self.html(date=None).replace("</html>", "<body>")
        for owner, evidence in (
                ("itemscope", f'<time itemprop="datePublished" datetime="{PAST}"></time>'),
                ('about="/related"', f'<meta property="article:published_time" content="{PAST}">')):
            for opening, closing in (("<div>", "</div>"), ("<section>", "</section>")):
                for suffix in ("</span>", "</span>" + closing):
                    result, reason = publications.verify_publication(
                        Client(prefix + f"<span {owner}>" + opening + suffix + evidence + "</body></html>"),
                        self.row, self.source, self.cfg, NOW)
                    self.assertIsNone(result)
                    self.assertEqual(reason, "ambiguous_page_metadata")
                result, reason = publications.verify_publication(
                    Client(prefix + f"<span {owner}>" + opening + closing + "</span>" + evidence + "</body></html>"),
                    self.row, self.source, self.cfg, NOW)
                self.assertIsNone(reason)
                self.assertEqual(result["date_source"], "page_publication_metadata")

    def test_head_closes_on_body_text_but_not_head_content(self):
        head = f'<html lang="en"><head itemscope><link rel="canonical" href="{self.url}">'
        date = f'<meta itemprop="datePublished" content="{PAST}">'
        for body in ("Article text", "</head><body>Article text"):
            result, reason = publications.verify_publication(
                Client(head + body + date + "</html>"), self.row, self.source, self.cfg, NOW)
            self.assertIsNone(reason)
            self.assertEqual(result["date_source"], "page_publication_metadata")
        for protected in (" \t\n", "<title>Page title</title>", "<style>p{color:red}</style>",
                          "<script>var x = 1;</script>", "<template>Inert text</template>",
                          "<noscript>Fallback text</noscript>"):
            with self.subTest(protected=protected):
                result, reason = publications.verify_publication(
                    Client(head + protected + date + "</head></html>"), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(reason)
                self.assertEqual(result["date_source"], "feed_order_only")

    def test_paragraph_scope_closes_at_html_block_tokens(self):
        prefix = self.html(date=None).replace("</html>", "<body>")
        date = f'<time itemprop="datePublished" datetime="{PAST}"></time>'
        for tag in ("xmp", "center", "dir", "listing", "summary"):
            for end in ("", "</p>"):
                with self.subTest(tag=tag, end=end):
                    html = prefix + f'<p itemscope>Caption{end}<{tag}>Example</{tag}>' + date + "</body></html>"
                    result, reason = publications.verify_publication(
                        Client(html), self.row, self.source, self.cfg, NOW)
                    self.assertIsNone(reason)
                    self.assertEqual(result["date_source"], "page_publication_metadata")
        result, reason = publications.verify_publication(
            Client(prefix + '<p itemscope><span>Caption</span>' + date + "</p></body></html>"),
            self.row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["date_source"], "feed_order_only")

    def test_table_paragraph_closure_requires_known_nonquirks(self):
        prefix = self.html(date=None).replace("</html>", "<body>")
        date = f'<time itemprop="datePublished" datetime="{PAST}"></time>'
        for declaration, expected in (
                ("", "feed_order_only"),
                ("<!DOCTYPE html>", "page_publication_metadata"),
                ('<!DOCTYPE html SYSTEM "about:legacy-compat">', "page_publication_metadata"),
                ("<!DOCTYPE html SYSTEM 'about:legacy-compat'>", "page_publication_metadata"),
                ('<!DOCTYPE html PUBLIC "-//W3C//DTD HTML 3.2 Final//EN">', "feed_order_only")):
            for end in ("", "</p>"):
                with self.subTest(declaration=declaration, end=end):
                    html = (declaration + prefix + f'<p itemscope>Caption{end}<table><tr><td>'
                            + date + "</td></tr></table></body></html>")
                    result, reason = publications.verify_publication(Client(html), self.row, self.source, self.cfg, NOW)
                    self.assertIsNone(reason)
                    self.assertEqual(result["date_source"], "page_publication_metadata" if end else expected)
        late = prefix + '<!DOCTYPE html><p itemscope>Caption<table><tr><td>' + date + "</table></body></html>"
        result, reason = publications.verify_publication(Client(late), self.row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["date_source"], "feed_order_only")

    def test_unknown_doctype_cannot_hide_conflicting_date(self):
        prefix = self.html().replace("</html>", "<body>")
        date = '<time itemprop="datePublished" datetime="2026-12-08T10:00:00Z"></time>'
        fragment = '<p itemscope>Caption<table><tr><td>' + date + "</td></tr></table></body></html>"
        for declaration, expected in (
                ('<!DOCTYPE html SYSTEM "about:legacy-compat">', "conflicting_publication_date"),
                ('<!DOCTYPE html PUBLIC "-//W3C//DTD XHTML 1.0 Transitional//EN" '
                 '"http://www.w3.org/TR/xhtml1/DTD/xhtml1-transitional.dtd">', "ambiguous_page_metadata")):
            with self.subTest(declaration=declaration):
                result, reason = publications.verify_publication(
                    Client(declaration + prefix + fragment), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(result)
                self.assertEqual(reason, expected)
        result, reason = publications.verify_publication(
            Client('<!DOCTYPE html SYSTEM "unrecognized">' + prefix +
                   '<p itemscope>Caption<table><tr><td>No date</td></tr></table></body></html>'),
            self.row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["date_source"], "page_publication_metadata")

    def test_reconstructed_formatting_scope_cannot_supply_or_hide_date(self):
        prefix = self.html(date=None).replace("</html>", "<body>")
        date = f'<time itemprop="datePublished" datetime="{PAST}"></time>'
        for fragment in (f'<p><b itemscope>Caption<center>{date}</center>',
                         f'<p><em itemscope>Caption</p><div>{date}</div>',
                         f'<ul><li><i itemscope>Caption<li>{date}</ul>'):
            with self.subTest(fragment=fragment):
                result, reason = publications.verify_publication(
                    Client(prefix + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(result)
                self.assertEqual(reason, "ambiguous_page_metadata")
        for fragment in (f'<p><b itemscope>Caption</b><center>{date}</center>',
                         f'<p><b>Caption<center>{date}</center>',
                         f'<template><p><b itemscope>Caption<center></center></template>{date}'):
            with self.subTest(fragment=fragment):
                result, reason = publications.verify_publication(
                    Client(prefix + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(reason)
                self.assertEqual(result["date_source"], "page_publication_metadata")
        fragment = f'<p><b about="/related">Caption<center><meta property="article:published_time" content="{PAST}"></center>'
        result, reason = publications.verify_publication(
            Client(prefix + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
        self.assertIsNone(result)
        self.assertEqual(reason, "ambiguous_page_metadata")

    def test_misnested_formatting_end_cannot_lose_intervening_owner(self):
        prefix = self.html(date=None).replace("</html>", "<body>")
        date = f'<time itemprop="datePublished" datetime="{PAST}"></time>'
        for fragment in (f'<b><div itemscope>Caption</b>{date}</div>',
                         f'<b itemscope><div>Caption</b>{date}</div>',
                         f'<em><section itemscope>Caption</em>{date}</section>',
                         f'<b><div about="/related">Caption</b><meta property="article:published_time" content="{PAST}"></div>'):
            with self.subTest(fragment=fragment):
                result, reason = publications.verify_publication(
                    Client(prefix + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(result)
                self.assertEqual(reason, "ambiguous_page_metadata")
        result, reason = publications.verify_publication(
            Client(prefix + f'<b><div itemscope>Caption</div></b>{date}</body></html>'),
            self.row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["date_source"], "page_publication_metadata")

    def test_nested_active_anchor_cannot_hide_conflicting_date(self):
        prefix = self.html().replace("</html>", "<body>")
        date = '<time itemprop="datePublished" datetime="2026-12-08T10:00:00Z"></time>'
        for tag in ("a", "nobr"):
            with self.subTest(tag=tag):
                result, reason = publications.verify_publication(
                    Client(prefix + f'<{tag} itemscope>Related<{tag}>Next</{tag}>' + date + "</body></html>"),
                    self.row, self.source, self.cfg, NOW)
                self.assertIsNone(result)
                self.assertEqual(reason, "ambiguous_page_metadata")
        result, reason = publications.verify_publication(
            Client(prefix + '<a itemscope>Related</a><a>Next</a>' + date + "</body></html>"),
            self.row, self.source, self.cfg, NOW)
        self.assertIsNone(result)
        self.assertEqual(reason, "conflicting_publication_date")

    def test_detached_formatting_repair_cannot_hide_later_owners(self):
        prefix = self.html().replace("</html>", "<body>")
        date = '<time itemprop="datePublished" datetime="2026-12-08T10:00:00Z"></time>'
        for tag in ("a", "nobr"):
            for repair in (f'<{tag}>second</{tag}>', f'</{tag}>'):
                with self.subTest(tag=tag, repair=repair):
                    fragment = f'<p><{tag}>first</p><span itemscope>{repair}{date}</span>'
                    result, reason = publications.verify_publication(
                        Client(prefix + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
                    self.assertIsNone(result)
                    self.assertEqual(reason, "ambiguous_page_metadata")
            # Ordinary, explicitly closed formatting does not establish
            # uncertainty, nor does inert template-only formatting.
            for fragment in (
                    f'<p><{tag}>first</{tag}></p><span itemscope><{tag}>second</{tag}>{date}</span>',
                    f'<template><p><{tag}>first</p></template><span itemscope><{tag}>second</{tag}>{date}</span>'):
                with self.subTest(tag=tag, fragment=fragment):
                    result, reason = publications.verify_publication(
                        Client(prefix + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
                    self.assertIsNone(reason)
                    self.assertEqual(result["date_source"], "page_publication_metadata")
        fragment = ('<p><a>first</p><span about="/related"><a>second</a>'
                    '<meta property="article:published_time" content="2026-12-08T10:00:00Z"></span>')
        result, reason = publications.verify_publication(
            Client(prefix + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
        self.assertIsNone(result)
        self.assertEqual(reason, "ambiguous_page_metadata")

    def test_uncertain_table_owner_ends_at_direct_paragraph_close(self):
        prefix = '<!DOCTYPE html SYSTEM "unrecognized">' + self.html(date=None).replace("</html>", "<body>")
        date = f'<time itemprop="datePublished" datetime="{PAST}"></time>'
        result, reason = publications.verify_publication(
            Client(prefix + '<p itemscope>Caption<table></table></p>' + date + "</body></html>"),
            self.row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["date_source"], "page_publication_metadata")
        result, reason = publications.verify_publication(
            Client(prefix + '<p itemscope>Caption<table><tr><td>' + date +
                   '</td></tr></table></p>' + date + "</body></html>"),
            self.row, self.source, self.cfg, NOW)
        self.assertIsNone(result)
        self.assertEqual(reason, "ambiguous_page_metadata")
        result, reason = publications.verify_publication(
            Client(prefix + '<p about="/related">Caption<table></table></p>' +
                   f'<meta property="article:published_time" content="{PAST}"></body></html>'),
            self.row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["date_source"], "page_publication_metadata")

    def test_itemref_discards_only_microdata_value_ambiguity(self):
        prefix = self.html().replace("</html>", "<body>")
        owner = '<aside itemscope itemref="related"></aside>'
        for date in ('<time id="related" itemprop="datePublished" datetime="&#11;"></time>',
                     '<meta id="related" itemprop="datePublished" content="&#11;">',
                     '<time id="related" itemprop="datePublished">&#11;</time>'):
            for fragment in (owner + date, date + owner):
                with self.subTest(fragment=fragment):
                    result, reason = publications.verify_publication(
                        Client(prefix + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
                    self.assertIsNone(reason)
                    self.assertEqual(result["date_source"], "page_publication_metadata")
            result, reason = publications.verify_publication(
                Client(prefix + date + "</body></html>"), self.row, self.source, self.cfg, NOW)
            self.assertIsNone(result)
            self.assertEqual(reason, "ambiguous_page_metadata")
        for date in ('<meta property="article:published_time" itemprop="datePublished" content="&#11;">',
                     '<meta property="og:url" content="&#11;">',
                     '<time itemprop="datePublished&#11;" datetime="invalid"></time>'):
            result, reason = publications.verify_publication(
                Client(prefix + owner + date + "</body></html>"), self.row, self.source, self.cfg, NOW)
            self.assertIsNone(result)
            self.assertEqual(reason, "ambiguous_page_metadata")

    def test_scoped_rdfa_dates_do_not_supply_article_evidence(self):
        html = self.html(date=None).replace("</html>", "<body>")
        for prop in ("datePublished", "article:published_time"):
            fragment = f'<aside itemscope vocab="https://schema.org/" about="/related"><meta property="{prop}" content="{PAST}"></aside>'
            result, reason = publications.verify_publication(
                Client(html + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
            self.assertIsNone(reason)
            self.assertEqual(result["date_source"], "feed_order_only")
        nested = f'<table><tr><td itemscope><table><tr><td><time itemprop="datePublished" datetime="{PAST}"></time></table></table>'
        result, reason = publications.verify_publication(
            Client(html + nested + "</body></html>"), self.row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["date_source"], "feed_order_only")

    def test_template_end_cannot_remove_outer_owner(self):
        prefix = self.html(date=None).replace("</html>", "<body>")
        date = f'<time itemprop="datePublished" datetime="{PAST}"></time>'
        for template in ("<template></div></template>",
                         "<template><template></div></template></template>",
                         "<template><div></div></div></template>"):
            with self.subTest(template=template):
                result, reason = publications.verify_publication(
                    Client(prefix + '<div itemscope>' + template + date + "</div></body></html>"),
                    self.row, self.source, self.cfg, NOW)
                self.assertIsNone(reason)
                self.assertEqual(result["date_source"], "feed_order_only")
        result, reason = publications.verify_publication(
            Client(prefix + '<div itemscope><template></div></template></div>' + date + "</body></html>"),
            self.row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["date_source"], "page_publication_metadata")

    def test_table_foster_parenting_cannot_hide_scoped_date(self):
        prefix = self.html().replace("</html>", "<body>")
        date = '<time itemprop="datePublished" datetime="2026-12-08T10:00:00Z"></time>'
        for fragment in ('<table itemscope>' + date + "</table>",
                         '<table><tbody itemscope>' + date + "</tbody></table>",
                         '<table><tr itemscope>' + date + "</tr></table>",
                         '<table about="/related"><meta property="article:published_time" '
                         'content="2026-12-08T10:00:00Z"></table>'):
            with self.subTest(fragment=fragment):
                result, reason = publications.verify_publication(
                    Client(prefix + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(result)
                self.assertEqual(reason, "ambiguous_page_metadata")
        for fragment in ('<table itemscope><tr><td>' + date + "</td></tr></table>",
                         '<table itemscope><caption>' + date + "</caption></table>",
                         '<table><tbody itemscope><tr><td>' + date + "</td></tr></tbody></table>",
                         '<table><tr itemscope><td>' + date + "</td></tr></table>",
                         '<table><tr><td itemscope>' + date + "</td></tr></table>"):
            result, reason = publications.verify_publication(
                Client(prefix + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
            self.assertIsNone(reason)
            self.assertEqual(result["date_source"], "page_publication_metadata")

    def test_table_structural_transition_cannot_hide_foster_parented_owner(self):
        prefix = self.html().replace("</html>", "<body>")
        date = '<time itemprop="datePublished" datetime="2026-12-08T10:00:00Z"></time>'
        rdfa = '<meta property="article:published_time" content="2026-12-08T10:00:00Z">'
        for owner, evidence in (("itemscope", date), ('about="/related"', rdfa)):
            for opening, closing in (("<tr><td>", "</td></tr>"),
                                     ("<tbody><tr><td>", "</td></tr></tbody>"),
                                     ("<caption>", "</caption>")):
                fragment = f"<table><div {owner}>" + opening + evidence + closing + "</table>"
                with self.subTest(fragment=fragment):
                    result, reason = publications.verify_publication(
                        Client(prefix + fragment + "</body></html>"),
                        self.row, self.source, self.cfg, NOW)
                    self.assertIsNone(result)
                    self.assertEqual(reason, "ambiguous_page_metadata")

    def test_foster_table_uncertainty_ends_at_table_boundary(self):
        prefix = self.html(date=None).replace("</html>", "<body>")
        date = f'<time itemprop="datePublished" datetime="{PAST}"></time>'
        rdfa = f'<meta property="article:published_time" content="{PAST}">'
        for owner, evidence in (("itemscope", date), ('about="/related"', rdfa)):
            table = f"<table><div {owner}><tr><td></td></tr></table>"
            for fragment in (table, "<template>" + table + "</template>"):
                with self.subTest(fragment=fragment, evidence=evidence):
                    result, reason = publications.verify_publication(
                        Client(prefix + fragment + evidence + "</body></html>"),
                        self.row, self.source, self.cfg, NOW)
                    self.assertIsNone(reason)
                    self.assertEqual(result["date_source"], "page_publication_metadata")
            # Closing the table must not erase an earlier ambiguous candidate.
            fragment = table.replace("<td></td>", "<td>" + evidence + "</td>")
            result, reason = publications.verify_publication(
                Client(prefix + fragment + evidence + "</body></html>"),
                self.row, self.source, self.cfg, NOW)
            self.assertIsNone(result)
            self.assertEqual(reason, "ambiguous_page_metadata")

    def test_mismatched_close_cannot_discharge_table_ownership(self):
        prefix = self.html(date=None).replace("</html>", "<body>")
        date = f'<time itemprop="datePublished" datetime="{PAST}"></time>'
        rdfa = f'<meta property="article:published_time" content="{PAST}">'
        for owner, evidence in (("itemscope", date), ('about="/related"', rdfa)):
            for wrapper in ("", f"<div {owner}>"):
                for cell in ("<tr><td>", "<caption>"):
                    fragment = f"<section {owner}><table>{wrapper}{cell}</section>"
                    with self.subTest(fragment=fragment, evidence=evidence):
                        result, reason = publications.verify_publication(
                            Client(prefix + fragment + evidence + "</body></html>"),
                            self.row, self.source, self.cfg, NOW)
                        self.assertIsNone(result)
                        self.assertEqual(reason, "ambiguous_page_metadata")
            # A genuinely matched table close and outer close still permit
            # subsequent document-owned evidence.
            fragment = f"<section {owner}><table><tr><td></td></tr></table></section>"
            result, reason = publications.verify_publication(
                Client(prefix + fragment + evidence + "</body></html>"),
                self.row, self.source, self.cfg, NOW)
            self.assertIsNone(reason)
            self.assertEqual(result["date_source"], "page_publication_metadata")

    def test_unconfirmed_table_pop_invalidates_later_evidence(self):
        prefix = self.html(date=None).replace("</html>", "<body>")
        date = f'<time itemprop="datePublished" datetime="{PAST}"></time>'
        rdfa = f'<meta property="article:published_time" content="{PAST}">'
        for owner, evidence in (("itemscope", date), ('about="/related"', rdfa),
                                ("", date), ("", rdfa)):
            for cell in ("<tr><td>", "<caption>"):
                fragment = f"<section {owner}><div><table>{cell}</div></section>"
                with self.subTest(fragment=fragment, evidence=evidence):
                    result, reason = publications.verify_publication(
                        Client(prefix + fragment + evidence + "</body></html>"),
                        self.row, self.source, self.cfg, NOW)
                    self.assertIsNone(result)
                    self.assertEqual(reason, "ambiguous_page_metadata")
            # A confirmed close still allows later independent evidence.
            fragment = f"<section {owner}><div><table><tr><td></table></div></section>"
            result, reason = publications.verify_publication(
                Client(prefix + fragment + evidence + "</body></html>"),
                self.row, self.source, self.cfg, NOW)
            self.assertIsNone(reason)
            self.assertEqual(result["date_source"], "page_publication_metadata")
        # Already collected evidence cannot make a lost insertion mode safe.
        result, reason = publications.verify_publication(
            Client(prefix + date + "<div><table><tr><td></div></body></html>"),
            self.row, self.source, self.cfg, NOW)
        self.assertIsNone(result)
        self.assertEqual(reason, "ambiguous_page_metadata")

    def test_shared_foreign_formatting_name_is_conservatively_unsupported(self):
        prefix = self.html().replace("</html>", "<body>")
        fragment = '<p><a>first</p><svg><a href="#diagram"><path/></a></svg>'
        result, reason = publications.verify_publication(
            Client(prefix + fragment + "</body></html>"),
            self.row, self.source, self.cfg, NOW)
        self.assertIsNone(result)
        self.assertEqual(reason, "ambiguous_page_metadata")

    def test_implied_closure_uses_index_not_ancestor_scan(self):
        parser = publications.PageMeta()
        parser.feed("<div>" * 10000)
        class NoIndex(list):
            def __getitem__(self, index):
                raise AssertionError("ancestor scan")

            def __iter__(self):
                raise AssertionError("ancestor scan")

            def __reversed__(self):
                raise AssertionError("ancestor scan")
        parser.html_ancestors = NoIndex(parser.html_ancestors)
        parser.close_implied({"p"}, {"html"})
        self.assertEqual(len(parser.html_ancestors), 10000)

    def test_time_text_publication_evidence_requires_absent_datetime(self):
        prefix = self.html(date=None).replace("</html>", "<body>")
        for fragment in (f'<time itemprop="datePublished"> {PAST} </time>',
                         f'<time itemprop="datePublished" datetime="{PAST}">Visible date</time>'):
            row, reason = publications.verify_publication(
                Client(prefix + fragment + "</body></html>"), self.row, self.source, self.cfg, NOW)
            self.assertIsNone(reason)
            self.assertEqual(row["published"], "2026-12-09T10:00:00+00:00")
        for fragment in (f'<time itemprop="datePublished" datetime="">{PAST}</time>',
                         f'<time itemprop="datePublished" datetime="bad">{PAST}</time>',
                         f'<time itemprop="datePublished"><span>{PAST}</span></time>',
                         f'<time itemprop="datePublished">{PAST}',
                         '<time itemprop="datePublished">invalid</time>'):
            with self.subTest(fragment=fragment):
                row, reason = publications.verify_publication(
                    Client(prefix + fragment), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(row)
                self.assertEqual(reason, "invalid_publication_date")

    def test_time_text_numeric_references_preserve_date_identity(self):
        prefix = self.html(date=None).replace("</html>", "<body>\n")
        for stamp, valid in (("20&#11;26-12-09T10:00:00Z", False),
                             ("20&#xB;26-12-09T10:00:00Z", False),
                             ("20&#xFDD0;26-12-09T10:00:00Z", False),
                             ("20&#127;26-12-09T10:00:00Z", False),
                             ("20<!-- ignored &#11; -->26-12-09T10:00:00Z", True),
                             ("&#9;2026-12-09T10:00:00Z&#10;", True),
                             ("20&#50;6-12-09T10:00:00Z", True),
                             ("2026-12-09T10:00:00Z", True)):
            with self.subTest(stamp=stamp):
                html = (prefix + '<p>Unrelated &#11; text</p>\n'
                        '<time itemprop="datePublished">' + stamp + '</time></body></html>')
                result, reason = publications.verify_publication(
                    Client(html), self.row, self.source, self.cfg, NOW)
                self.assertEqual(result is not None, valid)
                self.assertEqual(reason, None if valid else "ambiguous_page_metadata")
                if valid:
                    self.assertEqual(result["published"], "2026-12-09T10:00:00+00:00")

    def test_numeric_html_whitespace_preserves_metadata_token_lists(self):
        for reference in ("&#9;", "&#10;", "&#12;", "&#13;"):
            with self.subTest(reference=reference):
                html = self.html().replace('rel="canonical"', 'rel="alternate' + reference + 'canonical"')
                row, reason = publications.verify_publication(
                    Client(html), self.row, self.source, self.cfg, NOW)
                self.assertIsNotNone(row)
                self.assertIsNone(reason)

    def test_korean_page_labelled_not_english(self):
        row, reason = publications.verify_publication(Client(self.html(lang="ko-KR")), self.row,
                                            self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(row["language_label"], "Article in Korean")
        self.assertEqual(row["language"], "ko-KR")

    def test_blog_rejects_korean_even_with_english_title(self):
        url = "https://blog.ox0.uk/korean/"
        row, reason = publications.verify_publication(Client(self.html(lang="ko-KR", canonical=url)),
                                            dict(self.row, url=url), self.blog,
                                            self.cfg, NOW)
        self.assertIsNone(row)
        self.assertEqual(reason, "page_language_not_allowed")

    def test_duplicate_page_evidence_rejected(self):
        for html in (self.html().replace('lang="en"', 'lang="ko" lang="en"'),
                     self.html().replace('rel="canonical"', 'rel="alternate" rel="canonical"')):
            row, reason = publications.verify_publication(Client(html), self.row, self.source, self.cfg, NOW)
            self.assertIsNone(row)
            self.assertEqual(reason, "ambiguous_page_metadata")

    def test_canonical_relation_uses_html_ascii_whitespace(self):
        url = "https://blog.ox0.uk/test/"
        for delimiter, accepted in ((" ", True), ("\t", True), ("\n", True), ("\f", True),
                                    ("\r", True), ("\u00a0", False), ("\u2003", False)):
            parser = publications.PageMeta()
            parser.feed('<link rel="alternate' + delimiter + 'canonical" href="' + url + '">')
            parser.close()
            self.assertEqual(parser.canonicals, [url] if accepted else [])

    def test_html_ancestor_tracking_avoids_stack_scans(self):
        class NoScanStack(list):
            def __contains__(self, item):
                raise AssertionError("ancestor membership must use the index")

            def __getitem__(self, key):
                if isinstance(key, slice):
                    raise AssertionError("ancestor stack must not be copied")
                return super().__getitem__(key)

        parser = publications.PageMeta()
        parser.html_ancestors = NoScanStack()
        parser.feed("<html lang='en'><div>" + "<section>" * 10000
                    + "</section>" * 10000 + "</div>")
        self.assertEqual(parser.html_ancestors, ["html"])
        self.assertEqual(parser.html_positions, {"html": [0]})
        parser.feed("<div><span><div><em></div></span></div>")
        self.assertEqual(parser.html_ancestors, ["html"])
        self.assertEqual(parser.html_positions, {"html": [0]})
        parser.feed("<article><svg></article></svg></article></html>")
        parser.close()
        self.assertTrue(parser.ambiguous)
        self.assertEqual(parser.html_ancestors, [])
        self.assertEqual(parser.html_positions, {})

    def test_foreign_context_membership_uses_counts(self):
        class NoScanStack(list):
            def __contains__(self, item):
                raise AssertionError("foreign membership must use tag counts")

        parser = publications.PageMeta()
        parser.foreign_contexts = NoScanStack()
        parser.feed("<html><article>" + "<svg>" * 10000)
        self.assertEqual(parser.foreign_counts, {"svg": 10000})
        parser.feed("</article>" * 10000)
        self.assertTrue(parser.ambiguous)
        parser.feed("</svg>" * 10000 + "</article></html>")
        self.assertEqual(parser.foreign_contexts, [])
        self.assertEqual(parser.foreign_counts, {})

        parser = publications.PageMeta()
        parser.foreign_contexts = NoScanStack()
        parser.feed("<html><svg><math><mi>x</mi></math><svg/></svg></html>")
        parser.close()
        self.assertFalse(parser.ambiguous)
        self.assertEqual(parser.foreign_counts, {})
        self.assertEqual(parser.foreign_integration, 0)

    def test_plaintext_eof_preserves_only_preceding_metadata(self):
        from unittest.mock import patch

        prefix = self.html().replace("</html>", "<body>")
        tail = ('<plaintext>literal <svg><template><script>'
                '<link rel="canonical" href="https://ek.ox0.uk/other">')
        modes = publications.PageMeta.CDATA_CONTENT_ELEMENTS
        # Exercise both tokenizers that do and do not enter a plaintext mode.
        for cdata in (tuple(tag for tag in modes if tag != "plaintext"),
                      tuple(tag for tag in modes if tag != "plaintext") + ("plaintext",)):
            with self.subTest(cdata=cdata), patch.object(
                    publications.PageMeta, "CDATA_CONTENT_ELEMENTS", cdata):
                result, reason = publications.verify_publication(
                    Client(prefix + tail), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(reason)
                self.assertEqual(result["url_evidence"], "canonical")
                self.assertEqual(result["date_source"], "page_publication_metadata")
                result, reason = publications.verify_publication(
                    Client('<html lang="en"><plaintext>' + prefix),
                    self.row, self.source, self.cfg, NOW)
                self.assertIsNone(result)
                self.assertEqual(reason, "canonical_not_confirmed")
        result, reason = publications.verify_publication(
            Client(prefix + "<script>unfinished"), self.row, self.source, self.cfg, NOW)
        self.assertIsNone(result)
        self.assertEqual(reason, "ambiguous_page_metadata")

    def test_canonical_not_guessed(self):
        row, reason = publications.verify_publication(Client(self.html(canonical="https://ek.ox0.uk/other")),
                                            self.row, self.source, self.cfg, NOW)
        self.assertIsNone(row)
        self.assertEqual(reason, "canonical_not_confirmed")

    def test_quartz_og_and_sitemap_agreement(self):
        html = '<html lang="ko"><head><meta property="og:url" content="' + self.url + '"></head></html>'
        row, reason = publications.verify_publication(Client(html), self.row, self.source, self.cfg, NOW, {self.url})
        self.assertIsNone(reason)
        self.assertEqual(row["url_evidence"], "og_url_and_public_sitemap")
        self.assertEqual(row["language_label"], "Article in Korean")
        self.assertIsNone(row["published"])
        for sitemap in (None, set(), {"https://ek.ox0.uk/other"}):
            row, reason = publications.verify_publication(Client(html), self.row, self.source, self.cfg, NOW, sitemap)
            self.assertIsNone(row)
            self.assertEqual(reason, "canonical_not_confirmed")

    def test_rdfa_subject_binds_url_and_date_evidence(self):
        og = f'<meta property="og:url" content="{self.url}"><meta property="article:published_time" content="{PAST}">'
        for subject, expected in (("", True), (f' about="{self.url}"', True),
                                  (' about="/related"', False),
                                  (f' about="{self.url}" about="/other"', False)):
            with self.subTest(subject=subject):
                html = f'<html lang="en"{subject}><head>{og}</head></html>'
                result, reason = publications.verify_publication(
                    Client(html), self.row, self.source, self.cfg, NOW, {self.url})
                self.assertEqual(result is not None, expected)
                if expected:
                    self.assertEqual(result["published"], "2026-12-09T10:00:00+00:00")
                else:
                    self.assertEqual(reason, "canonical_not_confirmed")
        html = f'<html lang="en"><head about="/related">{og}</head></html>'
        result, reason = publications.verify_publication(
            Client(html), self.row, self.source, self.cfg, NOW, {self.url})
        self.assertIsNone(result)
        self.assertEqual(reason, "canonical_not_confirmed")
        html = self.html().replace('<html lang="en">', f'<html lang="en" about="{self.url}">')
        result, reason = publications.verify_publication(Client(html), self.row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["published"], "2026-12-09T10:00:00+00:00")

    def test_rdfa_resource_attributes_do_not_supply_article_evidence(self):
        og = f'<meta property="og:url" content="{self.url}"><meta property="article:published_time" content="{PAST}">'
        for scope in (f'<a href="/related">{og}</a>',
                      f'<div src="/related">{og}</div>',
                      f'<div href="/related"><section>{og}</section></div>',
                      f'<meta href="/related" property="og:url" content="{self.url}">'
                      f'<meta src="/related" property="article:published_time" content="{PAST}">'):
            with self.subTest(scope=scope):
                prefix = f'<html lang="en" about="{self.url}">'
                result, reason = publications.verify_publication(
                    Client(prefix + scope + "</html>"), self.row, self.source, self.cfg, NOW, {self.url})
                self.assertIsNone(result)
                self.assertEqual(reason, "canonical_not_confirmed")
                canonical = f'<head><link rel="canonical" href="{self.url}"></head>'
                result, reason = publications.verify_publication(
                    Client(prefix + canonical + "<body>" + scope + "</body></html>"),
                    self.row, self.source, self.cfg, NOW)
                self.assertIsNone(reason)
                self.assertEqual(result["date_source"], "feed_order_only")
                result, reason = publications.verify_publication(
                    Client(prefix + canonical + "<body>" + scope + og + "</body></html>"),
                    self.row, self.source, self.cfg, NOW)
                self.assertIsNone(reason)
                self.assertEqual(result["published"], "2026-12-09T10:00:00+00:00")

    def test_irrelevant_scoped_values_do_not_invalidate_publication(self):
        prefix = self.html(date=None).replace("</html>", "<body>")
        for scoped, eligible in (
                ('<aside itemscope><time itemprop="datePublished" datetime="&#11;"></time></aside>',
                 '<time itemprop="datePublished" datetime="&#11;"></time>'),
                ('<aside itemscope><meta itemprop="datePublished" content="&#11;"></aside>',
                 '<meta itemprop="datePublished" content="&#11;">'),
                ('<aside about="/related"><meta property="article:published_time" content="&#11;"></aside>',
                 '<meta property="article:published_time" content="&#11;">'),
                ('<aside about="/related"><meta property="og:url" content="&#11;"></aside>',
                 '<meta property="og:url" content="&#11;">')):
            with self.subTest(scoped=scoped):
                result, reason = publications.verify_publication(
                    Client(prefix + scoped + "</body></html>"), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(reason)
                self.assertEqual(result["date_source"], "feed_order_only")
                result, reason = publications.verify_publication(
                    Client(prefix + eligible + "</body></html>"), self.row, self.source, self.cfg, NOW)
                self.assertIsNone(result)
                self.assertEqual(reason, "ambiguous_page_metadata")

    def test_explicit_conflicting_canonical_never_overridden(self):
        html = self.html(canonical="https://ek.ox0.uk/other").replace(
            "</head>", '<meta property="og:url" content="' + self.url + '"></head>')
        row, reason = publications.verify_publication(Client(html), self.row, self.source, self.cfg, NOW, {self.url})
        self.assertIsNone(row)
        self.assertEqual(reason, "canonical_not_confirmed")

    def test_blog_never_uses_og_sitemap_fallback(self):
        url = "https://blog.ox0.uk/test/"
        html = '<html lang="en"><meta property="og:url" content="' + url + '"></html>'
        row, reason = publications.verify_publication(Client(html), dict(self.row, url=url),
                                            self.blog, self.cfg, NOW, {url})
        self.assertIsNone(row)
        self.assertEqual(reason, "canonical_not_confirmed")

    def test_sitemap_extensions_cannot_wrap_core_fields(self):
        start = '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" xmlns:x="urn:extension">'
        entry = f'<url><loc>{self.url}</loc></url>'
        for body in (f'<x:wrapper>{entry}</x:wrapper>',
                     f'<url><loc>{self.url}</loc><x:wrapper><loc>{self.url}</loc></x:wrapper></url>',
                     f'<url><loc>{self.url}</loc><x:wrapper><x:nested>{entry}</x:nested></x:wrapper></url>'):
            with self.subTest(body=body), self.assertRaisesRegex(core.CollectionError, "invalid sitemap"):
                publications.parse_sitemap((start + body + '</urlset>').encode(), self.source["host"], self.cfg)
        body = f'<url><loc>{self.url}</loc><x:image><x:loc>https://example.org/image</x:loc></x:image></url>'
        self.assertEqual(publications.parse_sitemap((start + body + '</urlset>').encode(),
                                                    self.source["host"], self.cfg), {self.url})

    def test_sitemap_is_bounded_same_origin_xml(self):
        start = '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">'
        entry = '<url><loc>' + self.url + '</loc></url>'
        data = (start + entry + '</urlset>').encode()
        self.assertEqual(publications.parse_sitemap(data, "ek.ox0.uk", self.cfg), {self.url})
        indented = data.replace(b"<loc>", b"<loc> \t\n").replace(b"</loc>", b" \r\n</loc>")
        self.assertEqual(publications.parse_sitemap(indented, "ek.ox0.uk", self.cfg), {self.url})
        extended = data.replace(b"</url>", b"<lastmod>2026-12-10</lastmod>"
                                b'<image:image xmlns:image="http://www.google.com/schemas/sitemap-image/1.1">'
                                b"<image:loc>https://example.org/image.jpg</image:loc></image:image></url>")
        self.assertEqual(publications.parse_sitemap(extended, "ek.ox0.uk", self.cfg), {self.url})
        self.assertEqual(publications.parse_sitemap((start + "</urlset>").encode(),
                                                    "ek.ox0.uk", self.cfg), set())
        for invalid in ((start + entry + entry + '</urlset>').encode(),
                        (start + "<loc>" + self.url + "</loc></urlset>").encode(),
                        data.replace(b"</urlset>", b"<loc>https://ek.ox0.uk/other</loc></urlset>"),
                        data.replace(b"</url>", b"<url/><extra/></url>"),
                        (start + "temporarily unavailable</urlset>").encode(),
                        data.replace(b"<url>", b"<url>unexpected"),
                        data.replace(b"</url>", b"unexpected</url>"),
                        data.replace(b"</urlset>", b"unexpected</urlset>"),
                        data.replace(b"</url>", b"<lastmod><extra/></lastmod></url>"),
                        data.replace(b"</url>", b"<priority>1</priority><priority>0</priority></url>"),
                        data.replace(b"<url>", b"&#160;<url>"),
                        data.replace(b"</loc>", b"&#160;</loc>"),
                        data.replace(b"<loc>", b"<loc>&#x2003;"),
                        data.replace(b"</urlset>", b'<url xmlns=""/></urlset>'),
                        data.replace(b"ek.ox0.uk", b"evil.example"),
                        data.replace(b"</loc>", b"<extra/>tail</loc>"),
                        b'<!DOCTYPE urlset>' + data):
            with self.assertRaises(core.CollectionError):
                publications.parse_sitemap(invalid, "ek.ox0.uk", self.cfg)

    def test_quartz_feed_date_is_not_publication_proof(self):
        row, reason = publications.verify_publication(Client(self.html(date=None)), self.row,
                                            self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertIsNone(row["published"])
        self.assertEqual(row["date_source"], "feed_order_only")
        self.assertEqual(row["sort_at"], "2026-12-09T10:00:00+00:00")

    def test_quartz_feed_authority_rejected(self):
        from unittest.mock import patch
        for source in self.cfg["sources"]:
            if source["host"] == "blog.ox0.uk":
                continue
            bad = dict(source, date_authority="feed")
            with self.subTest(host=source["host"]), self.assertRaisesRegex(core.CollectionError, "date authority"):
                publications.verify_publication(Client(self.html(date=None)), self.row, bad, self.cfg, NOW)
            source["date_authority"] = "feed"
            try:
                with patch.object(core, "policy_load", return_value=self.p), \
                     self.assertRaisesRegex(core.CollectionError, "invalid feed policy"):
                    ac.load()
            finally:
                source["date_authority"] = "page_or_feed_order"

    def test_invalid_og_candidate_date_does_not_fetch_sitemap(self):
        prefix = ('<html lang="en"><meta property="og:url" content="' + self.url + '">')
        def sitemap():
            self.fail("ineligible OG candidate must not request sitemap")
        for metadata, expected in (
            ('<meta itemprop="datePublished" content="unknown">', "invalid_publication_date"),
            ('<meta itemprop="datePublished" content="2099-01-01T00:00:00Z">', "future_publication"),
            ('<meta itemprop="datePublished" content="2026-12-09T00:00:00Z">'
             '<meta itemprop="datePublished" content="2026-12-08T00:00:00Z">', "conflicting_publication_date"),
        ):
            with self.subTest(expected=expected):
                result, reason = publications.verify_publication(
                    Client(prefix + metadata + "</html>"), self.row, self.source, self.cfg, NOW, sitemap)
                self.assertIsNone(result)
                self.assertEqual(reason, expected)
        calls = []
        def matching_sitemap():
            calls.append(self.url)
            return {self.url}
        result, reason = publications.verify_publication(
            Client(prefix + "</html>"), self.row, self.source, self.cfg, NOW, matching_sitemap)
        self.assertIsNone(reason)
        self.assertEqual(result["url_evidence"], "og_url_and_public_sitemap")
        self.assertEqual(calls, [self.url])

    def test_malformed_date_rejects_article_without_feed_fallback(self):
        for date in ("unknown", "2026-99-99T00:00:00Z"):
            result, reason = publications.verify_publication(Client(self.html(date=date)), self.row, self.source, self.cfg, NOW)
            self.assertIsNone(result)
            self.assertEqual(reason, "invalid_publication_date")
        result, reason = publications.verify_publication(Client(self.html()), self.row, self.source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertIsNotNone(result)

    def test_abrupt_comment_cannot_hide_conflicting_canonical(self):
        prefix = '<html lang="en"><meta property="og:url" content="' + self.url + '">'
        conflict = '<link rel="canonical" href="https://ek.ox0.uk/other">'
        for opening in ("<!-->", "<!--->", "<!-- text --!>", "<!-- text -- >"):
            result, reason = publications.verify_publication(Client(prefix + opening + conflict + "<!-- ordinary --></html>"), self.row, self.source, self.cfg, NOW, {self.url})
            self.assertIsNone(result)
            self.assertEqual(reason, "ambiguous_page_metadata")
        result, reason = publications.verify_publication(Client(prefix + "<!-- ordinary --></html>"), self.row, self.source, self.cfg, NOW, {self.url})
        self.assertIsNone(reason)
        self.assertEqual(result["url_evidence"], "og_url_and_public_sitemap")

    def test_publisher_rss_date(self):
        source = self.blog
        url = "https://blog.ox0.uk/real-english/"
        row = dict(self.row, source=self.blog["name"], url=url)
        result, reason = publications.verify_publication(Client(self.html(canonical=url, date=None)),
                                               row, source, self.cfg, NOW)
        self.assertIsNone(reason)
        self.assertEqual(result["date_source"], "publisher_rss_pubdate")

    def test_latest_rank_preserves_exact_microseconds_and_ties(self):
        old = {"source": "Knowledge", "url": "https://ek.ox0.uk/a",
               "published": "1600-01-01T10:00:00.000001Z"}
        new = dict(old, url="https://ek.ox0.uk/z", published="1600-01-01T10:00:00.000002Z")
        for rows in ([old, new], [new, old]):
            self.assertEqual(ranking.latest_rank(rows, 1), [new])
        tied = dict(old, published="1600-01-01T09:00:00.000002-01:00")
        self.assertEqual(ranking.latest_rank([new, tied], 1), [tied])

    def test_latest_diversity_and_determinism(self):
        rows = [
            {"source": "Writing", "url": "https://blog.ox0.uk/new/", "published": PAST},
            {"source": "Writing", "url": "https://blog.ox0.uk/old/", "published": "2026-12-01T00:00:00Z"},
            {"source": "Research", "url": "https://r2a.ox0.uk/note", "published": "2026-12-08T00:00:00Z"},
        ]
        result = ranking.latest_rank(rows, 3)
        self.assertEqual([row["url"] for row in result], [rows[0]["url"], rows[2]["url"]])
        self.assertEqual(result, ranking.latest_rank(list(reversed(rows)), 3))


class PortfolioTest(unittest.TestCase):
    def policy(self):
        p = ac.load()
        cfg = p["advanced"]["portfolio"]
        cfg.update(slots=3, min_score=6,
                   weights={"documented": 2, "stable_release": 4, "adoption": 1},
                   star_thresholds=[1, 10, 50, 100], max_adoption_band=4)
        cfg["marketplace"]["download_thresholds"] = [100, 500, 1000, 5000]
        return p

    def test_stable_release_and_adoption(self):
        p = self.policy()
        rows = [
            {"id": 1, "documented": True, "stable_release": True, "stars": 10},
            {"id": 2, "documented": True, "stable_release": False, "stars": 1000},
            {"id": 3, "documented": False, "stable_release": True, "stars": 1000},
            {"id": 4, "documented": True, "stable_release": False, "stars": None},
            {"id": 5, "documented": True, "stable_release": True, "stars": None},
        ]
        ranked = ranking.featured_rank(p, rows)
        self.assertEqual([x["id"] for x in ranked], [1, 5])
        self.assertEqual(ranked[0]["score"], 8)
        self.assertEqual(ranked[1]["score"], 6)
        self.assertIsNone(ranked[-1]["stars"])
        self.assertIn("adoption unverified", ranked[-1]["reasons"])

    def test_stable_distribution_parity_no_double_count(self):
        p = self.policy()
        m = {"channel": "JetBrains Marketplace", "version": "1.0"}
        rows = [
            {"id": 1, "documented": True, "stable_release": True, "stars": 0},
            {"id": 2, "documented": True, "stable_release": False, "marketplace": m, "stars": 0},
            {"id": 3, "documented": True, "stable_release": True, "marketplace": m, "stars": 0},
        ]
        self.assertEqual([x["score"] for x in ranking.featured_rank(p, rows)], [6, 6, 6])

    def test_adoption_uses_max_band_not_sum(self):
        p = self.policy()
        row = {"id": 1, "documented": True, "stable_release": True,
               "stars": 10, "marketplace_downloads": 1632}
        result = ranking.featured_rank(p, [row])[0]
        self.assertEqual(result["score"], 9)  # 2 documentation + 4 maturity + max(2, 3)
        row["stars"] = 100
        self.assertEqual(ranking.featured_rank(p, [row])[0]["score"], 10)

    def test_marketplace_downloads_do_not_require_or_establish_stable_distribution(self):
        p = self.policy()
        row = {"id": 1, "documented": True, "stable_release": True,
               "stars": 0, "marketplace": None, "marketplace_downloads": 1632}
        self.assertEqual(ranking.featured_rank(p, [row])[0]["score"], 9)
        row["stable_release"] = False
        self.assertEqual(ranking.featured_rank(p, [row]), [])

    def test_focus_only_breaks_ties(self):
        p = self.policy()
        rows = [{"id": i, "documented": True, "stable_release": True, "stars": 0}
                for i in (1, 2)]
        self.assertEqual([x["id"] for x in ranking.featured_rank(p, rows, [1])], [2, 1])
        rows[0]["stars"] = 100
        self.assertEqual([x["id"] for x in ranking.featured_rank(p, rows, [1])], [1, 2])


class FixAPI:
    SHA = "a" * 40

    def __init__(self, body="Fixes #12", merged=True, repo="upstream/product",
                 confirmed=True, merge_sha=None, closure_date=PAST,
                 merged_at="2026-12-09T00:00:00Z", pr_created_at="2025-01-01T00:00:00Z"):
        self.body, self.merged, self.repo = body, merged, repo
        self.confirmed = confirmed
        self.merge_sha = self.SHA if merge_sha is None else merge_sha
        self.closure_date, self.merged_at = closure_date, merged_at
        self.pr_created_at = pr_created_at

    def issue_closure(self, repo, number):
        base = "https://github.com/" + repo
        pr_repo = {"nameWithOwner": self.repo, "isPrivate": False, "visibility": "PUBLIC"}
        closer = {"__typename": "PullRequest", "number": 30,
                  "url": "https://github.com/" + self.repo + "/pull/30",
                  "createdAt": self.pr_created_at, "merged": self.merged, "mergedAt": self.merged_at,
                  "repository": pr_repo, "mergeCommit": {"oid": self.merge_sha}}
        return {"nameWithOwner": repo, "isPrivate": False, "visibility": "PUBLIC",
                "issue": {"number": number, "url": base + "/issues/" + str(number),
                          "createdAt": "2025-01-01T00:00:00Z",
                          "closedAt": self.closure_date, "state": "CLOSED", "stateReason": "COMPLETED",
                          "timelineItems": {"nodes": [{"__typename": "ClosedEvent",
                              "createdAt": self.closure_date,
                              "closer": closer if self.confirmed else None}]}}}


class ImpactTest(unittest.TestCase):
    def setUp(self):
        self.cfg = ac.load()["advanced"]["impact"]
        self.cfg["recent_fix_days"] = 2
        self.issue = {"number": 12, "state": "closed", "state_reason": "completed",
                      "created_at": "2025-01-01T00:00:00Z", "closed_at": PAST}

    def test_recent_outcome_handles_large_windows_and_exact_boundary(self):
        cfg = dict(self.cfg, recent_fix_days=180)
        cutoff = NOW - timedelta(days=180)
        self.assertTrue(ranking.recent_outcome(cutoff, NOW, cfg))
        self.assertFalse(ranking.recent_outcome(cutoff - timedelta(microseconds=1), NOW, cfg))
        self.assertFalse(ranking.recent_outcome(NOW + timedelta(microseconds=1), NOW, cfg))
        self.assertTrue(ranking.recent_outcome(cutoff, NOW, dict(cfg, recent_fix_days=10**9)))

    def test_explicit_fix(self):
        for body in ("Fixes #12", "", "Edited after merge", "Related to #12"):
            with self.subTest(body=body):
                result = contributions.verified_fix(FixAPI(), "upstream/product", dict(self.issue, body=body), NOW, self.cfg)
                self.assertEqual(result["fix_url"], "https://github.com/upstream/product/pull/30")

    def test_closure_urls_allow_only_repository_case_difference(self):
        api = FixAPI(repo="Upstream/PRODUCT")
        data = api.issue_closure("upstream/product", 12)
        data["issue"]["url"] = "https://github.com/UPSTREAM/Product/issues/12"
        with patch.object(api, "issue_closure", return_value=data):
            result = contributions.verified_fix(api, "upstream/product", self.issue, NOW, self.cfg)
        self.assertEqual(result["fix_url"], "https://github.com/upstream/product/pull/30")
        for url in ("https://github.com/other/product/issues/12",
                    "https://github.com/upstream/product/ISSUES/12",
                    "https://github.com/upstream/product/issues/13", None):
            with self.subTest(url=url), patch.object(api, "issue_closure", return_value=data):
                data["issue"]["url"] = url
                with self.assertRaisesRegex(core.CollectionError, "closure issue identity mismatch"):
                    contributions.verified_fix(api, "upstream/product", self.issue, NOW, self.cfg)

    def test_unconfirmed_closing_text_never_proves_fix(self):
        for body in ("Fixes #12", "Fixes #123", "Fixes other/project#12",
                     "    Fixes #12", "<!--\nFixes #12\n-->", "~~~\nFixes #12\n~~~",
                     "Related to #12\n\n\x60example\nFixes #12\n\x60",
                     '[example]: /guide "Example\nFixes #12\ntext"',
                     "Related to #12\n\n    <!--\n\n~~~\n-->\nFixes #12\n~~~",
                     "~~~python\u2028~~~\nFixes #12\n~~~",
                     "~~~\n~~~\u00a0\nFixes #12\n~~~",
                     "- ~~~\n  Fixes #12\n  ~~~", "<pre>\nFixes #12\n</pre>",
                     " " * 65536 + "Fixes #12"):
            with self.subTest(body=body[:80]):
                self.assertIsNone(contributions.verified_fix(FixAPI(confirmed=False), "upstream/product",
                                                  dict(self.issue, body=body), NOW, self.cfg))

    def test_closer_must_identify_same_repository_merged_pr(self):
        for api in (FixAPI(merged=False, merged_at=None), FixAPI(repo="another/project"),
                    FixAPI(merged_at="2026-12-10T00:00:00Z")):
            with self.subTest(api=vars(api)):
                self.assertIsNone(contributions.verified_fix(api, "upstream/product", self.issue, NOW, self.cfg))

    def test_closer_rejects_contradictory_merge_timestamp(self):
        with self.assertRaisesRegex(core.CollectionError, "contradictory closure merge evidence"):
            contributions.verified_fix(FixAPI(merged=False), "upstream/product", self.issue, NOW, self.cfg)

    def test_closing_pr_creation_must_precede_or_equal_merge(self):
        merged = core.utc("2026-12-09T00:00:00Z")
        for delta in (-1, 0, 1):
            api = FixAPI(pr_created_at=(merged + timedelta(seconds=delta)).isoformat())
            with self.subTest(delta=delta):
                result = contributions.verified_fix(api, "upstream/product", self.issue, NOW, self.cfg)
                self.assertEqual(result is not None, delta <= 0)
        for invalid in (None, "not-a-timestamp"):
            with self.subTest(invalid=invalid), self.assertRaises(core.CollectionError):
                contributions.verified_fix(FixAPI(pr_created_at=invalid), "upstream/product",
                                           self.issue, NOW, self.cfg)

    def test_latest_closure_event_and_visibility_must_match(self):
        from copy import deepcopy
        from unittest.mock import patch
        api = FixAPI()
        original = api.issue_closure("upstream/product", 12)
        for kind in ("missing", "commit", "project", "no_merge_commit", "delayed_event", "future_event"):
            with self.subTest(kind=kind):
                data = deepcopy(original)
                nodes = data["issue"]["timelineItems"]["nodes"]
                if kind == "missing":
                    nodes.clear()
                elif kind in ("commit", "project"):
                    nodes[0]["closer"] = {"__typename": "Commit" if kind == "commit" else "ProjectV2"}
                elif kind == "no_merge_commit":
                    nodes[0]["closer"]["mergeCommit"] = None
                elif kind == "future_event":
                    nodes[0]["createdAt"] = (NOW + timedelta(seconds=1)).isoformat()
                else:
                    nodes[0]["createdAt"] = "2026-12-09T10:00:01Z"
                with patch.object(api, "issue_closure", return_value=data):
                    result = contributions.verified_fix(api, "upstream/product", self.issue, NOW, self.cfg)
                self.assertEqual(result is not None, kind == "delayed_event")
        for kind in ("reopened", "stale_event", "ambiguous", "changed_state", "wrong_issue", "float_issue",
                     "private_repository", "private_pr", "bad_sha", "wrong_url"):
            with self.subTest(kind=kind):
                data = deepcopy(original)
                nodes = data["issue"]["timelineItems"]["nodes"]
                if kind == "reopened":
                    nodes[0]["__typename"] = "ReopenedEvent"
                elif kind == "stale_event":
                    nodes[0]["createdAt"] = "2026-12-08T10:00:00Z"
                elif kind == "ambiguous":
                    nodes.append(deepcopy(nodes[0]))
                elif kind == "changed_state":
                    data["issue"]["closedAt"] = "2026-12-08T10:00:00Z"
                elif kind == "wrong_issue":
                    data["issue"]["number"] = True
                elif kind == "float_issue":
                    data["issue"]["number"] = 12.0
                elif kind == "private_repository":
                    data["visibility"] = "PRIVATE"
                elif kind == "private_pr":
                    nodes[0]["closer"]["repository"]["isPrivate"] = True
                elif kind == "bad_sha":
                    nodes[0]["closer"]["mergeCommit"]["oid"] = "invalid"
                elif kind == "wrong_url":
                    nodes[0]["closer"]["url"] = "https://github.com/another/project/pull/30"
                expected = core.VisibilityError if kind in ("private_repository", "private_pr") else core.CollectionError
                with patch.object(api, "issue_closure", return_value=data), self.assertRaises(expected) as raised:
                    contributions.verified_fix(api, "upstream/product", self.issue, NOW, self.cfg)
                self.assertIs(type(raised.exception), expected)

    def test_closed_not_planned_not_fix(self):
        self.issue["state_reason"] = "not_planned"
        self.assertIsNone(contributions.verified_fix(FixAPI(), "upstream/product", self.issue,
                                          NOW, self.cfg))

    def test_short_report_not_notable(self):
        cfg = {"min_body_chars": 20,
               "signals": {"bug": {"pattern": "Bug report", "points": 2}}}
        self.assertEqual(ranking.evidence_score("Bug report", cfg), (0, []))
        self.assertEqual(ranking.evidence_score("Bug report" + " " * 10, cfg), (2, ["bug"]))

    def test_evidence_signals_not_raw_body(self):
        body = ("Steps to reproduce. Expected result. Actual result. Root cause. "
                "Measurement: 20 MiB. Environment: Linux. " * 4)
        cfg = {"min_body_chars": 30, "signals": {
            "reproduction": {"pattern": r"steps to reproduce", "points": 2},
            "measurement": {"pattern": r"\d+ MiB", "points": 3},
            "unmatched": {"pattern": "unrelated signal", "points": 9},
        }}
        score, reasons = ranking.evidence_score(body, cfg)
        self.assertEqual(score, 5)
        self.assertEqual(reasons, ["measurement", "reproduction"])
        self.assertNotIn(body, str(reasons))

    def test_outcome_and_upstream_diversity(self):
        self.cfg.update(report_slots=2, outcome_slots=1, min_score=6)
        rows = [
            {"repo": "a/project", "url": "a/1", "kind": "upstream_fix", "score": 2,
             "created": PAST, "outcome_at": PAST, "fix": {"fix_url": "a/2"}},
            {"repo": "a/project", "url": "a/3", "kind": "report", "score": 20, "created": PAST},
            {"repo": "b/project", "url": "b/1", "kind": "report", "score": 8, "created": PAST},
            {"repo": "b/project", "url": "b/2", "kind": "report", "score": 7, "created": PAST},
            {"repo": "c/project", "url": "c/1", "kind": "report", "score": 6, "created": PAST},
            {"repo": "d/project", "url": "d/1", "kind": "report", "score": 1, "created": PAST},
        ]
        self.assertEqual([r["url"] for r in ranking.impact_rank(rows, self.cfg)],
                         ["a/1", "b/1", "c/1"])

    def test_notable_caps_and_report_floor_independently(self):
        self.cfg.update(report_slots=2, outcome_slots=1, min_score=6)
        outcomes = [{"repo": f"outcome/{i}", "url": f"outcome/{i}", "kind": "merged_pr",
                     "score": 0, "created": PAST, "outcome_at": PAST} for i in range(3)]
        reports = [{"repo": f"report/{i}", "url": f"report/{i}", "kind": "report",
                    "score": 9 - i, "created": PAST} for i in range(3)]
        low = {"repo": "low/project", "url": "low/1", "kind": "report", "score": 5, "created": PAST}
        self.assertEqual(ranking.impact_rank(outcomes, self.cfg), outcomes[:1])
        self.assertEqual(ranking.impact_rank(reports, self.cfg), reports[:2])
        self.assertEqual(ranking.impact_rank([reports[0], low], self.cfg), reports[:1])

    def test_collector_requires_coherent_merged_pr_state(self):
        p = ac.load()
        p["owner"] = "fixture-author"
        p["advanced"]["impact"].update(recent_fix_days=2, max_title_chars=64,
                                       outcome_slots=1)
        repo = "upstream/product"
        item = {"repository_url": contributions.gh.API + "/repos/" + repo,
                "number": 1, "user": {"login": p["owner"]}, "state": "closed",
                "closed_at": PAST}
        detail = dict(item, html_url="https://github.com/" + repo + "/pull/1",
                      title="Fix product behavior", created_at="2025-01-01T00:00:00Z",
                      merged=True, merged_at=PAST)
        for changes, count, error in (
                ({"state": "open"}, None, "contradictory external merge evidence"),
                ({"state": "open", "merged": False, "merged_at": None}, 0, None),
                ({"state": "open", "merged": False}, None, "contradictory external merge evidence"),
                ({"state": None}, None, "invalid external detail state"),
                ({"state": "unknown"}, None, "invalid external detail state"),
                ({"user": {"login": "FIXTURE-AUTHOR"}}, 1, None),
                ({"user": [1]}, None, "external contribution identity mismatch"),
                ({"html_url": 1}, None, "external contribution identity mismatch"),
                ({}, 1, None),
                ({"number": True}, None, "external contribution identity mismatch"),
                ({"number": 1.0}, None, "external contribution identity mismatch"),
                ({"merged": False, "merged_at": None}, 0, None),
                ({"merged": False, "merged_at": PAST}, None, "contradictory external merge evidence"),
                ({"merged": None}, None, "unknown external merge status"),
                ({"merged": 0}, None, "unknown external merge status"),
                ({"merged": "false"}, None, "unknown external merge status"),
                ({"merged_at": None}, None, "missing external merge timestamp"),
                ({"merged_at": ""}, None, "missing external merge timestamp")):
            with self.subTest(changes=changes), patch.object(contributions.gh, "search_history",
                    side_effect=[[], [item]]), patch.object(contributions.gh, "get_object",
                    return_value=dict(detail, **changes)), patch.object(contributions.repositories,
                    "repo_meta", return_value={"id": 1, "fork": False, "archived": False}):
                if error:
                    with self.assertRaisesRegex(core.CollectionError, error):
                        contributions.collect_impact(None, p, NOW)
                else:
                    rows, _ = contributions.collect_impact(None, p, NOW)
                    self.assertEqual(len(rows), count)
                    if count:
                        self.assertEqual(rows[0]["kind"], "merged_pr")

    def test_external_search_identity_types_and_casing(self):
        p = ac.load()
        p["owner"] = "FIXTURE-AUTHOR"
        p["advanced"]["impact"].update(recent_fix_days=2, max_title_chars=64, outcome_slots=1)
        repo = "upstream/product"
        item = {"repository_url": contributions.gh.API + "/repos/" + repo,
                "number": 1, "user": {"login": "fixture-author"}, "state": "closed",
                "closed_at": PAST}
        detail = dict(item, html_url="https://github.com/" + repo + "/pull/1",
                      title="Fix product behavior", created_at="2025-01-01T00:00:00Z",
                      merged=True, merged_at=PAST)
        for changes, error in (({}, None), ({"repository_url": 1}, "invalid external source host"),
                               ({"user": [1]}, "external author mismatch"),
                               ({"user": {"login": "other"}}, "external author mismatch")):
            with self.subTest(changes=changes), patch.object(contributions.gh, "search_history",
                    side_effect=[[], [dict(item, **changes)]]), patch.object(contributions.gh, "get_object",
                    return_value=detail), patch.object(contributions.repositories, "repo_meta",
                    return_value={"id": 1, "fork": False, "archived": False}):
                if error:
                    with self.assertRaisesRegex(core.CollectionError, error):
                        contributions.collect_impact(None, p, NOW)
                else:
                    rows, _ = contributions.collect_impact(None, p, NOW)
                    self.assertEqual(len(rows), 1)

    def test_closed_search_requires_closure_timestamp_before_exclusion(self):
        p = ac.load()
        p["owner"] = "fixture-author"
        item = {"repository_url": contributions.gh.API + "/repos/upstream/product",
                "number": 1, "user": {"login": p["owner"]}, "state": "closed", "body": ""}
        for fields in ({}, {"closed_at": None}, {"closed_at": ""}):
            with self.subTest(fields=fields), patch.object(contributions.gh, "search_history",
                    side_effect=[[], [dict(item, **fields)]]), self.assertRaisesRegex(
                    core.CollectionError, "missing external closure timestamp"):
                contributions.collect_impact(None, p, NOW)

    def test_merged_pr_is_distinguished_from_report(self):
        rows = [{"repo": "a/project", "url": "a/1", "kind": "merged_pr",
                 "score": 0, "created": PAST, "outcome_at": PAST}]
        self.assertEqual(ranking.impact_rank(rows, self.cfg)[0]["kind"], "merged_pr")


if __name__ == "__main__":
    unittest.main()
