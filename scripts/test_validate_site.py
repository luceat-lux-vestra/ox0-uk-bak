"""Regression tests for the public artifact contract."""
from pathlib import Path
import shutil
import tempfile
import unittest
from unittest.mock import patch

import validate_site as site


class SiteValidationTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        for name in site.PUBLIC:
            shutil.copyfile(site.ROOT / name, self.root / name)
        self.html = self.root / "index.html"
        patcher = patch.object(site, "ROOT", self.root)
        patcher.start()
        self.addCleanup(patcher.stop)

    def insert_html(self, fragment):
        content = self.html.read_text(encoding="utf-8")
        self.html.write_text(content.replace("</body>", fragment + "</body>"), encoding="utf-8")

    def test_valid_site(self):
        site.validate()

    def test_template_fragment_ids_are_not_active_targets(self):
        original = self.html.read_text(encoding="utf-8")
        for fragment in ('<template><span id="projects">Projects</span></template>',
                         '<template><template id="projects"></template></template>',
                         '<template id="projects"></template>'):
            with self.subTest(fragment=fragment):
                self.html.write_text(original.replace('id="projects"', 'id="other-projects"'),
                                     encoding="utf-8")
                self.insert_html(fragment)
                with self.assertRaisesRegex(SystemExit, "broken fragment link"):
                    site.validate()
        self.html.write_text(original, encoding="utf-8")
        self.insert_html('<template><span id="projects">Projects</span></template>')
        site.validate()

    def test_outer_template_ids_share_document_uniqueness(self):
        original = self.html.read_text(encoding="utf-8")
        for placement in ("before", "after"):
            with self.subTest(placement=placement):
                fragment = '<template id="projects"></template>'
                if placement == "before":
                    self.html.write_text(original.replace("<body>", "<body>" + fragment),
                                         encoding="utf-8")
                else:
                    self.html.write_text(original, encoding="utf-8")
                    self.insert_html(fragment)
                with self.assertRaisesRegex(SystemExit, "duplicate or empty id"):
                    site.validate()
        self.html.write_text(original, encoding="utf-8")
        self.insert_html('<template><template id="projects"></template></template>')
        site.validate()

    def test_text_only_elements_do_not_change_template_scope(self):
        original = self.html.read_text(encoding="utf-8")
        for fragment in ("<textarea><template></textarea>",
                         "<textarea></template></textarea>",
                         "<textarea>&lt;template&gt;</textarea>"):
            with self.subTest(fragment=fragment):
                self.html.write_text(original.replace("<body>", "<body>" + fragment),
                                     encoding="utf-8")
                site.validate()
        self.html.write_text(original, encoding="utf-8")
        self.insert_html('<template><textarea></template></textarea>'
                         '<span id="projects">Inert</span></template>')
        site.validate()
        self.html.write_text(original, encoding="utf-8")
        self.insert_html("<textarea>&#x4E2D;</textarea>")
        with self.assertRaisesRegex(SystemExit, "invalid public text characters"):
            site.validate()

    def test_foreign_template_cannot_hide_document_ids(self):
        original = self.html.read_text(encoding="utf-8")
        for fragment in ('<svg><template><g id="projects"/></template></svg>',
                         '<math><template><mi id="projects">x</mi></template></math>',
                         '<svg><foreignObject><template></template></foreignObject></svg>'):
            with self.subTest(fragment=fragment):
                self.html.write_text(original, encoding="utf-8")
                self.insert_html(fragment)
                with self.assertRaisesRegex(SystemExit, "unsupported foreign (template|decoration)"):
                    site.validate()
        self.html.write_text(original, encoding="utf-8")
        self.insert_html('<svg><g id="projects"/></svg>')
        with self.assertRaisesRegex(SystemExit, "duplicate or empty id"):
            site.validate()
        self.html.write_text(original, encoding="utf-8")
        self.insert_html('<svg><title>Decoration</title><g id="decoration"/></svg>')
        site.validate()

    def test_foreign_content_cannot_supply_html_contract(self):
        for root in ("svg", "math"):
            for element in (f'<link rel="canonical" href="{site.CANONICAL}"/>',
                            '<link rel="stylesheet" href="./styles.css"/>',
                            '<h1>Heading</h1>', '<main></main>',
                            '<p>Breakout</p>', '<a href="#projects">Projects</a>',
                            '<a href="#missing">Broken</a>', '<a href="javascript:alert(1)">Bad</a>',
                            '<foreignObject><a href="#projects">Projects</a></foreignObject>',
                            '<title><link rel="stylesheet" href="./styles.css"/></title>'):
                with self.subTest(root=root, element=element), self.assertRaisesRegex(
                        SystemExit, "unsupported foreign decoration"):
                    parser = site.Site()
                    parser.feed(f"<{root}>{element}</{root}>")
                    parser.close()
        for markup in ('<svg><g id="decoration"/></svg>',
                       '<math><mi id="decoration">x</mi></math>'):
            parser = site.Site()
            parser.feed(markup)
            parser.close()
            self.assertIn("decoration", parser.document_ids)
            self.assertNotIn("decoration", parser.ids)
            self.assertEqual(parser.links, set())
        original = self.html.read_text(encoding="utf-8")
        self.html.write_text(original.replace('id="projects"', 'id="other-projects"'),
                             encoding="utf-8")
        self.insert_html('<svg><g id="projects"/></svg>')
        with self.assertRaisesRegex(SystemExit, "broken fragment link"):
            site.validate()

    def test_noscript_cannot_supply_stylesheet(self):
        original = self.html.read_text(encoding="utf-8")
        stylesheet = '<link rel="stylesheet" href="./styles.css">'
        self.assertIn(stylesheet, original)
        self.html.write_text(original.replace(stylesheet, "<noscript>" + stylesheet + "</noscript>"),
                             encoding="utf-8")
        with self.assertRaisesRegex(SystemExit, "runtime content: noscript"):
            site.validate()
        self.html.write_text(original, encoding="utf-8")
        site.validate()

    def test_template_links_do_not_supply_live_navigation(self):
        original = self.html.read_text(encoding="utf-8")
        self.insert_html('<template><a href="#card">Card</a><span id="card">Details</span></template>')
        site.validate()
        self.html.write_text(original.replace('href="#projects"', 'href="#about"'), encoding="utf-8")
        self.insert_html('<template><a href="#projects">Projects</a></template>')
        with self.assertRaisesRegex(SystemExit, "missing links"):
            site.validate()
        self.html.write_text(original, encoding="utf-8")
        self.insert_html('<template><a href="javascript:alert(1)">Invalid</a></template>')
        with self.assertRaisesRegex(SystemExit, "unsupported navigation"):
            site.validate()

    def test_duplicate_attributes(self):
        content = self.html.read_text(encoding="utf-8")
        self.html.write_text(content.replace('id="projects"', 'id="wrong" ID="projects"'),
                             encoding="utf-8")
        with self.assertRaisesRegex(SystemExit, "duplicate attribute"):
            site.validate()

    def test_encoded_host_attribute(self):
        for fragment in ('<a href="https://stats&#46;ox0.uk/">Metrics</a>',
                         '<a href="https://stats%2eox0.uk/">Metrics</a>'):
            with self.subTest(fragment=fragment):
                original = self.html.read_text(encoding="utf-8")
                self.insert_html(fragment)
                with self.assertRaisesRegex(SystemExit, "operations host in HTML attribute"):
                    site.validate()
                self.html.write_text(original, encoding="utf-8")

    def test_encoded_host_text(self):
        self.insert_html("<p>stats&#46;ox0.uk</p>")
        with self.assertRaisesRegex(SystemExit, "operations host in HTML text"):
            site.validate()

    def test_split_host_text(self):
        self.insert_html("<p>stats<span>&#46;</span>ox0.uk</p>")
        with self.assertRaisesRegex(SystemExit, "operations host in HTML text"):
            site.validate()

    def test_decoded_display_attributes(self):
        for fragment in ('<input type="button" value="&#x4E2D;">',
                         '<span aria-label="&#44032;">English</span>'):
            with self.subTest(fragment=fragment):
                original = self.html.read_text(encoding="utf-8")
                self.insert_html(fragment)
                with self.assertRaisesRegex(SystemExit, "invalid public attribute characters"):
                    site.validate()
                self.html.write_text(original, encoding="utf-8")

    def test_display_value_depends_on_input_type(self):
        original = self.html.read_text(encoding="utf-8")
        for fragment in ('<button type="submit" name="topic" value="&#x4E2D;">Choose topic</button>',
                         '<input type="hidden" value="&#x4E2D;">',
                         '<input type="checkbox" value="&#x4E2D;">',
                         '<input type="CHECKBOX" value="&#x4E2D;">',
                         '<option value="&#x4E2D;">English</option>'):
            with self.subTest(fragment=fragment):
                self.html.write_text(original, encoding="utf-8")
                self.insert_html(fragment)
                site.validate()
        for kind in ("submit", "reset", "text", "search", "unknown", "chec&#x212A;box"):
            with self.subTest(kind=kind):
                self.html.write_text(original, encoding="utf-8")
                self.insert_html('<input type="' + kind + '" value="&#x4E2D;">')
                with self.assertRaisesRegex(SystemExit, "invalid public attribute characters"):
                    site.validate()
        self.html.write_text(original, encoding="utf-8")
        self.insert_html('<button value="&#44032;">English</button>')
        with self.assertRaisesRegex(SystemExit, "invalid public attribute characters"):
            site.validate()

    def test_datalist_option_values_are_display_text(self):
        original = self.html.read_text(encoding="utf-8")
        for fragment, valid in (
                ('<input list="topics"><datalist id="topics"><option value="&#x4E2D;"></option></datalist>', False),
                ('<input list="topics"><datalist id="topics"><option value="Caf&#233;"></option></datalist>', True),
                ('<datalist id="topics"><option value="English"></option></datalist>'
                 '<select><option value="&#x4E2D;">English</option></select>', True)):
            self.html.write_text(original, encoding="utf-8")
            self.insert_html(fragment)
            with self.subTest(fragment=fragment):
                if valid:
                    site.validate()
                else:
                    with self.assertRaisesRegex(SystemExit, "invalid public attribute characters"):
                        site.validate()

    def test_datalist_template_scopes_do_not_leak(self):
        original = self.html.read_text(encoding="utf-8")
        for fragment, valid in (
                ('<datalist><option value="English"><template><select>'
                 '<option value="&#x4E2D;">English</option></select></template></datalist>', True),
                ('<datalist><template><template><select><option value="&#x4E2D;">English</option>'
                 '</select></template></template><option value="English"></datalist>', True),
                ('<datalist><template/></datalist><select><option value="&#x4E2D;">English</option>'
                 '</select></template><option value="&#x4E2D;"></datalist>', False),
                ('<datalist><template><select><option value="English"></option></select>'
                 '</template><option value="&#x4E2D;"></datalist>', False),
                ('<template><datalist><option value="&#x4E2D;"></datalist></template>', False)):
            with self.subTest(fragment=fragment):
                self.html.write_text(original, encoding="utf-8")
                self.insert_html(fragment)
                if valid:
                    site.validate()
                else:
                    with self.assertRaisesRegex(SystemExit, "invalid public attribute characters"):
                        site.validate()

    def test_human_readable_aria_attributes(self):
        original = self.html.read_text(encoding="utf-8")
        for field in ("aria-valuetext", "aria-roledescription", "aria-placeholder",
                      "aria-braillelabel", "aria-brailleroledescription"):
            self.html.write_text(original, encoding="utf-8")
            self.insert_html('<span ' + field + '="&#x4E2D;">English</span>')
            with self.assertRaisesRegex(SystemExit, "invalid public attribute characters"):
                site.validate()
        self.html.write_text(original, encoding="utf-8")
        self.insert_html('<span aria-valuetext="Caf&#233;" aria-roledescription="Progress" '
                         'aria-placeholder="Search" aria-braillelabel="Label" '
                         'aria-brailleroledescription="Progress" '
                         'aria-labelledby="&#x4E2D;">English</span>')
        site.validate()

    def test_table_header_abbreviation_is_display_text(self):
        original = self.html.read_text(encoding="utf-8")
        self.insert_html('<table><tr><th abbr="&#x4E2D;">Status</th></tr></table>')
        with self.assertRaisesRegex(SystemExit, "invalid public attribute characters"):
            site.validate()
        self.html.write_text(original, encoding="utf-8")
        self.insert_html('<table><tr><th abbr="Status" headers="&#x4E2D;">Status</th></tr></table>')
        site.validate()

    def test_extended_hangul_decoded_text_and_attributes(self):
        original = self.html.read_text(encoding="utf-8")
        for char in ("&#xA960;", "&#xD7B0;", "&#xFFA1;", "&#x302E;", "&#x3200;", "&#x3260;"):
            for fragment in ("<p>" + char + "</p>", '<span aria-label="' + char + '">English</span>'):
                with self.subTest(fragment=fragment):
                    self.html.write_text(original, encoding="utf-8")
                    self.insert_html(fragment)
                    with self.assertRaisesRegex(SystemExit, "invalid public (text|attribute) characters"):
                        site.validate()

    def test_non_latin_display_not_structural_attributes(self):
        original = self.html.read_text(encoding="utf-8")
        for char in ("&#x4E2D;", "&#x0416;", "&#x03B1;", "&#x3042;", "&#x0627;"):
            for fragment in ("<p>" + char + "</p>", '<span title="' + char + '">English</span>',
                             '<meta name="description" content="' + char + '">'):
                with self.subTest(fragment=fragment):
                    self.html.write_text(original, encoding="utf-8")
                    self.insert_html(fragment)
                    with self.assertRaisesRegex(SystemExit, "invalid public (text|attribute) characters"):
                        site.validate()
        self.html.write_text(original, encoding="utf-8")
        self.insert_html('<a href="https://example.org/&#x4E2D;">Caf&#233; — notes</a>')
        site.validate()

    def test_format_controls_and_twitter_display_metadata_rejected(self):
        self.assertFalse(site.public_display_allowed("English\u202e text"))
        original = self.html.read_text(encoding="utf-8")
        for field in ("description", "Description", "twitter:title", "twitter:description", "Twitter:Title",
                      "twitter:image:alt", "Twitter:Image:Alt"):
            self.html.write_text(original, encoding="utf-8")
            self.insert_html('<meta name="' + field + '" content="&#x4E2D;">')
            with self.assertRaisesRegex(SystemExit, "invalid public attribute characters"):
                site.validate()

    def test_social_display_metadata_is_consistent_across_attributes(self):
        original = self.html.read_text(encoding="utf-8")
        for attr in ("name", "property"):
            for field in ("twitter:image:alt", "Twitter:Image:Alt", "twitter:title",
                          "twitter:description", "og:image:alt", "og:site_name"):
                with self.subTest(attr=attr, field=field):
                    self.html.write_text(original, encoding="utf-8")
                    self.insert_html(f'<meta {attr}="{field}" content="&#x4E2D;">')
                    with self.assertRaisesRegex(SystemExit, "invalid public attribute characters"):
                        site.validate()
                    self.html.write_text(original, encoding="utf-8")
                    self.insert_html(f'<meta {attr}="{field}" content="Team photo">')
                    self.insert_html(f'<meta {attr}="twitter:image" content="https://example.org/&#x4E2D;">')
                    site.validate()

    def test_open_graph_display_metadata_not_structural_urls(self):
        original = self.html.read_text(encoding="utf-8")
        for field in ("og:site_name", "og:image:alt", "OG:IMAGE:ALT"):
            with self.subTest(field=field):
                self.html.write_text(original, encoding="utf-8")
                self.insert_html('<meta property="' + field + '" content="&#x4E2D;">')
                with self.assertRaisesRegex(SystemExit, "invalid public attribute characters"):
                    site.validate()
        self.html.write_text(original, encoding="utf-8")
        self.insert_html('<meta property="og:site_name" content="Caf&#233;">'
                         '<meta property="og:image:alt" content="Engineering portfolio">'
                         '<meta property="og:image" content="https://example.org/&#x4E2D;">'
                         '<meta property="og:url" content="https://example.org/&#x4E2D;">')
        site.validate()

    def test_boolean_href(self):
        self.insert_html("<a href>Invalid</a>")
        with self.assertRaisesRegex(SystemExit, "unsupported navigation"):
            site.validate()

    def test_sitemap_dtd(self):
        path = self.root / "sitemap.xml"
        xml = path.read_text(encoding="utf-8")
        path.write_text(xml.replace("<urlset", "<!DOCTYPE urlset>\n<urlset"), encoding="utf-8")
        with self.assertRaisesRegex(SystemExit, "sitemap DTD"):
            site.validate()

    def test_sitemap_requires_one_entry(self):
        path = self.root / "sitemap.xml"
        original = path.read_text(encoding="utf-8")
        for extra in ("<url/>", "<url><lastmod>2026-12-10</lastmod></url>",
                      "<loc>https://other.example/</loc>"):
            with self.subTest(extra=extra):
                path.write_text(original.replace("</urlset>", extra + "</urlset>"), encoding="utf-8")
                with self.assertRaisesRegex(SystemExit, "sitemap mismatch"):
                    site.validate()
        path.write_text(original, encoding="utf-8")
        site.validate()

    def test_sitemap_rejects_unexpected_url_content(self):
        path = self.root / "sitemap.xml"
        original = path.read_text(encoding="utf-8")
        for extra in ("<extra/>", "<lastmod>2026-12-10</lastmod>", "unexpected text"):
            with self.subTest(extra=extra):
                path.write_text(original.replace("</url>", extra + "</url>"), encoding="utf-8")
                with self.assertRaisesRegex(SystemExit, "sitemap mismatch"):
                    site.validate()
        path.write_text(original, encoding="utf-8")
        site.validate()

    def test_sitemap_rejects_non_xml_whitespace(self):
        path = self.root / "sitemap.xml"
        original = path.read_text(encoding="utf-8")
        for tag in ("<url>", "</loc>", "</url>"):
            with self.subTest(tag=tag):
                path.write_text(original.replace(tag, tag + "&#160;"), encoding="utf-8")
                with self.assertRaisesRegex(SystemExit, "sitemap mismatch"):
                    site.validate()
        path.write_text(original.replace("<url>", "<url> \t\n"), encoding="utf-8")
        site.validate()

    def test_stage_only_public_files(self):
        (self.root / "README.md").write_text("not public", encoding="utf-8")
        stage = self.root / "output"
        with patch("sys.argv", ["validate_site.py", "--stage", str(stage)]):
            site.main()
        self.assertEqual({path.name for path in stage.iterdir()}, set(site.PUBLIC))
        for name in site.PUBLIC:
            self.assertEqual((stage / name).read_bytes(), (self.root / name).read_bytes())


if __name__ == "__main__":
    unittest.main()
