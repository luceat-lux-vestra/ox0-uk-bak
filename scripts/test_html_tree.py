"""Behavioral contract for the shared HTML5 tree bridge."""
import unittest
from html_tree import HTML, HTMLTreeError, parse_html, MAX_INPUT

class TreeTest(unittest.TestCase):
    def test_offsets_and_template_content(self):
        source = '<!doctype html><p>😀</p><!-- CURATION:FOCUS --><template><a id="hidden">x</a></template>'
        nodes = parse_html(source)["nodes"]
        comment = next(n for n in nodes if n["name"] == "#comment")
        self.assertEqual(source[slice(*comment["span"])], "<!-- CURATION:FOCUS -->")
        anchor = next(n for n in nodes if n["name"] == "a")
        self.assertEqual(anchor["ns"], HTML)
        self.assertTrue(anchor["inert"])
        self.assertEqual(dict(anchor["attrs"]), {"id": "hidden"})

    def test_html5_namespace_and_duplicate_errors(self):
        tree = parse_html('<svg><title>x</title></svg><a href="a" href="b">A</a>')
        title = next(n for n in tree["nodes"] if n["name"] == "title")
        self.assertNotEqual(title["ns"], HTML)
        self.assertIn("duplicate-attribute", tree["errors"])

    def test_input_limit(self):
        with self.assertRaises(HTMLTreeError):
            parse_html("x" * (MAX_INPUT + 1))

    def test_scripting_mode(self):
        source = '<head><noscript><link rel="canonical" href="https://example.org/"></noscript></head>'
        self.assertFalse(any(n["name"] == "link" for n in parse_html(source)["nodes"]))
        self.assertTrue(any(n["name"] == "link" for n in parse_html(source, scripting=False)["nodes"]))
