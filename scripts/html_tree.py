"""Bounded build-time bridge to parse5, not a sanitizer or network client."""
import json
from pathlib import Path
import shutil
import subprocess

HTML = "http://www.w3.org/1999/xhtml"
MAX_INPUT = 4 * 1024 * 1024
MAX_OUTPUT = 64 * 1024 * 1024
BRIDGE = Path(__file__).resolve().with_name("html_tree.mjs")


class HTMLTreeError(ValueError):
    """Parser unavailable or bounded parse failed."""


def parse_html(source, *, scripting=True):
    data = source.encode("utf-8", errors="strict")
    if len(data) > MAX_INPUT:
        raise HTMLTreeError("HTML input limit")
    node = shutil.which("node")
    if node is None:
        raise HTMLTreeError("Node.js is required for HTML validation")
    try:
        result = subprocess.run(
            [node, "--max-old-space-size=256", str(BRIDGE),
             "script" if scripting else "no-script"],
            input=data, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
            # The parser does not need GitHub credentials or NODE_OPTIONS.
            env={}, timeout=20, check=True,
        )
        if len(result.stdout) > MAX_OUTPUT:
            raise HTMLTreeError("HTML result limit")
        return json.loads(result.stdout)
    except (OSError, subprocess.SubprocessError, ValueError) as exc:
        raise HTMLTreeError("HTML parser failed") from exc
