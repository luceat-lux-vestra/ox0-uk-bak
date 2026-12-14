"""Shared bounded HTTP response framing and redirect policy."""
import re
from urllib.request import HTTPRedirectHandler

from curation_core import bounded_byte_limit, need, read_at_most


# HTTP framing limits, independent of editorial policy. Match a conservative
# HTTP field/line size and bound cumulative trailers even for an empty body.
MAX_FRAMING_LINE = 8192
MAX_TRAILER_BYTES = 65536
MAX_CHUNK_FRAMING_BYTES = 1024 * 1024


def framing_line(stream):
    line = stream.readline(MAX_FRAMING_LINE + 1)
    need(len(line) <= MAX_FRAMING_LINE and line.endswith(b"\r\n"),
         "incomplete or oversized chunk framing")
    return line[:-2]


def read_chunked(stream, limit):
    """Decode chunked transfer coding, requiring the final CRLF after trailers."""
    raw = bytearray()
    framing_bytes = 0
    while True:
        line = framing_line(stream)
        framing_bytes += len(line) + 2
        need(framing_bytes <= MAX_CHUNK_FRAMING_BYTES, "oversized chunk framing budget")
        size_text, _, extension = line.partition(b";")
        need(re.fullmatch(rb"[0-9A-Fa-f]{1,16}", size_text) is not None and
             all(c == 9 or 32 <= c <= 126 for c in extension),
             "invalid chunk size or extension")
        size = int(size_text, 16)
        need(size <= limit - len(raw), "response too large")
        if size == 0:
            trailer_bytes = 0
            while True:
                trailer = framing_line(stream)
                trailer_bytes += len(trailer) + 2
                need(trailer_bytes <= MAX_TRAILER_BYTES, "oversized chunk trailers")
                if not trailer:
                    return bytes(raw)
                name, sep, value = trailer.partition(b":")
                need(sep and re.fullmatch(rb"[!#$%&'*+.^_`|~0-9A-Za-z-]+", name) and
                     all(c == 9 or 32 <= c <= 126 or c >= 128 for c in value),
                     "invalid chunk trailer")
        framing_bytes += 2
        need(framing_bytes <= MAX_CHUNK_FRAMING_BYTES, "oversized chunk framing budget")
        part = read_at_most(stream, size)
        need(len(part) == size and stream.read(2) == b"\r\n", "incomplete chunk body")
        raw.extend(part)


def read_bounded(response, limit):
    """Reject incomplete or ambiguous wire framing, including parseable prefixes."""
    need(bounded_byte_limit(limit), "invalid response byte limit")
    lengths = response.headers.get_all("Content-Length", [])
    transfers = response.headers.get_all("Transfer-Encoding", [])
    need(len(lengths) <= 1, "ambiguous response length")
    if transfers:
        need(not lengths and len(transfers) == 1 and
             transfers[0].strip(" \t").lower() == "chunked", "invalid response framing")
        # urllib exposes the HTTPResponse's buffered wire stream; its normal
        # read() discards chunk framing and accepts EOF before the trailer CRLF.
        # Fail closed if a different response implementation hides that stream.
        stream = getattr(response, "fp", None)
        need(stream is not None and callable(getattr(stream, "readline", None)) and
             callable(getattr(stream, "read", None)),
             "chunk framing unavailable")
        return read_chunked(stream, limit)
    declared = None
    if lengths:
        value = lengths[0].strip(" \t")
        need(re.fullmatch(r"[0-9]{1,20}", value) is not None, "invalid response framing")
        declared = int(value)
        need(declared <= limit, "response too large")
    raw = read_at_most(response, limit + 1)
    need(len(raw) <= limit, "response too large")
    need(declared is None or len(raw) == declared, "incomplete response body")
    return raw


class NoRedirect(HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, msg, headers, newurl):
        return None
