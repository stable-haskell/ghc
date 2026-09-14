# SPDX-License-Identifier: Apache-2.0
"""Exact reader and renderer for the canonical JSON of docs/spec/JSTG-V2.md V1.1.

The reader accepts only bytes that are already the canonical rendering of the
value they denote. Every departure raises CanonicalError with the byte offset of
the first offending byte. Python's json module is not used for reading: it
accepts whitespace, duplicate keys, any escape, fractions, exponents and null.

Values map to Python as: object -> dict, array -> list, string -> str,
number -> int, true/false -> bool.
"""

import re

RULE = "V1.1"
BOM = b"\xef\xbb\xbf"
LIMIT = 2**31

# A canonical string body: no raw '"', '\' or U+0000..U+001F; the only escapes
# are \" , \\ and \u00xx (lowercase hex) of a U+0000..U+001F character.
_STRING = re.compile(r'"((?:[^"\\\x00-\x1f]|\\["\\]|\\u00[01][0-9a-f])*)"')
_ESCAPE = re.compile(r'\\(["\\]|u00[01][0-9a-f])')
_DIGITS = re.compile(r"[0-9]+")
_WHITESPACE = " \t\n\r"


class CanonicalError(ValueError):
    """The bytes are not canonical JSON (rule V1.1)."""

    def __init__(self, offset, message):
        super().__init__(f"byte {offset}: {message}")
        self.offset = offset
        self.reason = message


def _unescape(match):
    body = match.group(1)
    return body if len(body) == 1 else chr(int(body[1:], 16))


class _Reader:
    def __init__(self, text):
        self.text = text

    def fail(self, index, message):
        offset = len(self.text[:index].encode("utf-8"))
        raise CanonicalError(offset, message)

    def fail_expecting(self, index, expected):
        s = self.text
        if index >= len(s):
            self.fail(index, f"unexpected end of input, expected {expected}")
        if s[index] in _WHITESPACE:
            self.fail(index, "whitespace outside a string")
        self.fail(index, f"expected {expected}, found {s[index]!r}")

    def string(self, i):
        match = _STRING.match(self.text, i)
        if match:
            body = match.group(1)
            if "\\" in body:
                body = _ESCAPE.sub(_unescape, body)
            return body, match.end()
        self.string_error(i)

    def string_error(self, i):
        """Locate the first non-canonical character of a string at i."""
        s = self.text
        j = i + 1
        while j < len(s):
            c = s[j]
            if c == '"':
                break
            if ord(c) < 0x20:
                self.fail(j, f"raw control character U+{ord(c):04X} in a string")
            if c == "\\":
                e = s[j + 1 : j + 2]
                if e in ('"', "\\"):
                    j += 2
                    continue
                if e != "u":
                    self.fail(j, f"non-canonical escape \\{e}")
                hexits = s[j + 2 : j + 6]
                if not re.fullmatch(r"[0-9a-fA-F]{4}", hexits):
                    self.fail(j, "malformed \\u escape")
                if hexits != hexits.lower():
                    self.fail(j, f"uppercase hex digits in \\u{hexits}")
                if int(hexits, 16) >= 0x20:
                    self.fail(j, f"escape \\u{hexits} of a character that is written as itself")
                j += 6
                continue
            j += 1
        else:
            self.fail(j, "unterminated string")
        self.fail(i, "non-canonical string")  # unreachable: the pattern would match

    def number(self, i):
        s = self.text
        digits = _DIGITS.match(s, i).group(0)
        end = i + len(digits)
        if len(digits) > 1 and digits[0] == "0":
            self.fail(i, "number with a leading zero")
        if end < len(s) and s[end] == ".":
            self.fail(end, "number with a fraction")
        if end < len(s) and s[end] in "eE":
            self.fail(end, "number with an exponent")
        if len(digits) > 10 or int(digits) >= LIMIT:
            self.fail(i, "number not below 2^31")
        return int(digits), end

    def key(self, i):
        if i < len(self.text) and self.text[i] == '"':
            return self.string(i)
        self.fail_expecting(i, "an object key")

    def colon(self, i):
        if i < len(self.text) and self.text[i] == ":":
            return i + 1
        self.fail_expecting(i, "':'")

    def value(self):
        s = self.text
        n = len(s)
        i = 0
        # Each frame is [container, current key or None, key start index].
        stack = []
        while True:
            if i >= n:
                self.fail(i, "unexpected end of input, expected a value")
            c = s[i]
            if c == "{":
                if i + 1 < n and s[i + 1] == "}":
                    value, i = {}, i + 2
                else:
                    key, j = self.key(i + 1)
                    stack.append([{}, key, i + 1])
                    i = self.colon(j)
                    continue
            elif c == "[":
                if i + 1 < n and s[i + 1] == "]":
                    value, i = [], i + 2
                else:
                    stack.append([[], None, None])
                    i += 1
                    continue
            elif c == '"':
                value, i = self.string(i)
            elif "0" <= c <= "9":
                value, i = self.number(i)
            elif s.startswith("true", i):
                value, i = True, i + 4
            elif s.startswith("false", i):
                value, i = False, i + 5
            elif s.startswith("null", i):
                self.fail(i, "null")
            elif c == "-":
                self.fail(i, "negative number")
            elif c in _WHITESPACE:
                self.fail(i, "whitespace outside a string")
            else:
                self.fail(i, f"expected a value, found {c!r}")

            # A value is complete: attach it to the enclosing containers.
            while stack:
                frame = stack[-1]
                container = frame[0]
                if isinstance(container, dict):
                    container[frame[1]] = value
                    if i < n and s[i] == ",":
                        key, j = self.key(i + 1)
                        if key == frame[1]:
                            self.fail(i + 1, f"duplicate key {key!r}")
                        if key < frame[1]:
                            self.fail(i + 1, f"key {key!r} not sorted after {frame[1]!r}")
                        frame[1], frame[2] = key, i + 1
                        i = self.colon(j)
                        break
                    if i < n and s[i] == "}":
                        value, i = container, i + 1
                        stack.pop()
                        continue
                    self.fail_expecting(i, "',' or '}'")
                else:
                    container.append(value)
                    if i < n and s[i] == ",":
                        i += 1
                        break
                    if i < n and s[i] == "]":
                        value, i = container, i + 1
                        stack.pop()
                        continue
                    self.fail_expecting(i, "',' or ']'")
            else:
                if i < n:
                    if s[i:] == "\n":
                        self.fail(i, "trailing newline")
                    if s[i] in _WHITESPACE:
                        self.fail(i, "whitespace outside a string")
                    self.fail(i, "bytes after the value")
                return value


def parse(data):
    """Parse canonical JSON bytes. Raise CanonicalError on any departure."""
    if not isinstance(data, (bytes, bytearray)):
        raise TypeError("canonical.parse reads bytes")
    data = bytes(data)
    if data.startswith(BOM):
        raise CanonicalError(0, "byte-order mark")
    try:
        text = data.decode("utf-8")
    except UnicodeDecodeError as exc:
        raise CanonicalError(exc.start, "invalid UTF-8") from None
    value = _Reader(text).value()
    # The reader is strict by construction; the round trip is a second,
    # independent statement of the rule "bytes equal the canonical rendering".
    rendered = render(value)
    if rendered != data:
        at = next((k for k, (a, b) in enumerate(zip(rendered, data)) if a != b), min(len(rendered), len(data)))
        raise CanonicalError(at, "bytes differ from the canonical rendering")
    return value


def _render_string(text, out):
    out.append('"')
    for ch in text:
        if ch == '"':
            out.append('\\"')
        elif ch == "\\":
            out.append("\\\\")
        elif ord(ch) < 0x20:
            out.append(f"\\u{ord(ch):04x}")
        else:
            out.append(ch)
    out.append('"')


def render(value):
    """Render a value as canonical JSON bytes. Iterative, so nesting depth is not bounded by recursion."""
    out = []
    # Work items are (is_text, item): text is emitted as is, a value is rendered.
    work = [(False, value)]
    while work:
        is_text, item = work.pop()
        if is_text:
            out.append(item)
        elif item is True:
            out.append("true")
        elif item is False:
            out.append("false")
        elif isinstance(item, int):
            if not 0 <= item < LIMIT:
                raise ValueError(f"number {item} has no canonical form")
            out.append(str(item))
        elif isinstance(item, str):
            _render_string(item, out)
        elif isinstance(item, list):
            pieces = [(True, "[")]
            for k, element in enumerate(item):
                if k:
                    pieces.append((True, ","))
                pieces.append((False, element))
            pieces.append((True, "]"))
            work.extend(reversed(pieces))
        elif isinstance(item, dict):
            if not all(isinstance(key, str) for key in item):
                raise ValueError("object keys are strings")
            pieces = [(True, "{")]
            for k, key in enumerate(sorted(item)):
                if k:
                    pieces.append((True, ","))
                key_text = []
                _render_string(key, key_text)
                pieces.append((True, "".join(key_text) + ":"))
                pieces.append((False, item[key]))
            pieces.append((True, "}"))
            work.extend(reversed(pieces))
        else:
            raise ValueError(f"{type(item).__name__} has no canonical form")
    return "".join(out).encode("utf-8")


def rendering(value):
    """The canonical rendering as a str, used to compare and sort identities."""
    return render(value).decode("utf-8")
