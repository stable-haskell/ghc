# SPDX-License-Identifier: Apache-2.0
"""Unit tests for the V1.1 canonical-JSON reader and renderer."""

import pathlib
import sys
import unittest

ROOT = pathlib.Path(__file__).resolve().parent.parent
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from jstg2 import canonical  # noqa: E402

FIXTURE = ROOT / "jstg2" / "fixtures" / "pos.C5Unar-O1.json"


class Accepts(unittest.TestCase):
    """Positive controls: canonical bytes parse and round-trip exactly."""

    def accepts(self, data, value):
        self.assertEqual(canonical.parse(data), value)
        self.assertEqual(canonical.render(value), data)

    def test_scalars_and_containers(self):
        self.accepts(b"{}", {})
        self.accepts(b"[]", [])
        self.accepts(b'""', "")
        self.accepts(b"0", 0)
        self.accepts(b"true", True)
        self.accepts(b"false", False)
        self.accepts(b'{"a":[1,true,"x"],"b":{}}', {"a": [1, True, "x"], "b": {}})

    def test_booleans_are_not_numbers(self):
        self.assertIs(canonical.parse(b"[true]")[0], True)
        self.assertIs(type(canonical.parse(b"[1]")[0]), int)

    def test_largest_number(self):
        self.accepts(b"2147483647", 2**31 - 1)

    def test_escapes_that_are_canonical(self):
        self.accepts(b'"\\"\\\\"', '"\\')
        self.accepts(b'"\\u0000\\u001f\\u000a"', "\x00\x1f\n")

    def test_characters_written_as_themselves(self):
        self.accepts('"é/\x7f\U0001F600"'.encode("utf-8"), "é/\x7f\U0001F600")

    def test_keys_sorted_by_code_point(self):
        # U+FFFF sorts before U+1F600 by code point, after it in UTF-16.
        self.accepts('{"￿":1,"\U0001F600":2}'.encode("utf-8"), {"￿": 1, "\U0001F600": 2})

    def test_real_document_round_trips(self):
        data = FIXTURE.read_bytes()
        self.assertEqual(canonical.render(canonical.parse(data)), data)


class Refuses(unittest.TestCase):
    """Each V1.1 departure is refused; each case has a canonical twin above or beside it."""

    def refuses(self, data, reason):
        with self.assertRaises(canonical.CanonicalError) as caught:
            canonical.parse(data)
        self.assertIn(reason, caught.exception.reason)
        return caught.exception

    def test_invalid_utf8(self):
        self.refuses(b'"\xff"', "invalid UTF-8")
        self.refuses(b'"\xc0\xaf"', "invalid UTF-8")  # overlong '/'
        self.refuses(b'"\xed\xa0\x80"', "invalid UTF-8")  # encoded surrogate

    def test_byte_order_mark(self):
        self.refuses(canonical.BOM + b"{}", "byte-order mark")
        canonical.parse(b"{}")

    def test_trailing_newline(self):
        error = self.refuses(b"{}\n", "trailing newline")
        self.assertEqual(error.offset, 2)

    def test_bytes_after_the_value(self):
        self.refuses(b"{}{}", "bytes after the value")
        self.refuses(b"{} ", "whitespace outside a string")

    def test_whitespace_outside_strings(self):
        for data in (b" {}", b'{ "a":1}', b'{"a" :1}', b'{"a": 1}', b'{"a":1 }', b"[1, 2]", b"[1 ,2]", b"[\n]", b"[\t1]", b"[1\r]"):
            with self.subTest(data=data):
                self.refuses(data, "whitespace outside a string")
        self.assertEqual(canonical.parse(b'[" "]'), [" "])

    def test_unsorted_keys(self):
        self.refuses(b'{"b":1,"a":2}', "not sorted")
        canonical.parse(b'{"a":2,"b":1}')

    def test_keys_sorted_by_utf16_are_refused(self):
        self.refuses('{"\U0001F600":1,"￿":2}'.encode("utf-8"), "not sorted")

    def test_duplicate_keys(self):
        self.refuses(b'{"a":1,"a":1}', "duplicate key")

    def test_negative_number(self):
        self.refuses(b"[-1]", "negative number")
        self.refuses(b"[-0]", "negative number")

    def test_fraction(self):
        self.refuses(b"[1.0]", "fraction")
        self.refuses(b"[0.5]", "fraction")

    def test_exponent(self):
        self.refuses(b"[1e2]", "exponent")
        self.refuses(b"[1E2]", "exponent")

    def test_leading_zero(self):
        self.refuses(b"[01]", "leading zero")
        self.refuses(b"[00]", "leading zero")
        canonical.parse(b"[0,10]")

    def test_number_not_below_2_31(self):
        self.refuses(b"2147483648", "not below 2^31")
        self.refuses(b"99999999999999999999999999", "not below 2^31")

    def test_null(self):
        self.refuses(b"null", "null")
        self.refuses(b'{"a":null}', "null")

    def test_other_literals(self):
        self.refuses(b"[True]", "expected a value")
        self.refuses(b"[NaN]", "expected a value")

    def test_short_escapes_are_refused(self):
        for escape in (b"\\n", b"\\t", b"\\r", b"\\b", b"\\f", b"\\/"):
            with self.subTest(escape=escape):
                self.refuses(b'"' + escape + b'"', "non-canonical escape")

    def test_uppercase_hex_escape(self):
        self.refuses(b'"\\u001F"', "uppercase hex")
        canonical.parse(b'"\\u001f"')

    def test_escape_of_a_non_control_character(self):
        self.refuses(b'"\\u0041"', "written as itself")
        self.refuses(b'"\\u0020"', "written as itself")
        self.refuses(b'"\\u00e9"', "written as itself")
        self.refuses(b'"\\ud83d\\ude00"', "written as itself")

    def test_malformed_escape(self):
        self.refuses(b'"\\u00"', "malformed")

    def test_raw_control_characters(self):
        for ch in (b"\x00", b"\x01", b"\x09", b"\x0a", b"\x1f"):
            with self.subTest(ch=ch):
                self.refuses(b'"' + ch + b'"', "raw control character")

    def test_structural_errors(self):
        self.refuses(b"", "unexpected end")
        self.refuses(b'"abc', "unterminated string")
        self.refuses(b'{"a":1,}', "object key")
        self.refuses(b"[1,]", "expected a value")
        self.refuses(b"{1:2}", "object key")
        self.refuses(b'{"a"}', "':'")
        self.refuses(b"[1", "',' or ']'")
        self.refuses(b'{"a":1', "',' or '}'")

    def test_deep_nesting_is_read_without_recursion(self):
        depth = 5000
        data = b"[" * depth + b"]" * depth
        value = canonical.parse(data)
        for _ in range(depth - 1):
            value = value[0]
        self.assertEqual(value, [])

    def test_offsets_are_byte_offsets(self):
        error = self.refuses('["é",01]'.encode("utf-8"), "leading zero")
        self.assertEqual(error.offset, 6)


class Renderer(unittest.TestCase):
    def test_escapes(self):
        self.assertEqual(canonical.render('"\\\x00\x1fé'), '"\\"\\\\\\u0000\\u001fé"'.encode("utf-8"))

    def test_sorts_keys(self):
        self.assertEqual(canonical.render({"b": 1, "a": 2}), b'{"a":2,"b":1}')

    def test_refuses_values_without_canonical_form(self):
        for value in (None, 1.5, -1, 2**31, {1: 2}, (1,)):
            with self.subTest(value=value):
                with self.assertRaises(ValueError):
                    canonical.render(value)

    def test_renders_largest_number(self):
        self.assertEqual(canonical.render(2**31 - 1), b"2147483647")


if __name__ == "__main__":
    unittest.main()
