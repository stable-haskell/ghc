# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Native-FIRST source-to-JAR acceptance for one direct chr# worker.

Run the selected case only inside the existing admitted compiler/native/JAR
controller. The test requires the fresh pinned capture to retain the exact
NOINLINE rawChr :: Int# -> Char# body; it never substitutes synthetic JSTG or
a cached program. Out-of-range Char# payloads are not part of this portable
Haskell/native differential.
"""
from __future__ import annotations

import ast
import copy
import hashlib
import importlib.util
import re
import sys
import types
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


char_ord = _load("char_ord_driver_for_chr_pipeline",
                 ROOT / "tests/e2e/test_native_char_ord_pipeline.py")
word_driver = char_ord.reused
shared = char_ord.shared
FIXTURE = Path("native-hs/plan/fixtures/plan-char-chr/chr/Main.hs")
SOURCE_SHA256 = "f111fdbbc1c5a8684a511b898f03d791cf09f8a69cbecca52fa3bdf76db93bbb"
VALUES = (0, 1, 65, 127, 128, 55295, 55296, 57343, 57344,
          65535, 65536, 128512, 1114111)

case = char_ord.CharCase("CharChr", "rawChr", "chr#", FIXTURE.as_posix(),
                         SOURCE_SHA256, len(VALUES), "int", "word")


def _sha(payload: bytes) -> str:
    return hashlib.sha256(payload).hexdigest()


def _fixture(test: unittest.TestCase, selected):
    path = ROOT / selected.fixture
    test.assertTrue(path.is_file(), f"missing pinned chr# FIRST fixture: {path}")
    source = path.read_bytes()
    test.assertEqual(_sha(source), selected.source_sha256,
                     "do not rewrite source to manufacture a chr# capture")
    text = source.decode("utf-8")
    test.assertEqual(text.count("{-# NOINLINE rawChr #-}"), 1)
    test.assertIn("rawChr :: Int# -> Char#", text)
    test.assertIn("rawChr value = chr# value", text)
    test.assertIn("observe (I# value) = print (I# (ord# (rawChr value)))", text)
    match = re.search(r"inputs\s*=\s*(\[[^\]]+\])", text)
    test.assertIsNotNone(match, "the committed valid-range edge pool changed")
    inputs = tuple(ast.literal_eval(match.group(1)))
    test.assertEqual(inputs, VALUES)
    test.assertTrue(all(type(value) is int and 0 <= value <= 0x10FFFF for value in inputs))
    return path, source, inputs


def _check_output(test: unittest.TestCase, selected, inputs, data: bytes):
    rows = data.split(b"\n")
    test.assertEqual(len(rows), selected.observation_count + 1)
    test.assertEqual(rows[-1], b"", "native/JAR output must end in exactly one LF")
    for index, (row, value) in enumerate(zip(rows[:-1], inputs)):
        test.assertIsNotNone(re.fullmatch(rb"(?:0|[1-9][0-9]*)", row))
        test.assertEqual(int(row), ord(chr(value)), f"chr#/ord# valid Char round-trip {index}")


# The original CharOrd receipt verifier and native-to-JAR supervisor are
# reused unchanged. Bind every module it executes; this file changes only the
# immutable FIRST fixture and the output oracle callbacks.
REUSED_FILES = {
    "char_ord_pipeline": Path(char_ord.__file__),
    **char_ord.REUSED_FILES,
}


def _family_binding(path: Path):
    result = shared._file_binding(path)
    if Path(path).resolve() == Path(__file__).resolve():
        result["reused_sources"] = {
            name: shared._file_binding(source) for name, source in REUSED_FILES.items()
        }
    return result


def _assert_family_bindings(test, bindings):
    ordinary = copy.deepcopy(bindings)
    inherited = ordinary["test"].pop("reused_sources")
    test.assertEqual(set(inherited), set(REUSED_FILES))
    shared._assert_file_bindings(test, ordinary)
    shared._assert_file_bindings(test, inherited)


def _bound_driver():
    def fixture_for_case(test):
        return _fixture(test, case)

    def output_for_case(test, inputs, data):
        return _check_output(test, case, inputs, data)

    def receipt_for_case(test, jar, source):
        return char_ord._check_receipt(test, case, jar, source)

    scope = dict(word_driver._bound_driver.__globals__, __file__=__file__,
                 _fixture=fixture_for_case, _check_output=output_for_case,
                 _check_receipt=receipt_for_case, SOURCE_SHA256=SOURCE_SHA256,
                 _family_binding=_family_binding,
                 _assert_family_bindings=_assert_family_bindings)
    return types.FunctionType(word_driver._bound_driver.__code__, scope)()


class NativeCharChrPipeline(unittest.TestCase):
    def test_chr(self):
        _bound_driver()(self)


class CharChrSourceControls(unittest.TestCase):
    def test_original_first_fixture_and_valid_range_oracle(self):
        _, source, inputs = _fixture(self, case)
        self.assertEqual(_sha(source), SOURCE_SHA256)
        self.assertEqual(len(inputs), 13)
        self.assertEqual([ord(chr(value)) for value in inputs], list(inputs))
        self.assertIn(55296, inputs)  # pinned GHC chr guard permits this code value
        self.assertIn(1114111, inputs)

    def test_valid_roundtrip_output_requires_exact_canonical_rows(self):
        payload = b"".join(f"{value}\n".encode("ascii") for value in VALUES)
        _check_output(self, case, VALUES, payload)
        bad_payloads = (
            payload[:-1],
            payload + b"\n",
            payload.replace(b"65\n", b"+65\n", 1),
            payload.replace(b"65\n", b"66\n", 1),
            payload.replace(b"65\n", b"65\r\n", 1),
        )
        for bad in bad_payloads:
            with self.subTest(payload=bad[:12]), self.assertRaises(AssertionError):
                _check_output(self, case, VALUES, bad)

    def test_out_of_range_payloads_stay_out_of_portable_fixture(self):
        _, _, inputs = _fixture(self, case)
        for value in (-1, 0x110000, -(1 << 63), (1 << 63) - 1):
            self.assertNotIn(value, inputs)
