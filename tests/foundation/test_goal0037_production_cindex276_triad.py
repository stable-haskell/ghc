#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Checked-index integer-returning signatures (cindex276).

Regression: the pre-extension grammar refused every non-void result,
so a canonical index row carrying e.g. ten int8 parameters and an
int8 result raised CheckedCError before any staging check.
Positive (+): the exact new grammar -- 1..10 parameters drawn from
int8/int16/int32/uint8/uint16/uint32 and one result drawn from the
same six, canonical comma/``->`` syntax with no spaces -- validates
through validate_signature, validate_binding, parse_index and
binding_for_libraries; old signed ``->void`` shapes are unchanged.
Negative (-): 11 parameters, unsigned-to-void, any int64/uint64 in
the new shape, mixed ``void`` tokens, spaces, empty/missing result
or parameters, and upper-case spellings all refuse deterministically.
No fixture name or symbol is hardcoded: rows are built generically.
"""
from __future__ import annotations

import hashlib
import json
import os
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import checked_c_companion as cc  # noqa: E402

NEW_TYPES = ("int8", "int16", "int32", "uint8", "uint16", "uint32")


def sig(params, result):
    return ",".join(params) + "->" + result


def sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def manifest(rows) -> bytes:
    return json.dumps({"version": 1, "libraries": rows},
                      sort_keys=True, separators=(",", ":")).encode()


def row(sources, symbol, signature):
    return {"sources": sources, "image": "addall.dylib",
            "sha256": "0" * 64, "symbols": {symbol: signature}}


class Cindex276TriadTest(unittest.TestCase):
    def test_regression_nonvoid_new_shapes_previously_refused(self):
        for result in NEW_TYPES:
            shape = sig([result] * 10, result)
            with self.subTest(shape=shape):
                self.assertEqual(cc.validate_signature(shape), shape)

    def test_regression_parse_index_and_binding_end_to_end(self):
        shape = sig(["uint8"] * 10, "uint8")
        parsed = cc.parse_index(manifest([row({"AddAll_c.c": sha(b"c")}, "add_all", shape)]))
        self.assertEqual(parsed[0]["symbols"], {"add_all": shape})
        digest = "a" * 64
        self.assertEqual(cc.validate_binding(f"{digest}:add_all:{shape}"),
                         (digest, "add_all", shape))
        cwd = os.getcwd()
        try:
            with tempfile.TemporaryDirectory() as td:
                Path(td, "AddAll_c.c").write_bytes(b"c")
                os.chdir(td)
                parsed[0]["sha256"] = sha(b"image")
                self.assertEqual(cc.binding_for_libraries(parsed, "AddAll_c.c"),
                                 f"{sha(b'image')}:add_all:{shape}")
        finally:
            os.chdir(cwd)

    def test_positive_new_grammar_boundaries_and_mixed(self):
        cases = [sig([t], t) for t in NEW_TYPES]
        cases += [sig([t] * 10, t) for t in NEW_TYPES]
        cases += [sig(list(NEW_TYPES), "uint32"),
                  sig(["int8", "uint16", "int32"], "uint8"),
                  sig(["uint32"], "int8"),
                  sig(["int16"] * 2, "uint16")]
        for shape in cases:
            with self.subTest(shape=shape):
                self.assertEqual(cc.validate_signature(shape), shape)
                parsed = cc.parse_index(manifest([row({"AddAll_c.c": sha(b"c")}, "add_all", shape)]))
                self.assertEqual(parsed[0]["symbols"]["add_all"], shape)

    def test_positive_old_void_grammar_unchanged(self):
        cases = ["void->void", "int8->void", "int64->void",
                 "int64,int32,int16,int8->void",
                 sig(["int32"] * 8, "void"), sig(["int64"] * 8, "void")]
        for shape in cases:
            with self.subTest(shape=shape):
                self.assertEqual(cc.validate_signature(shape), shape)

    def test_negative_new_shape_refusals(self):
        bad = [
            sig(["int8"] * 11, "int8"),          # 11 params exceeds 1..10
            sig(["uint8"] * 11, "uint8"),
            sig(["int8"] * 9, "void"),           # old cap is 8 for ->void
            sig(["int8"] * 10, "void"),
            "uint8->void", "uint16->void", "uint32->void",
            "int64->int64", "int8,int64->int8", "uint8->int64",
            "uint64->uint64", "int8->uint64", "uint64,int8->uint8",
            "void,int8->int8", "int8,void->int8", "void->int8",
            "int8->void,int8", "int8->int8->int8",
            "int8 ->int8", "int8-> int8", "int8, int8->int8",
            " int8->int8", "int8->int8 ", "int8\t->int8",
            "->int8", "int8->", "->", "", "int8", "Int8->Int8",
            "int8->Int8", "float32->float32", "int8->float32",
            "int128->int128", "uint128->uint128", "int8,,int8->int8",
            ",int8->int8", "int8,->int8", "int8->int8,",
        ]
        for shape in bad:
            with self.subTest(shape=shape):
                with self.assertRaises(cc.CheckedCError):
                    cc.validate_signature(shape)
                with self.assertRaises(cc.CheckedCError):
                    cc.parse_index(manifest([row({"AddAll_c.c": sha(b"c")}, "add_all", shape)]))

    def test_negative_nonstring_signature_refused(self):
        for shape in (None, 8, ["int8->int8"], b"int8->int8"):
            with self.subTest(shape=shape):
                with self.assertRaises(cc.CheckedCError):
                    cc.validate_signature(shape)


if __name__ == "__main__":
    unittest.main()
