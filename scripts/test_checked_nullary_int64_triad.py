#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: nullary int64 checked-C result (ffi018).

Regression: ``HsInt64 f(void)`` (ffi/should_run/ffi018) died because
no validator admitted the sole zero-parameter value shape
``void->int64``: the Python index validator, the dynamic prototype
derivation, the Haskell driver signature check and the production
lowering all required 1..10 parameters for a value result (or the
sole ``void->void``).  Positive (+): the exact shape validates,
binds by staged hash through a provisioned index row carrying the
exact pinned ffi018 bytes, and derives from the pinned C prototype
and definition.  Negative (-): every other nullary result, mixed
``void`` parameters, spaces and non-nullary derivations refuse.
No other form is admitted: ``void->void`` and the 1..10 value
grammar are unchanged.
"""
from __future__ import annotations
import hashlib, importlib.util, json, os, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[1]
def _load(name, rel):
    s = importlib.util.spec_from_file_location(name, ROOT / rel)
    m = importlib.util.module_from_spec(s); s.loader.exec_module(m); return m
CC = _load("nullary_int64_checked_c", "scripts/checked_c_companion.py")
RU = _load("nullary_int64_runtests", "scripts/run_upstream_runtests.py")
# Exact pinned bytes (testsuite/ffi/should_run/ffi018_c.c / ffi018.h).
FFI018_C = (b'#include "ffi018.h"\n\n'
            b'HsInt64 f(void) {\n'
            b'    return 0x123456789ABCDEF0LL;\n'
            b'}\n')
FFI018_H = b'#include "HsFFI.h"\n\nHsInt64 f(void);\n'
SIG = "void->int64"
IMG_SHA = "33" * 32
def _sha(b): return hashlib.sha256(b).hexdigest()
def _index():
    row = {"image": "ffi018_c.dylib", "sha256": IMG_SHA,
           "sources": {"ffi018_c.c": _sha(FFI018_C), "ffi018.h": _sha(FFI018_H)},
           "symbols": {"f": SIG}}
    raw = json.dumps({"version": 1, "libraries": [row]}, sort_keys=True,
                     separators=(",", ":"), ensure_ascii=True).encode()
    return CC.parse_index(raw)
class NullaryInt64Test(unittest.TestCase):
    def setUp(self): self._cwd = os.getcwd()
    def tearDown(self): os.chdir(self._cwd)
    def test_regression_signature_validates(self):
        self.assertEqual(CC.validate_signature(SIG), SIG)
        self.assertEqual(CC.validate_binding("%s:f:%s" % (IMG_SHA, SIG)),
                         (IMG_SHA, "f", SIG))
    def test_regression_exact_pinned_bytes_bind(self):
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path("ffi018_c.c").write_bytes(FFI018_C)
            Path("ffi018.h").write_bytes(FFI018_H)
            self.assertEqual(
                CC.bindings_for_libraries(_index(), "ffi018_c.c"),
                ["%s:f:%s" % (IMG_SHA, SIG)])
    def test_regression_derives_from_pinned_prototype(self):
        self.assertEqual(
            RU.checked_c_signature_for_c_source(FFI018_C.decode(), "f"), SIG)
        self.assertEqual(
            RU.checked_c_signature_for_c_source(FFI018_H.decode(), "f"), SIG)
    def test_positive_existing_shapes_unchanged(self):
        for sig in ("void->void", "int64->int64", "int8->void",
                    "uint8*->uint8", "void**->uint8"):
            self.assertEqual(CC.validate_signature(sig), sig)
    def test_negative_other_nullary_results_refuse(self):
        for sig in ("void->int32", "void->uint8", "void->uint64",
                    "void->int8", "void->void ", " void->int64",
                    "->int64", "void,int64->int64", "int64,void->int64"):
            with self.assertRaises(CC.CheckedCError, msg=sig):
                CC.validate_signature(sig)
    def test_negative_derivation_refuses_beyond_exact_shape(self):
        for text in ("HsInt64 f(int x) { return 0; }\n",
                     "int f(void) { return 0; }\n",
                     "unsigned long f(void) { return 0; }\n",
                     "HsInt64 f(void, int x) { return 0; }\n"):
            self.assertIsNone(
                RU.checked_c_signature_for_c_source(text, "f"), msg=text)
    def test_negative_tampered_staged_bytes_refuse(self):
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path("ffi018_c.c").write_bytes(FFI018_C.replace(b"DEF0", b"DEF1"))
            Path("ffi018.h").write_bytes(FFI018_H)
            with self.assertRaises(CC.CheckedCError):
                CC.bindings_for_libraries(_index(), "ffi018_c.c")
if __name__ == "__main__":
    unittest.main()
