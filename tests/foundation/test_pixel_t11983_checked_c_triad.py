#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pinned checked-C provision for ffi:T11983.

Regression: ffi:T11983 died with ``checked-C supplied .c is not a
manifest-declared companion: 'T11983.c'`` (rca268/delta2683).  Root
cause: the pinned Nix index carried no T11983 row, the void grammar
refused the pointer-sized tokens ``intptr``/``uintptr``, and every
index layer admitted exactly one symbol per library although the
pinned module declares two default-safe foreign imports
(``IntPtr -> IO ()`` / ``WordPtr -> IO ()``) over one headerful .c.
Positive (+): the exact pinned bytes bind both symbols, every
declared symbol is validated, and the singular door still binds
one-symbol rows exactly as before (multi-symbol rows refuse there
instead of silently selecting one).  Negative (-): value-lane and
``uint64`` spellings of the new tokens, tampered staged bytes,
duplicate JSON keys, wrong-field rows, duplicate manifests and a
malformed sibling symbol all refuse fail-closed.  The tokens are
params-only for a ``void`` result (1..8 parameters, integer values
only); the existing value grammar and its limits are unchanged.
"""
from __future__ import annotations
import hashlib, importlib.util, json, os, re, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
def _load(name, rel):
    s = importlib.util.spec_from_file_location(name, ROOT / rel)
    m = importlib.util.module_from_spec(s); s.loader.exec_module(m); return m
CC = _load("t11983_checked_c", "scripts/checked_c_companion.py")
NIX = (ROOT / "nix/pixel-c-companions.nix").read_text()
# Exact pinned bytes (ghc-src 9.14.1 testsuite/ffi/should_compile).
T11983_C = (b'#include <stdint.h>\n#include "T11983.h"\n\n'
            b'void intptr_example(intptr_t i)   {}\n'
            b'void uintptr_example(uintptr_t u) {}\n')
T11983_H = (b'#if !defined(T11983_H)\n#define T11983_H\n\n'
            b'#include <stdint.h>\n\n'
            b'void intptr_example(intptr_t);\n'
            b'void uintptr_example(uintptr_t);\n\n'
            b'#endif // T11983_H\n')
SYMBOLS = {"intptr_example": "intptr->void", "uintptr_example": "uintptr->void"}
IMG_SHA = "22" * 32
def _sha(b): return hashlib.sha256(b).hexdigest()
def _entry(stem):
    seg = NIX[NIX.index('imageStem = "%s"' % stem):]
    seg = seg[:seg.index("}\n", seg.index("symbols"))]
    sources = {n: h for n, h in re.findall(r'"([\w.-]+)" = "([0-9a-f]{64})"', seg)}
    symbols = dict(re.findall(r'"(\w+)" = "([^"]+)"', seg[seg.index("symbols"):]))
    direc = re.search(r'dir = "([^"]+)"', seg).group(1)
    return direc, sources, symbols
def _row(symbols=None, sha=IMG_SHA):
    return {"image": "T11983_c.dylib", "sha256": sha,
            "sources": {"T11983.c": _sha(T11983_C), "T11983.h": _sha(T11983_H)},
            "symbols": dict(SYMBOLS if symbols is None else symbols)}
def _index(rows):
    raw = json.dumps({"version": 1, "libraries": rows}, sort_keys=True,
                     separators=(",", ":"), ensure_ascii=True).encode()
    return CC.parse_index(raw)
def _stage(td, c=T11983_C, h=T11983_H):
    Path(td, "T11983.c").write_bytes(c)
    if h is not None:
        Path(td, "T11983.h").write_bytes(h)
class T11983Test(unittest.TestCase):
    def setUp(self): self._cwd = os.getcwd()
    def tearDown(self): os.chdir(self._cwd)
    def test_regression_declared_with_exact_pinned_hashes(self):
        direc, sources, symbols = _entry("T11983_c")
        self.assertEqual(direc, "testsuite/tests/ffi/should_compile")
        self.assertEqual(sources, {"T11983.c": _sha(T11983_C), "T11983.h": _sha(T11983_H)})
        self.assertEqual(sources["T11983.c"],
                         "6a05e9953d910a7db4c8ff9c099dd0554d2b8b3bf8947d135ae72e7fb88ee0c7")
        self.assertEqual(sources["T11983.h"],
                         "330c69788bc25ec25c2cf032f79d8ab43e50d2f4f68df1e85d42692796f34d0a")
        self.assertEqual(symbols, SYMBOLS)
    def test_regression_refused_before_and_admitted_now(self):
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td); _stage(td)
            with self.assertRaisesRegex(CC.CheckedCError, "not a manifest-declared"):
                CC.bindings_for_libraries([], "T11983.c")
            libs = _index([_row()])
            self.assertEqual(CC.bindings_for_libraries(libs, "T11983.c"),
                             ["%s:intptr_example:intptr->void" % IMG_SHA,
                              "%s:uintptr_example:uintptr->void" % IMG_SHA])
    def test_positive_abi_probe_tables(self):
        # Provisioning data the eval-time probe binds through: LP64
        # signed/unsigned long at width 8, void-lane (cTypes) only.
        ctypes = re.search(r"cTypes = \{(.*?)\};", NIX, re.S).group(1)
        self.assertIn('"signed long"', ctypes)
        self.assertEqual(re.search(r'intptr = "([^"]+)"', ctypes).group(1), "signed long")
        self.assertEqual(re.search(r'uintptr = "([^"]+)"', ctypes).group(1), "unsigned long")
        sizes = re.search(r"cSizes = \{([^}]*)\};", NIX).group(1)
        self.assertIn("intptr = 8", sizes); self.assertIn("uintptr = 8", sizes)
        stdint = re.search(r"stdintTypes = \{(.*?)\};", NIX, re.S).group(1)
        self.assertNotIn("intptr", stdint); self.assertNotIn("uintptr", stdint)
    def test_positive_mixed_void_lanes_and_singular_door(self):
        for sig in ("intptr->void", "uintptr->void",
                    "intptr,uintptr,int32->void",
                    ",".join(["uintptr"] * 8) + "->void"):
            with self.subTest(sig=sig):
                self.assertEqual(CC.validate_signature(sig), sig)
        # Singular door preserved: a one-symbol row binds as before.
        libs = _index([_row({"intptr_example": "intptr->void"})])
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td); _stage(td)
            self.assertEqual(CC.binding_for_libraries(libs, "T11983.c"),
                             "%s:intptr_example:intptr->void" % IMG_SHA)
    def test_positive_full_allowlist_parses_with_t11983(self):
        stems = re.findall(r'imageStem = "([^"]+)"', NIX)
        self.assertEqual(stems[-2:], ["T11983_c", "ffi018_c"])
        libs = []
        for i, stem in enumerate(stems):
            _, sources, symbols = _entry(stem)
            libs.append({"image": stem + ".dylib", "sha256": "%064x" % (i + 1),
                         "sources": sources, "symbols": symbols})
        parsed = _index(libs)
        self.assertEqual(len(parsed), len(stems))
        t11983 = next(r for r in parsed if r["image"] == "T11983_c.dylib")
        self.assertEqual(t11983["symbols"], SYMBOLS)
    def test_negative_value_lane_and_uint64_refused(self):
        for sig in ("uint64->void", "intptr->uint8", "uintptr->int32",
                    "int32->intptr", "intptr->intptr", "uint32->void",
                    ",".join(["intptr"] * 9) + "->void", "intptr,->void",
                    "intptr ->void", "intptr->void ", ""):
            with self.subTest(sig=sig), self.assertRaises(CC.CheckedCError):
                CC.validate_signature(sig)
    def test_negative_singular_door_refuses_multi_symbol(self):
        libs = _index([_row()])
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td); _stage(td)
            with self.assertRaisesRegex(CC.CheckedCError, "singular"):
                CC.binding_for_libraries(libs, "T11983.c")
    def test_negative_tampered_staged_bytes_refuse(self):
        libs = _index([_row()])
        for c, h in ((T11983_C.replace(b"intptr_example", b"intptr_examplf"), T11983_H),
                     (T11983_C, T11983_H.replace(b"uintptr_t", b"uint64_t ")),
                     (T11983_C, None)):
            with tempfile.TemporaryDirectory() as td:
                os.chdir(td); _stage(td, c, h)
                with self.assertRaisesRegex(CC.CheckedCError, "exactly one required"):
                    CC.bindings_for_libraries(libs, "T11983.c")
    def test_negative_malformed_sibling_refuses_whole_index(self):
        # Every symbol is validated, not only a selected one.
        for symbols in ({"intptr_example": "intptr->void", "bogus": "uint64->void"},
                        {"intptr_example": "intptr->void", "9bad": "intptr->void"},
                        {}, {"s%d" % i: "intptr->void" for i in range(9)}):
            with self.subTest(symbols=symbols), self.assertRaises(CC.CheckedCError):
                _index([_row(symbols)])
    def test_negative_wrong_fields_and_duplicate_manifest(self):
        row = _row(); row["extra"] = 1
        with self.assertRaisesRegex(CC.CheckedCError, "exactly"):
            _index([row])
        row2 = _row(); del row2["sha256"]
        with self.assertRaisesRegex(CC.CheckedCError, "exactly"):
            _index([row2])
        with self.assertRaisesRegex(CC.CheckedCError, "unambiguous"):
            _index([_row(), _row()])
        # Duplicate JSON key inside symbols refuses (raw bytes).
        raw = json.dumps({"version": 1, "libraries": [_row()]}, sort_keys=True,
                         separators=(",", ":")).encode()
        dup = raw.replace(b'"intptr_example":"intptr->void"',
                          b'"intptr_example":"intptr->void","intptr_example":"uintptr->void"')
        self.assertNotEqual(dup, raw)
        with self.assertRaisesRegex(CC.CheckedCError, "duplicate JSON key"):
            CC.parse_index(dup)
if __name__ == "__main__":
    unittest.main()
