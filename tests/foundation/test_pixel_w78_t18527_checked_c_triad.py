#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w78): checked-C support for the T18527 ABI.

Regression: codeGen:T18527 died in the checked-C lane with
'checked-C supplied .c is not a manifest-declared companion:
T18527FFI.c' (wave54 fail.json) because (a) nix/pixel-c-companions.nix
declared no T18527FFI companion and (b) the value-result grammar
admitted only int8/int16/int32/uint8/uint16/uint32 lanes, so the
fixture's general mixed-width shape int64,uint32,int64,int64->int64
(Int64 -> Word32 -> Int64 -> Int64 -> IO Int64) refused at every
descriptor lane even had it been declared.  Positive (+): the exact
pinned upstream T18527FFI.c is declared hash-pinned and binds, and
general equivalent int64-lane value signatures (1..10 params, any
draw from int8/int16/int32/int64/uint8/uint16/uint32, result from the
same seven) validate.  Negative (-): uint64 lanes, 11 parameters,
unsigned->void, void mixed into a value shape, spaced arrows and
tampered staged sources all refuse fail-closed; the legacy void
grammar and the void-result door are unchanged.

Blocker note (not asserted here): the production archive lowering in
native-hs/mstg/JvmProductionLower.hs (parseCheckedCBinding /
checkedCValueLanes, deliberately outside this lane's edit scope)
still refuses int64 value lanes, so a Pixel run of T18527 remains
blocked at that lane until its owner widens the same seven-token set
there; every lane owned here (Nix companion/probe, Python descriptor,
Haskell driver validator, Java RTS value door) accepts it.
"""
from __future__ import annotations
import hashlib, importlib.util, json, os, re, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
def _load(name, rel):
    s = importlib.util.spec_from_file_location(name, ROOT / rel)
    m = importlib.util.module_from_spec(s); s.loader.exec_module(m); return m
CC = _load("w78_checked_c", "scripts/checked_c_companion.py")
NIX = (ROOT / "nix/pixel-c-companions.nix").read_text()
# Exact pinned bytes (ghc-src 9.14.1 testsuite/codeGen/should_run).
T18527_C = (b'#include <stdio.h>\n#include <stdint.h>\n\n'
            b'int64_t func(int64_t a, uint32_t b, int64_t c, int64_t d) {\n'
            b'    printf("ffi call");\n'
            b'    if (a == 1) {\n'
            b'        printf(" with corrupted convention\\n");\n'
            b'    }\n'
            b'    else {\n'
            b'        printf("\\n");\n'
            b'    }\n'
            b'    return 0;\n}\n\n')
SIG = "int64,uint32,int64,int64->int64"
def _sha(b): return hashlib.sha256(b).hexdigest()
def _entry(stem):
    seg = NIX[NIX.index('imageStem = "%s"' % stem):]
    seg = seg[:seg.index("}\n", seg.index("symbols"))]
    sources = {n: h for n, h in re.findall(r'"([\w.-]+)" = "([0-9a-f]{64})"', seg)}
    symbols = dict(re.findall(r'"(\w+)" = "([^"]+)"', seg[seg.index("symbols"):]))
    direc = re.search(r'dir = "([^"]+)"', seg).group(1)
    return direc, sources, symbols
def _libraries(stems):
    libs, digests = [], {}
    for stem in stems:
        _, sources, symbols = _entry(stem)
        digests[stem] = "%064x" % (len(libs) + 1)
        libs.append({"image": stem + ".dylib", "sha256": digests[stem],
                     "sources": sources, "symbols": symbols})
    raw = json.dumps({"version": 1, "libraries": libs}, sort_keys=True,
                     separators=(",", ":"), ensure_ascii=True).encode()
    return CC.parse_index(raw), digests
class T18527Test(unittest.TestCase):
    def setUp(self): self._cwd = os.getcwd()
    def tearDown(self): os.chdir(self._cwd)
    def test_regression_declared_with_exact_pinned_hash(self):
        direc, sources, symbols = _entry("T18527FFI_c")
        self.assertEqual(direc, "testsuite/tests/codeGen/should_run")
        self.assertEqual(sources, {"T18527FFI.c": _sha(T18527_C)})
        self.assertEqual(symbols, {"func": SIG})
        self.assertEqual(CC.validate_signature(SIG), SIG)
        # The Nix stdint probe tables carry the int64 lane (width 8).
        self.assertIn('int64 = "int64_t"', NIX)
        self.assertIn("int64 = 8", NIX)
    def test_regression_refused_before_and_admitted_now(self):
        # Pre-fix allowlist shape: every declared stem except T18527FFI_c.
        stems = [s for s in re.findall(r'imageStem = "([^"]+)"', NIX)
                 if s != "T18527FFI_c"]
        old, _ = _libraries(stems)
        libs, digests = _libraries(stems + ["T18527FFI_c"])
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path("T18527FFI.c").write_bytes(T18527_C)
            with self.assertRaisesRegex(CC.CheckedCError, "not a manifest-declared"):
                CC.binding_for_libraries(old, "T18527FFI.c")
            self.assertEqual(CC.binding_for_libraries(libs, "T18527FFI.c"),
                             "%s:func:%s" % (digests["T18527FFI_c"], SIG))
    def test_positive_general_equivalent_signatures_validate(self):
        for sig in ("void->int64", "int64->int64", "int64->uint32", "uint8->int64",
                    "int8,int64->uint32", "uint32,int64->int64",
                    ",".join(["int64"] * 10) + "->int64",
                    "int64,int64,int64->int64"):
            with self.subTest(sig=sig):
                self.assertEqual(CC.validate_signature(sig), sig)
                digest = "a" * 64
                self.assertEqual(CC.validate_binding("%s:func:%s" % (digest, sig)),
                                 (digest, "func", sig))
        # Legacy void grammar unchanged, incl. its int64 lane.
        for sig in ("void->void", "int64,int32->void"):
            self.assertEqual(CC.validate_signature(sig), sig)
    def test_negative_out_of_grammar_shapes_refused(self):
        for sig in ("uint64->int64", "int64->uint64", "uint64->uint64",
                    ",".join(["int64"] * 11) + "->int64",
                    "uint32->void", "void->int32", "void->uint64", "void,void->int64",
                    "->int64", "int64,void->int64",
                    "int64, uint32->int64", "int64 ->int64", ""):
            with self.subTest(sig=sig), self.assertRaises(CC.CheckedCError):
                CC.validate_signature(sig)
    def test_negative_tampered_source_refuses(self):
        libs, _ = _libraries(["T18527FFI_c"])
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path("T18527FFI.c").write_bytes(T18527_C.replace(b"func", b"funk"))
            with self.assertRaisesRegex(CC.CheckedCError, "matches 0 approved"):
                CC.binding_for_libraries(libs, "T18527FFI.c")
if __name__ == "__main__":
    unittest.main()
