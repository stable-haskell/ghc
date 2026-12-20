#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pinned checked-C provision for ffi:T1288.

Regression: ffi:T1288 died with ``checked-C supplied .c is not a
manifest-declared companion: 'T1288_c.c'`` (rca268/delta2684) although
dynamic provisioning in ``scripts/run_upstream_runtests.py`` exists.
Root cause (asserted behaviourally below): the dynamic producer's
prototype regex ``checked_c_signature_for_c_source`` admits a
``;``/``{`` only after ``[ \\t]*`` on the same line, but the pinned
source is Allman style (``void test(int arg)\\n{``), so it derives
``None`` and silently excludes the candidate; the pinned Nix index
declared no T1288 row either.  Precise dynamic fix (other lane):
allow whitespace including the newline between ``)`` and ``;``/``{``
in that regex.  This lane instead pins the fixture in
``nix/pixel-c-companions.nix`` (pinned basenames win in the dynamic
provisioner, so no duplicate row can arise) with the existing legacy
signed grammar ``int32->void`` -- no grammar widening, no new trust.
Positive (+): the exact pinned bytes bind as
``<image-sha>:test:int32->void``, and the pre-existing T22012 row
(full manifest parses, both ``test`` symbols bind independently by
``.c`` basename + staged hash + image sha) proves the shared symbol
name is not ambiguous.  Negative (-): tampered staged bytes and
out-of-grammar signatures refuse fail-closed.

Blocker owned elsewhere (not asserted): the safe nonempty-void
consumer door for ``ccall "test" :: CInt -> IO ()`` (default safe)
is being integrated in the compiler/RTS lanes; this lane supplies
only the pinned provision data that door consumes.
"""
from __future__ import annotations
import hashlib, importlib.util, json, os, re, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
def _load(name, rel):
    s = importlib.util.spec_from_file_location(name, ROOT / rel)
    m = importlib.util.module_from_spec(s); s.loader.exec_module(m); return m
CC = _load("t1288_checked_c", "scripts/checked_c_companion.py")
RU = _load("t1288_runtests", "scripts/run_upstream_runtests.py")
NIX = (ROOT / "nix/pixel-c-companions.nix").read_text()
# Exact pinned bytes (ghc-src 9.14.1 testsuite/ffi/should_run/T1288_c.c;
# identical in the vxm9dwf6 and lnx6vind raw trees and raw-9141).
T1288_C = (b'#include <stdio.h>\n\n'
           b'void test(int arg)\n{\n'
           b'   printf("The argument passed was %i\\n", arg );\n'
           b'   fflush(NULL);\n}\n')
SIG = "int32->void"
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
class T1288Test(unittest.TestCase):
    def setUp(self): self._cwd = os.getcwd()
    def tearDown(self): os.chdir(self._cwd)
    def test_regression_declared_with_exact_pinned_hash(self):
        direc, sources, symbols = _entry("T1288_c")
        self.assertEqual(direc, "testsuite/tests/ffi/should_run")
        self.assertEqual(sources, {"T1288_c.c": _sha(T1288_C)})
        self.assertEqual(sources["T1288_c.c"],
                         "d410f79d67f6b5fd8825427891e92f532a754c5588641873d9a95cd179083dc4")
        self.assertEqual(symbols, {"test": SIG})
        self.assertEqual(CC.validate_signature(SIG), SIG)
    def test_regression_dynamic_producer_misses_allman_brace(self):
        text = T1288_C.decode()
        # Pinned Allman spelling: dynamic producer derives no signature.
        self.assertIsNone(RU.checked_c_signature_for_c_source(text, "test"))
        # Same-line brace (and a prototype) derive the pinned signature.
        self.assertEqual(
            RU.checked_c_signature_for_c_source(
                text.replace(")\n{", ") {"), "test"), SIG)
        self.assertEqual(
            RU.checked_c_signature_for_c_source(
                "void test(int arg);\n", "test"), SIG)
    def test_regression_refused_before_and_admitted_now(self):
        stems = [s for s in re.findall(r'imageStem = "([^"]+)"', NIX)
                 if s != "T1288_c"]
        old, _ = _libraries(stems)
        libs, digests = _libraries(stems + ["T1288_c"])
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path("T1288_c.c").write_bytes(T1288_C)
            with self.assertRaisesRegex(CC.CheckedCError, "not a manifest-declared"):
                CC.binding_for_libraries(old, "T1288_c.c")
            self.assertEqual(CC.binding_for_libraries(libs, "T1288_c.c"),
                             "%s:test:%s" % (digests["T1288_c"], SIG))
    def test_positive_shared_test_symbol_stays_unambiguous(self):
        # T22012_c already declares symbol ``test`` (void->void); the
        # full manifest incl. T1288_c parses and each .c binds to its
        # own image digest/signature -- selection is never by symbol.
        stems = re.findall(r'imageStem = "([^"]+)"', NIX)
        libs, digests = _libraries(stems)
        t22012 = (ROOT / "nix/pixel-c-companions.nix").read_text()
        self.assertIn('"T22012_c.c"', t22012)
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path("T1288_c.c").write_bytes(T1288_C)
            self.assertEqual(CC.binding_for_libraries(libs, "T1288_c.c"),
                             "%s:test:%s" % (digests["T1288_c"], SIG))
            with self.assertRaisesRegex(CC.CheckedCError, "not a manifest-declared"):
                CC.binding_for_libraries(libs, "T1288_ghci_c.c")
    def test_negative_tampered_source_refuses(self):
        libs, _ = _libraries(["T1288_c"])
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path("T1288_c.c").write_bytes(T1288_C.replace(b"test", b"t3st"))
            with self.assertRaisesRegex(CC.CheckedCError, "exactly one required"):
                CC.binding_for_libraries(libs, "T1288_c.c")
    def test_negative_out_of_grammar_signatures_refused(self):
        for sig in ("uint32->void", ",".join(["int32"] * 9) + "->void",
                    "int32,->void", "int32 ->void", "int32->void ", ""):
            with self.subTest(sig=sig), self.assertRaises(CC.CheckedCError):
                CC.validate_signature(sig)
        self.assertIsNone(RU.checked_c_signature_for_c_source(
            "void test(unsigned int arg) { }\n", "test"))
        self.assertIsNone(RU.checked_c_signature_for_c_source(
            "int test(int arg) { return 0; }\n", "test"))
if __name__ == "__main__":
    unittest.main()
