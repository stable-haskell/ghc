#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w314-06): admit T7040_c / t25150 checked-C companions.

Regression: rts:T7040 and driver:t25150 died in
checked_c_companion.binding_for_libraries with 'checked-C supplied .c is
not a manifest-declared companion' because nix/pixel-c-companions.nix
rawLibraries declared only the original eight fixtures.  Positive (+):
the two integral void->void fixtures (T7040_c.c/.h, t25150 dir/a.c, exact
pinned sha256) are declared and bind.  Negative (-): the four fixtures
whose signatures fall outside the strict integral grammar stay refused
fail-closed -- T10904lib.c (int* params, two symbols), T16514_c.c
(double params, multi-symbol + callback), T25252_c.c (<Rts.h> Stg*
pointer, uint64 return; INV-FFI-003), hs_try_putmvar002_c.c
(HsStablePtr pointer params, four symbols) -- plus tampered sources.
"""
from __future__ import annotations
import hashlib, importlib.util, json, os, re, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
def _load(name, rel):
    s = importlib.util.spec_from_file_location(name, ROOT / rel)
    m = importlib.util.module_from_spec(s); s.loader.exec_module(m); return m
CC = _load("w314_checked_c", "scripts/checked_c_companion.py")
NIX = (ROOT / "nix/pixel-c-companions.nix").read_text()
# Exact pinned bytes (ghc-src 2c2ebfa) for the two admitted fixtures.
T7040_C = b'#include <stdio.h>\n#include "T7040_c.h"\n\nint x = 0;\n\nvoid printx() {\n  printf("x: %d\\n", x);\n  x = 1;\n  printf("x: %d\\n", x);\n}\n\n'
T7040_H = b'void printx();\n\n'
A_C = b'// dir/Aux.c\n#include <stdio.h>\nvoid hello() {\n   printf("hi");\n}\n'
def _sha(b): return hashlib.sha256(b).hexdigest()
ADMITTED = {  # imageStem -> (dir, {source: bytes}, {symbol: signature})
    "T7040_c": ("testsuite/tests/rts", {"T7040_c.c": T7040_C, "T7040_c.h": T7040_H},
                {"printx": "void->void"}),
    "t25150_c": ("testsuite/tests/driver/t25150/dir", {"a.c": A_C},
                 {"hello": "void->void"}),
}
REFUSED = ["T10904lib.c", "T16514_c.c", "T25252_c.c", "hs_try_putmvar002_c.c"]
def _entry(stem):
    """One rawLibraries row parsed from the nix allowlist text."""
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
class AdmissionTest(unittest.TestCase):
    def setUp(self): self._cwd = os.getcwd()
    def tearDown(self): os.chdir(self._cwd)
    def test_regression_rows_declared_with_exact_pinned_hashes(self):
        # Failing-before condition: neither stem existed in rawLibraries.
        for stem, (direc, files, symbols) in ADMITTED.items():
            with self.subTest(stem=stem):
                got_dir, got_src, got_sym = _entry(stem)
                self.assertEqual(got_dir, direc)
                self.assertEqual(got_src, {n: _sha(b) for n, b in files.items()})
                self.assertEqual(got_sym, symbols)
                for sig in symbols.values():
                    self.assertEqual(CC.validate_signature(sig), sig)
    def test_regression_binding_refused_before_and_admitted_now(self):
        old, _ = _libraries(["T22012_c"])  # pre-fix allowlist shape
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path("T7040_c.c").write_bytes(T7040_C); Path("T7040_c.h").write_bytes(T7040_H)
            with self.assertRaisesRegex(CC.CheckedCError, "not a manifest-declared"):
                CC.binding_for_libraries(old, "T7040_c.c")
    def test_positive_admitted_fixtures_bind(self):
        libs, digests = _libraries(list(ADMITTED))
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            for files in ADMITTED.values():
                for name, body in files[1].items():
                    Path(name).write_bytes(body)
            for stem, (_, files, symbols) in ADMITTED.items():
                (sym, sig), = symbols.items()
                c_name = next(n for n in files if n.endswith(".c"))
                self.assertEqual(CC.binding_for_libraries(libs, c_name),
                                 "%s:%s:%s" % (digests[stem], sym, sig))
    def test_negative_out_of_grammar_fixtures_stay_refused(self):
        libs, _ = _libraries(list(ADMITTED))
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            for name in REFUSED:
                Path(name).write_bytes(b"/* upstream fixture */\n")
                with self.subTest(name=name), self.assertRaisesRegex(
                        CC.CheckedCError, "not a manifest-declared"):
                    CC.binding_for_libraries(libs, name)
    def test_negative_tampered_source_refuses(self):
        libs, _ = _libraries(["T7040_c"])
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path("T7040_c.c").write_bytes(T7040_C.replace(b"printx", b"printy"))
            Path("T7040_c.h").write_bytes(T7040_H)
            with self.assertRaisesRegex(CC.CheckedCError, "matches 0 approved"):
                CC.binding_for_libraries(libs, "T7040_c.c")
    def test_positive_full_allowlist_still_canonical_and_unambiguous(self):
        stems = re.findall(r'imageStem = "([^"]+)"', NIX)
        self.assertEqual(len(stems), 19)  # original eight + two w314 + w78 T18527 + w116 T16650a + unlifted offset + T16650b/c/d identity + w275 T1288 + T11983 + ffi018
        libs, _ = _libraries(stems)  # parse_index refuses dup .c/sha/image
        self.assertEqual(len(libs), 19)
if __name__ == "__main__":
    unittest.main()
