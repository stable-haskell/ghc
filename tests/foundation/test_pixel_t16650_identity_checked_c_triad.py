#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: checked-C anonymous pointer-identity companions.

Regression: ffi:T16650b/c/d each died in the checked-C lane with
'checked-C supplied .c is not a manifest-declared companion:
T16650<b|c|d>_c.c' (rca183) because nix/pixel-c-companions.nix
declared none of the three sources and both signature grammars
refused the pinned C shape ``uint8_t
is_doubleton_homogenous(void **arr)`` (``arr[0] == arr[1]``).
Positive (+): the three exact pinned sources are declared
hash-pinned under the sole exact signature ``void**->uint8`` and
bind through the real Python validator; the full sixteen-library
allowlist parses canonically.  Negative (-): every other pointer
spelling (``void*``, ``void***``, ``uint8**``, ``void**`` at any
other arity/position/result), tampered or cross-paired staged
sources, and a manifest carrying a ``void***`` entry all refuse.
T16650c_c.c and T16650d_c.c are byte-identical pinned sources
(same hash under distinct basenames/stems); T16650b_c.c differs.

Scope note: this lane owns only the Python/Nix producer+validator
side.  Producer admission grants no consumer permission: a
consumer door may feed the pinned C only private anonymous
identity tokens in a call-confined segment (never a real heap
reference or invented raw guest address), synchronously and
read-only, with the array rooted for exactly the call; fail-closed
consumers without such a door refuse this shape outright.
"""
from __future__ import annotations
import hashlib, importlib.util, json, os, re, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
def _load(name, rel):
    s = importlib.util.spec_from_file_location(name, ROOT / rel)
    m = importlib.util.module_from_spec(s); s.loader.exec_module(m); return m
CC = _load("t16650id_checked_c", "scripts/checked_c_companion.py")
NIX = (ROOT / "nix/pixel-c-companions.nix").read_text()
# Exact pinned bytes (ghc-src 9.14.1 testsuite/tests/ffi/should_run).
B_C = (b'#include <stdint.h>\n\n'
       b'// Check to see if the first two elements in the array are\n'
       b'// the same pointer. Technically, GHC only promises that this is\n'
       b'// deterministic for arrays of unlifted identity-supporting\n'
       b'// types (MutableByteArray#, TVar#, MutVar#, etc.). However,\n'
       b'// in the tests, we assume that even for types that do not\n'
       b'// support identity (all lifted types, ByteArray#, Array#, etc.),\n'
       b'// GHC initializes every element in an array to the same pointer\n'
       b'// with newArray#. This is the GHC\'s actual behavior, and if\n'
       b'// newArray# stopped behaving this way, even if it wouldn\'t\n'
       b'// be a semantic bug, it would be a performance bug. Consequently,\n'
       b'// we assume this behavior in tests T16650c and T16650d.\n'
       b'uint8_t is_doubleton_homogenous (void **arr) {\n'
       b'  return (arr[0] == arr[1]);\n}\n\n')
CD_C = (b'#include <stdint.h>\n\n'
        b'// See T16650b_c.c for commentary.\n'
        b'uint8_t is_doubleton_homogenous (void **arr) {\n'
        b'  return (arr[0] == arr[1]);\n}\n\n')
SIG = "void**->uint8"
SYM = "is_doubleton_homogenous"
CASES = (("T16650b_c", "T16650b_c.c", B_C),
         ("T16650c_c", "T16650c_c.c", CD_C),
         ("T16650d_c", "T16650d_c.c", CD_C))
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
class T16650IdentityTest(unittest.TestCase):
    def setUp(self): self._cwd = os.getcwd()
    def tearDown(self): os.chdir(self._cwd)
    def test_regression_declared_with_exact_pinned_hashes(self):
        # c/d share pinned bytes (same declared hash); b differs.
        self.assertEqual(list(_entry("T16650c_c")[1].values()),
                         list(_entry("T16650d_c")[1].values()))
        self.assertNotEqual(_sha(B_C), _sha(CD_C))
        for stem, name, data in CASES:
            with self.subTest(stem=stem):
                direc, sources, symbols = _entry(stem)
                self.assertEqual(direc, "testsuite/tests/ffi/should_run")
                self.assertEqual(sources, {name: _sha(data)})
                self.assertEqual(symbols, {SYM: SIG})
        self.assertEqual(CC.validate_signature(SIG), SIG)
        self.assertIn('pinnedIdentitySig = "void**->uint8"', NIX)
        self.assertIn('"void**" = "void **"', NIX)
        self.assertIn('"void**" = 8', NIX)
        self.assertIn("checkedPinnedIdentityCases (checkedPinnedPointerCases rawLibraries)", NIX)
    def test_regression_refused_before_and_admitted_now(self):
        # Pre-fix allowlist shape: every declared stem except the three.
        new = {s for s, _, _ in CASES}
        stems = [s for s in re.findall(r'imageStem = "([^"]+)"', NIX) if s not in new]
        old, _ = _libraries(stems)
        libs, digests = _libraries(stems + [s for s, _, _ in CASES])
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            for stem, name, data in CASES:
                Path(name).write_bytes(data)
                with self.subTest(name=name), self.assertRaisesRegex(
                        CC.CheckedCError, "not a manifest-declared"):
                    CC.binding_for_libraries(old, name)
                self.assertEqual(CC.binding_for_libraries(libs, name),
                                 "%s:%s:%s" % (digests[stem], SYM, SIG))
    def test_positive_binding_and_full_allowlist_parse(self):
        digest = "c" * 64
        self.assertEqual(CC.validate_binding("%s:%s:%s" % (digest, SYM, SIG)),
                         (digest, SYM, SIG))
        for sig in ("void->void", "uint8*->uint8", "uint8,uint8->uint8"):
            with self.subTest(sig=sig):
                self.assertEqual(CC.validate_signature(sig), sig)
        stems = re.findall(r'imageStem = "([^"]+)"', NIX)
        self.assertEqual(stems[-4:-1], ["T16650b_c", "T16650c_c", "T16650d_c"])
        libs, _ = _libraries(stems)
        self.assertEqual(len(libs), 17)
        self.assertEqual(NIX.count('"%s" = "%s"' % (SYM, SIG)), 3)
    def test_negative_pointer_spellings_refused(self):
        for sig in ("void*->uint8", "void***->uint8", "uint8**->uint8",
                    "void**->void", "void**->uint16", "void**,uint8->uint8",
                    "uint8,void**->uint8", "void**->uint8*", "void** ->uint8",
                    "void **->uint8", "void**-> uint8", "void**->uint8 ", ""):
            with self.subTest(sig=sig), self.assertRaises(CC.CheckedCError):
                CC.validate_signature(sig)
    def test_negative_tampered_and_cross_paired_sources_refuse(self):
        libs, digests = _libraries([s for s, _, _ in CASES])
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            # Tampered comparison in the staged bytes.
            Path("T16650b_c.c").write_bytes(B_C.replace(b"arr[0] == arr[1]", b"arr[0] != arr[1]"))
            with self.assertRaisesRegex(CC.CheckedCError, "matches 0 approved"):
                CC.binding_for_libraries(libs, "T16650b_c.c")
            # b bytes under the c basename (distinct pinned hash).
            Path("T16650c_c.c").write_bytes(B_C)
            with self.assertRaisesRegex(CC.CheckedCError, "matches 0 approved"):
                CC.binding_for_libraries(libs, "T16650c_c.c")
            # Undeclared sibling basename stays refused.
            Path("T16650e_c.c").write_bytes(CD_C)
            with self.assertRaisesRegex(CC.CheckedCError, "not a manifest-declared"):
                CC.binding_for_libraries(libs, "T16650e_c.c")
    def test_negative_wrong_shape_manifest_poisons_parse_index(self):
        libs, _ = _libraries(["T23034_c"])
        poisoned = [{"sources": {"T16650b_c.c": _sha(B_C)},
                     "image": "T16650b_c.dylib", "sha256": "d" * 64,
                     "symbols": {SYM: "void***->uint8"}}]
        raw = json.dumps({"version": 1, "libraries": libs + poisoned},
                         sort_keys=True, separators=(",", ":"), ensure_ascii=True).encode()
        with self.assertRaises(CC.CheckedCError):
            CC.parse_index(raw)
if __name__ == "__main__":
    unittest.main()
