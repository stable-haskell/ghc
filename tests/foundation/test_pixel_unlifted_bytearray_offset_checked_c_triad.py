#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: second pinned pointer companion, independent selection.

Regression: ffi:UnliftedNewtypesByteArrayOffset died in the checked-C
lane with 'checked-C supplied .c is not a manifest-declared
companion: UnliftedNewtypesByteArrayOffset_c.c' (px150 retry154
junit.xml) because nix/pixel-c-companions.nix declared no companion
for it and the Nix provisioning guard admitted at most one
``uint8*->uint8`` case.  Positive (+): the exact pinned upstream
UnliftedNewtypesByteArrayOffset_c.c (uint8_t head_bytearray(uint8_t
*arr), foreign import ccall unsafe through an erased unlifted
newtype) is declared hash-pinned beside T16650a_c under the same
symbol/signature, and each supplied plain .c binds independently
through the real Python validator.  Negative (-): cross-pairing the
two sources' bytes/hashes, basename laundering (path spellings,
renamed copies), tampered staged bytes, duplicate image/sha/.c-name
manifest identities, an unrelated symbol and a third
pointer case at Nix provisioning all refuse fail-closed.  The Nix
guard alone refuses a duplicated .c hash or a foreign symbol for
the pinned pointer pair; the Python index admits the same .c
content under distinct names for unrelated scalar entries (+),
each still binding only its own image digest by exact basename.

Scope: producer/validator side only (Nix allowlist + Python index).
The Haskell/Java consumers admit the same exact shape per binding
(sha:symbol:signature) selected by supplied source name; producer
admission grants no consumer permission (INV-FFI-002 door unchanged).
"""
from __future__ import annotations
import copy, hashlib, importlib.util, json, os, re, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
def _load(name, rel):
    s = importlib.util.spec_from_file_location(name, ROOT / rel)
    m = importlib.util.module_from_spec(s); s.loader.exec_module(m); return m
CC = _load("unlifted_offset_checked_c", "scripts/checked_c_companion.py")
NIX = (ROOT / "nix/pixel-c-companions.nix").read_text()
# Exact pinned bytes (ghc-src 9.14.1 testsuite/tests/ffi/should_run).
UNLIFTED_C = (b'#include <stdint.h>\n\n'
              b'uint8_t head_bytearray (uint8_t *arr) {\n'
              b'  return arr[0];\n}\n')
T16650A_C = (b'#include <stdint.h>\n\n'
             b'// Take the first element of a byte array. The array\n'
             b'// must have length >= 1.\n'
             b'uint8_t head_bytearray (uint8_t *arr) {\n'
             b'  return arr[0];\n}\n')
SIG = "uint8*->uint8"
STEM_A, STEM_U = "T16650a_c", "UnliftedNewtypesByteArrayOffset_c"
NAME_A, NAME_U = "T16650a_c.c", "UnliftedNewtypesByteArrayOffset_c.c"
def _sha(b): return hashlib.sha256(b).hexdigest()
def _entry(stem):
    seg = NIX[NIX.index('imageStem = "%s"' % stem):]
    seg = seg[:seg.index("}\n", seg.index("symbols"))]
    sources = {n: h for n, h in re.findall(r'"([\w.-]+)" = "([0-9a-f]{64})"', seg)}
    symbols = dict(re.findall(r'"(\w+)" = "([^"]+)"', seg[seg.index("symbols"):]))
    direc = re.search(r'dir = "([^"]+)"', seg).group(1)
    return direc, sources, symbols
def _row(stem, sha):
    _, sources, symbols = _entry(stem)
    return {"image": stem + ".dylib", "sha256": sha,
            "sources": sources, "symbols": symbols}
def _index(rows):
    raw = json.dumps({"version": 1, "libraries": rows}, sort_keys=True,
                     separators=(",", ":"), ensure_ascii=True).encode()
    return CC.parse_index(raw)
def _pair():
    return _index([_row(STEM_A, "a" * 64), _row(STEM_U, "b" * 64)])
_STUB_LIB = """
  lib = {
    splitString = sep: s: builtins.filter builtins.isString (builtins.split sep s);
    hasAttr = builtins.hasAttr;
    hasSuffix = suffix: s: builtins.substring (builtins.stringLength s - builtins.stringLength suffix) (builtins.stringLength suffix) s == suffix;
    filter = builtins.filter;
    length = builtins.length;
    all = pred: list: builtins.foldl' (acc: x: acc && pred x) true list;
    optional = cond: v: if cond then [ v ] else [ ];\n    unique = list: builtins.foldl' (acc: x: if builtins.elem x acc then acc else acc ++ [ x ]) [ ] list;
  };\n"""
def _nix_guard():
    start = NIX.index("  cTypes = {")
    logic = NIX[start:NIX.index("  checkedSource")]
    expr = ("let\n" + _STUB_LIB + logic + _PAIR_FN + """
  cases = %s;
  run = entries: let r = builtins.tryEval (checkedPinnedPointerCases entries);
                 in r.success;
in { valid_pair = run cases.valid_pair; unrelated = run cases.unrelated;
     dup_stem = run cases.dup_stem; dup_hash = run cases.dup_hash;
     foreign_dup_hash = run cases.foreign_dup_hash;
     three = run cases.three; two_symbols = run cases.two_symbols; }
""" % (_CASES,))
    with tempfile.TemporaryDirectory(prefix="unlifted-nix-") as td:
        path = Path(td) / "cases.nix"; path.write_text(expr)
        proc = subprocess.run(
            ["nix-instantiate", "--eval", "--strict", "--json", str(path)],
            capture_output=True, text=True, timeout=120)
    if proc.returncode != 0:
        raise AssertionError(f"nix-instantiate eval failed: {proc.stderr}")
    return json.loads(proc.stdout)
_CASES = """
    { valid_pair = [ (pair "head_bytearray" "a_c" "a_c.c" "hash-a")
                     (pair "head_bytearray" "b_c" "b_c.c" "hash-b") ];
      unrelated = [ (pair "head_bytearray" "a_c" "a_c.c" "hash-a")
                    (pair "other_head" "b_c" "b_c.c" "hash-b") ];
      dup_stem = [ (pair "head_bytearray" "a_c" "a_c.c" "hash-a")
                   (pair "head_bytearray" "a_c" "b_c.c" "hash-b") ];
      dup_hash = [ (pair "head_bytearray" "a_c" "a_c.c" "hash-a")
                   (pair "head_bytearray" "b_c" "b_c.c" "hash-a") ];
      foreign_dup_hash = [ (pair "head_bytearray" "a_c" "a_c.c" "hash-a")
                   (pair "other_head" "b_c" "b_c.c" "hash-a") ];
      three = [ (pair "head_bytearray" "a_c" "a_c.c" "hash-a")
                (pair "head_bytearray" "b_c" "b_c.c" "hash-b")
                (pair "head_bytearray" "c_c" "c_c.c" "hash-c") ];
      two_symbols = [ { imageStem = "a_c"; sources = { "a_c.c" = "hash-a"; };
                        symbols = { head_bytearray = "uint8*->uint8";
                                    other_head = "uint8*->uint8"; }; } ]; }
"""
_PAIR_FN = 'pair = sym: stem: cname: chash: { imageStem = stem; sources = { "${cname}" = chash; }; symbols = { "${sym}" = "uint8*->uint8"; }; };\n'
class UnliftedByteArrayOffsetPairTest(unittest.TestCase):
    def setUp(self): self._cwd = os.getcwd()
    def tearDown(self): os.chdir(self._cwd)
    def test_regression_declared_with_exact_pinned_hash(self):
        direc, sources, symbols = _entry(STEM_U)
        self.assertEqual(direc, "testsuite/tests/ffi/should_run")
        self.assertEqual(sources, {NAME_U: _sha(UNLIFTED_C)})
        self.assertEqual(symbols, {"head_bytearray": SIG})
        # Independently known pinned digests of both upstream files.
        self.assertEqual(_sha(UNLIFTED_C),
                         "2266b811a3538988246150692d032e7b5686f51b1c6510b753c3e6929d2d2724")
        self.assertEqual(_sha(T16650A_C),
                         "705659c70f069503442f44ec21db7563f71f5e7af7aaa3e4b604c334812807ce")
        self.assertNotEqual(_sha(UNLIFTED_C), _sha(T16650A_C))
        self.assertEqual(NIX.count('"head_bytearray" = "uint8*->uint8"'), 2)
        for needle in ('imageStem = "UnliftedNewtypesByteArrayOffset_c"',
                       '"UnliftedNewtypesByteArrayOffset_c.c" = "2266b811a3538988246150692d032e7b5686f51b1c6510b753c3e6929d2d2724"',
                       "-Wl,-soname,${entry.image}"):
            self.assertIn(needle, NIX)
    def test_regression_refused_before_and_admitted_now(self):
        # Pre-fix manifest (every stem except this one) reproduces the
        # junit failure; with the entry declared it binds.
        stems = [s for s in re.findall(r'imageStem = "([^"]+)"', NIX)
                 if s != STEM_U]
        old = _index([_row(s, "%064x" % (i + 1)) for i, s in enumerate(stems)])
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path(NAME_U).write_bytes(UNLIFTED_C)
            with self.assertRaisesRegex(CC.CheckedCError, "not a manifest-declared"):
                CC.binding_for_libraries(old, NAME_U)
            libs = _pair()
            self.assertEqual(CC.binding_for_libraries(libs, NAME_U),
                             "%s:head_bytearray:%s" % ("b" * 64, SIG))
    def test_positive_two_independent_selections(self):
        libs = _pair()
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path(NAME_A).write_bytes(T16650A_C)
            Path(NAME_U).write_bytes(UNLIFTED_C)
            # Both staged at once: each plain name selects only its own
            # entry/image digest, in either request order.
            self.assertEqual(CC.binding_for_libraries(libs, NAME_A),
                             "%s:head_bytearray:%s" % ("a" * 64, SIG))
            self.assertEqual(CC.binding_for_libraries(libs, NAME_U),
                             "%s:head_bytearray:%s" % ("b" * 64, SIG))
            self.assertEqual(CC.binding_for_libraries(libs, NAME_U),
                             "%s:head_bytearray:%s" % ("b" * 64, SIG))
            # Full allowlist still parses canonically with both cases.
            stems = re.findall(r'imageStem = "([^"]+)"', NIX)
            full = _index([_row(s, "%064x" % (i + 1)) for i, s in enumerate(stems)])
            self.assertEqual(len(full), 16)
    def test_negative_cross_paired_bytes_refuse(self):
        libs = _pair()
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            # Each source's bytes under the other's basename: the
            # staged hash never equals the declared hash for that name.
            Path(NAME_A).write_bytes(UNLIFTED_C)
            Path(NAME_U).write_bytes(T16650A_C)
            for name in (NAME_A, NAME_U):
                with self.subTest(name=name), self.assertRaisesRegex(
                        CC.CheckedCError, "matches 0 approved"):
                    CC.binding_for_libraries(libs, name)
    def test_negative_cross_paired_manifest_hashes_refuse(self):
        rows = [_row(STEM_A, "a" * 64), _row(STEM_U, "b" * 64)]
        rows[0]["sources"][NAME_A], rows[1]["sources"][NAME_U] = (
            rows[1]["sources"][NAME_U], rows[0]["sources"][NAME_A])
        libs = _index(rows)
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path(NAME_A).write_bytes(T16650A_C)
            Path(NAME_U).write_bytes(UNLIFTED_C)
            for name in (NAME_A, NAME_U):
                with self.subTest(name=name), self.assertRaisesRegex(
                        CC.CheckedCError, "matches 0 approved"):
                    CC.binding_for_libraries(libs, name)
    def test_negative_basename_laundering_refuses(self):
        libs = _pair()
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path(NAME_U).write_bytes(UNLIFTED_C)
            Path("renamed.c").write_bytes(UNLIFTED_C)
            for arg in ("./" + NAME_U, "sub/" + NAME_U, "../" + NAME_U,
                        str(Path(td) / NAME_U), "renamed.c"):
                with self.subTest(arg=arg), self.assertRaises(CC.CheckedCError):
                    CC.binding_for_libraries(libs, arg)
    def test_negative_tampered_staged_source_refuses(self):
        libs = _pair()
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path(NAME_U).write_bytes(UNLIFTED_C.replace(b"arr[0]", b"arr[1]"))
            with self.assertRaisesRegex(CC.CheckedCError, "matches 0 approved"):
                CC.binding_for_libraries(libs, NAME_U)
    def test_positive_same_content_unrelated_scalar_manifest_admitted(self):
        # Same .c content (same digest) under two distinct unrelated
        # scalar entries is legitimate in Haskell/Java and must parse:
        # distinct .c names, images, image digests, symbols and scalar
        # signatures, each binding only by its exact plain basename.
        shared = b'#include <stdint.h>\nint64_t scalar_first(int64_t x) { return x; }\n'
        digest = _sha(shared)
        rows = [{"image": "scalar_first_c.dylib", "sha256": "c" * 64,
                 "sources": {"scalar_first_c.c": digest},
                 "symbols": {"scalar_first": "int64->int64"}},
                {"image": "scalar_second_c.dylib", "sha256": "d" * 64,
                 "sources": {"scalar_second_c.c": digest},
                 "symbols": {"scalar_second": "int32->int32"}}]
        libs = _index(rows)
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path("scalar_first_c.c").write_bytes(shared)
            Path("scalar_second_c.c").write_bytes(shared)
            self.assertEqual(CC.binding_for_libraries(libs, "scalar_first_c.c"),
                             "%s:scalar_first:int64->int64" % ("c" * 64,))
            self.assertEqual(CC.binding_for_libraries(libs, "scalar_second_c.c"),
                             "%s:scalar_second:int32->int32" % ("d" * 64,))
    def test_negative_duplicate_manifest_identities_refuse(self):
        base = [_row(STEM_A, "a" * 64), _row(STEM_U, "b" * 64)]
        variants = []
        dup = copy.deepcopy(base)
        dup[1]["image"] = dup[0]["image"]; variants.append(dup)          # image
        dup = copy.deepcopy(base)
        dup[1]["sha256"] = dup[0]["sha256"]; variants.append(dup)        # image sha
        dup = copy.deepcopy(base)
        dup[1]["sources"] = {NAME_A: _sha(UNLIFTED_C)}; variants.append(dup)  # .c name
        dup = copy.deepcopy(base)
        dup.append(copy.deepcopy(base[1])); variants.append(dup)         # whole entry twice
        for i, rows in enumerate(variants):
            with self.subTest(variant=i), self.assertRaisesRegex(
                    CC.CheckedCError, "unambiguous"):
                _index(rows)
    @unittest.skipUnless(shutil.which("nix-instantiate"), "nix-instantiate unavailable")
    def test_negative_nix_guard_unrelated_duplicate_third_refuse(self):
        out = _nix_guard()
        self.assertTrue(out["valid_pair"])
        for key in ("unrelated", "dup_stem", "dup_hash", "foreign_dup_hash", "three", "two_symbols"):
            with self.subTest(case=key):
                self.assertFalse(out[key])
if __name__ == "__main__":
    unittest.main()
