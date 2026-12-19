#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w116): checked-C pinned pointer shape for T16650a.

Regression: ffi:T16650a died in the checked-C lane with
'checked-C supplied .c is not a manifest-declared companion:
T16650a_c.c' (wave54 fail.json) because (a) nix/pixel-c-companions.nix
declared no T16650a companion and (b) both signature grammars admitted
only integral/void tokens, so the fixture's exact shape
``uint8_t head_bytearray(uint8_t *arr)`` (foreign import ccall unsafe
"head_bytearray" :: MutableByteArray# RealWorld -> IO Word8) refused
even had it been declared.  Positive (+): the exact pinned upstream
T16650a_c.c is declared hash-pinned under the sole exact pointer
signature ``uint8*->uint8`` and binds through the real Python
validator, and the full sixteen-library allowlist still parses
canonically.  Negative (-): every other pointer spelling (``void***``,
bare ``addr``, ``uint8*`` at any other arity/position/result, other
pointees), a never-declared sibling basename, a manifest carrying
a ``void***`` entry (poisons parse_index fail-closed), and tampered
staged sources all refuse.  The exact ``void**->uint8`` shape is
admitted separately by its own triad
(test_pixel_t16650_identity_checked_c_triad.py).
The sibling UnliftedNewtypesByteArrayOffset_c.c is declared as the
second pinned case of the same shape by its own triad
(test_pixel_unlifted_bytearray_offset_checked_c_triad.py).

Scope note: this lane owns only the Python/Nix producer+validator
side.  The Haskell lowering and Java RTS lanes admit the same exact
shape through the synchronous ByteArray door (ccall unsafe,
argument proved rep ``unlifted`` typed ByteArray, payload pinned
exactly for the call, INV-FFI-002); no closure, callback or
lifted-element carrier is admitted here, and producer admission
grants no consumer permission.

Contract note (creview126 #4/#5): signature admission in Python,
Haskell and Nix ``checkedSig`` is shape-only over provisioned data
-- no fixture or symbol name is matched, so a synthetic second
pointer entry with distinct stem/symbol/source validates in the
Python lane by design and still refuses on tampered bytes.  The
two pinned pointer cases are instead enforced name-free at Nix
provisioning time over the allowlist data
(``checkedPinnedPointerCases``): at most two cases, exactly one
such symbol per entry, and a pair must have distinct stems, .c
names and .c hashes while naming the same symbol; a third case,
two symbols in one entry, an unrelated symbol or a duplicated
identity refuses at eval time whatever they are called.
"""
from __future__ import annotations
import hashlib, importlib.util, json, os, re, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
def _load(name, rel):
    s = importlib.util.spec_from_file_location(name, ROOT / rel)
    m = importlib.util.module_from_spec(s); s.loader.exec_module(m); return m
CC = _load("w116_checked_c", "scripts/checked_c_companion.py")
NIX = (ROOT / "nix/pixel-c-companions.nix").read_text()
# Exact pinned bytes (ghc-src 9.14.1 testsuite/tests/ffi/should_run).
T16650A_C = (b'#include <stdint.h>\n\n'
             b'// Take the first element of a byte array. The array\n'
             b'// must have length >= 1.\n'
             b'uint8_t head_bytearray (uint8_t *arr) {\n'
             b'  return arr[0];\n}\n')
SIG = "uint8*->uint8"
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
# Synthetic second pointer case (distinct stem/symbol/source from
# every provisioned entry): proves validator admission is driven by
# provisioned data + exact shape/bytes, never by name matching.
SYNTH_C = (b'#include <stdint.h>\n'
           b'uint8_t synthetic_head (uint8_t *arr) {\n'
           b'  return arr[0];\n}\n')
def _synthetic_library():
    return {"image": "synthetic_ptr_c.dylib", "sha256": "e" * 64,
            "sources": {"synthetic_ptr_c.c": _sha(SYNTH_C)},
            "symbols": {"synthetic_head": SIG}}
def _synthetic_index(libraries):
    raw = json.dumps({"version": 1, "libraries": libraries}, sort_keys=True,
                     separators=(",", ":"), ensure_ascii=True).encode()
    return CC.parse_index(raw)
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
def _nix_pointer_case_counts():
    # Pure eval of the extracted Nix logic block (no derivation
    # build, no C compiler): count + guard over synthetic entries.
    start = NIX.index("  cTypes = {")
    logic = NIX[start:NIX.index("  checkedSource")]
    expr = ("let\n" + _STUB_LIB + logic + """
  pair = sym: stem: cname: chash: { imageStem = stem;
    sources = { "${cname}" = chash; }; symbols = { "${sym}" = "uint8*->uint8"; }; };
  cases = {
    none = [ { symbols = { f = "int64->int64"; }; } ];
    one = [ { symbols = { synthetic_head = "uint8*->uint8"; }; } ];
    valid_pair = [ (pair "head_bytearray" "a_c" "a_c.c" "hash-a")
                   (pair "head_bytearray" "b_c" "b_c.c" "hash-b") ];
    two_entries = [ (pair "synthetic_head" "a_c" "a_c.c" "hash-a")
                    (pair "other_head" "b_c" "b_c.c" "hash-b") ];
    dup_pair = [ (pair "head_bytearray" "a_c" "a_c.c" "hash-a")
                 (pair "head_bytearray" "a_c" "a_c.c" "hash-a") ];
    three = [ (pair "head_bytearray" "a_c" "a_c.c" "hash-a")
              (pair "head_bytearray" "b_c" "b_c.c" "hash-b")
              (pair "head_bytearray" "c_c" "c_c.c" "hash-c") ];
    two_symbols = [ { symbols = { a = "uint8*->uint8"; b = "uint8*->uint8"; }; } ];
  };
  run = name: let r = builtins.tryEval (checkedPinnedPointerCases cases.${name});
              in { success = r.success;
                   length = if r.success then builtins.length r.value else 0; };
in { none = run "none"; one = run "one"; valid_pair = run "valid_pair";
     two_entries = run "two_entries"; dup_pair = run "dup_pair";
     three = run "three"; two_symbols = run "two_symbols";
     count_none = pinnedPointerCaseCount cases.none;
     count_one = pinnedPointerCaseCount cases.one;
     count_two = pinnedPointerCaseCount cases.two_entries; }
""")
    with tempfile.TemporaryDirectory(prefix="w116-nix-") as td:
        path = Path(td) / "cases.nix"
        path.write_text(expr)
        proc = subprocess.run(
            ["nix-instantiate", "--eval", "--strict", "--json", str(path)],
            capture_output=True, text=True, timeout=120)
    if proc.returncode != 0:
        raise AssertionError(f"nix-instantiate eval failed: {proc.stderr}")
    return json.loads(proc.stdout)
class T16650aPointerTest(unittest.TestCase):
    def setUp(self): self._cwd = os.getcwd()
    def tearDown(self): os.chdir(self._cwd)
    def test_regression_declared_with_exact_pinned_hash(self):
        direc, sources, symbols = _entry("T16650a_c")
        self.assertEqual(direc, "testsuite/tests/ffi/should_run")
        self.assertEqual(sources, {"T16650a_c.c": _sha(T16650A_C)})
        self.assertEqual(symbols, {"head_bytearray": SIG})
        self.assertEqual(CC.validate_signature(SIG), SIG)
        # The Nix probe spells the token exactly (uint8_t *, LP64
        # pointer width) and checkedSig admits it as exact string.
        self.assertIn('pinnedPointerSig = "uint8*->uint8"', NIX)
        self.assertIn('"uint8*" = "uint8_t *"', NIX)
        self.assertIn('"uint8*" = 8', NIX)
    def test_regression_refused_before_and_admitted_now(self):
        # Pre-fix allowlist shape: every declared stem except T16650a_c.
        stems = [s for s in re.findall(r'imageStem = "([^"]+)"', NIX)
                 if s != "T16650a_c"]
        old, _ = _libraries(stems)
        libs, digests = _libraries(stems + ["T16650a_c"])
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path("T16650a_c.c").write_bytes(T16650A_C)
            with self.assertRaisesRegex(CC.CheckedCError, "not a manifest-declared"):
                CC.binding_for_libraries(old, "T16650a_c.c")
            self.assertEqual(CC.binding_for_libraries(libs, "T16650a_c.c"),
                             "%s:head_bytearray:%s" % (digests["T16650a_c"], SIG))
    def test_positive_binding_and_full_allowlist_parse(self):
        digest = "b" * 64
        self.assertEqual(CC.validate_binding("%s:head_bytearray:%s" % (digest, SIG)),
                         (digest, "head_bytearray", SIG))
        # Legacy and value grammars unchanged.
        for sig in ("void->void", "int64,int32->void",
                    "uint8,uint8->uint8", "int64->int64"):
            with self.subTest(sig=sig):
                self.assertEqual(CC.validate_signature(sig), sig)
        stems = re.findall(r'imageStem = "([^"]+)"', NIX)
        self.assertEqual(stems[-5:-3], ["T16650a_c", "UnliftedNewtypesByteArrayOffset_c"])
        libs, _ = _libraries(stems)
        self.assertEqual(len(libs), 16)
    def test_negative_pointer_spellings_refused(self):
        # void**->uint8 is now admitted only as its own exact pinned
        # shape (see test_pixel_t16650_identity_checked_c_triad.py);
        # every other pointer spelling still refuses here.
        for sig in ("void***->uint8", "addr->uint8", "uint8*->void",
                    "uint8*->uint16", "uint8*->int8", "uint16*->uint16",
                    "int8*->int8", "uint8**->uint8", "uint8*,uint8->uint8",
                    "uint8,uint8*->uint8", "uint8->uint8*",
                    "uint8* ->uint8", "uint8*-> uint8", "uint8 *->uint8",
                    "uint8*->uint8 ", ""):
            with self.subTest(sig=sig), self.assertRaises(CC.CheckedCError):
                CC.validate_signature(sig)
    def test_negative_sibling_fixtures_stay_undeclared(self):
        libs, _ = _libraries(re.findall(r'imageStem = "([^"]+)"', NIX))
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            # A never-declared sibling basename stays undeclared; the
            # void** fixtures are declared by their own triad (see
            # module doc) and the erased-newtype sibling by its own.
            for name in ("T16650e_c.c",):
                Path(name).write_bytes(T16650A_C)
                with self.subTest(name=name), self.assertRaisesRegex(
                        CC.CheckedCError, "not a manifest-declared"):
                    CC.binding_for_libraries(libs, name)
    def test_negative_voidstar_manifest_poisons_parse_index(self):
        # A hypothetical void*** entry must refuse the whole manifest
        # fail-closed (parse_index validates every signature), never
        # silently pass the other libraries through.  (The exact
        # void**->uint8 shape itself is admitted as its own pinned
        # shape; only this neighbouring spelling poisons.)
        libs, digests = _libraries(["T23034_c"])
        poisoned = [{"sources": {"T16650b_c.c": "c" * 64},
                     "image": "T16650b_c.dylib",
                     "sha256": "d" * 64,
                     "symbols": {"is_doubleton_homogenous": "void***->uint8"}}]
        raw = json.dumps({"version": 1, "libraries": libs + poisoned},
                         sort_keys=True, separators=(",", ":"),
                         ensure_ascii=True).encode()
        with self.assertRaises(CC.CheckedCError):
            CC.parse_index(raw)
    def test_negative_tampered_source_refuses(self):
        libs, _ = _libraries(["T16650a_c"])
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path("T16650a_c.c").write_bytes(T16650A_C.replace(b"arr[0]", b"arr[1]"))
            with self.assertRaisesRegex(CC.CheckedCError, "matches 0 approved"):
                CC.binding_for_libraries(libs, "T16650a_c.c")
    def test_positive_synthetic_pointer_entry_is_data_driven(self):
        # creview126 #4 contract: the Python validator matches no
        # fixture/symbol name.  A synthetic entry carrying the exact
        # pinned shape with its own hash-pinned source validates and
        # binds purely from provisioned data; admission here is not
        # end-to-end permission (Nix provisioning and the Haskell/
        # Java consumers gate consumption separately).
        libs = _synthetic_index([_synthetic_library()])
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path("synthetic_ptr_c.c").write_bytes(SYNTH_C)
            self.assertEqual(
                CC.binding_for_libraries(libs, "synthetic_ptr_c.c"),
                "%s:synthetic_head:%s" % ("e" * 64, SIG))
    def test_negative_synthetic_pointer_entry_tampered_bytes_refuse(self):
        # Exact byte-index verification, not the name, gates the
        # synthetic case: bytes that do not hash to the declared
        # source digest refuse fail-closed.
        libs = _synthetic_index([_synthetic_library()])
        with tempfile.TemporaryDirectory() as td:
            os.chdir(td)
            Path("synthetic_ptr_c.c").write_bytes(
                SYNTH_C.replace(b"arr[0]", b"arr[1]"))
            with self.assertRaisesRegex(CC.CheckedCError, "matches 0 approved"):
                CC.binding_for_libraries(libs, "synthetic_ptr_c.c")
    @unittest.skipUnless(shutil.which("nix-instantiate"), "nix-instantiate unavailable")
    def test_regression_second_pointer_case_refuses_at_nix_provisioning(self):
        # creview126 #4 regression, as extended for the second pinned
        # case: at Nix provisioning the exact pinned shape is
        # counted over allowlist data name-free -- zero/one cases and
        # one valid independently-selectable pair pass, while an
        # unrelated-symbol pair, a duplicated identity, a third case
        # and two symbols in one entry throw whatever they are called.
        out = _nix_pointer_case_counts()
        self.assertEqual(out["none"], {"success": True, "length": 1})
        self.assertEqual(out["one"], {"success": True, "length": 1})
        self.assertEqual(out["valid_pair"], {"success": True, "length": 2})
        self.assertFalse(out["two_entries"]["success"])
        self.assertFalse(out["dup_pair"]["success"])
        self.assertFalse(out["three"]["success"])
        self.assertFalse(out["two_symbols"]["success"])
        self.assertEqual(out["count_none"], 0)
        self.assertEqual(out["count_one"], 1)
        self.assertEqual(out["count_two"], 2)
        # The provisioned allowlist itself carries the two pinned
        # cases and the guard is wired into library construction.
        self.assertIn("checkedPinnedPointerCases rawLibraries", NIX)
        self.assertEqual(NIX.count('"head_bytearray" = "uint8*->uint8"'), 2)
if __name__ == "__main__":
    unittest.main()
