#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 cnix217 triad: pinned headerless T22012 C companion.

Regression: before this slice ``validate_signature("void->void")``
and any two-library manifest carrying the pinned ``rts/T22012_c.c``
entry refused outright, and the Nix derivation provisioned only
T23034; ``->void`` had to stay refused, so the zero-parameter shape
needed its sole explicit ``void->void`` spelling.
Positive (+): both exact shapes validate, a canonical two-library
manifest (T23034 first, headerless T22012 second, exact pinned
hashes) parses, staged sources select each binding exactly, and the
Nix probe binds the actual ``void test(void)`` definition
compile-only under C11.
Negative (-): ``->void``, mixed/doubled ``void`` tokens, non-void
results, spacing/case drift, tampered staged T22012 source against
the exact pinned hash, and non-canonical manifest bytes all refuse.
No Nix/compiler execution here; the coordinator builds the manifest.
"""
from __future__ import annotations
import hashlib, json, os, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import checked_c_companion as cc  # noqa: E402

H23034_C = "cb95a961590fdd4033946c240832541ea5671e345d7148101124ae98c7f8c953"
H23034_H = "c6307a84a7602b3aded17f12b81e03e91b45067b8031222d656f7b17b843657c"
H22012_C = "728c7c70faf90bb594b116d7a072354259d5b66df678dac880080a197768d637"
SIG23034, SIG22012 = "int64,int32,int16,int8->void", "void->void"


def sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def librow(sources, image, symbols):
    return {"sources": sources, "image": image, "sha256": "0" * 64, "symbols": symbols}


def manifest(rows) -> bytes:
    return json.dumps({"version": 1, "libraries": rows}, sort_keys=True,
                      separators=(",", ":")).encode()


def real_rows():
    return [librow({"T23034_c.c": H23034_C, "T23034.h": H23034_H},
                   "T23034_c.dylib", {"t_printf": SIG23034}),
            librow({"T22012_c.c": H22012_C}, "T22012_c.dylib", {"test": SIG22012})]


class RegressionTest(unittest.TestCase):
    def test_regression_void_to_void_and_two_library_manifest(self):
        # Failed before this slice: CheckedCError on both the sole
        # zero-parameter signature and the two-library manifest.
        self.assertEqual(cc.validate_signature(SIG22012), SIG22012)
        parsed = cc.parse_index(manifest(real_rows()))
        self.assertEqual([r["symbols"] for r in parsed],
                         [{"t_printf": SIG23034}, {"test": SIG22012}])
        self.assertEqual(parsed[1]["sources"], {"T22012_c.c": H22012_C})


class PositiveTest(unittest.TestCase):
    def test_both_shapes_and_bindings(self):
        self.assertEqual(cc.validate_signature(SIG23034), SIG23034)
        self.assertEqual(cc.validate_binding("0" * 64 + ":test:void->void"),
                         ("0" * 64, "test", SIG22012))
        one = cc.parse_index(manifest(real_rows()[:1]))  # old manifest still parses
        self.assertEqual(one[0]["symbols"], {"t_printf": SIG23034})

    def test_staged_selection_exact_for_each_library(self):
        img = sha(b"image")
        rows = [librow({"T23034_c.c": sha(b"c34"), "T23034.h": sha(b"h34")},
                       "T23034_c.dylib", {"t_printf": SIG23034}),
                librow({"T22012_c.c": sha(b"c12")}, "T22012_c.dylib", {"test": SIG22012})]
        for r in rows: r["sha256"] = img
        parsed = cc.parse_index(manifest(rows))
        with tempfile.TemporaryDirectory() as td:
            for name, body in (("T23034_c.c", b"c34"), ("T23034.h", b"h34"),
                               ("T22012_c.c", b"c12")):
                (Path(td) / name).write_bytes(body)
            cwd = os.getcwd()
            try:
                os.chdir(td)
                self.assertEqual(cc.binding_for_libraries(parsed, "T22012_c.c"),
                                 f"{img}:test:void->void")
                self.assertEqual(cc.binding_for_libraries(parsed, "T23034_c.c"),
                                 f"{img}:t_printf:{SIG23034}")
            finally:
                os.chdir(cwd)


class NegativeTest(unittest.TestCase):
    def test_bad_zero_parameter_spellings_refused(self):
        for bad in ("->void", "void,int32->void", "int32,void->void",
                    "void,void->void", "void->int64", "void ->void",
                    "void->void ", "VOID->void", "void->VOID", "",
                    ",".join(["int8"] * 9) + "->void", "uint32->void"):
            with self.subTest(sig=bad), self.assertRaises(cc.CheckedCError):
                cc.validate_signature(bad)

    def test_tampered_staged_t22012_refused_against_pinned_hash(self):
        parsed = cc.parse_index(manifest(real_rows()))
        with tempfile.TemporaryDirectory() as td:
            (Path(td) / "T22012_c.c").write_bytes(b"void test(int x){(void)x;}\n")
            cwd = os.getcwd()
            try:
                os.chdir(td)
                with self.assertRaises(cc.CheckedCError):
                    cc.binding_for_libraries(parsed, "T22012_c.c")
            finally:
                os.chdir(cwd)

    def test_noncanonical_and_wrong_signature_manifests_refused(self):
        good = manifest(real_rows())
        with self.assertRaises(cc.CheckedCError):
            cc.parse_index(good + b"\n")
        rows = real_rows(); rows[1]["symbols"] = {"test": "->void"}
        with self.assertRaises(cc.CheckedCError):
            cc.parse_index(manifest(rows))
        rows = real_rows(); rows[1]["sources"] = {"T22012_c.c": H22012_C.upper()}
        with self.assertRaises(cc.CheckedCError):
            cc.parse_index(manifest(rows))


class NixWiringTest(unittest.TestCase):
    def test_t22012_nix_pins_probe_and_order(self):
        nix = (ROOT / "nix/pixel-c-companions.nix").read_text()
        for needle in ("T22012_c.c", H22012_C, '"test" = "void->void"',
                       "testsuite/tests/rts", 'sig == "void->void"',
                       "${entry.cSource}'", "-fsyntax-only", "-std=c11",
                       H23034_C, H23034_H, '"t_printf" = "int64,int32,int16,int8->void"'):
            self.assertIn(needle, nix)
        self.assertLess(nix.index('"T23034_c.c"'), nix.index('"T22012_c.c"'))
        self.assertEqual(nix.count("-std=c11"), 2)
        self.assertNotIn('"->void"', nix)
        self.assertNotIn("T22012.h", nix)
        self.assertIn("-Wl,-undefined,error", nix)
        self.assertIn("-Wl,--no-undefined", nix)
        self.assertNotIn("dynamic_lookup", nix)


if __name__ == "__main__":
    unittest.main()
