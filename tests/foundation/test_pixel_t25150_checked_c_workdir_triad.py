#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: t25150 checked-C companion under -working-dir.

Regression: driver:t25150 died with 'checked-C staging matches 0
approved fixtures' while rts:T7040 (same void->void shape) passed.
T7040 stages T7040_c.c/.h at the invocation root and links with
-o; t25150 stages a.c under t25150/dir/ via '-working-dir
t25150/dir', but the adapter validated the binding mid-scan
against the invocation cwd, where a.c does not exist. Positive
(+): the exact pinned a.c (hello void->void) binds scoped to the
final effective working directory, in any token order, last wins;
T7040's cwd-root shape is unchanged. Negative (-): tampered or
root-only a.c, traversal/absolute/blank staging words, and
symlinks escaping the staging root refuse fail-closed; the
the no-`-o` multimod shape now rides the adapter's checked-C
default-output admission (exact upstream invocation, no user
option overridden; the dedicated installed triad is
test_pixel_t25150_checked_c_no_output_triad, and the compiler
door's own .c+-working-dir authentication is covered by
test_pixel_t25150_checked_c_workdir_door_triad).
"""
from __future__ import annotations
import hashlib, json, os, shutil, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import checked_c_companion as cc  # noqa: E402
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
A_C = b'// dir/Aux.c\n#include <stdio.h>\nvoid hello() {\n   printf("hi");\n}\n'
T_C = b'#include <stdio.h>\n#include "T7040_c.h"\n\nint x = 0;\n\nvoid printx() {\n  printf("x: %d\\n", x);\n  x = 1;\n  printf("x: %d\\n", x);\n}\n\n'
T_H = b'void printx();\n\n'
MAIN = b'foreign import ccall "hello" hello :: IO ()\nmain :: IO ()\nmain = hello\n'
IMG_A = "bf818a647ac7a20ecbe15dadb67402bac81c6a46b7f0d147d8c76419eef5905a"
IMG_T = "89f782661ab6b77cccbd7f315ddc54285343d3f2b5f50a232af2d873784c6616"
FAKE = "/nix/store/" + "a" * 32 + "-ghc-jvm-pixel-c-companions/manifest.json"
def sha(b): return hashlib.sha256(b).hexdigest()
def libs():
    rows = [
        {"image": "t25150_c.dylib", "sha256": IMG_A,
         "sources": {"a.c": sha(A_C)}, "symbols": {"hello": "void->void"}},
        {"image": "T7040_c.dylib", "sha256": IMG_T,
         "sources": {"T7040_c.c": sha(T_C), "T7040_c.h": sha(T_H)},
         "symbols": {"printx": "void->void"}},
    ]
    raw = json.dumps({"version": 1, "libraries": rows}, sort_keys=True,
                     separators=(",", ":")).encode()
    assert sha(A_C) == "16ad2a0bcd308d509166310acd7daa4e1963b5a972f61e0e1c1366e008c8ad17"
    return cc.parse_index(raw)
class T25150WorkdirTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="t25150-wd-")
        self.addCleanup(tmp.cleanup); self.td = Path(tmp.name)
        prev = os.getcwd(); os.chdir(self.td); self.addCleanup(os.chdir, prev)
        (self.td / "t25150" / "dir").mkdir(parents=True)
    def stage_a(self, body=A_C):
        (self.td / "t25150/dir/Main.hs").write_bytes(MAIN)
        (self.td / "t25150/dir/a.c").write_bytes(body)
    def test_regression_unscoped_call_refuses_scoped_call_binds(self):
        self.stage_a()
        with self.assertRaisesRegex(cc.CheckedCError, "matches 0 approved"):
            cc.binding_for_libraries(libs(), "a.c")
        self.assertEqual(
            cc.binding_for_libraries(libs(), "a.c", staging_dir="t25150/dir"),
            IMG_A + ":hello:void->void")
    def test_positive_t7040_cwd_root_shape_unchanged(self):
        (self.td / "T7040_c.c").write_bytes(T_C)
        (self.td / "T7040_c.h").write_bytes(T_H)
        self.assertEqual(cc.binding_for_libraries(libs(), "T7040_c.c"),
                         IMG_T + ":printx:void->void")
    def test_positive_adapter_defers_to_final_working_dir(self):
        self.stage_a(); env = {cc.INDEX_ENV: FAKE}; out = {}
        good = IMG_A + ":hello:void->void"
        with mock.patch.object(cc, "bindings_for", return_value=[good]) as bf:
            got = adapter.compile_arguments(
                ["--make", "-o", "Prog", "Main.hs",
                 "-working-dir", "t25150/dir", "a.c"],
                checked_c_environ=env, checked_c_out=out)
        bf.assert_called_once_with("a.c", env, staging_dir="t25150/dir")
        self.assertEqual(got, ["-O0", "-o", "Prog", "Main.hs",
                               "-working-dir", "t25150/dir"])
        self.assertEqual(out, {"c_source": "a.c", "index": FAKE})
    def test_positive_adapter_token_order_and_last_wins(self):
        self.stage_a(); env = {cc.INDEX_ENV: FAKE}
        good = IMG_A + ":hello:void->void"
        with mock.patch.object(cc, "bindings_for", return_value=[good]) as bf:
            adapter.compile_arguments(
                ["--make", "-o", "Prog", "a.c", "-working-dir", "wrong",
                 "Main.hs", "-working-dir=t25150/dir"],
                checked_c_environ=env, checked_c_out={})
        bf.assert_called_once_with("a.c", env, staging_dir="t25150/dir")
    def test_positive_adapter_no_working_dir_keeps_two_arg_call(self):
        env = {cc.INDEX_ENV: FAKE}; good = IMG_T + ":printx:void->void"
        with mock.patch.object(cc, "bindings_for", return_value=[good]) as bf:
            adapter.compile_arguments(
                ["--make", "-o", "T7040", "T7040.hs", "T7040_c.c"],
                checked_c_environ=env, checked_c_out={})
        bf.assert_called_once_with("T7040_c.c", env)
    def test_negative_tampered_and_root_only_refuse(self):
        self.stage_a(A_C.replace(b"hello", b"hellx"))
        with self.assertRaisesRegex(cc.CheckedCError, "matches 0 approved"):
            cc.binding_for_libraries(libs(), "a.c", staging_dir="t25150/dir")
        (self.td / "t25150/dir/a.c").unlink()
        (self.td / "a.c").write_bytes(A_C)  # root copy never rides a named wd
        with self.assertRaisesRegex(cc.CheckedCError, "matches 0 approved"):
            cc.binding_for_libraries(libs(), "a.c", staging_dir="t25150/dir")
    def test_negative_bad_staging_words_refuse(self):
        self.stage_a()
        for bad in ("../x", "/abs", "a//b", "a/./b", "a/../b", "-lead",
                    "", "a b", ".", ".."):
            with self.subTest(wd=bad), self.assertRaises(cc.CheckedCError):
                cc.binding_for_libraries(libs(), "a.c", staging_dir=bad)
    def test_negative_symlink_escapes_refuse(self):
        self.stage_a()
        out_file = Path(tempfile.mkdtemp(prefix="t25150-outf-")) / "a.c"
        self.addCleanup(shutil.rmtree, out_file.parent, True)
        outside = out_file; outside.write_bytes(A_C)
        (self.td / "t25150/dir/a.c").unlink()
        (self.td / "t25150/dir/a.c").symlink_to(outside)
        with self.assertRaises(cc.CheckedCError):
            cc.binding_for_libraries(libs(), "a.c", staging_dir="t25150/dir")
        (self.td / "t25150/dir/a.c").unlink()
        (self.td / "root-a.c").write_bytes(A_C)
        (self.td / "t25150/dir/a.c").symlink_to(self.td / "root-a.c")
        with self.assertRaises(cc.CheckedCError):
            cc.binding_for_libraries(libs(), "a.c", staging_dir="t25150/dir")
        # A working-dir component symlinked out of the invocation tree.
        out_dir = Path(tempfile.mkdtemp(prefix="t25150-out-"))
        self.addCleanup(shutil.rmtree, out_dir, True)
        (out_dir / "dir").mkdir()
        (out_dir / "dir" / "a.c").write_bytes(A_C)
        (self.td / "linkdir").symlink_to(out_dir)
        with self.assertRaises(cc.CheckedCError):
            cc.binding_for_libraries(libs(), "a.c", staging_dir="linkdir/dir")
    def test_negative_adapter_refusal_records_nothing(self):
        self.stage_a(); env = {cc.INDEX_ENV: FAKE}; out = {}
        boom = cc.CheckedCError("checked-C staging matches 0 approved fixtures; exactly one required")
        with mock.patch.object(cc, "bindings_for", side_effect=boom), \
                self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["--make", "-o", "Prog", "Main.hs",
                 "-working-dir", "t25150/dir", "a.c"],
                checked_c_environ=env, checked_c_out=out)
        self.assertEqual(out, {})
    def test_positive_adapter_no_output_multimod_admitted(self):
        # Exact upstream t25150 shape (multimod_compile:
        # '--make Main.hs' + '-v0 -working-dir t25150/dir a.c'):
        # no -o is synthesized or overridden; the binding is still
        # scoped to the effective working directory.
        self.stage_a(); env = {cc.INDEX_ENV: FAKE}; out = {}
        good = IMG_A + ":hello:void->void"
        with mock.patch.object(cc, "bindings_for", return_value=[good]) as bf:
            got = adapter.compile_arguments(
                ["--make", "Main.hs", "-v0",
                 "-working-dir", "t25150/dir", "a.c"],
                checked_c_environ=env, checked_c_out=out)
        bf.assert_called_once_with("a.c", env, staging_dir="t25150/dir")
        self.assertEqual(got, ["-O0", "Main.hs", "-v0",
                               "-working-dir", "t25150/dir"])
        self.assertEqual(out, {"c_source": "a.c", "index": FAKE})
    def test_negative_adapter_no_output_ineligible_shapes_refuse(self):
        self.stage_a(); env = {cc.INDEX_ENV: FAKE}
        good = IMG_A + ":hello:void->void"
        shapes = [
            # plain one-shot: checked-C never rides without --make
            ["Main.hs", "-v0", "-working-dir", "t25150/dir", "a.c"],
            ["--make", "-c", "Main.hs", "-working-dir", "t25150/dir", "a.c"],
            ["--make", "-no-link", "Main.hs",
             "-working-dir", "t25150/dir", "a.c"],
            ["--make", "Main.hs", "-main-is", "Main.main",
             "-working-dir", "t25150/dir", "a.c"],
            ["--make", "Main.hs", "-this-unit-id", "p1-0",
             "-working-dir", "t25150/dir", "a.c"],
            ["--make", "Main.hs", "-odir", "out",
             "-working-dir", "t25150/dir", "a.c"],
            ["--make", "Main.hs", "Other.hs",
             "-working-dir", "t25150/dir", "a.c"],
        ]
        for argv in shapes:
            with self.subTest(argv=argv):
                out = {}
                with mock.patch.object(cc, "bindings_for",
                                       return_value=[good]), \
                        self.assertRaises(adapter.AdapterError) as caught:
                    adapter.compile_arguments(
                        argv, checked_c_environ=env, checked_c_out=out)
                if "-odir" in argv:
                    expected = ("unsupported compiler flag '-odir'; "
                                "not dropped or translated")
                elif "--make" not in argv:
                    expected = ("initial link profile needs exactly one .hs "
                                "source and explicit -o output")
                else:
                    expected = ("checked-C companion requires a link of exactly "
                                "one Haskell source with explicit -o or plain "
                                "--make with default output")
                self.assertEqual(str(caught.exception), expected)
                self.assertEqual(out, {})
if __name__ == "__main__":
    unittest.main()
