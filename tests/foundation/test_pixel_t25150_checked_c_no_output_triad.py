#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: t25150 no-`-o` checked-C multimod shape.

Regression: upstream driver:t25150 is a ``multimod_compile`` row
(``--make Main.hs -v0 -working-dir t25150/dir a.c``, verified on
disk in the pinned testsuite source): no ``-o`` argument at all.
The adapter's checked-C gate required an explicit ``-o``, the
installed door's auto-link parser finish gate refused every
non-Haskell root, and its alongside shape gate required the
``.c`` stem to match the ``.hs`` stem (``a.c`` beside ``Main.hs``
fails that) -- three refusals of one genuine upstream invocation
whose companion hash binding was already authenticated.
Positive (+): the exact upstream shape binds scoped to the
effective ``-working-dir`` at the wrapper (mocked binding lane,
unmocked argv translation through ``restore_no_link_make``), a
user ``-O1``/``-v0`` rides verbatim with no synthesized ``-o`` or
``-O0`` override, and the installed compiler runs the translated
no-``-o`` auto-link argv end to end, publishing the
graph-derived default output (pinned ``guessOutputFile`` stem)
that prints ``hi``.  Negative (-): ineligible no-``-o`` shapes
(no ``--make``, ``-c``, ``-no-link``, ``-main-is``,
``-this-unit-id``, ``-odir``, two ``.hs`` sources) refuse at the
wrapper recording nothing; tampered or cwd-only companions and a
no-Main graph refuse at the installed door writing no output.
"""
from __future__ import annotations
import glob, hashlib, json, os, subprocess, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import checked_c_companion as cc  # noqa: E402
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import (  # noqa: E402
    InstalledCompilerFixture,
)
INDEX_ENV = "GHC_JVM_TEST_C_INDEX"
A_C = b'// dir/Aux.c\n#include <stdio.h>\nvoid hello() {\n   printf("hi");\n}\n'
MAIN_HS = ('{-# LANGUAGE ForeignFunctionInterface #-}\n'
           'module Main where\n'
           'foreign import ccall "hello"\n'
           '  hello :: IO ()\n'
           'main :: IO ()\n'
           'main = hello\n')
LIB_HS = ('{-# LANGUAGE ForeignFunctionInterface #-}\n'
          'module Lib where\n'
          'foreign import ccall "hello"\n'
          '  hello :: IO ()\n')
IMG_A = "bf818a647ac7a20ecbe15dadb67402bac81c6a46b7f0d147d8c76419eef5905a"
FAKE = "/nix/store/" + "a" * 32 + "-ghc-jvm-pixel-c-companions/manifest.json"
def sha(b): return hashlib.sha256(b).hexdigest()
def find_index():
    env = os.environ.get(INDEX_ENV, "")
    if env and Path(env).is_file(): return Path(env)
    hits = sorted(glob.glob("/nix/store/*-ghc-jvm-pixel-c-companions/manifest.json"))
    return Path(hits[-1]) if hits else None
def row_for(manifest, name):
    for lib in manifest["libraries"]:
        if name in lib["sources"]: return lib
    return None
class NoOutputAdapterTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="t25150-noo-")
        self.addCleanup(tmp.cleanup); self.td = Path(tmp.name)
        prev = os.getcwd(); os.chdir(self.td); self.addCleanup(os.chdir, prev)
        (self.td / "t25150" / "dir").mkdir(parents=True)
        (self.td / "t25150/dir/Main.hs").write_text(MAIN_HS, encoding="utf-8")
        (self.td / "t25150/dir/a.c").write_bytes(A_C)
    def test_regression_upstream_shape_binds_and_restores_make(self):
        env = {cc.INDEX_ENV: FAKE}; out = {}
        good = IMG_A + ":hello:void->void"
        argv = ["--make", "Main.hs", "-v0",
                "-working-dir", "t25150/dir", "a.c"]
        with mock.patch.object(cc, "bindings_for", return_value=[good]) as bf:
            got = adapter.compile_arguments(
                argv, checked_c_environ=env, checked_c_out=out)
            restored = adapter.restore_no_link_make(argv, got)
        bf.assert_called_once_with("a.c", env, staging_dir="t25150/dir")
        self.assertEqual(got, ["-O0", "Main.hs", "-v0",
                               "-working-dir", "t25150/dir"])
        self.assertEqual(restored, ["--make", "-O0", "Main.hs", "-v0",
                                    "-working-dir", "t25150/dir"])
        self.assertEqual(out, {"c_source": "a.c", "index": FAKE})
    def test_positive_user_options_verbatim_no_override(self):
        env = {cc.INDEX_ENV: FAKE}; out = {}
        good = IMG_A + ":hello:void->void"
        with mock.patch.object(cc, "bindings_for", return_value=[good]):
            got = adapter.compile_arguments(
                ["--make", "-O1", "a.c", "Main.hs",
                 "-working-dir=t25150/dir"],
                checked_c_environ=env, checked_c_out=out)
        self.assertIn("-O1", got)
        self.assertNotIn("-O0", got)
        self.assertNotIn("-o", got)
        self.assertFalse(any(t.startswith("-o") and len(t) > 2 for t in got))
        self.assertEqual(out, {"c_source": "a.c", "index": FAKE})
    def test_positive_explicit_o_lane_unchanged(self):
        env = {cc.INDEX_ENV: FAKE}; out = {}
        good = IMG_A + ":hello:void->void"
        with mock.patch.object(cc, "bindings_for", return_value=[good]):
            got = adapter.compile_arguments(
                ["--make", "-o", "Prog", "Main.hs",
                 "-working-dir", "t25150/dir", "a.c"],
                checked_c_environ=env, checked_c_out=out)
        self.assertEqual(got, ["-O0", "-o", "Prog", "Main.hs",
                               "-working-dir", "t25150/dir"])
    def test_regression_explicit_output_does_not_turn_no_link_into_a_link(self):
        out = {}
        with mock.patch.object(cc, "bindings_for",
                               return_value=[IMG_A + ":hello:void->void"]):
            with self.assertRaisesRegex(
                    adapter.AdapterError,
                    "requires a link of exactly one Haskell source"):
                adapter.compile_arguments(
                    ["--make", "-no-link", "-o", "Prog", "Main.hs",
                     "-working-dir", "t25150/dir", "a.c"],
                    checked_c_environ={cc.INDEX_ENV: FAKE}, checked_c_out=out)
        self.assertEqual(out, {})

    def test_negative_ineligible_no_output_shapes_refuse(self):
        env = {cc.INDEX_ENV: FAKE}; good = IMG_A + ":hello:void->void"
        shapes = [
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
    def test_negative_tampered_binding_refuses_no_output_shape(self):
        env = {cc.INDEX_ENV: FAKE}; out = {}
        boom = cc.CheckedCError(
            "checked-C staging matches 0 approved fixtures; exactly one required")
        with mock.patch.object(cc, "bindings_for", side_effect=boom), \
                self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["--make", "Main.hs", "-v0",
                 "-working-dir", "t25150/dir", "a.c"],
                checked_c_environ=env, checked_c_out=out)
        self.assertEqual(out, {})
class NoOutputInstalledTest(InstalledCompilerFixture):
    """Installed unified compiler: no-`-o` checked-C auto-link lane."""
    @classmethod
    def setUpClass(cls):
        cls.index = find_index()
        if cls.index is None:
            raise unittest.SkipTest("trusted C index not provisioned in /nix/store")
        cls.manifest = json.loads(cls.index.read_text(encoding="utf-8"))
        cls.row_a = row_for(cls.manifest, "a.c")
        if cls.row_a is None or cls.row_a["sources"].get("a.c") != sha(A_C):
            raise unittest.SkipTest("pinned a.c row absent or bytes drifted")
        super().setUpClass()
        cls.child = {**cls.child, INDEX_ENV: str(cls.index)}
    def _stage(self, name, body=A_C, at_wd=True, hs_name="Main.hs",
               hs_text=MAIN_HS):
        land = self.workdir(name)
        wd = land / "t25150" / "dir"; wd.mkdir(parents=True, exist_ok=True)
        (wd / hs_name).write_text(hs_text, encoding="utf-8")
        if at_wd: (wd / "a.c").write_bytes(body)
        else: (land / "a.c").write_bytes(body)
        return land
    def _compile_no_output(self, land, extra=()):
        # The translated production auto-link argv for the exact
        # upstream shape: --make/--entry/auto-link triggers are the
        # adapter's, user -v0/-working-dir ride verbatim, the .c
        # positional is appended last, and no -o appears anywhere.
        if self.hits.exists(): self.hits.unlink()
        argv = [str(self.ghc), "--make", "--target=jvm",
                "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "--entry", "main",
                "-v0", "Main.hs", "-working-dir", "t25150/dir",
                "--testsuite-auto-link", "a.c", *extra]
        res = subprocess.run(argv, cwd=land, env=dict(self.child),
                             timeout=600, capture_output=True)
        self.assertFalse(self.hits.exists(),
                         f"poisoned tool: {self.hits.read_text() if self.hits.exists() else ''}")
        return res
    def _outputs(self, land):
        return [p for p in land.rglob("*")
                if p.is_file() and p.name in ("Main", "Lib", "a")
                and p.suffix == ""]
    def test_regression_installed_no_output_binds_runs_default_name(self):
        land = self._stage("noo-reg")
        res = self._compile_no_output(land)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        outs = self._outputs(land)
        self.assertEqual([str(p.relative_to(land)) for p in outs],
                         ["t25150/dir/Main"], outs)
        self.assertTrue(outs[0].stat().st_size > 0)
        run = self.run_jar(outs[0])
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, b"hi", b""), run.stderr[-1000:])
    def test_positive_installed_no_output_equals_working_dir(self):
        land = self._stage("noo-eq")
        if self.hits.exists(): self.hits.unlink()
        argv = [str(self.ghc), "--make", "--target=jvm",
                "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "--entry", "main",
                "Main.hs", "-working-dir=t25150/dir",
                "--testsuite-auto-link", "a.c"]
        res = subprocess.run(argv, cwd=land, env=dict(self.child),
                             timeout=600, capture_output=True)
        self.assertFalse(self.hits.exists())
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        outs = self._outputs(land)
        self.assertEqual(len(outs), 1, outs)
        run = self.run_jar(outs[0])
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, b"hi", b""), run.stderr[-1000:])
    def test_negative_installed_refusals_write_no_output(self):
        cases = []
        land = self._stage("noo-tamp", A_C.replace(b"hello", b"hellx"))
        cases.append((land, self._compile_no_output(land)))
        land = self._stage("noo-cwdonly", at_wd=False)
        cases.append((land, self._compile_no_output(land)))
        for land, res in cases:
            self.assertNotEqual(res.returncode, 0, (res.stdout + res.stderr)[-2000:])
            self.assertEqual(self._outputs(land), [],
                             f"refused compile left output in {land}")
            self.assertEqual(list(land.rglob("*.jar")), [])
    def test_negative_installed_no_main_graph_refuses_companion(self):
        land = self._stage("noo-nomain", hs_name="Lib.hs", hs_text=LIB_HS)
        if self.hits.exists(): self.hits.unlink()
        argv = [str(self.ghc), "--make", "--target=jvm",
                "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "--entry", "main",
                "Lib.hs", "-working-dir", "t25150/dir",
                "--testsuite-auto-link", "a.c"]
        res = subprocess.run(argv, cwd=land, env=dict(self.child),
                             timeout=600, capture_output=True)
        self.assertFalse(self.hits.exists())
        self.assertNotEqual(res.returncode, 0, (res.stdout + res.stderr)[-2000:])
        self.assertEqual(self._outputs(land), [])
        self.assertIn(b"checked C", res.stderr + res.stdout)
if __name__ == "__main__":
    unittest.main()
