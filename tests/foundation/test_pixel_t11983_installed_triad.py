#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: installed T11983 one-shot checked-C ``-c`` door.

Regression: upstream ``ffi:T11983`` is a ``compile`` row --
``{{compiler}} -c T11983.hs T11983.c``, no ``-o``, no ``--make`` --
whose module declares two default-safe imports over one
provisioned headerful companion. Before this slice the adapter
refused every checked-C ``-c`` shape, the installed compiler
refused ``.c`` off the link door, and its singular loader refused
the two-symbol library, so the genuine invocation could never
bind either symbol. Positive (+): the exact upstream shape binds
both ``intptr->void``/``uintptr->void`` symbols through the
adapter (mocked validation seam, real ``production_argv``
translation: bare ``-c``, no synthesized ``--make``) and through
the installed compiler direct door publishing ``T11983.jar``;
the plural link door still binds and runs. Negative (-):
``--make -c``, ``-c -o``, ``-c -fno-code``, tampered bytes,
multiple roots/sources, and a module consuming only one of the
two bindings all refuse fail-closed writing no jar.
"""
from __future__ import annotations
import glob, hashlib, json, os, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import checked_c_companion as cc  # noqa: E402
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
from unified_testsuite_argv import production_argv  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import (  # noqa: E402
    InstalledCompilerFixture,
)
INDEX_ENV = "GHC_JVM_TEST_C_INDEX"
T11983_HS = ('{-# LANGUAGE ForeignFunctionInterface #-}\n'
             'module T11983 where\n\n\n\n'
             'import Foreign.Ptr\n\n'
             'foreign import ccall "intptr_example"\n'
             '    intPtrExample :: IntPtr -> IO ()\n'
             'foreign import ccall "uintptr_example"\n'
             '    wordPtrExample :: WordPtr -> IO ()\n')
ONE_HS = ('{-# LANGUAGE ForeignFunctionInterface #-}\n'
          'module T11983 where\n'
          'import Foreign.Ptr\n'
          'foreign import ccall "intptr_example"\n'
          '    intPtrExample :: IntPtr -> IO ()\n')
MAIN_HS = ('{-# LANGUAGE ForeignFunctionInterface #-}\n'
           'module Main where\n'
           'import Foreign.Ptr\n'
           'import T11983 (intPtrExample, wordPtrExample)\n'
           'main :: IO ()\n'
           'main = intPtrExample 0 >> wordPtrExample 0 >> putStrLn "ok"\n')
T11983_C = (b'#include <stdint.h>\n#include "T11983.h"\n\n'
            b'void intptr_example(intptr_t i)   {}\n'
            b'void uintptr_example(uintptr_t u) {}\n')
T11983_H = (b'#if !defined(T11983_H)\n#define T11983_H\n\n'
            b'#include <stdint.h>\n\n'
            b'void intptr_example(intptr_t);\n'
            b'void uintptr_example(uintptr_t);\n\n'
            b'#endif // T11983_H\n')
IMG = "22" * 32
GOOD = [IMG + ":intptr_example:intptr->void",
        IMG + ":uintptr_example:uintptr->void"]
FAKE = "/nix/store/" + "a" * 32 + "-ghc-jvm-pixel-c-companions/manifest.json"
def sha(b): return hashlib.sha256(b).hexdigest()
def find_index():
    env = os.environ.get(INDEX_ENV, "")
    if env and Path(env).is_file(): return Path(env)
    hits = sorted(glob.glob("/nix/store/*-ghc-jvm-pixel-c-companions/manifest.json"))
    return Path(hits[-1]) if hits else None
class OneShotAdapterTest(unittest.TestCase):
    def setUp(self):
        self._cwd = os.getcwd()
        self.addCleanup(os.chdir, self._cwd)
        self._td = tempfile.TemporaryDirectory(prefix="t11983-oneshot-")
        self.addCleanup(self._td.cleanup)
        os.chdir(self._td.name)
    def _admit(self, argv):
        out = {}
        with mock.patch.object(cc, "bindings_for", return_value=GOOD) as bf:
            got = adapter.compile_arguments(
                argv, checked_c_environ={cc.INDEX_ENV: FAKE},
                checked_c_out=out)
        return got, out, bf
    def test_regression_bare_c_oneshot_admits_and_translates(self):
        got, out, bf = self._admit(["-c", "T11983.hs", "T11983.c"])
        bf.assert_called_once_with("T11983.c", {cc.INDEX_ENV: FAKE})
        self.assertEqual(got, ["-O0", "-c", "T11983.hs"])
        self.assertEqual(out, {"c_source": "T11983.c", "index": FAKE})
        # Real translation: bare -c keeps ccExplicitMake false (no
        # synthesized --make); the .c basename is appended by main.
        with tempfile.TemporaryDirectory() as td:
            boot = Path(td, "boot.jar"); boot.write_bytes(b"x")
            translated = production_argv(got, boot)
        self.assertNotIn("--make", translated)
        self.assertIn("-c", translated)
        self.assertEqual(translated[:3],
                         ["--target=jvm", "--rts-abi=production", "--boot-jar"])
    def test_positive_order_and_link_controls_unchanged(self):
        got, out, _ = self._admit(["T11983.hs", "-c", "T11983.c"])
        self.assertEqual(got, ["-O0", "T11983.hs", "-c"])
        self.assertEqual(out["c_source"], "T11983.c")
        got, out, _ = self._admit(
            ["--make", "-o", "Prog", "T11983.hs", "T11983.c"])
        self.assertIn("-o", got)
        self.assertNotIn("T11983.c", got)
    def test_negative_shapes_refuse_recording_nothing(self):
        shapes = [
            ["--make", "-c", "T11983.hs", "T11983.c"],
            ["-c", "-o", "T11983.jar", "T11983.hs", "T11983.c"],
            ["-c", "-fno-code", "T11983.hs", "T11983.c"],
            ["-c", "T11983.hs", "Other.hs", "T11983.c"],
            ["-c", "-working-dir", "sub", "T11983.hs", "T11983.c"],
            ["-c", "-no-link", "T11983.hs", "T11983.c"],
        ]
        for argv in shapes:
            with self.subTest(argv=argv):
                out = {}
                with mock.patch.object(cc, "bindings_for",
                                       return_value=GOOD), \
                        self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(
                        argv, checked_c_environ={cc.INDEX_ENV: FAKE},
                        checked_c_out=out)
                self.assertEqual(out, {})
    def test_negative_second_c_and_tamper_refuse(self):
        out = {}
        with mock.patch.object(cc, "bindings_for", return_value=GOOD), \
                self.assertRaisesRegex(adapter.AdapterError, "exactly one .c"):
            adapter.compile_arguments(
                ["-c", "T11983.hs", "T11983.c", "Other.c"],
                checked_c_environ={cc.INDEX_ENV: FAKE}, checked_c_out=out)
        self.assertEqual(out, {})
        boom = cc.CheckedCError(
            "checked-C staging matches 0 approved fixtures; exactly one required")
        with mock.patch.object(cc, "bindings_for", side_effect=boom), \
                self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["-c", "T11983.hs", "T11983.c"],
                checked_c_environ={cc.INDEX_ENV: FAKE}, checked_c_out=out)
        self.assertEqual(out, {})
class OneShotInstalledTest(InstalledCompilerFixture):
    """Installed unified compiler: bare ``-c`` checked-C door."""
    @classmethod
    def setUpClass(cls):
        cls.index = find_index()
        if cls.index is None:
            raise unittest.SkipTest("trusted C index not provisioned in /nix/store")
        cls.manifest = json.loads(cls.index.read_text(encoding="utf-8"))
        cls.row = next((lib for lib in cls.manifest["libraries"]
                        if "T11983.c" in lib["sources"]), None)
        if cls.row is None or cls.row["sources"] != {
                "T11983.c": "6a05e9953d910a7db4c8ff9c099dd0554d2b8b3bf8947d135ae72e7fb88ee0c7",
                "T11983.h": "330c69788bc25ec25c2cf032f79d8ab43e50d2f4f68df1e85d42692796f34d0a"}:
            raise unittest.SkipTest("pinned T11983 row absent or bytes drifted")
        super().setUpClass()
        cls.child = {**cls.child, INDEX_ENV: str(cls.index)}
    def _stage(self, name, hs=T11983_HS, c=T11983_C, extra=None):
        land = self.workdir(name)
        (land / "T11983.hs").write_text(hs, encoding="utf-8")
        (land / "T11983.c").write_bytes(c)
        (land / "T11983.h").write_bytes(T11983_H)
        for fname, text in (extra or {}).items():
            (land / fname).write_text(text, encoding="utf-8")
        return land
    def _direct(self, land, args):
        if self.hits.exists(): self.hits.unlink()
        res = subprocess.run(
            [str(self.ghc), "--target=jvm", "--rts-abi=production",
             "--boot-jar", str(self.libexec / "boot.jar"), *args],
            cwd=land, env=dict(self.child), timeout=600, capture_output=True)
        self.assertFalse(self.hits.exists(),
                         f"poisoned tool: {self.hits.read_text() if self.hits.exists() else ''}")
        return res
    def _assert_jar(self, jar):
        self.assertTrue(jar.is_file() and jar.stat().st_size > 0, jar)
        with zipfile.ZipFile(jar) as z:
            self.assertTrue(any(n.endswith(".class") for n in z.namelist()),
                            z.namelist()[:10])
    def test_regression_installed_bare_c_binds_both_symbols(self):
        land = self._stage("oneshot-reg")
        res = self._direct(land, ["-c", "T11983.hs", "T11983.c"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self._assert_jar(land / "T11983.jar")
    def test_positive_installed_link_control_binds_and_runs(self):
        land = self._stage("oneshot-link", extra={"Main.hs": MAIN_HS})
        res = self._direct(land, ["--make", "--entry", "main", "-o", "Prog",
                                  "Main.hs", "T11983.c"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self._assert_jar(land / "Prog")
        run = self.run_jar(land / "Prog")
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, b"ok\n", b""), run.stderr[-1000:])
    def test_negative_installed_refusals_write_no_jar(self):
        cases = []
        land = self._stage("oneshot-makec")
        cases.append((land, self._direct(
            land, ["--make", "-c", "T11983.hs", "T11983.c"])))
        land = self._stage("oneshot-out")
        cases.append((land, self._direct(
            land, ["-c", "-o", "T11983.jar", "T11983.hs", "T11983.c"])))
        land = self._stage("oneshot-nocode")
        cases.append((land, self._direct(
            land, ["--make", "-c", "-fno-code", "T11983.hs", "T11983.c"])))
        land = self._stage("oneshot-tamper",
                           c=T11983_C.replace(b"intptr_example", b"intptr_examplf"))
        cases.append((land, self._direct(
            land, ["-c", "T11983.hs", "T11983.c"])))
        land = self._stage("oneshot-unused", hs=ONE_HS)
        cases.append((land, self._direct(
            land, ["-c", "T11983.hs", "T11983.c"])))
        land = self._stage("oneshot-multi",
                           extra={"Other.hs": "module Other where\n"})
        cases.append((land, self._direct(
            land, ["-c", "T11983.hs", "Other.hs", "T11983.c"])))
        for land, res in cases:
            self.assertNotEqual(res.returncode, 0,
                                (res.stdout + res.stderr)[-2000:])
            self.assertEqual(list(land.rglob("*.jar")), [],
                             f"refused compile left a jar in {land}")
            self.assertFalse((land / "Prog").exists())
if __name__ == "__main__":
    unittest.main()
