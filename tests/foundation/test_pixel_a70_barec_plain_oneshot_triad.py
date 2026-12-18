#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Bare ``-c`` plain ``.hs`` one-shot triad (T14887/T19361/T19627).

Regression: pixel-shaped bare ``-c T14887.hs`` (and T19361/T19627)
had the adapter synthesize ``--make``, so failures printed with
per-module DynFlags: file pragmas/extensions leaked into the
diagnostic (``-fprint-explicit-kinds`` -> ``@{k}``, ``LinearTypes``
-> ``(m :: Multiplicity)``, ``NoStarIsType`` -> ``Type`` vs ``*``).
Stock bare ``-c`` is OneShot and prints with command-line DynFlags
only.  Fix: the exact bare single-source shape omits the
synthesized ``--make`` for plain ``.hs`` roots too, and the capture
routes that lane (package-only imports only) through its existing
one-shot machinery; explicit ``--make`` and every protected shape
keep the armed prefix, and a command-line print flag stays in argv
so downstream session printing keeps it verbose.

Behavioural installed tests (coordinator-run) compile genuine
fixtures through the installed ``ghc``: bare ``-c`` diagnostics
carry no file-pragma colouring, explicit ``--make`` and a
command-line print flag do, package-only and sibling-fallback
roots publish jars, and a missing import fails with no jar.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import (  # noqa: E402
    InstalledCompilerFixture,
)

PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]

# Verbatim upstream should_fail sources (pinned 9.14 testsuite);
# their .stderr goldens are the bare -c (OneShot) renderings.
T14887_SRC = """{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# OPTIONS_GHC -fprint-explicit-kinds #-}
module T14887 where

import Data.Kind
import Data.Type.Equality

type family Foo1 (e :: (a :: k) :~: (a :: k)) :: Type where
  Foo1 (e :: a :~: a) = a :~: a

type family Foo2 (k :: Type) (e :: (a :: k) :~: (a :: k)) :: Type where
  Foo2 k (e :: a :~: a) = a :~: a
"""
T19361_SRC = """{-# LANGUAGE LinearTypes #-}

module T19361 where

f :: a %m -> a
f x = g x

g :: a -> a
g x = x
"""


class BareCPlainOneShot(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="barec-plain-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"
        self.boot.write_bytes(b"jar")
        self.old = Path.cwd()
        self.addCleanup(os.chdir, self.old)
        os.chdir(self.dir)
        (self.dir / "T14887.hs").write_text(
            "{-# OPTIONS_GHC -fprint-explicit-kinds #-}\n"
            "module T14887 where\nimport Data.Kind\n")
        (self.dir / "T19361.hs").write_text(
            "{-# LANGUAGE LinearTypes #-}\nmodule T19361 where\n"
            "f :: a %m -> a\nf x = x\n")
        (self.dir / "T19627.hs").write_text(
            "{-# LANGUAGE NoStarIsType #-}\nmodule T19627 where\n"
            "import Data.Kind\n")

    def tail(self, args):
        got = argv_mod.production_argv(list(args), self.boot)
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        return got[5:]

    def single_shot_tail(self, args):
        got = argv_mod.production_argv(list(args), self.boot)
        self.assertEqual(got[:4], PREFIX[1:] + [str(self.boot)])
        self.assertNotIn("--make", got)
        return got[4:]

    # Regression: the three pixel shapes drop the synthesized prefix.
    def test_regression_golden_shapes_are_one_shot(self):
        for name in ("T14887.hs", "T19361.hs", "T19627.hs"):
            with self.subTest(name=name):
                self.assertEqual(self.single_shot_tail(["-c", name]),
                                 ["-c", name])

    # Positive: generic names, subdir roots, -i operands, and a
    # command-line print flag preserved verbatim for the session.
    def test_positive_generic_and_cmdline_flag_preserved(self):
        (self.dir / "sub").mkdir()
        (self.dir / "sub/Zed.hs").write_text("module Zed where\n")
        self.assertEqual(self.single_shot_tail(["-c", "sub/Zed.hs"]),
                         ["-c", "sub/Zed.hs"])
        args = ["-c", "-fprint-explicit-kinds", "T14887.hs"]
        self.assertEqual(self.single_shot_tail(args), args)
        (self.dir / "dir.hs").mkdir()
        args = ["-c", "-i", "dir.hs", "T14887.hs"]
        self.assertEqual(self.single_shot_tail(args), args)
        # Options/extensions in the file are never stripped or read.
        for name in ("T14887.hs", "T19361.hs", "T19627.hs"):
            self.assertTrue((self.dir / name).is_file())

    # Negative: explicit --make, -fno-code, custom output, identity
    # flags and multi-root shapes keep the armed prefix.
    def test_negative_protected_shapes_keep_make(self):
        (self.dir / "sub").mkdir(exist_ok=True)
        kept = [
            ["--make", "-c", "T14887.hs"],
            ["-c", "T14887.hs", "-fno-code"],
            ["-c", "T14887.hs", "-o", "T14887.o"],
            ["-c", "T14887.hs", "-hidir", "hi"],
            ["-c", "T14887.hs", "-odir", "out"],
            ["-c", "T14887.hs", "T19361.hs"],
            ["-c", "T14887.hs", "-working-dir", "sub"],
            ["-c", "T14887.hs", "-main-is", "T14887"],
        ]
        for args in kept:
            with self.subTest(args=args):
                want = [a for a in args if a != "--make"]
                self.assertEqual(self.tail(args), want)

    # Negative/positive: the private cache env is unchanged -- a
    # plain no-sibling root earns none, a sibling root still does.
    def test_cache_env_unchanged_for_plain_lane(self):
        classes = self.dir / "rts-classes"
        (classes / "ghcjvm/rts").mkdir(parents=True)
        (classes / "ghcjvm/rts/JarMain.class").write_bytes(b"launcher")
        env = adapter.bmstg_cache_env(
            "a" * 64, "b" * 64, classes,
            ["--target=jvm", "-c", "T14887.hs"],
            root=self.dir / "cache-root")
        self.assertEqual(env, {})
        (self.dir / "T14887.hi-boot").write_bytes(b"boot")
        env = adapter.bmstg_cache_env(
            "a" * 64, "b" * 64, classes,
            ["--target=jvm", "-c", "T14887.hs"],
            root=self.dir / "cache-root2")
        self.assertEqual(env.get("GHCJVM_TESTSUITE_BMSTG_ENABLE"), "1")


class BareCPlainInstalled(InstalledCompilerFixture):
    """Real installed bare -c vs explicit --make behaviour."""

    def run_ghc(self, land, args):
        return subprocess.run([self.ghc, *args], cwd=land, env=self.child,
                              capture_output=True, timeout=240)

    def bare_args(self, args):
        boot = self.libexec / "boot.jar"
        got = argv_mod.production_argv(list(args), boot)
        self.assertEqual(got[:4], PREFIX[1:] + [str(boot)])
        self.assertNotIn("--make", got)
        return got

    def assert_one_jar_with(self, land, suffix):
        jars = list(land.rglob("*.jar"))
        self.assertEqual(len(jars), 1, jars)
        with zipfile.ZipFile(jars[0]) as z:
            self.assertTrue(z.namelist())
            self.assertTrue(any(n.endswith(suffix) for n in z.namelist()),
                            z.namelist()[:20])
        return jars[0]

    def assert_jar_with(self, land, suffix):
        jars = list(land.rglob("*.jar"))
        self.assertTrue(jars, "no jar published")
        for jar in jars:
            with zipfile.ZipFile(jar) as z:
                if any(n.endswith(suffix) for n in z.namelist()):
                    return jar
        self.fail(f"no jar contains {suffix}: {jars}")

    def test_regression_bare_diagnostics_ignore_file_pragmas(self):
        # Failing-first shape: bare -c T14887.hs must print like
        # stock OneShot (golden: no @{k} colouring) even though the
        # file carries OPTIONS_GHC -fprint-explicit-kinds; bare
        # T19361 must not leak LinearTypes multiplicity rendering.
        land = self.workdir("barekinds")
        (land / "T14887.hs").write_text(T14887_SRC)
        r = self.run_ghc(land, self.bare_args(["-c", "T14887.hs"]))
        self.assertNotEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertIn(b"(a :~: a)", r.stderr)
        self.assertNotIn(b"@{k}", r.stderr)
        self.assertEqual(list(land.rglob("*.jar")), [])
        (land / "T19361.hs").write_text(T19361_SRC)
        r = self.run_ghc(land, self.bare_args(["-c", "T19361.hs"]))
        self.assertNotEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertIn(b"Couldn't match", r.stderr)
        self.assertNotIn(b"Multiplicity", r.stderr)
        self.assertEqual(list(land.rglob("*.jar")), [])

    def test_positive_cmdline_flag_and_explicit_make_stay_verbose(self):
        land = self.workdir("bareflag")
        (land / "T14887.hs").write_text(T14887_SRC)
        r = self.run_ghc(land, self.bare_args(
            ["-c", "-fprint-explicit-kinds", "T14887.hs"]))
        self.assertNotEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertIn(b"@{k}", r.stderr)
        boot = self.libexec / "boot.jar"
        r = self.run_ghc(land, [*PREFIX, str(boot), "-c", "T14887.hs"])
        self.assertNotEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertIn(b"@{k}", r.stderr)
        self.assertEqual(list(land.rglob("*.jar")), [])

    def test_positive_bare_package_only_publishes_jar(self):
        land = self.workdir("baregood")
        (land / "Good.hs").write_text(
            "module Good where\nimport Data.Kind\n"
            "x :: Int\nx = 1\ntype W = Int\ny :: W\ny = 2\n")
        r = self.run_ghc(land, self.bare_args(["-c", "Good.hs"]))
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assert_one_jar_with(land, "Good.class")

    def test_positive_bare_sibling_fallback_still_compiles(self):
        # Home-source import demotes the plain lane to the guarded
        # graph load, which compiles B from source (no B.hi needed).
        land = self.workdir("baresibling")
        (land / "B.hs").write_text("module B where\nb :: Int\nb = 2\n")
        (land / "A.hs").write_text(
            "module A where\nimport B\nx :: Int\nx = b\n")
        r = self.run_ghc(land, self.bare_args(["-c", "A.hs"]))
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assert_jar_with(land, "A.class")

    def test_positive_bare_lhs_still_compiles(self):
        land = self.workdir("barelhs")
        (land / "GoodLit.lhs").write_text(
            "> module GoodLit where\n> x :: Int\n> x = 1\n")
        r = self.run_ghc(land, self.bare_args(["-c", "GoodLit.lhs"]))
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assert_one_jar_with(land, "GoodLit.class")

    def test_negative_bare_missing_import_fails_no_jar(self):
        land = self.workdir("baremissing")
        (land / "Bad.hs").write_text(
            "module Bad where\nimport NoSuchModuleA70\nx :: Int\nx = 1\n")
        r = self.run_ghc(land, self.bare_args(["-c", "Bad.hs"]))
        self.assertNotEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertIn(b"Could not find module", r.stderr)
        self.assertEqual(list(land.rglob("*.jar")), [])


if __name__ == "__main__":
    unittest.main()
