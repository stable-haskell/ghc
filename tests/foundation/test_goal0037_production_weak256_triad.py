#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 weak256 triad: levity-polymorphic weak/stable derefs.

Regression: pinned UnliftedStablePtr/UnliftedWeakPtr refused in
JvmProductionLower (deRefStablePtr# ["unlifted"]: want ["lifted"];
deRefWeak# ["int","unlifted"]: want ["int","lifted"]) although the
payload is a_levpoly and lifted/unlifted share the reference lane.
Positive (+): both verbatim pinned sources run to exact .stdout; an
ordinary lifted newStablePtr/deRefStablePtr/mkWeak/deRefWeak program
is unchanged; direct-MSTG deRefStablePtr# ["unlifted"], deRefWeak#
["int","unlifted"] and finalizeWeak# ["int","lifted"] are accepted.
Negative (-): direct real MSTG mutations (JvmProductionWeakopsCheck,
the existing weakops harness) with illicit physical results --
deRefStablePtr# ["addr"], deRefWeak# ["int","addr"],
finalizeWeak# ["int","unlifted"] -- refuse fail-closed naming the
primop; no Haskell-level Addr# case is relied on. Opt-in via
GHC_JVM_TESTSUITE_BOOT_JAR; fixture per installedcold78.
"""
from __future__ import annotations
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as btc  # noqa: E402
from unified_testsuite_argv import production_argv  # noqa: E402

PINNED = btc.PINNED_SOURCE / "testsuite/tests/primops/should_run"
HOST_GHC = (os.environ.get("GHC_JVM_STANDALONE_GHC")
            or os.environ.get("GHC_JVM_HOST_GHC") or shutil.which("ghc"))
LIFTED = b"""module Main where
import Foreign.StablePtr (deRefStablePtr, newStablePtr)
import System.Mem.Weak (deRefWeak, mkWeak)
main :: IO ()
main = do
  sp <- newStablePtr "stable"
  v <- deRefStablePtr sp
  wk <- mkWeak sp v Nothing
  mv <- deRefWeak wk
  print (v, mv)
"""


class Weak256Installed(InstalledCompilerFixture):
    def combined(self):
        boot = Path(os.environ.get("GHC_JVM_TESTSUITE_BOOT_JAR", ""))
        if not boot.is_file():
            self.skipTest("set GHC_JVM_TESTSUITE_BOOT_JAR to the real "
                          "combined production-boot-closure jar")
        return boot

    def build(self, name, data, out):
        land = self.workdir(name)
        (land / "Main.hs").write_bytes(data)
        argv = production_argv(["--make", "Main.hs", "-o", out], self.combined())
        self.compile(self.ghc, argv, out, land)
        self.assert_cold(land)
        return land

    def pinned(self, base):
        if not PINNED.is_dir():
            self.skipTest("pinned GHC source absent on this host")
        return (PINNED / f"{base}.hs").read_bytes()

    def run_pinned(self, base):
        land = self.build(base, self.pinned(base), f"{base}.jar")
        res = self.run_jar(land / f"{base}.jar")
        self.assertEqual((res.returncode, res.stderr), (0, b""), res.stderr[-2000:])
        self.assertEqual(res.stdout, (PINNED / f"{base}.stdout").read_bytes())

    def test_regression_unlifted_stable_ptr_exact_stdout(self):
        self.run_pinned("UnliftedStablePtr")

    def test_regression_unlifted_weak_ptr_exact_stdout(self):
        self.run_pinned("UnliftedWeakPtr")

    def test_positive_lifted_derefs_unchanged(self):
        land = self.build("LiftedWeak", LIFTED, "LiftedWeak.jar")
        res = self.run_jar(land / "LiftedWeak.jar")
        self.assertEqual((res.returncode, res.stderr), (0, b""), res.stderr[-2000:])
        self.assertEqual(res.stdout, b'("stable",Just "stable")\n')


class Weak256MstgTest(unittest.TestCase):
    """Direct real-MSTG accepts/refusals via the existing weakops check."""

    @classmethod
    def setUpClass(cls):
        if not HOST_GHC:
            raise unittest.SkipTest("no host ghc (set GHC_JVM_HOST_GHC)")
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-weak256-")
        cls.addClassCleanup(cls.tmp.cleanup)
        work = Path(cls.tmp.name)
        includes = [f"-i{ROOT}/native-hs/{d}"
                    for d in ("codegen", "mstg", "driver", "jstg", "ghcd")]
        cmd = [HOST_GHC, "--make", "-O0", "-outputdir", ".", "-cpp",
               *includes, str(ROOT / "native-hs/mstg/JvmProductionWeakopsCheck.hs"),
               "-o", "weakopscheck"]
        if sys.platform.startswith("linux"):
            cmd += ["-lcrypto"]
        build = subprocess.run(cmd, cwd=work, timeout=900, capture_output=True, text=True)
        if build.returncode != 0:
            raise AssertionError(f"weakopscheck build refused:\n{build.stderr[-4000:]}")
        cls.check_result = subprocess.run([str(work / "weakopscheck")], cwd=work,
                                 timeout=300, capture_output=True, text=True)

    def test_positive_mstg_unlifted_derefs_and_finalize_accepted(self):
        self.assertEqual((self.check_result.returncode, self.check_result.stdout),
                         (0, "JvmProductionWeakopsCheck: ok\n"), self.check_result.stderr)

    def test_negative_mstg_illicit_physical_results_refused(self):
        # The check exits nonzero naming the case if any illicit
        # ["addr"] / ["int","addr"] deref or ["int","unlifted"]
        # finalizeWeak# mutation is wrongly accepted.
        self.assertEqual((self.check_result.returncode, self.check_result.stderr),
                         (0, ""), self.check_result.stdout + self.check_result.stderr)


if __name__ == "__main__":
    unittest.main()
