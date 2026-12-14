#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 weak256 triad: levity-polymorphic weak/stable derefs.
Regression: pinned UnliftedStablePtr/UnliftedWeakPtr refused in JvmProductionLower
(deRefStablePtr# ["unlifted"]: want ["lifted"]; deRefWeak# ["int","unlifted"]: want
["int","lifted"]) although payload is a_levpoly and lifted/unlifted share the lane.
Positive (+): pinned sources run exact .stdout; lifted derefs unchanged; key read
via readMutVar# after direct unIO performGC (no keepAlive# around GC) stays live
in continuation so deRefWeak# stays 1; MSTG accepted. Negative (-): illicit MSTG
deRefStablePtr# ["addr"], deRefWeak# ["int","addr"], finalizeWeak# ["int","unlifted"]
refuse fail-closed naming primop. Opt-in via GHC_JVM_TESTSUITE_BOOT_JAR.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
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
LIVEKEPT = b"""{-# LANGUAGE BlockArguments, MagicHash, UnboxedTuples #-}
module Main where
import GHC.Exts
import GHC.IO
import System.Mem (performGC)
main :: IO ()
main = do
  res <- IO \\s0 ->
    case newMVar# s0 of
      (# s1, mvar #) ->
        case newMutVar# False s1 of
          (# s2, v #) ->
            case newByteArray# 42# s2 of
              (# s3, ba# #) ->
                case mkWeak# v ba# (fin mvar) s3 of
                  (# s4, wk #) ->
                    case unIO performGC s4 of
                      (# s5, _ #) ->
                        case deRefWeak# wk s5 of
                          (# s6, i, _ #) ->
                            case readMutVar# v s6 of
                              (# s7, b #) -> (# s7, [show (I# i), show b] #)
  print res
fin mvar s0 = case putMVar# mvar "finalised!" s0 of s1 -> (# s1, () #)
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

    def test_positive_live_key_not_finalised_after_gc(self):
        land = self.build("LiveKept", LIVEKEPT, "LiveKept.jar")
        res = self.run_jar(land / "LiveKept.jar")
        self.assertEqual((res.returncode, res.stderr), (0, b""), res.stderr[-2000:])
        self.assertEqual(res.stdout, b'["1","False"]\n')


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
