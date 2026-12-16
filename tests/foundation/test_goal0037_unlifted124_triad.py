#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 unlifted124 triad: ready-ref cases must not box error thunks.

Regression: ``ByteArray`` ``stimes`` at ``Int`` maxBound (and the
``2^62 * 4`` wrap-to-zero sibling) silently succeeded at WHNF and
then faulted with ``ClassCastException: Thunk -> ByteArray`` when
fully forced, instead of raising ``ErrorCall size overflow``. The
unlifted-case continuation bound whatever reference lane ``r[0]``
held -- including the lifted ``stimesOverflowErr`` CAF thunk a
checked unlifted allocation returns on overflow -- directly as the
ready ``ByteArray#`` carrier. Fix: ``lowerReadyRefCase`` reuses the
``DemandWHNF`` continuation guard, which ENTERs a thunk before any
frame is popped and binds ready carriers (never thunks) as-is.
Positive (+): exact small multipliers on both the ``Int`` and
``Integer`` routes (0, 1, 3) and the ``timesInt2#`` primitive lanes.
Negative (-): negative multipliers on both routes still raise the
upstream ``ErrorCall``, no Java fault escapes, and a missing boot
jar refuses the compile fail-closed. Behavioural: drives the real
installed compiler on a staged temp fixture mirroring the case117
probe; skipped (not passed) when installed assets are absent.
"""
from __future__ import annotations
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path


def _env(*names):
    for n in names:
        v = os.environ.get(n)
        if v:
            return v
    return None


GHC = _env("G37_INSTALLED_GHC", "GHC_JVM_EXE_GHC")
BOOT = _env("G37_BOOT_JAR", "GHC_JVM_PRODUCTION_BOOT_CLOSURE_JAR")
COMPILE_T, RUN_T = 600, 180

MAIN_HS = r"""{-# LANGUAGE MagicHash, UnboxedTuples, TypeApplications #-}
module Main where

import Control.Exception
import Data.Semigroup (stimes)
import Data.Array.Byte (ByteArray)
import GHC.Exts (Int(..), Int#, IsList(..), timesInt2#)

probeTimes :: Int -> Int -> (Int, Int, Int)
probeTimes (I# x#) (I# y#) = case timesInt2# x# y# of
  (# f#, hi#, lo# #) -> (I# f#, I# hi#, I# lo#)

small22 :: ByteArray
small22 = fromList [1, 2]

report :: String -> IO Int -> IO ()
report label act = do
  r <- try @SomeException act
  case r of
    Left e -> putStrLn (label ++ ": EXC " ++ show e)
    Right n -> putStrLn (label ++ ": Right " ++ show n)

reportErr :: String -> IO a -> IO ()
reportErr label act = do
  r <- try @ErrorCall act
  case r of
    Left e -> putStrLn (label ++ ": ErrorCall " ++ show e)
    Right _ -> putStrLn (label ++ ": no ErrorCall")

main :: IO ()
main = do
  print (maxBound @Int)
  print (maxBound @Int > 0)
  print (toInteger (maxBound @Int) > 0)
  print (probeTimes maxBound 2)
  print (probeTimes maxBound 3)
  print (probeTimes 3 4)
  print (probeTimes maxBound 1)
  reportErr "P2 evaluate stimesInt-maxBound [1,2]"
    (evaluate (stimes @ByteArray @Int maxBound small22))
  report "P3 fullforce len stimesInt-maxBound [1,2]"
    (evaluate $ length (toList (stimes @ByteArray @Int maxBound small22)))
  reportErr "P4a evaluate stimesInteger-maxBound [1,2]"
    (evaluate (stimes @ByteArray @Integer (toInteger (maxBound @Int)) small22))
  report "P4b fullforce len stimesInteger-maxBound [1,2]"
    (evaluate $ length (toList (stimes @ByteArray @Integer (toInteger (maxBound @Int)) small22)))
  report "P5 fullforce len stimesInt-2^62 [1,2,3,4]"
    (evaluate $ length (toList (stimes @ByteArray @Int (2 ^ 62) (fromList [1, 2, 3, 4]))))
  reportErr "P6a evaluate stimesInt-(-1) [1,2]"
    (evaluate (stimes @ByteArray @Int (-1) small22))
  report "P6b fullforce len stimesInt-3 [1,2] (expect 6)"
    (evaluate $ length (toList (stimes @ByteArray @Int 3 small22)))
  report "Q1 fullforce len stimesInteger-3 [1,2] (expect 6)"
    (evaluate $ length (toList (stimes @ByteArray @Integer 3 small22)))
  report "Q2 fullforce len stimesInt-0 [1,2] (expect 0)"
    (evaluate $ length (toList (stimes @ByteArray @Int 0 small22)))
  report "Q3 fullforce len stimesInt-1 [1,2] (expect 2)"
    (evaluate $ length (toList (stimes @ByteArray @Int 1 small22)))
  reportErr "Q4 evaluate stimesInteger-(-2) [1,2]"
    (evaluate (stimes @ByteArray @Integer (-2) small22))
"""

EXPECTED = [
    "9223372036854775807",
    "True",
    "True",
    "(1,0,-2)",
    "(1,1,9223372036854775805)",
    "(0,0,12)",
    "(0,0,9223372036854775807)",
    "P2 evaluate stimesInt-maxBound [1,2]: ErrorCall Data.Array.Byte.stimes: size overflow",
    "P3 fullforce len stimesInt-maxBound [1,2]: EXC Data.Array.Byte.stimes: size overflow",
    "P4a evaluate stimesInteger-maxBound [1,2]: ErrorCall Data.Array.Byte.stimes: size overflow",
    "P4b fullforce len stimesInteger-maxBound [1,2]: EXC Data.Array.Byte.stimes: size overflow",
    "P5 fullforce len stimesInt-2^62 [1,2,3,4]: EXC Data.Array.Byte.stimes: size overflow",
    "P6a evaluate stimesInt-(-1) [1,2]: ErrorCall stimes @ByteArray: negative multiplier",
    "P6b fullforce len stimesInt-3 [1,2] (expect 6): Right 6",
    "Q1 fullforce len stimesInteger-3 [1,2] (expect 6): Right 6",
    "Q2 fullforce len stimesInt-0 [1,2] (expect 0): Right 0",
    "Q3 fullforce len stimesInt-1 [1,2] (expect 2): Right 2",
    "Q4 evaluate stimesInteger-(-2) [1,2]: ErrorCall stimes @ByteArray: negative multiplier",
]
FAULTS = ("ClassCastException", "ghc-jvm: fault", "ENTER of non-closure")


def _find_tool(name):
    cands = []
    java_home = os.environ.get("JAVA_HOME", "")
    if java_home:
        cands.append(os.path.join(java_home, "bin", name))
    cands.append(shutil.which(name) or "")
    return next((c for c in cands if c and Path(c).is_file()), "")


class Unlifted124Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.java = _find_tool("java")
        if not (GHC and BOOT and cls.java) or not Path(BOOT).is_file():
            raise unittest.SkipTest(
                "need installed ghc, production boot jar and Temurin java")
        cls.tmp = Path(tempfile.mkdtemp(prefix="unlifted124-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        cls.stage = cls.tmp / "src"
        cls.stage.mkdir()
        (cls.stage / "Main.hs").write_text(MAIN_HS)
        cls.runs = {}
        for opt in ("-O0", "-O1"):
            cls.runs[opt] = cls._build_run(opt)

    @classmethod
    def _compile(cls, opt, jar, boot):
        args = [GHC, "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(boot), "--entry", "main", opt,
                "-o", str(jar), "Main.hs"]
        return subprocess.run(args, cwd=str(cls.stage),
                              capture_output=True, text=True,
                              timeout=COMPILE_T)

    @classmethod
    def _build_run(cls, opt):
        jar = cls.stage / f"app{opt}.jar"
        res = cls._compile(opt, jar, BOOT)
        if res.returncode:
            raise AssertionError((opt, (res.stdout + res.stderr)[-3000:]))
        if not jar.is_file() or jar.stat().st_size == 0:
            raise AssertionError(f"{opt}: compiler did not publish a nonempty jar")
        run = subprocess.run(
            [cls.java, "-Xverify:all", "-Xss1m", "-Xmx256m", "-XX:ActiveProcessorCount=2",
             "--enable-native-access=ALL-UNNAMED", "-XX:-UsePerfData",
             f"-Djava.io.tmpdir={cls.stage}", "-jar", str(jar)],
            cwd=str(cls.stage), capture_output=True, text=True,
            timeout=RUN_T)
        if run.stderr:
            raise AssertionError((opt, run.returncode, run.stderr[-3000:]))
        return run.stdout, run.returncode

    def test_regression_overflow_errorcall_both_opts(self):
        want = "\n".join(EXPECTED) + "\n"
        for opt, (out, rc) in self.runs.items():
            with self.subTest(opt=opt):
                self.assertEqual(rc, 0, out[-3000:])
                self.assertEqual(out, want)
                for fault in FAULTS:
                    self.assertNotIn(fault, out)

    def test_positive_exact_controls_both_routes(self):
        for opt, (out, _rc) in self.runs.items():
            with self.subTest(opt=opt):
                for line in EXPECTED[:7] + EXPECTED[13:17]:
                    self.assertIn(line, out)

    def test_negative_refusals_fail_closed(self):
        for opt, (out, _rc) in self.runs.items():
            with self.subTest(opt=opt):
                self.assertIn(EXPECTED[12], out)
                self.assertIn(EXPECTED[17], out)
                for fault in FAULTS:
                    self.assertNotIn(fault, out)
        jar = self.stage / "noboot.jar"
        res = self._compile("-O0", jar, self.stage / "no-such-boot.jar")
        self.assertNotEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertFalse(jar.exists())


if __name__ == "__main__":
    unittest.main()
