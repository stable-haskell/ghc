#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Installed signed Int adjustor callbacks run as fresh bound incalls.

Regression (astra131 item 4): a copied parent mask / unbound callback
fiber reports the caller's masking and ``bound=False``. Pinned GHC
9.14.1 instead creates the incall TSO fresh: ``createThread`` zeroes
``tso->flags`` (``rts/Threads.c``), so ``rts_inCall`` starts
``Unmasked`` (``rts/RtsAPI.c``), and ``scheduleWaitThread`` binds it
(``tso->bound = task->incall``, ``rts/Schedule.c``), so
``isCurrentThreadBound`` is ``True`` -- while the suspended safe-call
parent retains its own mask. The callback encodes
``10*x + maskCode + (bound ? 100 : 0)`` in its ``Int`` result
(``Unmasked=0``, ``MaskedInterruptible=1``, ``MaskedUninterruptible=2``).

Positive (+): repeated independent invocations under
``uninterruptibleMask_`` each start fresh, and the parent still
reports ``MaskedUninterruptible`` afterwards.

Negative (-): a callback raising ``exitWith (ExitFailure 7)`` exits
the program with code 7; the caller's ``try`` cannot catch it and no
result/``after`` output is produced.
"""
import subprocess
import zipfile
from tests.foundation.test_goal0037_production_dynword115_triad import (
    DynWord115TriadTest,
)
from tests.foundation.test_goal0037_production_createcheck115_triad import PROBE

HEADER = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Control.Concurrent (isCurrentThreadBound)
import Control.Exception (MaskingState(..), SomeException, getMaskingState,
  mask_, try, uninterruptibleMask_)
import Foreign
import System.Exit (ExitCode(..), exitWith)
type Cb = Int -> IO Int
foreign import ccall "wrapper" wrap_cb :: Cb -> IO (FunPtr Cb)
foreign import ccall safe "dynamic" dyn_cb :: FunPtr Cb -> Cb
"""
PROBE_INC = """maskCode :: MaskingState -> Int
maskCode Unmasked = 0
maskCode MaskedInterruptible = 1
maskCode MaskedUninterruptible = 2
probe :: Cb
probe x = do
  ms <- getMaskingState
  bound <- isCurrentThreadBound
  return (x * 10 + maskCode ms + if bound then 100 else 0)
"""
REGRESSION = HEADER + PROBE_INC + """main :: IO ()
main = do
  fp <- wrap_cb probe
  mask_ $ do
    r <- dyn_cb fp 4
    print r
    getMaskingState >>= print
"""
POSITIVE = HEADER + PROBE_INC + """main :: IO ()
main = do
  fp <- wrap_cb probe
  uninterruptibleMask_ $ do
    r1 <- dyn_cb fp 5
    r2 <- dyn_cb fp (-3)
    print r1
    print r2
    getMaskingState >>= print
"""
HOSTILE = HEADER + """boom :: Cb
boom _ = exitWith (ExitFailure 7)
main :: IO ()
main = do
  fp <- wrap_cb boom
  r <- (try (dyn_cb fp 1) :: IO (Either SomeException Int))
  case r of
    Left _ -> putStrLn "caught"
    Right v -> print v
  putStrLn "after"
"""


class Bound133TriadTest(DynWord115TriadTest):
    def build(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                self.libexec / "boot.jar", "--entry", "main", "-o", "app.jar",
                "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        jar = land / "app.jar"
        with zipfile.ZipFile(jar) as z:
            self.assertIn("hs/main/Main.class", z.namelist())
            self.assertIn(b"requestAdjustor", z.read("hs/main/Main.class"))
        (land / "LoaderProbe.java").write_text(PROBE)
        rts = self.libexec / "rts-classes"
        subprocess.run([self.jdk / "javac", "-cp", rts, "LoaderProbe.java"],
                       cwd=land, timeout=120, check=True)
        probe = self.run_program([self.jdk / "java", "-Xmx256m",
                                  "-XX:-UsePerfData", "-cp", f"{rts}:{land}:{jar}",
                                  "LoaderProbe", jar, "hs/main/Main"])
        self.assertEqual(probe.returncode, 0, probe.stderr)
        self.assertIn(b"LOADER-OK hs/main/Main", probe.stdout)
        return jar

    def test_regression_masked_parent_callback_unmasked_bound(self):
        # 4*10 + Unmasked(0) + bound(100) = 140; parent keeps its mask.
        self.assertEqual(self.app("regression", REGRESSION),
                         b"140\nMaskedInterruptible\n")

    def test_positive_repeated_uninterruptible_independent_invocations(self):
        # 5*10+100=150, -3*10+100=70; parent keeps MaskedUninterruptible.
        self.assertEqual(self.app("positive", POSITIVE),
                         b"150\n70\nMaskedUninterruptible\n")

    def test_negative_callback_exit_not_catchable_by_caller(self):
        result = self.run_jar(self.build("hostile", HOSTILE))
        self.assertEqual(result.returncode, 7, result.stderr[-1500:])
        self.assertEqual(result.stdout, b"")
        self.assertNotIn(b"caught", result.stdout + result.stderr)
        self.assertNotIn(b"after", result.stdout)
