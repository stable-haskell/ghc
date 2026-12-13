#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Nested signed64 safe-dynamic callbacks through the installed compiler.

Regression: a Haskell callback that re-enters itself through the
pinned ``safe`` ``dynamic`` import, counting its ``Int`` argument
down to ``0``, nests six deep -- beyond the four safe-I/O workers
the prior scheduler parked each level on, so it wedged with no
timeout.  Here the fixture's bounded run turns that hang into a
failure and the fixed scheduler must complete it.

Positive (+): the 1-arg and 2-arg pure boundaries nest through
``dynamic`` (depth 2 and a six-level countdown chain).

Negative (-), pinned semantics (ffi008): the generated wrapper's
top handler owns callback exceptions, so a caller-side ``try``
cannot catch them.  A throwing target exits the process with code
1 and an uncaught report naming the error; ``exitWith
(ExitFailure 3)`` in the target exits 3.  Both are observed as
subprocesses because the exit terminates the whole program.

Only signed64 ``Int`` payloads over safe ``dynamic`` are used (the
supported production shape); no raw FFM.  Exact stderr text is not
asserted, only exit status, the reported message, and that the
caller's ``try`` never observes the exception.  Missing installed
inputs skip via the shared fixture.
"""
import subprocess
import unittest
import zipfile
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
from tests.foundation.test_goal0037_production_createcheck115_triad import PROBE

NEST6 = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
type IOF = Int -> IO Int
foreign import ccall "wrapper" wrap_io :: IOF -> IO (FunPtr IOF)
foreign import ccall safe "dynamic" dyn_io :: FunPtr IOF -> IOF
step :: IORef (FunPtr IOF) -> IOF
step ref x = if x <= 0 then return 0 else do f <- readIORef ref; y <- dyn_io f (x - 1); return (y + 1)
main :: IO ()
main = do
  ref <- newIORef nullFunPtr
  fp <- wrap_io (step ref)
  writeIORef ref fp
  r <- dyn_io fp 6
  print r"""
BOUNDARY = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
type F1 = Int -> Int
type F2 = Int -> Int -> Int
foreign import ccall "wrapper" wrap1 :: F1 -> IO (FunPtr F1)
foreign import ccall "wrapper" wrap2 :: F2 -> IO (FunPtr F2)
foreign import ccall safe "dynamic" dyn1 :: FunPtr F1 -> F1
foreign import ccall safe "dynamic" dyn2 :: FunPtr F2 -> F2
main :: IO ()
main = do
  fa <- wrap1 (\\x -> x * 10)
  fb <- wrap1 (\\x -> dyn1 fa x + 1)
  print (dyn1 fb 4)
  g1 <- wrap2 (\\a _ -> a)
  g2 <- wrap2 (\\a n -> if n <= 0 then a else dyn2 g1 (a + 1) (n - 1))
  g3 <- wrap2 (\\a n -> if n <= 0 then a else dyn2 g2 (a + 1) (n - 1))
  g4 <- wrap2 (\\a n -> if n <= 0 then a else dyn2 g3 (a + 1) (n - 1))
  g5 <- wrap2 (\\a n -> if n <= 0 then a else dyn2 g4 (a + 1) (n - 1))
  g6 <- wrap2 (\\a n -> if n <= 0 then a else dyn2 g5 (a + 1) (n - 1))
  print (dyn2 g6 10 6)"""
THROW = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
import Control.Exception (SomeException, try)
type IOF = Int -> IO Int
foreign import ccall "wrapper" wrap_io :: IOF -> IO (FunPtr IOF)
foreign import ccall safe "dynamic" dyn_io :: FunPtr IOF -> IOF
main :: IO ()
main = do
  fp <- wrap_io (\\_ -> error "boom-nest129")
  r <- (try (dyn_io fp 41) :: IO (Either SomeException Int))
  case r of
    Left _ -> print "caught-nest129"
    Right v -> print v"""
EXIT3 = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
import Control.Exception (SomeException, try)
import System.Exit (ExitCode (..), exitWith)
type IOF = Int -> IO Int
foreign import ccall "wrapper" wrap_io :: IOF -> IO (FunPtr IOF)
foreign import ccall safe "dynamic" dyn_io :: FunPtr IOF -> IOF
main :: IO ()
main = do
  fp <- wrap_io (\\_ -> exitWith (ExitFailure 3))
  r <- (try (dyn_io fp 41) :: IO (Either SomeException Int))
  case r of
    Left _ -> print "caught-nest129"
    Right v -> print v"""


class Nest129TriadTest(InstalledCompilerFixture):
    def build(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                self.libexec / "boot.jar", "--entry", "main", "-o", "app.jar", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        jar = land / "app.jar"
        with zipfile.ZipFile(jar) as z:
            self.assertIn("hs/main/Main.class", z.namelist())
            self.assertFalse(any(n.startswith("bridge/") for n in z.namelist()))
            self.assertIn(b"requestAdjustor", z.read("hs/main/Main.class"))
        (land / "LoaderProbe.java").write_text(PROBE)
        rts = self.libexec / "rts-classes"
        subprocess.run([self.jdk / "javac", "-cp", rts, "LoaderProbe.java"],
                       cwd=land, timeout=120, check=True)
        probe = self.run_program([self.jdk / "java", "-Xmx256m", "-XX:-UsePerfData",
                                  "-cp", f"{rts}:{land}:{jar}", "LoaderProbe", jar, "hs/main/Main"])
        self.assertEqual(probe.returncode, 0, probe.stderr)
        self.assertIn(b"LOADER-OK hs/main/Main", probe.stdout)
        return jar

    def test_regression_six_deep_dynamic_callbacks_complete(self):
        # Prior scheduler: each nested dynamic parked on the bounded
        # safe-I/O lane, so six deep wedged until the run timeout.
        # The callback argument (6,5,...,0) terminates the recursion.
        result = self.run_jar(self.build("nest6", NEST6))
        self.assertEqual(result.returncode, 0, result.stderr[-1500:])
        self.assertEqual(result.stdout, b"6\n")

    def test_positive_one_and_two_arg_nested_boundary(self):
        result = self.run_jar(self.build("boundary", BOUNDARY))
        self.assertEqual(result.returncode, 0, result.stderr[-1500:])
        self.assertEqual(result.stdout, b"41\n15\n")

    def test_negative_throwing_and_exitfailure_targets_uncaught(self):
        thrown = self.run_jar(self.build("throw", THROW))
        self.assertEqual(thrown.returncode, 1, thrown.stderr[-1500:])
        self.assertIn(b"boom-nest129", thrown.stderr)
        self.assertNotIn(b"caught-nest129", thrown.stdout)
        exited = self.run_jar(self.build("exit3", EXIT3))
        self.assertEqual(exited.returncode, 3, exited.stderr[-1500:])
        self.assertNotIn(b"caught-nest129", exited.stdout)


if __name__ == "__main__":
    unittest.main()
