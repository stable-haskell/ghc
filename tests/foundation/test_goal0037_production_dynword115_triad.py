#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Installed signed Int callbacks, through the real JVM scheduler and verifier."""
import os
from pathlib import Path
import subprocess
import zipfile
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
from tests.foundation.test_goal0037_production_createcheck115_triad import PROBE

FFI006 = """-- !!! Test that we can call a foreign import "wrapper" using foreign
-- import "dynamic", in both IO and non-IO flavours.
import Foreign
import Foreign.C
type IOF = Int -> IO Int
type F   = Int ->    Int
foreign import ccall "wrapper" wrap_f    :: F -> IO (FunPtr F)
foreign import ccall "wrapper" wrap_f_io :: IOF -> IO (FunPtr IOF)
foreign import ccall "dynamic" f    :: FunPtr F   -> F
foreign import ccall "dynamic" f_io :: FunPtr IOF -> IOF
double :: Int -> Int
double x = x * 2
double_io :: Int -> IO Int
double_io x = return (x * 2)
main = do
  double1 <- wrap_f double
  print (f double1 42)
  double2 <- wrap_f_io double_io
  x <- f_io double2 42
  print x"""
VARIANT = FFI006.replace("x * 2", "x * 3").replace("print (f double1 42)", "print (f double1 (20 + 22))").replace("x <- f_io double2 42", "x <- f_io double2 (-7)")
ADD = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
type Add = Int -> Int -> Int
foreign import ccall "wrapper" wrap_add :: Add -> IO (FunPtr Add)
foreign import ccall safe "dynamic" add_dyn :: FunPtr Add -> Add
add :: Add
add x y = x + y
main :: IO ()
main = do
  fp <- wrap_add add
  print (add_dyn fp 20 22)"""
UNSAFE = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
foreign import ccall unsafe "dynamic" dyn_u :: FunPtr (Int -> Int) -> Int -> Int
g :: FunPtr (Int -> Int) -> Int -> Int
g fp x = dyn_u fp x
main :: IO ()
main = return ()"""
FLOAT = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
foreign import ccall safe "dynamic" dyn_d :: FunPtr (Double -> Double) -> Double -> Double
g :: FunPtr (Double -> Double) -> Double -> Double
g fp x = dyn_d fp x
main :: IO ()
main = return ()"""
PTR = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
foreign import ccall safe "dynamic" dyn_p :: FunPtr (Ptr Int -> Int) -> Ptr Int -> Int
g :: FunPtr (Ptr Int -> Int) -> Ptr Int -> Int
g fp x = dyn_p fp x
main :: IO ()
main = return ()"""


class DynWord115TriadTest(InstalledCompilerFixture):
    def app(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        boot = self.libexec / "boot.jar"
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar", boot,
                "--entry", "main", "-o", "app.jar", "Main.hs"]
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
        result = self.run_jar(jar)
        self.assertEqual(result.returncode, 0, result.stderr[-1500:])
        return result.stdout

    def test_regression_exact_upstream_ffi006(self):
        src = Path(os.environ["GHC_SRC"]) / "testsuite/tests/ffi/should_run/ffi006.hs"
        self.assertEqual(self.app("ffi006", src.read_text()), b"84\n84\n")

    def test_positive_triple_variant_and_two_int_payload(self):
        self.assertEqual(self.app("variant", VARIANT), b"126\n-21\n")
        self.assertEqual(self.app("add", ADD), b"42\n")

    def test_negative_unsafe_float_and_pointer_payload_refused(self):
        for name, src in (("Unsafe", UNSAFE), ("Float", FLOAT), ("Ptr", PTR),
                          ("Broken", "module Broken where\nx :: Int ->\n")):
            with self.subTest(name=name):
                land = self.workdir(name)
                (land / "Main.hs").write_text(src)
                args = ["--target=jvm", "--rts-abi=production", "--boot-archive",
                        "--boot-jar", self.libexec / "boot.jar", "Main.hs", "-o", "bad.jar"]
                r = self.compile(self.ghc, args, "bad.jar", land, ok=False)
                if name != "Broken":
                    self.assertIn(b"dynamic-ffi", r.stderr)
