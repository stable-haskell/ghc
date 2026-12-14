#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Installed signed Int, Int64/Word64 and nullary IO () callbacks (dyn256), via the JVM scheduler. T1679 (System.Mem/Control.Exception) needs the real combined GHC_JVM_TESTSUITE_BOOT_JAR; all other cases keep standalone libexec boot.jar."""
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
BADVOID = "module Main where\nimport Foreign\nforeign import ccall safe \"dynamic\" dyn_v :: FunPtr (Int -> IO ()) -> Int -> IO ()\ng :: FunPtr (Int -> IO ()) -> Int -> IO ()\ng fp x = dyn_v fp x\nmain :: IO ()\nmain = return ()\n"
BADTWO = "{-# LANGUAGE ForeignFunctionInterface #-}\nmodule Main where\nimport Foreign\nimport Data.Int\nforeign import ccall safe \"dynamic\" dyn_t :: FunPtr (Int64 -> Int64 -> Int64) -> Int64 -> Int64 -> Int64\ng :: FunPtr (Int64 -> Int64 -> Int64) -> Int64 -> Int64 -> Int64\ng fp x y = dyn_t fp x y\nmain :: IO ()\nmain = return ()\n"
BADMIX = "{-# LANGUAGE ForeignFunctionInterface #-}\nmodule Main where\nimport Foreign\nimport Data.Int\nimport Data.Word\nforeign import ccall safe \"dynamic\" dyn_m :: FunPtr (Word64 -> Int64) -> Word64 -> Int64\ng :: FunPtr (Word64 -> Int64) -> Word64 -> Int64\ng fp x = dyn_m fp x\nmain :: IO ()\nmain = return ()\n"
PTR = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
foreign import ccall safe "dynamic" dyn_p :: FunPtr (Ptr Int -> Int) -> Ptr Int -> Int
g :: FunPtr (Ptr Int -> Int) -> Ptr Int -> Int
g fp x = dyn_p fp x
main :: IO ()
main = return ()"""


class DynWord115TriadTest(InstalledCompilerFixture):
    def combined(self):
        boot = Path(os.environ.get("GHC_JVM_TESTSUITE_BOOT_JAR", ""))
        if not boot.is_file(): self.skipTest("set GHC_JVM_TESTSUITE_BOOT_JAR to the real combined production-boot-closure jar")
        return boot
    def app(self, name, src, ok=True, boot=None):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        boot = boot or (self.libexec / "boot.jar")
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
        if ok:
            self.assertEqual(result.returncode, 0, result.stderr[-1500:])
            return result.stdout
        self.assertNotEqual(result.returncode, 0, result.stdout[-500:])
        return result.stdout + result.stderr

    def test_regression_exact_upstream_ffi006(self):
        src = Path(os.environ["GHC_SRC"]) / "testsuite/tests/ffi/should_run/ffi006.hs"
        self.assertEqual(self.app("ffi006", src.read_text()), b"84\n84\n")

    def test_positive_triple_variant_and_two_int_payload(self):
        self.assertEqual(self.app("variant", VARIANT), b"126\n-21\n")
        self.assertEqual(self.app("add", ADD), b"42\n")

    def test_regression_dyn256_ffi019_and_t1679_exact(self):
        root = Path(os.environ["GHC_SRC"]) / "testsuite/tests/ffi/should_run"
        self.assertEqual(self.app("ffi019", (root / "ffi019.hs").read_text()), b"4\n6\n")
        self.assertEqual(self.app("t1679", (root / "T1679.hs").read_text(), boot=self.combined()), b"5000050000\nok\n")

    def test_regression_dyn256_ffi008_raised_exact(self):
        root = Path(os.environ["GHC_SRC"]) / "testsuite/tests/ffi/should_run"
        out = self.app("ffi008", (root / "ffi008.hs").read_text(), ok=False)
        self.assertIn(b"this is an error", out)

    def test_positive_dyn256_variants(self):
        root = Path(os.environ["GHC_SRC"]) / "testsuite/tests/ffi/should_run"
        o19 = (root / "ffi019.hs").read_text()
        v19 = (o19.replace("x + 1", "x + 10").replace("x + 2", "x + 5")
               .replace("call_w fp 4", "call_w fp 37").replace("call_i fp 3", "call_i fp (32 :: Int64)"))
        self.assertNotEqual(v19, o19); self.assertEqual(self.app("ffi019v", v19), b"42\n42\n")
        o8 = (root / "ffi008.hs").read_text(); raised = o8.replace("this is an error", "dyn256 boom")
        self.assertNotEqual(raised, o8); self.assertIn(b"dyn256 boom", self.app("ffi008v", raised, ok=False))
        ot = (root / "T1679.hs").read_text(); t = ot.replace("sum [1..100000]", "sum [1..10]")
        self.assertNotEqual(t, ot); self.assertEqual(self.app("t1679v", t, boot=self.combined()), b"55\nok\n")

    def test_negative_unsafe_float_and_pointer_payload_refused(self):
        for name, src in (("Unsafe", UNSAFE), ("Float", FLOAT), ("Ptr", PTR),
                          ("VoidPayload", BADVOID), ("Int64Two", BADTWO),
                          ("Word64Mix", BADMIX), ("Broken", "module Broken where\nx :: Int ->\n")):
            with self.subTest(name=name):
                land = self.workdir(name)
                (land / "Main.hs").write_text(src)
                args = ["--target=jvm", "--rts-abi=production", "--boot-archive",
                        "--boot-jar", self.libexec / "boot.jar", "Main.hs", "-o", "bad.jar"]
                r = self.compile(self.ghc, args, "bad.jar", land, ok=False)
                if name != "Broken":
                    self.assertIn(b"dynamic-ffi", r.stderr)
