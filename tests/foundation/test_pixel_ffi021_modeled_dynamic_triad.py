#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Literal unsafe dynamic calls to malloc and write (ffi021).

Regression (fail pre-fix): the pinned expansion folds the &malloc /
&write FunPtr imports into literal LabelLit "function" dynamic
targets, which a variable-only FunPtr check refused at compile time
-- exact upstream ffi021 could not compile at all.

Positive: the two statically proven literal pairs (malloc
word64->addr, write int32,addr,word64->word64) compile to direct
MallocOps.malloc / PosixFdOps.write calls staged in the fiber bank
and run end-to-end, including exact upstream ffi021, zero-size and
literal-width variants, and observable result values.

Negative (all refuse at compile time, no jar): a non-literal
variable target, a data label, an unknown literal symbol, a literal
whose name mismatches the proven signature, wrong-width payloads,
and every other unsafe dynamic shape. The ccall safe dynamic door
is untouched: its genuine adjustor shape still compiles to
requestAdjustor, and its addr-result shape still refuses.
"""
import os
from pathlib import Path
import shutil
import subprocess
import zipfile
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

VARIANT = """{-# LANGUAGE ForeignFunctionInterface #-}
import Foreign
import Foreign.C
type Malloc = CSize -> IO (Ptr ())
type Write = CInt -> Ptr CChar -> CSize -> IO CSize
foreign import ccall unsafe "&malloc" pmalloc:: FunPtr Malloc
foreign import ccall unsafe "dynamic" callMalloc :: FunPtr Malloc -> Malloc
foreign import ccall unsafe "&write" pwrite:: FunPtr Write
foreign import ccall unsafe "dynamic" callWrite :: FunPtr Write -> Write
main = do
  p <- callMalloc pmalloc 96
  free p
  withCStringLen "direct394\\n" $ \\(p,len) -> callWrite pwrite 1 p (fromIntegral len)
  return ()
"""
ZERO = """{-# LANGUAGE ForeignFunctionInterface #-}
import Foreign
import Foreign.C
type Malloc = CSize -> IO (Ptr ())
foreign import ccall unsafe "&malloc" pmalloc:: FunPtr Malloc
foreign import ccall unsafe "dynamic" callMalloc :: FunPtr Malloc -> Malloc
main = do
  p <- callMalloc pmalloc 0
  free p
  putStrLn "ok"
"""
VALUE_USE = """{-# LANGUAGE ForeignFunctionInterface #-}
import Foreign
import Foreign.C
type Malloc = CSize -> IO (Ptr ())
type Write = CInt -> Ptr CChar -> CSize -> IO CSize
foreign import ccall unsafe "&malloc" pmalloc:: FunPtr Malloc
foreign import ccall unsafe "dynamic" callMalloc :: FunPtr Malloc -> Malloc
foreign import ccall unsafe "&write" pwrite:: FunPtr Write
foreign import ccall unsafe "dynamic" callWrite :: FunPtr Write -> Write
main = do
  p <- callMalloc pmalloc 96
  if p == nullPtr then error "null direct ptr" else return ()
  withCStringLen "ab" $ \\(q,len0) -> do
    _ <- callWrite pwrite 1 q (fromIntegral len0)
    return ()
  n <- withCStringLen "hello\\n" $ \\(q,len) -> callWrite pwrite 1 q (fromIntegral len)
  free p
  if n == 6 then putStrLn "direct394-value-ok" else error "stale write result"
"""
LITERAL_WIDTHS = """{-# LANGUAGE ForeignFunctionInterface #-}
import Foreign
import Foreign.C
type Malloc = CSize -> IO (Ptr ())
type Write = CInt -> Ptr CChar -> CSize -> IO CSize
foreign import ccall unsafe "&malloc" pmalloc:: FunPtr Malloc
foreign import ccall unsafe "dynamic" callMalloc :: FunPtr Malloc -> Malloc
foreign import ccall unsafe "&write" pwrite:: FunPtr Write
foreign import ccall unsafe "dynamic" callWrite :: FunPtr Write -> Write
main = do
  p <- callMalloc pmalloc (64 :: CSize)
  n <- withCStringLen "width" $ \\(q,_len) -> callWrite pwrite (1 :: CInt) q (5 :: CSize)
  free p
  if n == 5 then putStrLn "direct394-width-ok" else error "bad literal-width write"
"""
NONLITERAL_TARGET = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
import Foreign.C
type Malloc = CSize -> IO (Ptr ())
foreign import ccall unsafe "dynamic" callMalloc :: FunPtr Malloc -> Malloc
g :: FunPtr Malloc -> Malloc
g fp n = callMalloc fp n
main :: IO ()
main = return ()
"""
DATA_LABEL_TARGET = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
import Foreign.C
import Unsafe.Coerce (unsafeCoerce)
type Malloc = CSize -> IO (Ptr ())
foreign import ccall unsafe "&ffi394_data_label" pdata :: Ptr Int
foreign import ccall unsafe "dynamic" callMalloc :: FunPtr Malloc -> Malloc
main :: IO ()
main = do
  _ <- callMalloc (unsafeCoerce pdata) 32
  putStrLn "unreachable"
"""
UNKNOWN_SYMBOL = """{-# LANGUAGE ForeignFunctionInterface #-}
import Foreign
import Foreign.C
type Malloc = CSize -> IO (Ptr ())
foreign import ccall unsafe "&w394_no_such_symbol_xyz" punknown:: FunPtr Malloc
foreign import ccall unsafe "dynamic" callMalloc :: FunPtr Malloc -> Malloc
main = do
  _ <- callMalloc punknown 32
  putStrLn "unreachable"
"""
MISMATCHED_SYMBOL = """{-# LANGUAGE ForeignFunctionInterface #-}
import Foreign
import Foreign.C
type Malloc = CSize -> IO (Ptr ())
foreign import ccall unsafe "&write" pwrite:: FunPtr Malloc
foreign import ccall unsafe "dynamic" callMalloc :: FunPtr Malloc -> Malloc
main = do
  _ <- callMalloc pwrite 32
  putStrLn "unreachable"
"""
WRONG_WIDTH_PAYLOAD = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main (main) where
import Data.Int (Int32)
import Foreign
import Foreign.C
type BadMalloc = Int32 -> IO (Ptr ())
foreign import ccall unsafe "&malloc" pmalloc:: FunPtr BadMalloc
foreign import ccall unsafe "dynamic" callBadMalloc :: FunPtr BadMalloc -> BadMalloc
main :: IO ()
main = do
  _ <- callBadMalloc pmalloc (32 :: Int32)
  putStrLn "unreachable"
"""
BAD_PAYLOAD = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main (main) where
import Foreign
import Foreign.C
type Bad = Double -> IO (Ptr ())
foreign import ccall unsafe "&malloc" pmalloc:: FunPtr Bad
foreign import ccall unsafe "dynamic" callBad :: FunPtr Bad -> Bad
main :: IO ()
main = do
  _ <- callBad pmalloc 1.5
  return ()
"""
UNSAFE_INT = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
foreign import ccall unsafe "dynamic" dyn_u :: FunPtr (Int -> Int) -> Int -> Int
g :: FunPtr (Int -> Int) -> Int -> Int
g fp x = dyn_u fp x
main :: IO ()
main = return ()
"""
SAFE_ADDR = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
import Foreign.C
type Malloc = CSize -> IO (Ptr ())
foreign import ccall safe "dynamic" callMalloc :: FunPtr Malloc -> Malloc
g :: FunPtr Malloc -> Malloc
g fp n = callMalloc fp n
main :: IO ()
main = return ()
"""
SAFE_INT_DYNAMIC = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
foreign import ccall safe "dynamic" dyn_s :: FunPtr (Int -> Int) -> Int -> Int
g :: FunPtr (Int -> Int) -> Int -> Int
g fp x = dyn_s fp x
main :: IO ()
main = return ()
"""


class Ffi394DirectLiteralDynamicTriadTest(InstalledCompilerFixture):
    def compile_jar(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                self.libexec / "boot.jar", "--entry", "main", "-o", "app.jar", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        return land / "app.jar"

    def compile_run(self, name, src, writes=True):
        jar = self.compile_jar(name, src)
        with zipfile.ZipFile(jar) as z:
            cls = z.read("hs/main/Main.class")
        self.assertIn(b"MallocOps", cls)
        if writes:
            self.assertIn(b"PosixFdOps", cls)
        self.assertNotIn(b"invokeModeledDynamic", cls)
        return self.run_jar(jar)

    def compile_refused(self, name, src, needle, *, opt=None):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        # Keep exported wrappers for the nonliteral and adjustor checks.
        # For width checks, compile an executable with a private &malloc.
        # At -O0 its payload is a binder. At -O1 it is a literal.
        mode = ["--boot-archive"] if opt is None else ["--make", "--entry", "main", opt]
        args = ["--target=jvm", "--rts-abi=production", *mode,
                "--boot-jar", self.libexec / "boot.jar", "Main.hs", "-o", "bad.jar"]
        r = self.compile(self.ghc, args, "bad.jar", land, ok=False)
        self.assertIn(needle, r.stderr)

    def test_regression_exact_upstream_ffi021(self):
        src = None
        for name in ("GHC_SRC", "GHC_PINNED_SRC", "GHC_JVM_SRC"):
            if not os.environ.get(name):
                continue
            root = Path(os.environ[name])
            for cand in (root / "testsuite/tests/ffi/should_run/ffi021.hs",
                         root / "tests/ffi/should_run/ffi021.hs"):
                if cand.is_file():
                    src = cand
                    break
            if src is not None:
                break
        if src is None:
            self.skipTest("set GHC_SRC/GHC_PINNED_SRC to the pinned GHC 9.14 tree")
        result = self.compile_run("ffi021", src.read_text())
        self.assertEqual(result.returncode, 0, result.stderr[-1500:])
        self.assertEqual(result.stdout, b"hello\n")

    def test_positive_variant_and_zero_size(self):
        result = self.compile_run("variant", VARIANT)
        self.assertEqual(result.returncode, 0, result.stderr[-1500:])
        self.assertEqual(result.stdout, b"direct394\n")
        result = self.compile_run("zero", ZERO, writes=False)
        self.assertEqual(result.returncode, 0, result.stderr[-1500:])
        self.assertEqual(result.stdout, b"ok\n")

    def test_native_oracle_control(self):
        native, _temurin, _graal = self.differential_tools()
        land = self.workdir("native")
        (land / "Main.hs").write_text(VARIANT)
        r = subprocess.run([str(native), "-o", "native-app", "Main.hs"],
                           cwd=land, timeout=300, capture_output=True)
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        timeout = shutil.which("timeout")
        self.assertIsNotNone(timeout)
        out = self.run_program([timeout, "-k", "5", "60", str(land / "native-app")])
        self.assertEqual(out.returncode, 0, out.stderr[-1500:])
        self.assertEqual(out.stdout, b"direct394\n")

    def test_regression_results_staged_in_fiber_bank(self):
        result = self.compile_run("valueuse", VALUE_USE)
        self.assertEqual(result.returncode, 0, result.stderr[-1500:])
        self.assertEqual(result.stdout, b"abhello\ndirect394-value-ok\n")

    def test_positive_literal_widths(self):
        result = self.compile_run("widths", LITERAL_WIDTHS)
        self.assertEqual(result.returncode, 0, result.stderr[-1500:])
        self.assertEqual(result.stdout, b"widthdirect394-width-ok\n")

    def test_safe_dynamic_control_still_uses_adjustor(self):
        jar = self.compile_jar("safefp", SAFE_INT_DYNAMIC)
        with zipfile.ZipFile(jar) as z:
            cls = z.read("hs/main/Main.class")
        self.assertIn(b"requestAdjustor", cls)
        self.assertNotIn(b"invokeModeledDynamic", cls)
        self.assertNotIn(b"PosixFdOps", cls)

    def test_negative_targets_refused_at_compile_time(self):
        lit = b"dynamic-ffi unsafe literal target"
        self.compile_refused("Nonliteral", NONLITERAL_TARGET, lit)
        self.compile_refused("DataLabel", DATA_LABEL_TARGET, lit)
        self.compile_refused("UnknownSym", UNKNOWN_SYMBOL, lit)
        self.compile_refused("Mismatched", MISMATCHED_SYMBOL, lit)

    def test_negative_widths_and_shapes_refused_at_compile_time(self):
        self.compile_refused("WrongWidth", WRONG_WIDTH_PAYLOAD,
                             b"direct-dynamic-ffi payload literal lane int32: want word64",
                             opt="-O1")
        self.compile_refused("WrongWidthVariable", WRONG_WIDTH_PAYLOAD,
                             b"direct-dynamic-ffi payload lane int32: want word64",
                             opt="-O0")
        self.compile_refused("BadPayload", BAD_PAYLOAD,
                             b"direct-dynamic-ffi payload argument has no derivable word64 lane",
                             opt="-O1")
        self.compile_refused("UnsafeInt", UNSAFE_INT, b"dynamic-ffi")
        self.compile_refused("SafeAddr", SAFE_ADDR, b"dynamic-ffi")
