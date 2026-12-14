#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 nullverify302: minusAddr# against nullPtr.

Regression: pinned primops T4442, compiled using its CPP pragma and the
installed library paths, matches the pinned stdout plus the linefeed
from the final putStrLn. The pre-fix run printed Addr# mismatches and then
ClassCastException, casting StablePtr to Addr.

Positive (+): pinned ffi T2917a stays silent (allocaBytes/alloca
alignment via minusPtr nullPtr). A second program accepts a registered
newStablePtr, signed forward and reverse around null, and legitimate
interior offsets.

Negative (-): freeStablePtr, then castStablePtrToPtr minus nullPtr,
refuses with REFUSED and no Java ClassCastException. Opt-in boot jar is
GHC_JVM_TESTSUITE_BOOT_JAR (real combined production-boot-closure).
"""
from __future__ import annotations
import os, shutil, unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

RAW = Path("/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src")
LIVE = """{-# LANGUAGE ScopedTypeVariables #-}
module Main where
import Foreign
import Foreign.StablePtr
main = allocaBytes 64 $ \\(raw :: Ptr ()) -> do
  let p = raw `plusPtr` (16 :: Int)
      fwd = p `minusPtr` nullPtr
      rev = nullPtr `minusPtr` p
  putStrLn ("SIGN " ++ show (fwd > 0 && rev < 0 && fwd + rev == 0))
  putStrLn ("OFF " ++ show ((p `plusPtr` 24) `minusPtr` (p `plusPtr` (-8))))
  putStrLn ("DELTA " ++ show (((p `plusPtr` 24) `minusPtr` nullPtr) - fwd))
  putStrLn ("NEG " ++ show (((p `plusPtr` (-8)) `minusPtr` nullPtr) - fwd))
  sp <- newStablePtr ()
  let q = castStablePtrToPtr sp
      sf = q `minusPtr` nullPtr
      sr = nullPtr `minusPtr` q
  putStrLn ("STABLE " ++ show (sf > 0 && sr < 0 && sf + sr == 0))
"""
STALE = """module Main where
import Foreign.Ptr (nullPtr, minusPtr)
import Foreign.StablePtr (newStablePtr, freeStablePtr, castStablePtrToPtr)
import Control.Exception (evaluate)
import System.IO (hFlush, stdout)
main = do
  sp <- newStablePtr ()
  let p = castStablePtrToPtr sp
  freeStablePtr sp
  putStrLn "FREED"
  hFlush stdout
  evaluate (p `minusPtr` nullPtr) >>= print
"""
COPY_BITS = r"""{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import Foreign.Ptr (minusPtr, nullPtr)
import GHC.Exts
import GHC.IO (IO(..))
import GHC.Stable (StablePtr(..), castStablePtrToPtr, deRefStablePtr, newStablePtr)
import GHC.Word (Word64(..))
import System.IO (hFlush, stdout)

-- Read the actual bytes of a registered cell and copy just the word into
-- another array. Neither the new array nor this offset was registered.
copyBits :: StablePtr Int -> IO (Word64, StablePtr Int, StablePtr Int)
copyBits (StablePtr live) = IO $ \s0 ->
  case newByteArray# 16# s0 of
    (# s1, src #) -> case writeWord8ArrayAsStablePtr# src 1# live s1 of
      s2 -> case readWord8ArrayAsStablePtr# src 1# s2 of
        (# s3, real #) -> case readWord8ArrayAsWord64# src 1# s3 of
          (# s4, w #) -> case newByteArray# 16# s4 of
            (# s5, dst #) -> case writeWord8ArrayAsWord64# dst 3# w s5 of
              s6 -> case readWord8ArrayAsStablePtr# dst 3# s6 of
                (# s7, raw #) -> (# s7, (W64# w, StablePtr real, StablePtr raw) #)

main :: IO ()
main = do
  sp <- newStablePtr (42 :: Int)
  (word, real, raw) <- copyBits sp
  print (word == fromIntegral (castStablePtrToPtr sp `minusPtr` nullPtr))
  deRefStablePtr real >>= print
  hFlush stdout
  deRefStablePtr raw >>= print
"""
LIVE_OUT = b"SIGN True\nOFF 32\nDELTA 24\nNEG -8\nSTABLE True\n"


class PointerFixture(InstalledCompilerFixture):
    def setUp(self):
        clang = shutil.which("clang") or shutil.which("cc") or "/usr/bin/clang"
        if Path(clang).is_file():
            bindir = str(Path(clang).resolve().parent)
            if bindir not in self.child["PATH"].split(":"):
                self.child["PATH"] = self.child["PATH"] + ":" + bindir

    def boot(self):
        jar = Path(os.environ.get("GHC_JVM_TESTSUITE_BOOT_JAR", ""))
        if not jar.is_file():
            self.skipTest("set GHC_JVM_TESTSUITE_BOOT_JAR to the real combined production-boot-closure jar")
        return jar

    def tree(self):
        root = Path(os.environ["GHC_SRC"]) if os.environ.get("GHC_SRC") else RAW
        if not (root / "testsuite/tests").is_dir():
            self.skipTest("set GHC_SRC to the pinned GHC 9.14.1 tree")
        return root

    def run_hs(self, name, src):
        land = self.cwd / name
        land.mkdir()
        (land / "Main.hs").write_text(src, encoding="utf-8")
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar", str(self.boot()),
                "--entry", "main", "-o", name + ".jar"]
        args.append("Main.hs")
        self.compile(self.ghc, args, name + ".jar", land)
        return self.run_jar(land / (name + ".jar"))


class NullVerify302Triad(PointerFixture):
    def test_regression_pinned_t4442_golden(self):
        src = self.tree() / "testsuite/tests/primops/should_run/T4442.hs"
        golden = src.with_suffix(".stdout")
        if not src.is_file() or not golden.is_file():
            self.skipTest("pinned T4442.hs/.stdout missing")
        res = self.run_hs("t4442", src.read_text(encoding="utf-8"))
        blob = res.stdout + res.stderr
        self.assertNotIn(b"ClassCast", blob)
        self.assertNotIn(b"actual val", res.stdout)
        self.assertEqual(res.returncode, 0, blob[-2000:])
        self.assertEqual(res.stderr, b"")
        # The golden stops at the final #. The source uses putStrLn.
        self.assertTrue(golden.read_bytes().endswith(b"Double#"))
        self.assertEqual(res.stdout, golden.read_bytes() + b"\n")

    def test_positive_t2917a_stable_and_signed_offsets(self):
        src = self.tree() / "testsuite/tests/ffi/should_run/T2917a.hs"
        if not src.is_file():
            self.skipTest("pinned T2917a.hs missing")
        align = self.run_hs("t2917a", src.read_text(encoding="utf-8"))
        self.assertEqual((align.returncode, align.stdout, align.stderr), (0, b"", b""),
                         (align.stdout + align.stderr)[-2000:])
        live = self.run_hs("live302", LIVE)
        self.assertEqual((live.returncode, live.stdout, live.stderr), (0, LIVE_OUT, b""),
                         (live.stdout + live.stderr)[-2000:])

    def test_negative_copying_id_bytes_cannot_authorize_dereference(self):
        res = self.run_hs("copy314", COPY_BITS)
        self.assertEqual(res.stdout, b"True\n42\n", res.stderr[-1600:])
        self.assertNotEqual(res.returncode, 0)
        self.assertIn(b"REFUSED: non-StablePtr carrier", res.stderr)
        self.assertNotIn(b"ClassCast", res.stderr)

    def test_negative_freed_stable_ptr_minus_null_refused(self):
        res = self.run_hs("stale302", STALE)
        blob = res.stdout + res.stderr
        self.assertEqual(res.stdout, b"FREED\n", blob[-2000:])
        self.assertNotEqual(res.returncode, 0)
        self.assertIn(b"REFUSED", res.stderr)
        self.assertNotIn(b"ClassCast", blob)
        self.assertNotIn(b"classcast", blob.lower())


if __name__ == "__main__":
    unittest.main()
