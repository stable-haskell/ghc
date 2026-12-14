#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 nullverify302: minusAddr# against nullPtr.

Regression: pinned primops T4442, compiled -cpp with the rts include
that provides MachDeps.h (and ghcautoconf.h), matches the pinned stdout
golden line for line. The pre-fix run printed Addr# mismatches and then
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
ORACLE_LIB = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/lib")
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
LIVE_OUT = b"SIGN True\nOFF 32\nDELTA 24\nNEG -8\nSTABLE True\n"


class NullVerify302Triad(InstalledCompilerFixture):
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

    def rts_include(self):
        for root in ((self.libexec / "lib").resolve(), ORACLE_LIB):
            if not root.is_dir():
                continue
            for hit in sorted(root.glob("*/rts-*/include/MachDeps.h")):
                if (hit.parent / "ghcautoconf.h").is_file():
                    return hit.parent
        self.skipTest("rts include with MachDeps.h and ghcautoconf.h not found")

    def run_hs(self, name, src, cpp=False):
        land = self.cwd / name
        land.mkdir()
        (land / "Main.hs").write_text(src, encoding="utf-8")
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar", str(self.boot()),
                "--entry", "main", "-o", name + ".jar"]
        if cpp:
            args += ["-cpp", "-I" + str(self.rts_include())]
        args.append("Main.hs")
        self.compile(self.ghc, args, name + ".jar", land)
        return self.run_jar(land / (name + ".jar"))

    def test_regression_pinned_t4442_golden(self):
        src = self.tree() / "testsuite/tests/primops/should_run/T4442.hs"
        golden = src.with_suffix(".stdout")
        if not src.is_file() or not golden.is_file():
            self.skipTest("pinned T4442.hs/.stdout missing")
        res = self.run_hs("t4442", src.read_text(encoding="utf-8"), cpp=True)
        blob = res.stdout + res.stderr
        self.assertNotIn(b"ClassCast", blob)
        self.assertNotIn(b"actual val", res.stdout)
        self.assertEqual(res.returncode, 0, blob[-2000:])
        self.assertEqual(res.stderr, b"")
        self.assertEqual(res.stdout, golden.read_bytes())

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
