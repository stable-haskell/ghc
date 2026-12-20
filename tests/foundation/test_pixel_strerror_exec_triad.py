#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: unsafe ``strerror`` exec through installed ghc.

Regression: the pinned T14125 row ``ccall unsafe "string.h"
strerror :: IOErrno UnixReturn -> IO CString`` was refused as an
unsupported foreign call/signature (delta2683.log:858).  Base
4908005ad lowers exactly that shape through the existing generic
FFM downcall (``MallocOps.invokeForeign("strerror","int32->addr")``,
errno captured under F4 into ``DeviceErrno``, borrowed libc static
string never freed); no RTS change, no allowlist widening -- the
``safe``/``capi``/non-function spellings, wrong lanes and wrong
result reps keep refusing in the family's own name.

Behavioural installed tests (coordinator-run): the exact upstream
T14125.hs compiles through the installed unified ghc; a
self-contained harness calling ``ccall unsafe strerror`` on known
errnos and reading the returned ``CString`` with ``peekCString``
runs byte-identically (modulo the platform's own libc text, never
a machine golden) to the same source built by the pinned native
GHC oracle under ``LC_ALL=C`` on both pinned JVM 25s; malformed
and out-of-family variants (safe spelling, int64 lane, int32
result, truncated source) refuse with no jar published.
"""
from __future__ import annotations

import os
import subprocess
import unittest
import zipfile
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

# Verbatim pinned upstream ffi/should_compile/T14125.hs (9.14).
T14125_SRC = """{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE TypeFamilies #-}
module T14125 where

import Foreign.C.String
import Foreign.C.Types

data UnixReturn

data family IOErrno a
newtype instance IOErrno UnixReturn = UnixErrno CInt

foreign import ccall unsafe "string.h"
  strerror :: IOErrno UnixReturn -> IO CString

foreign import ccall unsafe "HsBase.h __hscore_get_errno"
  get_errno :: IO (IOErrno UnixReturn)
"""

HARNESS_SRC = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt(..))

foreign import ccall unsafe "string.h"
  strerror :: CInt -> IO CString

main :: IO ()
main = do
  lit2 <- strerror 2 >>= peekCString
  putStrLn lit2
  mapM_ (\\e -> strerror e >>= peekCString >>= putStrLn)
    ([2, 22, 0, 999999] :: [CInt])
"""

SAFE_SRC = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt(..))

foreign import ccall safe "string.h"
  strerror :: CInt -> IO CString

main :: IO ()
main = strerror 2 >>= peekCString >>= putStrLn
"""

INT64_SRC = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.String (CString, peekCString)
import Data.Int (Int64)

foreign import ccall unsafe "string.h"
  strerror :: Int64 -> IO CString

main :: IO ()
main = strerror 2 >>= peekCString >>= putStrLn
"""

WRONG_RESULT_SRC = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.Types (CInt(..))

foreign import ccall unsafe "string.h"
  strerror :: CInt -> IO CInt

main :: IO ()
main = strerror 2 >>= print
"""

MALFORMED_SRC = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Foreign.C.Types (CInt(..))

foreign import ccall unsafe "string.h"
  strerror :: CInt ->

main :: IO ()
main = pure ()
"""


class PixelStrerrorExecTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal)

    def _args(self, *tail):
        boot = Path(os.environ.get("GHC_JVM_TESTSUITE_BOOT_JAR", ""))
        if not boot.is_file():
            self.skipTest("set GHC_JVM_TESTSUITE_BOOT_JAR to the combined Pixel archive")
        return ["--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(boot), *tail]

    def _run_vm(self, java, jar):
        cmd = [str(java), "-Xverify:all", "-Xmx256m",
               "--enable-native-access=ALL-UNNAMED",
               f"-Djava.io.tmpdir={self.cwd}",
               "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
               "-jar", str(jar)]
        return self.run_program(cmd)

    def test_regression_t14125_compiles_installed(self):
        land = self.workdir("t14125")
        (land / "T14125.hs").write_text(T14125_SRC, encoding="utf-8")
        args = self._args("-c", "T14125.hs")
        res = subprocess.run([str(self.ghc), *args], cwd=land,
                             env=self.child, capture_output=True,
                             timeout=240)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        jars = list(land.rglob("*.jar"))
        self.assertTrue(jars, "T14125 published no jar")
        found = False
        for jar in jars:
            with zipfile.ZipFile(jar) as z:
                if any(n.endswith("T14125.class") for n in z.namelist()):
                    found = True
        self.assertTrue(found, "no jar contains T14125.class")

    def test_positive_strerror_exec_matches_native_both_jvms(self):
        land = self.workdir("exec")
        (land / "Main.hs").write_text(HARNESS_SRC, encoding="utf-8")
        jar_args = self._args("--entry", "main", "-o", "app.jar", "Main.hs")
        self.compile(self.ghc, jar_args, "app.jar", land)
        jar = land / "app.jar"

        native_env = dict(os.environ, LANG="C", LC_ALL="C")
        native_exe = land / "native_app"
        comp = subprocess.run(
            [str(self.native_ghc), "-o", str(native_exe), "Main.hs"],
            cwd=land, timeout=300, capture_output=True, env=native_env)
        self.assertEqual(comp.returncode, 0, comp.stderr[-2000:])
        self.assertTrue(native_exe.is_file())
        native = self.run_program([str(native_exe)])
        self.assertEqual(native.returncode, 0, native.stderr[-1000:])
        self.assertEqual(native.stderr, b"")
        lines = native.stdout.decode("utf-8", "replace").splitlines()
        # lit-2, var-2, var-22, var-0, var-999999: every readback is a
        # real libc string, the two errno-2 reads agree, and errno 22
        # does not collapse onto errno 2's text.
        self.assertEqual(len(lines), 5, native.stdout)
        self.assertTrue(all(lines), native.stdout)
        self.assertEqual(lines[0], lines[1], native.stdout)
        self.assertNotEqual(lines[1], lines[2], native.stdout)

        for java in self.vms:
            r = self._run_vm(java, jar)
            self.assertEqual(r.returncode, 0,
                             f"{java}: {r.stderr[-1000:]!r}")
            self.assertEqual(r.stdout, native.stdout,
                             f"{java} strerror text diverges from "
                             f"native libc oracle")
            self.assertEqual(r.stderr, b"")

    def test_negative_out_of_family_shapes_refused_no_jar(self):
        cases = [("safe", SAFE_SRC), ("int64-lane", INT64_SRC),
                 ("wrong-result", WRONG_RESULT_SRC),
                 ("malformed", MALFORMED_SRC)]
        for tag, src in cases:
            with self.subTest(tag=tag):
                land = self.workdir(f"neg-{tag}")
                (land / "Main.hs").write_text(src, encoding="utf-8")
                args = self._args("--entry", "main", "-o", "app.jar",
                                  "Main.hs")
                res = self.compile(self.ghc, args, "app.jar", land,
                                   ok=False)
                self.assertTrue(res.stderr.strip(),
                                f"{tag}: refusal printed no diagnostic")


if __name__ == "__main__":
    unittest.main()
