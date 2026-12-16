#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""T16918a lowers a discarded result of unsafe memset to the JVM fill.
Exercise the installed production compiler and ensure the safe variant
still refuses before it emits any archive.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURES = ROOT / "tests/foundation/fixtures/memset-io"
LOWER = ROOT / "native-hs/mstg/JvmProductionLower.hs"
UNSAFE_DECL = 'foreign import ccall unsafe "string.h" memset'
SAFE_DECL = 'foreign import ccall safe "string.h" memset'
SIG = ":: Ptr a -> CInt -> CSize -> IO ()"
FULL_IMPORT = "import Foreign.C.Types (CInt(..), CSize(..))"
SAFE_TUPLE = '("ccall","safe","memset",[])'


def _read(path):
    return path.read_text(encoding="utf-8")


class MemsetIOStaticTriad(unittest.TestCase):
    def test_regression_fixtures_carry_constructors_and_pinned_shape(self):
        for name, decl in (("MemsetIO.hs", UNSAFE_DECL),
                           ("MemsetIOSafeBad.hs", SAFE_DECL)):
            text = _read(FIXTURES / name)
            self.assertIn(FULL_IMPORT, text, name)
            self.assertIn(decl, text, name)
            self.assertIn(SIG, text, name)

    def test_positive_unsafe_memset_reaches_discard_rows(self):
        lower = _read(LOWER)
        self.assertEqual(lower.count(
            'RtsCall "ccall" "unsafe" "memset"'), 4)
        self.assertEqual(lower.count("RtsAddrDiscard"), 8)
        self.assertIn("[RtsAddr, RtsInt \"int32\", RtsLong \"word64\"] "
                      "(Just RtsAddrDiscard)", lower)

    def test_negative_no_safe_memset_row_admitted(self):
        lower = _read(LOWER)
        self.assertNotIn('RtsCall "ccall" "safe" "memset"', lower)
        self.assertNotIn('RtsCall "capi" "safe" "memset"', lower)
        self.assertIn(SAFE_DECL, _read(FIXTURES / "MemsetIOSafeBad.hs"))


class MemsetIOInstalledTriad(unittest.TestCase):
    """Installed legs: skip unless GHC_JVM_EXE_GHC is set (never fake)."""

    def setUp(self):
        ghc = os.environ.get("GHC_JVM_EXE_GHC", "")
        if not ghc or not Path(ghc).is_file():
            raise unittest.SkipTest(
                f"missing GHC_JVM_EXE_GHC installed binary: {ghc!r}")
        self.ghc = str(Path(ghc).resolve())
        self.boot = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR")
                         or Path(ghc).parent.parent / "libexec/ghc-jvm/boot.jar").resolve()
        self.assertTrue(self.boot.is_file(), str(self.boot))
        tmp = tempfile.TemporaryDirectory(prefix="memset-io-")
        self.addCleanup(tmp.cleanup)
        self.land = Path(tmp.name)

    def _compile_only(self, fixture, outname):
        work = self.land / outname
        work.mkdir()
        src = work / fixture.name
        shutil.copyfile(fixture, src)
        hi = work / "hi"
        hi.mkdir()
        cmd = [self.ghc, "--make", "-c", "--target=jvm",
               "--rts-abi=production", "--boot-jar", str(self.boot),
               "-hidir", "hi", "-odir", "hi", src.name]
        if profile := os.environ.get("GHC_JVM_TEST_COMPILER_PROFILE"):
            cmd = ["/usr/bin/sandbox-exec", "-f", profile, *cmd]
        res = subprocess.run(cmd, cwd=work, capture_output=True, text=True,
                             timeout=180)
        return res, work

    def test_positive_installed_unsafe_memset_compiles(self):
        res, work = self._compile_only(FIXTURES / "MemsetIO.hs", "unsafe")
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertGreater((work / "hi/MemsetIO.hi").stat().st_size, 0)
        with zipfile.ZipFile(work / "hi/MemsetIO.jar") as archive:
            classes = [name for name in archive.namelist()
                       if name.endswith("/MemsetIO.class")]
            self.assertEqual(len(classes), 1, archive.namelist())
            self.assertEqual(archive.read(classes[0])[:4], bytes.fromhex("cafebabe"))
            self.assertIsNone(archive.testzip())

    def test_negative_installed_safe_memset_refused(self):
        res, work = self._compile_only(
            FIXTURES / "MemsetIOSafeBad.hs", "safe")
        self.assertNotEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertIn("unsupported foreign call or signature", res.stderr)
        self.assertIn(SAFE_TUPLE, res.stderr)
        self.assertEqual(list(work.rglob("*.jar")), [],
                         "refused compile left a jar")


if __name__ == "__main__":
    unittest.main()
