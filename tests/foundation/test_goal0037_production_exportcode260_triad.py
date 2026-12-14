#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (exportcode260): checked local export lowering triad.

Regression: pre-fix, the same-module ``foreign export ccall fin`` /
``foreign import ccall "fin" finptr`` pair (ffi016) lowered the
import as an ordinary native ``ccall safe`` static call, which the
production kernel refuses (no C ``fin`` exists on this target).

Positive (+): the exact reserved node
``MForeignStatic "ghcjvm-local-ccall" "safe" symbol True`` over
``[stable binder, env Addr, arg Addr, State#]`` with physical
result ``[]`` lowers to the suspended ``MallocOps.requestLocalExport``
transfer; the checked ``$fstable`` wrapper runs as a scheduler child
and prints the real pointees. Exact installed ffi016 prints
``66 55``; a value variant prints its own pointees, proving real
execution rather than a canned answer.

Negative (-): an export whose result is not ``IO ()``, an unsafe
export, and an import-only ``finptr`` (no checked same-module
export) all refuse compilation fail-closed with no jar: no native
fallback by any route.
"""
from __future__ import annotations
import glob
import os
import unittest
import zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)


def ffi016_source() -> str:
    env = os.environ.get("GHC_SRC", "")
    roots = [Path(env)] if env else []
    roots += [Path(p) for p in sorted(glob.glob("/nix/store/*ghc-9.14.1-raw-src"))]
    for root in roots:
        src = root / "testsuite/tests/ffi/should_run/ffi016.hs"
        if src.is_file():
            return src.read_text()
    raise unittest.SkipTest("installed ffi016.hs not found (set GHC_SRC)")


class ExportCode260TriadTest(InstalledCompilerFixture):
    def app(self, name, src, ok=True):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        boot = self.libexec / "boot.jar"
        args = ["--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(boot), "--entry", "main",
                "-o", "app.jar", "Main.hs"]
        res = self.compile(self.ghc, args, "app.jar", land, ok=ok)
        if not ok:
            return res.stdout + res.stderr
        jar = land / "app.jar"
        with zipfile.ZipFile(jar) as z:
            self.assertIn("hs/main/Main.class", z.namelist())
            cls = z.read("hs/main/Main.class")
            self.assertIn(b"requestLocalExport", cls)
            self.assertNotIn(b"invokeForeign", cls)
        result = self.run_jar(jar)
        self.assertEqual(result.returncode, 0, result.stderr[-1500:])
        return result.stdout

    def test_regression_exact_installed_ffi016(self):
        self.assertEqual(self.app("ffi016", ffi016_source()), b"66 55\n")

    def test_positive_variant_real_pointees(self):
        src = (ffi016_source()
               .replace("(55 :: Int)", "(41 :: Int)")
               .replace("(66 :: Int)", "(17 :: Int)"))
        self.assertEqual(self.app("ffi016v", src), b"17 41\n")

    def test_negative_export_shape_mismatch_refused(self):
        src = ffi016_source().replace(
            "foreign export ccall fin :: Ptr Int -> Ptr Int -> IO ()",
            "foreign export ccall fin :: Ptr Int -> Ptr Int -> IO Int")
        self.assertTrue(self.app("badexport", src, ok=False))

    def test_negative_unsafe_and_import_only_refused(self):
        unsafe = ffi016_source().replace(
            "foreign export ccall fin", "foreign export ccall unsafe fin")
        self.assertTrue(self.app("unsafeexport", unsafe, ok=False))
        import_only = ffi016_source().replace(
            "foreign export ccall fin :: Ptr Int -> Ptr Int -> IO ()\n", "")
        self.assertTrue(self.app("importonly", import_only, ok=False))


if __name__ == "__main__":
    unittest.main()
