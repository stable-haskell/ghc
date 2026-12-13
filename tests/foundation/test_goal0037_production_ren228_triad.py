#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 ren228 triad: installed annrun01 on the combined jar.

Recovered from ren228 (e2b683551, g37-ser228) with its bogus-import
negative corrected to the real pinned-GHC diagnostic.

Regression: pinned annrun01 refused "unknown import (ghc-boot-9.14,
GHC.Serialized, deserializeWithData) in precompiled archive" because
the combined production-boot-closure jar carried no GHC.Serialized.
Positive (+): the verbatim pinned annrun01.hs/Annrun01_Help.hs, plus
the harness Config.hs from the Makefile ``config`` target (all.T
pre_cmd), compile installed/cold with the supplied ``-package ghc``
(all.T) through production_argv against the real combined jar, and
the jar runs to the exact pinned annrun01.stdout.  Config's cTop is
the installed ghc's libdir (libexec/ghc-jvm/lib, the installed
``--print-libdir``), not a source-tree path the cold sandbox denies.
Negative (-): bogus ``import GHC.SerializedBogus`` is refused by the
real GHC frontend as a missing module -- [GHC-87110] "Could not find
module" (GenericMissing) or [GHC-82272] "cannot be found locally"
(DriverModuleNotFound) naming GHC.SerializedBogus, in stdout+stderr,
never the JVM-lowering "unknown import", and with no jar.
Opt-in: skips unless GHC_JVM_TESTSUITE_BOOT_JAR names the real
combined jar; installed fixture env per installedcold78. No pinned
source rewrites.
"""
from __future__ import annotations
import os
import sys
import unittest
import zipfile
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as btc  # noqa: E402
from unified_testsuite_argv import production_argv  # noqa: E402

PINNED = (btc.PINNED_SOURCE / "testsuite/tests/annotations/should_run")
MISSING_CODES = (b"[GHC-87110]", b"[GHC-82272]")


class Ren228Installed(InstalledCompilerFixture):
    def combined(self):
        boot = Path(os.environ.get("GHC_JVM_TESTSUITE_BOOT_JAR", ""))
        if not boot.is_file():
            self.skipTest("set GHC_JVM_TESTSUITE_BOOT_JAR to the real "
                          "combined production-boot-closure jar")
        return boot

    def build(self, name, files, out, flags, ok=True):
        land = self.workdir(name)
        for fname, data in files.items():
            (land / fname).write_bytes(data)
        argv = production_argv(
            ["--make", *flags, "-o", out], self.combined())
        return land, self.compile(self.ghc, argv, out, land, ok=ok)

    def pinned_files(self):
        if not PINNED.is_dir():
            self.skipTest("pinned GHC source absent on this host")
        files = {n: (PINNED / n).read_bytes()
                 for n in ("annrun01.hs", "Annrun01_Help.hs")}
        # Makefile `config` target fixture, generated (not a pinned
        # rewrite): cTop is `ghc --print-libdir` for the installed ghc.
        ctop = str((self.libexec / "lib").resolve()).replace("\\", "\\\\")
        files["Config.hs"] = (
            "module Config where\n"
            "cTop :: String\n"
            f'cTop = "{ctop}"\n').encode()
        return files

    def test_regression_annrun01_installed_exact_stdout(self):
        land, _ = self.build("annrun01", self.pinned_files(),
                             "Annrun01.jar", ["-package", "ghc",
                                              "annrun01.hs"])
        self.assert_cold(land)
        res = self.run_jar(land / "Annrun01.jar")
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(res.stdout, (PINNED / "annrun01.stdout").read_bytes())
        self.assertEqual(res.stderr, b"")

    def test_positive_combined_jar_carries_serialized(self):
        with zipfile.ZipFile(self.combined()) as z:
            names = z.namelist()
        for suffix in ("/GHC/Serialized.class", "/GHC/Serialized.link.json"):
            self.assertTrue(any(n.startswith("hs/ghc-boot-")
                                and n.endswith(suffix) for n in names), suffix)

    def test_negative_bogus_serialized_import_missing_module(self):
        files = {"Bogus.hs": b"module Main where\n"
                             b"import GHC.SerializedBogus\n"
                             b"main :: IO ()\nmain = pure ()\n"}
        land, res = self.build("bogus", files, "Bogus.jar", ["Bogus.hs"],
                               ok=False)
        out = res.stdout + res.stderr
        self.assertIn(b"GHC.SerializedBogus", out)
        self.assertTrue(any(c in out for c in MISSING_CODES), out[-2000:])
        self.assertTrue(b"Could not find module" in out
                        or b"Could not load module" in out
                        or b"cannot be found locally" in out, out[-2000:])
        self.assertNotIn(b"unknown import", out.lower())
        self.assertFalse((land / "Bogus.jar").exists())


if __name__ == "__main__":
    unittest.main()
