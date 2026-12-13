#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Exercise the direct production typecheck-only option parser."""
import subprocess
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture


class TypecheckOperands(InstalledCompilerFixture):
    def check(self, tag, flags, *, ok=False):
        land = self.workdir(tag)
        (land / "Foo.hs").write_text("module Foo where\nx :: Int\nx = 42\n")
        args = [self.ghc, "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", self.libexec / "boot.jar", *flags]
        result = subprocess.run(args, cwd=land, env=self.child, timeout=240, capture_output=True)
        self.assertEqual(result.returncode == 0, ok, result.stderr[-1200:])
        self.assertFalse(self.hits.exists())
        if not ok:
            self.assertIn(b"ghc: refusing:", result.stderr)
            self.assertEqual(result.stdout, b"")
            self.assertFalse(list(land.rglob("*.hi")))
        for suffix in (".jar", ".class", ".o"):
            self.assertFalse(list(land.rglob("*" + suffix)))
        return land, result

    def test_regression_hidir_crossing_fno_code(self):
        for n, extra in enumerate([[], ["-fwrite-interface"]]):
            _, failure = self.check(f"bad{n}", ["-hidir", "-fno-code", "-c", "-c",
                                                "Foo.hs", "-fno-code", *extra])
            self.assertIn(b"missing argument to flag -hidir", failure.stderr)

    def test_positive_write_interface_in_requested_dir(self):
        land, _ = self.check("hi", ["-fno-code", "-hidir", "hi", "-c", "-i", ".",
                                   "-fwrite-interface", "Foo.hs", "-fno-code"], ok=True)
        self.assertGreater((land / "hi/Foo.hi").stat().st_size, 0)
        self.assertFalse((land / "Foo.hi").exists())

    def test_negative_no_option_as_operand_or_entry_override(self):
        for n, pair in enumerate([["-hidir", "-fwrite-interface"], ["-i", "-fno-code"],
                                  ["-package-db", "-fno-code"], ["-main-is", "Foo"]]):
            self.check(f"reject{n}", ["-c", *pair, "Foo.hs", "-fno-code"])
