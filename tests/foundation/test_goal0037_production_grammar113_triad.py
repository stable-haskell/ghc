#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Check that the adapter and ghc accept the same ASCII warning grammar."""
from __future__ import annotations
import os, re, sys, tempfile, unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
GOOD = ["-Wall", "-Werror", "-Wunused-imports", "-Wno-unused-imports",
        "-Werror=missing-methods", "-Wwarn=extra", "-Wno-error=all",
        "-Wx-custom", "-Wno-x-custom-1", "-Wdeprecations",
        "-Werror=x-custom", "-fwarn-unused-imports",
        "-fno-warn-name-shadowing", "-fwarn-tabs"]
NONASCII = ["-fwarn-α", "-fno-warn-café", "-fwarn-aα", "-Wx-café",
            "-Wno-x-α", "-Werror=x-café", "-Wwarn=x-café",
            "-Wno-error=x-α"]

class ProductionGrammar113Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="grammar113-")
        self.addCleanup(tmp.cleanup); self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text(
            "module Main where\nmain :: IO ()\nmain = pure ()\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)
    def ghcd_slice(self, start, end):
        text = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text(encoding="utf-8")
        return text[text.index(start):text.index(end)]

    def test_regression_nonascii_refused_at_translator(self):
        for bad in NONASCII:
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                self.translate(["-c", bad, "Main.hs"])
    def test_positive_ascii_spellings_preserved_verbatim(self):
        got = self.translate(["--make", "-c", *GOOD, "Main.hs"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-c", *GOOD, "Main.hs"])
        got = self.translate(["-Wall", "Main.hs", "-oapp.jar"])
        self.assertEqual(got[5:], ["--entry", "main", "-Wall",
                                   "Main.hs", "-oapp.jar"])
    def test_positive_pinned_name_group_parity_with_adapter(self):
        names = self.ghcd_slice("validWarningName n = n `elem`",
                                "validWarningGroupName ::")
        groups = self.ghcd_slice("validWarningGroupName n = n `elem`",
                                 "validCustomWarningCategory ::")
        self.assertEqual(set(re.findall(r'"([^"]+)"', names)),
                         set(adapter._WARNING_NAMES))
        self.assertEqual(set(re.findall(r'"([^"]+)"', groups)),
                         set(adapter._WARNING_GROUP_NAMES))
    def test_negative_malformed_spellings_refuse(self):
        for bad in ("-Wfoo", "-Wl,-z,now", "-Werror=", "-Werror=bogus-xyz",
                    "-fwarn-", "-fwarn-Upper", "-fwarn-unused-imports=x",
                    "-fno-warn-", "-Wx-", "-optc-Wall"):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                self.translate(["-c", bad, "Main.hs"])


class GrammarCompiler(InstalledCompilerFixture):
    def _unused(self, land):
        source = land / "Hello.hs"
        source.write_text(source.read_text().replace(
            "import System.IO", "import Data.Maybe (isJust)\nimport System.IO"))
    def test_positive_real_warning_output(self):
        land = self.workdir("gramvis"); self._unused(land)
        cmd = argv_mod.production_argv(
            ["--make", "-v0", "-Wall", "-Wunused-imports", "Hello.hs", "-o", "Hello.jar"],
            self.libexec / "boot.jar")
        result = self.compile(self.ghc, cmd, "Hello.jar", land)
        self.assert_jar(land / "Hello.jar")
        self.assertIn(b"unused", result.stderr.lower())
    def test_regression_nonascii_malformed_cli_refuses_on_real_door(self):
        land = self.workdir("grambad"); self._unused(land)
        for bad in ("-fwarn-α", "-Wx-café"):
            cmd = ["--make", "--target=jvm", "--rts-abi=production",
                   "--boot-jar", str(self.libexec / "boot.jar"),
                   bad, "-c", "Hello.hs"]
            with self.subTest(bad=bad):
                self.compile(self.ghc, cmd, "Hello.jar", land, ok=False)


if __name__ == "__main__":
    unittest.main()
