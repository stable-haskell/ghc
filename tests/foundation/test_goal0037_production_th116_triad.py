#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Multi-module TH on the installed JVM target with the testsuite closure."""
import os
from pathlib import Path
import unittest
import zipfile

from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture


class SpliceProviders(InstalledCompilerFixture):
    def build(self, name, target, files, ok=True):
        boot = Path(os.environ.get("GHC_JVM_TESTSUITE_BOOT_JAR", ""))
        if not boot.is_file():
            self.skipTest("set GHC_JVM_TESTSUITE_BOOT_JAR to the production boot and testsuite closure")
        land = self.workdir(name)
        for file, text in files.items():
            (land / file).write_text(text)
        result = self.run_program([self.ghc, "--make", "--target=jvm", "--rts-abi=production",
                                   "--boot-jar", boot, "-c", "-O0", "-v0", target, "-o", "Test.jar"])
        self.assertEqual(result.returncode == 0, ok, result.stderr[-1800:])
        self.assertNotIn(b"loadObj", result.stderr)
        self.assertFalse(self.hits.exists())
        self.assertFalse(list(land.rglob("*.o")))
        jar = land / "Test.jar"
        if ok:
            with zipfile.ZipFile(jar) as z:
                for file in files:
                    self.assertIn("hs/main/" + file[:-3] + ".class", z.namelist())
        else:
            self.assertFalse(jar.exists())
        return result

    def test_regression_t8540(self):
        src = Path(os.environ["GHC_SRC"]) / "testsuite/tests/th"
        self.build("upstream", "T8540.hs", {n: (src / n).read_text()
                   for n in ("T8540.hs", "T8540a.hs")})

    def test_positive_transitive_provider(self):
        self.build("transitive", "Client.hs", {
            "Client.hs": "{-# LANGUAGE TemplateHaskell #-}\nmodule Client where\n"
                         "import Provider\nv :: Int\nv = $foo\n",
            "Provider.hs": "{-# LANGUAGE TemplateHaskell #-}\nmodule Provider where\n"
                           "import Language.Haskell.TH\nimport Values\n"
                           "foo :: Q Exp\nfoo = [| val |]\n",
            "Values.hs": "module Values where\nval :: Int\nval = 7\n"})

    def test_negative_external_interpreter(self):
        r = self.build("external", "External.hs", {
            "External.hs": "{-# OPTIONS_GHC -fexternal-interpreter #-}\n"
                           "{-# LANGUAGE TemplateHaskell #-}\nmodule External where\n"
                           "import Provider\na :: Int\na = $foo\n",
            "Provider.hs": "{-# LANGUAGE TemplateHaskell #-}\nmodule Provider where\n"
                           "import Language.Haskell.TH\nfoo :: Q Exp\nfoo = [| 9 |]\n"}, ok=False)
        self.assertIn(b"interpreter", r.stderr)
