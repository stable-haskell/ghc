# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Check the installed link destination without deleting stale files first."""
import os
from pathlib import Path
import subprocess
import sys
import zipfile

from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
from unified_testsuite_argv import production_argv  # noqa: E402

LIB = b'module Lib (message) where\nmessage :: String\nmessage = "graph main"\n'
APP = b'module Main where\nimport Lib\nmain :: IO ()\nmain = putStrLn message\n'


class GraphOutput269(InstalledCompilerFixture):
    def launch(self, work, roots, main="Main.main", extra=()):
        # The fixture's compile() removes an existing destination, which
        # would mask both a stale executable and a symlink overwrite.
        old = Path.cwd()
        try:
            os.chdir(work)
            argv = production_argv([*roots, "-v0", "-main-is", main, *extra],
                                   self.libexec / "boot.jar")
        finally:
            os.chdir(old)
        p = subprocess.run([self.ghc, *argv], cwd=work, env=self.child,
                           timeout=900, capture_output=True)
        self.assertFalse(self.hits.exists())
        self.assertEqual(len(p.stdout), 0, p.stdout[:40])
        return p

    def sources(self, tag):
        work = self.workdir(tag)
        (work / "Lib.hs").write_bytes(LIB)
        (work / "App.hs").write_bytes(APP)
        return work

    def check_jar(self, result, artifact):
        self.assertEqual(result.returncode, 0, result.stderr[-1200:])
        self.assertTrue(zipfile.is_zipfile(artifact))
        ran = self.run_jar(artifact)
        self.assertEqual(ran.returncode, 0, ran.stderr[-1200:])
        self.assertEqual(ran.stdout, b"graph main\n")

    def test_regression_lib_precedes_differently_named_main(self):
        work = self.sources("unrelated-first")
        (work / "Lib").write_bytes(b"preserve")
        (work / "App").write_bytes(b"stale")
        result = self.launch(work, ["Lib.hs", "App.hs"])
        self.assertEqual((work / "Lib").read_bytes(), b"preserve")
        self.check_jar(result, work / "App")

    def test_positive_explicit_o_lib_precedes_main(self):
        # Regression lane with explicit -o: root Lib.hs is also found
        # as ./Lib.hs through App's import; one file, no duplicate.
        work = self.sources("explicit-o")
        result = self.launch(work, ["Lib.hs", "App.hs"], extra=["-o", "chosen.jar"])
        self.check_jar(result, work / "chosen.jar")
        self.assertFalse((work / "App").exists())

    def test_negative_two_different_files_claim_lib(self):
        work = self.sources("dup-lib")
        (work / "sub").mkdir()
        (work / "sub" / "Lib.hs").write_bytes(
            b'module Lib (message) where\nmessage :: String\nmessage = "other"\n')
        result = self.launch(work, ["Lib.hs", "sub/Lib.hs"])
        self.assertNotEqual(result.returncode, 0)
        self.assertIn(b"duplicate module Lib", result.stderr)
        self.assertIn(b"different source files", result.stderr)
        self.assertFalse((work / "App").exists())

    def test_positive_transitive_main_and_explicit_destination(self):
        work = self.sources("discovered")
        (work / "App.hs").rename(work / "Main.hs")
        (work / "Wrapper.hs").write_bytes(b"module Wrapper where\nimport Main ()\n")
        result = self.launch(work, ["Wrapper.hs"])
        self.assertFalse((work / "Wrapper").exists())
        self.check_jar(result, work / "Main")
        (work / "Main").write_bytes(b"preserve")
        result = self.launch(work, ["Main.hs"], extra=["-o", "chosen.jar"])
        self.assertEqual((work / "Main").read_bytes(), b"preserve")
        self.check_jar(result, work / "chosen.jar")

    def test_negative_alias_of_discovered_source(self):
        for link in ("hard", "symbolic", "dangling"):
            with self.subTest(link=link):
                work = self.sources(link)
                dest = work / "App"
                if link == "hard":
                    os.link(work / "Lib.hs", dest)
                else:
                    dest.symlink_to("Lib.hs" if link == "symbolic" else "missing")
                result = self.launch(work, ["App.hs"])
                self.assertNotEqual(result.returncode, 0)
                self.assertIn(b"--testsuite-implicit-output", result.stderr)
                self.assertIn(b"hardlink" if link == "hard" else b"symbolic link", result.stderr)
                self.assertEqual((work / "Lib.hs").read_bytes(), LIB)
                self.assertEqual((work / "App.hs").read_bytes(), APP)
                self.assertFalse((work / "missing").exists())

    def test_regression_short_alias_of_absolute_working_directory(self):
        # Model /tmp versus /private/tmp even when TMPDIR is canonical.
        work = self.sources("nested/actual")
        alias = self.cwd / "short"
        alias.symlink_to(work, target_is_directory=True)
        unrelated = self.cwd / "unrelated"
        unrelated.write_bytes(b"unchanged")
        dest = work / "App"
        dest.symlink_to(unrelated)
        arg = str(alias / "App.hs")
        failed = self.launch(work, [arg])
        self.assertEqual(unrelated.read_bytes(), b"unchanged")
        self.assertNotEqual(failed.returncode, 0)
        self.assertIn(b"symbolic link", failed.stderr)
        self.assertTrue(dest.is_symlink())
        dest.unlink()
        self.check_jar(self.launch(work, [arg]), dest)
