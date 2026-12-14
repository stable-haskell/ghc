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

    def launchv(self, work, roots, verb, main="Main.main", extra=()):
        old = Path.cwd()
        try: os.chdir(work); argv = production_argv([*roots, verb, "-main-is", main, *extra], self.libexec / "boot.jar")
        finally: os.chdir(old)
        p = subprocess.run([self.ghc, *argv], cwd=work, env=self.child, timeout=900, capture_output=True)
        self.assertFalse(self.hits.exists()); return p

    def t13727(self, tag):
        work = self.workdir(tag); (work / "src-lib").mkdir(); (work / "src-exe").mkdir()
        (work / "src-lib/M1.hs").write_bytes(b"module M1 where\n")
        (work / "src-exe/Main.hs").write_bytes(b"module Main (main) where\nimport M1 ()\nmain :: IO ()\nmain = return ()\n")
        (work / "src-exe/AltMain.hs").write_bytes(b"module AltMain (alt_main) where\nimport Main\nalt_main :: IO ()\nalt_main = Main.main\n"); return work

    def test_regression_t13727g_missing_home_and_genuine_linking(self):
        work = self.t13727("t13727g"); r = self.launchv(work, ["src-exe/AltMain.hs"], "-v1", "AltMain.alt_main", ["-isrc-exe", "-isrc-lib", "-Wmissing-home-modules"])
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-1200:]); out = r.stdout + r.stderr
        self.assertIn(b"[GHC-32850]", out); self.assertIn(b"M1 Main", out)
        self.assertIn(b"[1 of 4] Compiling M1", out); self.assertIn(b"[2 of 4] Compiling Main", out)
        self.assertIn(b"[3 of 4] Compiling AltMain", out); self.assertIn(b"[4 of 4] Linking src-exe/AltMain", out)
        ran = self.run_jar(work / "src-exe/AltMain"); self.assertEqual((ran.returncode, ran.stdout), (0, b""))

    def test_positive_v0_silent_and_explicit_o_totals_preserved(self):
        work = self.t13727("linkprog-v0")
        r = self.launchv(work, ["src-exe/AltMain.hs"], "-v0", "AltMain.alt_main", ["-isrc-exe", "-isrc-lib", "-Wmissing-home-modules"])
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-1200:]); self.assertNotIn(b"[1 of", r.stdout + r.stderr); self.assertNotIn(b"] Linking", r.stdout + r.stderr)
        self.assertTrue((work / "src-exe/AltMain").exists())
        r = self.launchv(work, ["src-exe/AltMain.hs"], "-v1", "AltMain.alt_main", ["-isrc-exe", "-isrc-lib", "-Wmissing-home-modules", "-o", "chosen.jar"])
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-1200:]); self.assertIn(b"[3 of 3] Compiling AltMain", r.stdout + r.stderr); self.assertNotIn(b"] Linking", r.stdout + r.stderr)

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
