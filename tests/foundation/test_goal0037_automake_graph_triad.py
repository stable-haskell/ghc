# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Bare explicit --make: one pinned graph selects link vs no-link.

The testsuite adapter emits the private --testsuite-auto-link
trigger with --entry main (instead of -c, no synthesized -v1) for
plain explicit --make with no -o over Haskell roots only. The
pinned GHC graph then selects the actual executable: with Main
in the graph the build links to the implicit output with genuine
GHC progress (the link step is reserved in the denominator even
when compilation then fails, upstream-style, but no Linking line
is fabricated); without Main the same single load publishes
per-root no-link artifacts.

Regression: DefaultImportFail01 shape -- a failing Main used to
print [1 of 2]/[2 of 2] (the synthesized -c lane dropped the
link node from the denominator; upstream prints [1 of 3]).
Positive (+): Main in a differently named root links and runs;
no-Main roots publish per-root jars; -v0 stays quiet.
Negative (-): -c/-o/-main-is/--testsuite-implicit-output/
non-Haskell/duplicate/wrong-entry shapes refuse the trigger,
a symlinked output refuses before publish, and the explicit
-c and explicit --entry lanes keep their old behaviour.

Code-mode gate (Note [Make-door code-mode selection
(-fobject-code)]): -fobject-code rides on the executable link
lane and on plain explicit -c (per-root jars), but this
synthesized auto-link lane is not plain -c, so the
graph-selected no-Main auto-link case must refuse it after
load and before any publication (no per-root jars) -- it must
not fall through to compile-only publication. With Main in
the graph the same flags link a real executable.
"""
import io
import os
import subprocess
import zipfile

from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

LIB = b'module Lib (message) where\nmessage :: String\nmessage = "graph main"\n'
APP = b'module Main where\nimport Lib\nmain :: IO ()\nmain = putStrLn message\n'
UTIL = b'module Util where\nimport Lib\nutil :: String\nutil = message\n'
SUM = (b'module NonExportMonoidSum where\n'
       b'data S = S deriving (Show)\n'
       b'instance Semigroup S where (<>) _ _ = S\n'
       b'instance Monoid S where mempty = S\n')
FAILMAIN = (b'module Main where\n'
            b'import NonExportMonoidSum\n'
            b'main :: IO ()\nmain = print mempty\n')


class AutoMakeGraph(InstalledCompilerFixture):
    def argv(self, roots, *extra, auto=True, entry="main"):
        argv = [str(self.ghc), "--make", "--target=jvm",
                "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar")]
        if auto:
            argv += ["--testsuite-auto-link", "--entry", entry]
        return [str(a) for a in argv] + [str(a) for a in extra] + roots

    def launch(self, work, argv):
        if self.hits.exists():
            self.hits.unlink()
        p = subprocess.run(argv, cwd=work, env=self.child,
                           timeout=900, capture_output=True)
        self.assertFalse(self.hits.exists())
        return p

    def pair(self, tag):
        work = self.workdir(tag)
        (work / "Lib.hs").write_bytes(LIB)
        (work / "App.hs").write_bytes(APP)
        return work

    def check_jar(self, result, artifact, expected=b"graph main\n"):
        self.assertEqual(result.returncode, 0, result.stderr[-1200:])
        self.assertTrue(zipfile.is_zipfile(artifact))
        ran = self.run_jar(artifact)
        self.assertEqual(ran.returncode, 0, ran.stderr[-1200:])
        self.assertEqual(ran.stdout, expected)

    def test_regression_duplicate_auto_root_diagnosed_before_progress(self):
        # driver/MultiRootsErr passes the same target twice to bare --make.
        work = self.workdir("auto-repeat")
        src = work / "A.hs"
        src.write_bytes(b"module A where\n")
        res = self.launch(work, self.argv(["A.hs", "A.hs"], "-v1"))
        self.assertEqual(res.returncode, 1, res.stderr[-1500:])
        self.assertEqual(res.stderr.count(b"GHC-29235"), 1, res.stderr)
        self.assertIn(b"defined in multiple files", res.stderr)
        self.assertNotIn(b"Compiling", res.stderr + res.stdout)
        self.assertEqual(list(work.glob("*.jar")), [])

    def test_positive_auto_unique_root(self):
        work = self.workdir("auto-single")
        (work / "A.hs").write_bytes(b"module A where\n")
        res = self.launch(work, self.argv(["A.hs"], "-v1"))
        self.assertEqual(res.returncode, 0, res.stderr[-1500:])
        self.assertIn(b"[1 of 1] Compiling A", res.stderr + res.stdout)
        self.assertTrue((work / "A.jar").is_file())

    def test_negative_no_link_alias_still_refuses(self):
        work = self.workdir("no-link-alias")
        src = work / "A.hs"
        src.write_bytes(b"module A where\n")
        res = self.launch(work, self.argv(["A.hs", "./A.hs"], "-c", auto=False))
        # The no-link preflight rejects the canonical collision before
        # loading the graph. Its GHC-29235 keeps both argv spellings.
        prefix = "    module ‘main:A’ is defined in multiple files: "
        want = ("<no location info>: error: [GHC-29235]\n" + prefix
                + "A.hs\n" + " " * len(prefix) + "./A.hs\n\n")
        self.assertEqual(res.returncode, 1)
        self.assertEqual(res.stderr, want.encode())
        self.assertEqual(res.stdout, b"")
        self.assertEqual(src.read_bytes(), b"module A where\n")
        self.assertEqual(list(work.glob("*.jar")), [])

    def test_regression_failed_main_keeps_link_denominator(self):
        work = self.workdir("defaultimportfail01")
        (work / "NonExportMonoidSum.hs").write_bytes(SUM)
        (work / "DefaultImportFail01.hs").write_bytes(FAILMAIN)
        r = self.launch(work, self.argv(
            ["DefaultImportFail01.hs", "NonExportMonoidSum.hs"]))
        self.assertNotEqual(r.returncode, 0)
        out = r.stdout + r.stderr
        self.assertIn(b"[1 of 3] Compiling NonExportMonoidSum", out)
        self.assertIn(b"[2 of 3] Compiling Main", out)
        self.assertIn(b"Ambiguous type variable", out)
        self.assertNotIn(b"Linking", out)
        self.assertFalse((work / "DefaultImportFail01").exists())

    def test_positive_main_in_app_links_and_runs(self):
        work = self.pair("auto-main")
        r = self.launch(work, self.argv(["Lib.hs", "App.hs"]))
        out = r.stdout + r.stderr
        self.assertIn(b"[1 of 3] Compiling Lib", out)
        self.assertIn(b"[2 of 3] Compiling Main", out)
        self.assertIn(b"[3 of 3] Linking App", out)
        self.check_jar(r, work / "App")
        self.assertEqual(list(work.glob("*.jar")), [])

    def test_regression_sole_home_unit_main_links_in_working_dir(self):
        work = self.workdir("sole-main")
        unit = work / "p1"
        unit.mkdir()
        (unit / "Main.hs").write_bytes(
            b'module Main where\nmain = putStrLn "sole home"\n')
        result = self.launch(work, self.argv(
            ["Main.hs"], "-working-dir", "p1", "-this-unit-id", "p1-0",
            "-this-package-name", "p1", "-fhide-source-paths"))
        self.check_jar(result, unit / "Main", b"sole home\n")
        self.assertIn(b"[2 of 2] Linking p1/Main", result.stdout + result.stderr)
        self.assertFalse((work / "Main").exists())

    def test_positive_sole_home_unit_main_links_discovered_dependency(self):
        work = self.pair("sole-import")
        result = self.launch(work, self.argv(
            ["App.hs"], "-this-unit-id", "demo-1", "-this-package-name", "demo"))
        self.check_jar(result, work / "App")
        self.assertIn(b"[3 of 3] Linking App", result.stdout + result.stderr)

    def test_negative_sole_home_unit_cannot_reexport_on_link(self):
        work = self.pair("sole-reexport")
        result = self.launch(work, self.argv(
            ["App.hs"], "-this-unit-id", "demo-1", "-reexported-module", "Lib"))
        self.assertNotEqual(result.returncode, 0)
        self.assertIn(b"-reexported-module", result.stderr)
        self.assertFalse((work / "App").exists())

    def test_positive_no_main_publishes_per_root(self):
        work = self.workdir("auto-nomain")
        (work / "Lib.hs").write_bytes(LIB)
        (work / "Util.hs").write_bytes(UTIL)
        r = self.launch(work, self.argv(["Lib.hs", "Util.hs"]))
        self.assertEqual(r.returncode, 0, r.stderr[-1200:])
        out = r.stdout + r.stderr
        self.assertIn(b"[1 of 2] Compiling Lib", out)
        self.assertIn(b"[2 of 2] Compiling Util", out)
        self.assertNotIn(b"Linking", out)
        self.assertTrue(zipfile.is_zipfile(work / "Lib.jar"))
        self.assertTrue(zipfile.is_zipfile(work / "Util.jar"))
        self.assertFalse((work / "Lib").exists())
        self.assertFalse((work / "Util").exists())

    def test_positive_v0_stays_quiet(self):
        work = self.pair("auto-v0")
        r = self.launch(work, self.argv(["Lib.hs", "App.hs"], "-v0"))
        out = r.stdout + r.stderr
        self.assertNotIn(b"[1 of", out)
        self.assertNotIn(b"Linking", out)
        self.check_jar(r, work / "App")

    def test_negative_trigger_refusals(self):
        shapes = [
            ("auto-c", ["-c"], {}),
            ("auto-o", ["-o", "chosen.jar"], {}),
            ("auto-mainis", ["-main-is", "Main.main"], {}),
            ("auto-implicit", ["--testsuite-implicit-output"], {}),
            ("auto-dup", ["--testsuite-auto-link"], {}),
            ("auto-entry", [], {"entry": "other"}),
        ]
        for tag, extra, kw in shapes:
            with self.subTest(tag=tag):
                work = self.pair(tag)
                r = self.launch(work, self.argv(["Lib.hs", "App.hs"],
                                                *extra, **kw))
                self.assertNotEqual(r.returncode, 0)
                self.assertIn(b"testsuite-auto-link",
                              r.stdout + r.stderr)
                self.assertFalse((work / "App").exists())
                self.assertFalse((work / "chosen.jar").exists())
        with self.subTest(tag="auto-nonhaskell"):
            work = self.pair("auto-nonhaskell")
            (work / "notes.txt").write_bytes(b"not haskell\n")
            r = self.launch(work, self.argv(["Lib.hs", "notes.txt"]))
            self.assertNotEqual(r.returncode, 0)
            self.assertIn(b"testsuite-auto-link", r.stdout + r.stderr)

    def test_negative_symlinked_output_refuses_before_publish(self):
        work = self.pair("auto-symlink")
        os.symlink("victim.jar", work / "App")
        r = self.launch(work, self.argv(["Lib.hs", "App.hs"]))
        self.assertNotEqual(r.returncode, 0)
        out = r.stdout + r.stderr
        self.assertIn(b"symbolic link", out)
        self.assertNotIn(b"Linking", out)
        self.assertFalse((work / "victim.jar").exists())

    def test_retained_explicit_c_and_entry_lanes(self):
        work = self.pair("retained-c")
        r = self.launch(work, self.argv(["Lib.hs", "App.hs"], "-c", "-v1",
                                        auto=False))
        self.assertEqual(r.returncode, 0, r.stderr[-1200:])
        out = r.stdout + r.stderr
        self.assertIn(b"[1 of 2] Compiling Lib", out)
        self.assertIn(b"[2 of 2] Compiling Main", out)
        self.assertNotIn(b"Linking", out)
        self.assertTrue(zipfile.is_zipfile(work / "Lib.jar"))
        self.assertTrue(zipfile.is_zipfile(work / "App.jar"))
        self.assertFalse((work / "App").exists())

        work = self.pair("retained-entry")
        r = self.launch(work, self.argv(["Lib.hs", "App.hs"], "-v0",
                                        "--entry", "main", auto=False))
        self.assertEqual(r.returncode, 0, r.stderr[-1200:])
        self.assertTrue(zipfile.is_zipfile(io.BytesIO(r.stdout)))
        self.assertFalse((work / "App").exists())

    def test_regression_no_main_fobject_code_refuses_without_outputs(self):
        # Failing-first: auto-link graphs Lib/Util with no Main;
        # -fobject-code (executable link lane only) must refuse
        # after load, before per-root publication -- no jars,
        # no executables, no Linking line.
        work = self.workdir("auto-nomain-object")
        (work / "Lib.hs").write_bytes(LIB)
        (work / "Util.hs").write_bytes(UTIL)
        r = self.launch(work, self.argv(["Lib.hs", "Util.hs"],
                                        "-fobject-code"))
        self.assertNotEqual(r.returncode, 0)
        out = r.stdout + r.stderr
        self.assertIn(b"-fobject-code", out)
        self.assertNotIn(b"Linking", out)
        self.assertEqual(list(work.glob("*.jar")), [])
        self.assertFalse((work / "Lib").exists())
        self.assertFalse((work / "Util").exists())

    def test_positive_main_fobject_code_links_real_executable(self):
        work = self.pair("auto-main-object")
        r = self.launch(work, self.argv(["Lib.hs", "App.hs"],
                                        "-fobject-code"))
        self.assertIn(b"Linking App", r.stdout + r.stderr)
        self.check_jar(r, work / "App")
        self.assertEqual(list(work.glob("*.jar")), [])

        # The explicit (non-auto) object-code entry lane must not
        # be broadened by the no-Main auto-link refusal.
        work = self.pair("explicit-main-object")
        r = self.launch(work, self.argv(
            ["Lib.hs", "App.hs"], "-fobject-code", "-v0",
            "--entry", "main", "-o", "App", auto=False))
        self.check_jar(r, work / "App")

    def test_positive_fobject_code_compile_only_publishes_jars(self):
        # Plain explicit -c admits -fobject-code: per-root JVM
        # jars, no executable, no Linking step.
        work = self.pair("object-compile-only")
        r = self.launch(work, self.argv(["Lib.hs", "App.hs"], "-c",
                                        "-fobject-code", auto=False))
        self.assertEqual(r.returncode, 0, r.stderr[-1200:])
        for jar in ("Lib.jar", "App.jar"):
            self.assertTrue(zipfile.is_zipfile(work / jar), jar)
        self.assertFalse((work / "App").exists())
        self.assertNotIn(b"Linking", r.stdout + r.stderr)

    def test_negative_fobject_code_last_byte_mode(self):

        # Last selector wins: -fobject-code then -fbyte-code ends
        # in byte-code mode, which has no JVM lane and refuses
        # before any output, Main in graph notwithstanding.
        work = self.pair("object-last-byte")
        r = self.launch(work, self.argv(
            ["Lib.hs", "App.hs"], "-fobject-code", "-fbyte-code"))
        self.assertNotEqual(r.returncode, 0)
        self.assertIn(b"byte-code", r.stdout + r.stderr)
        self.assertEqual(list(work.glob("*.jar")), [])
        self.assertFalse((work / "App").exists())
