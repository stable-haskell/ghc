#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 obj188 triad: ``-fobject-code`` executable-link mode only.

Regression: numeric/should_run rows carrying exact ``-fobject-code``
(``quotRem2`` etc.) died at ``production_argv`` although the adapter
forwarded it inertly; the first slice then also admitted ``-c``
shapes, breaking ``nocode109``.  Positive (+): on the executable
link lane (explicit ``-o``/``--entry main``, no ``-c``) the token
rides verbatim, in order, consumed by GhcdMain's make parser as
JAR/classes (never forwarded natively, never dropped); a preceding
byte-code selector is overridden there, last-selector-wins.
Negative (-): bare/synthesized ``-c`` (no conventional native
``.o``), final byte-code mode, ``-fno-code`` either order, glued
spellings, Backpack, missing boot/source refuse at every layer.
Plain explicit ``--make`` with no ``-o`` is the auto-link lane
(``--entry main`` + ``--testsuite-auto-link``), so its
``-fobject-code`` shapes ride there exactly as on ``-o``."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter
import unified_testsuite_argv as argv_mod
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]

class ProductionObj188Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="obj188-")
        self.addCleanup(tmp.cleanup); self.dir = Path(tmp.name)
        self.boot = self.dir / "boot-archive.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
    def translate(self, args, boot=None):
        return argv_mod.production_argv(list(args), boot or self.boot)

    def test_regression_numeric_link_shape(self):
        got = self.translate(["--make", "-fobject-code", "-o", "quotRem2.jar", "Main.hs"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["--entry", "main", "-fobject-code", "-o", "quotRem2.jar", "Main.hs"])
        self.assertEqual(adapter.compile_arguments(
            ["--make", "-fobject-code", "-o", "quotRem2.jar", "Main.hs"]),
            ["-O0", "-fobject-code", "-o", "quotRem2.jar", "Main.hs"])
    def test_positive_link_positions_repeats_and_order(self):
        for args, want in (
            (["--make", "-fobject-code", "-fobject-code", "-o", "a.jar", "Main.hs"], ["--entry", "main", "-fobject-code", "-fobject-code", "-o", "a.jar", "Main.hs"]),
            (["--make", "-o", "a.jar", "-fobject-code", "Main.hs"], ["--entry", "main", "-o", "a.jar", "-fobject-code", "Main.hs"]),
            (["-fobject-code", "--entry", "main", "Main.hs"], ["--entry", "main", "-fobject-code", "Main.hs", "--testsuite-implicit-output"]),
            (["--make", "-fobject-code", "Main.hs"], ["--entry", "main", "-fobject-code", "Main.hs", "--testsuite-auto-link"]),
            (["--make", "-fbyte-code-and-object-code", "-O2", "-fobject-code", "Main.hs"], ["--entry", "main", "-fbyte-code-and-object-code", "-O2", "-fobject-code", "Main.hs", "--testsuite-auto-link"]),
            (["--make", "-fbyte-code", "-fobject-code", "Main.hs"], ["--entry", "main", "-fbyte-code", "-fobject-code", "Main.hs", "--testsuite-auto-link"]),
            (["--make", "-fbyte-code", "-fobject-code", "-o", "a.jar", "Main.hs"], ["--entry", "main", "-fbyte-code", "-fobject-code", "-o", "a.jar", "Main.hs"]),
            (["--make", "-fbyte-code-and-object-code", "-O2", "-fobject-code", "-o", "a.jar", "Main.hs"], ["--entry", "main", "-fbyte-code-and-object-code", "-O2", "-fobject-code", "-o", "a.jar", "Main.hs"]),
        ):
            with self.subTest(args=args):
                self.assertEqual(self.translate(args)[5:], want)
    def test_positive_haskell_chain_in_sources(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text(encoding="utf-8")
        for s in ('arg == "-fobject-code"', "mkCodeMode = MkObjectCode",
                  'arg `elem` ["-fbyte-code", "-fbyte-code-and-object-code"]',
                  "has no JVM bytecode interpreter lane", "executable link mode only",
                  'not typecheckOnly && arg == "-fobject-code"'):
            self.assertIn(s, ghcd)
        self.assertIn("MkObjectCode && mkCompileOnly cfg", ghcd)
        seg = ghcd[ghcd.index('frontendFlag a = ("-X"'):ghcd.index("frontendFlag _ = False")]
        self.assertNotIn('"-fobject-code"', seg)  # consumed here, never forwarded
        ad = (ROOT / "scripts/ghc_testsuite_compiler_adapter.py").read_text(encoding="utf-8")
        self.assertIn("object_code_seen and fno_code_seen", ad)
        self.assertIn("object_code_seen and (compile_only", ad)
        self.assertIn("executable link mode only",
                      (ROOT / "scripts/unified_testsuite_argv.py").read_text(encoding="utf-8"))
    def test_positive_auto_make_shapes_at_both_python_layers(self):
        # Plain --make/-fobject-code is the auto-link lane: admitted
        # by the adapter and translated with the private trigger.
        for args in (["--make", "-fobject-code", "Main.hs"],
                     ["--make", "-fbyte-code", "-fobject-code", "Main.hs"]):
            with self.subTest(args=args):
                self.assertIn("-fobject-code", adapter.compile_arguments(args))
        # Explicit -no-link keeps the refusal at both layers.
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["--make", "-fobject-code", "-no-link", "Main.hs"])

    def test_negative_c_shapes_refuse_at_both_python_layers(self):
        for args in (["-c", "-fobject-code", "Main.hs"],
                     ["-fobject-code", "-fobject-code", "-c", "Main.hs"],
                     ["-fobject-code", "Main.hs"],
                     ["-c", "-fbyte-code", "-fobject-code", "Main.hs"]):
            with self.subTest(args=args), self.assertRaises(ValueError) as ctx:
                self.translate(args)
            self.assertIn("-fobject-code", str(ctx.exception))
        for args in (["-c", "-fobject-code", "Main.hs"],
                     ["--make", "-c", "-fobject-code", "-o", "a.jar", "Main.hs"]):
            with self.subTest(args=args), self.assertRaises(adapter.AdapterError):
                adapter.compile_arguments(args)
    def test_negative_final_byte_mode_refuses(self):
        for args in (["--make", "-fbyte-code", "-o", "a.jar", "Main.hs"],
                     ["--make", "-fobject-code", "-fbyte-code", "-o", "a.jar", "Main.hs"],
                     ["-c", "-fbyte-code-and-object-code", "Main.hs"],
                     ["-fobject-code", "-fbyte-code-and-object-code", "Main.hs"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_negative_fno_code_conflict_both_orders(self):
        for args in (["-fno-code", "-fobject-code", "Main.hs"], ["-fobject-code", "-fno-code", "Main.hs"]):
            with self.subTest(args=args), self.assertRaises(ValueError): self.translate(args)
            with self.subTest(args=args), self.assertRaises(adapter.AdapterError):
                adapter.compile_arguments(["--make", *args])
    def test_negative_spellings_backpack_and_missing_refuse(self):
        for bad in ("-fobject-code=1", "-fno-object-code", "-fobject-codex",
                    "--fobject-code", "-fbyte-code=1", "-Fobject-code"):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                self.translate(["--make", bad, "-o", "a.jar", "Main.hs"])
        with self.assertRaises(ValueError) as ctx:
            self.translate(["--backpack", "foo.bkp", "-fno-code",
                            "-fobject-code", "-outputdir", "foo.out"])
        self.assertIn("-fobject-code", str(ctx.exception))
        with self.assertRaises(ValueError):
            self.translate(["--make", "-fobject-code", "-o", "a.jar", "Main.hs"],
                           boot=self.dir / "missing.jar")
        with self.assertRaises(ValueError):  # extensionless root: resolver refuses
            self.translate(["--make", "-fobject-code", "-o", "a.jar", "Nope"])
class Obj188Compiler(InstalledCompilerFixture):
    def run_ghc(self, land, args):
        return subprocess.run([self.ghc, *args], cwd=land, env=self.child,
                              capture_output=True, timeout=240)
    def test_real_object_code_jar_runs(self):
        land = self.workdir("objreg"); boot = self.libexec / "boot.jar"
        args = argv_mod.production_argv(
            ["--make", "-fobject-code", "-o", "Hello.jar", "Hello.hs"], boot)
        r = self.run_ghc(land, args)
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assert_jar(land / "Hello.jar")  # verified classes, exact stdout
    def test_real_c_object_code_refuses_no_jar(self):
        land = self.workdir("objc"); boot = self.libexec / "boot.jar"
        with self.assertRaises(ValueError):
            argv_mod.production_argv(["-c", "-fobject-code", "Hello.hs"], boot)
        for sep in ([], ["--"]):
            r = self.run_ghc(land, [*PREFIX, str(boot), "-c", "-fobject-code", *sep, "Hello.hs"])
            self.assertNotEqual(r.returncode, 0, r.stderr[-1500:])
            self.assertIn(b"-fobject-code", r.stderr); self.assertIn(b"compile-only", r.stderr)
            self.assertEqual(list(land.rglob("*.jar")), [])
    def test_real_byte_then_object_order_compiles(self):
        land = self.workdir("objord"); boot = self.libexec / "boot.jar"
        r = self.run_ghc(land, [*PREFIX, str(boot), "--entry", "main",
                                 "-fbyte-code", "-fobject-code", "-o", "Hello.jar", "Hello.hs"])
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assert_jar(land / "Hello.jar")
    def test_real_final_byte_mode_refuses_no_jar(self):
        boot = self.libexec / "boot.jar"
        for i, order in enumerate((["-fbyte-code"], ["-fobject-code", "-fbyte-code"],
                                   ["-fbyte-code-and-object-code"])):
            with self.subTest(order=order):
                land = self.workdir(f"objref{i}")
                r = self.run_ghc(land, [*PREFIX, str(boot), "--entry", "main",
                                        *order, "-o", "Bad.jar", "Hello.hs"])
                self.assertNotEqual(r.returncode, 0, r.stderr[-1500:])
                self.assertIn(b"byte-code", r.stderr); self.assertIn(b"interpreter", r.stderr)
                self.assertFalse((land / "Bad.jar").exists())

if __name__ == "__main__":
    unittest.main()
