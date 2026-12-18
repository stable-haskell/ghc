#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 obj188 triad: ``-fobject-code`` link and ``-c`` lanes.

Regression: numeric/should_run rows carrying exact ``-fobject-code``
(``quotRem2`` etc.) died at ``production_argv`` although the adapter
forwarded it inertly, and ``partial-sigs:T12732`` (testlib-synthesized
``-c -fobject-code -fdefer-typed-holes``) died at every layer with a
compile-only refusal although pinned GHC emits the expected
deferred-hole diagnostics.  Positive (+): on the executable link
lane (explicit ``-o``/``--entry main``) and on explicit ``-c`` the
token rides verbatim, in order, consumed by GhcdMain's make parser
as JAR/classes (never forwarded natively, never dropped, never a
native ``.o``); a preceding byte-code selector is overridden
there, last-selector-wins.  Negative (-): synthesized ``-c`` (no
explicit ``-c`` token) and ``--make -no-link`` shapes, final
byte-code mode, ``-fno-code`` either order, glued spellings,
Backpack, missing boot/source refuse at every layer.  Plain
explicit ``--make`` with no ``-o`` is the auto-link lane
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
                  "has no JVM bytecode interpreter lane",
                  'not typecheckOnly && arg == "-fobject-code"'):
            self.assertIn(s, ghcd)
        # Dispatch admits the production link lane and the -c lane.
        self.assertIn("MkObjectCode && not ((bootAppMode && mkEntrySet mcfg) || bootLibMode)", ghcd)
        self.assertNotIn("MkObjectCode && mkCompileOnly cfg", ghcd)
        seg = ghcd[ghcd.index('frontendFlag a = ("-X"'):ghcd.index("frontendFlag _ = False")]
        self.assertNotIn('"-fobject-code"', seg)  # consumed here, never forwarded
        ad = (ROOT / "scripts/ghc_testsuite_compiler_adapter.py").read_text(encoding="utf-8")
        self.assertIn("object_code_seen and fno_code_seen", ad)
        self.assertIn("object_code_seen and (backpack_seen", ad)
        self.assertIn("not compile_only and output is None", ad)
        self.assertIn("executable link lane or explicit compile-only",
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

    def test_positive_c_shapes_compile_only_at_both_python_layers(self):
        # T12732 shape family: explicit -c admits the selector in
        # order, with no --entry and no link trigger emitted.
        # Exact prefix per shape: bare -c is the one-shot lane (no
        # synthesized --make, 4-word prefix); explicit --make -c -o
        # keeps the armed 5-word prefix.  Never accept either.
        for args, want, armed in (
            (["-c", "-fobject-code", "Main.hs"], ["-c", "-fobject-code", "Main.hs"], False),
            (["-fobject-code", "-fobject-code", "-c", "Main.hs"],
             ["-fobject-code", "-fobject-code", "-c", "Main.hs"], False),
            (["-c", "-fbyte-code", "-fobject-code", "Main.hs"],
             ["-c", "-fbyte-code", "-fobject-code", "Main.hs"], False),
            (["-c", "-fbyte-code-and-object-code", "-fobject-code", "Main.hs"],
             ["-c", "-fbyte-code-and-object-code", "-fobject-code", "Main.hs"], False),
            (["--make", "-c", "-fobject-code", "-o", "a.jar", "Main.hs"],
             ["-c", "-fobject-code", "-o", "a.jar", "Main.hs"], True),
        ):
            with self.subTest(args=args):
                got = self.translate(args)
                if armed:
                    self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
                    self.assertEqual(got[5:], want)
                else:
                    self.assertEqual(got[:4], PREFIX[1:] + [str(self.boot)])
                    self.assertNotIn("--make", got)
                    self.assertEqual(got[4:], want)
                self.assertNotIn("--entry", got)
                self.assertNotIn("--testsuite-implicit-output", got)
        for args in (["-c", "-fobject-code", "Main.hs"],
                     ["--make", "-c", "-fobject-code", "-o", "a.jar", "Main.hs"]):
            with self.subTest(args=args):
                self.assertIn("-fobject-code", adapter.compile_arguments(args))
    def test_negative_synthesized_c_and_no_link_shapes_refuse(self):
        # No explicit -c token off the link lane: synthesized -c
        # and --make -no-link keep the refusal at both layers.
        for args in (["-fobject-code", "Main.hs"],
                     ["--make", "-fobject-code", "-no-link", "Main.hs"]):
            with self.subTest(args=args), self.assertRaises(ValueError) as ctx:
                self.translate(args)
            self.assertIn("-fobject-code", str(ctx.exception))
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["--make", "-fobject-code", "-no-link", "Main.hs"])

    def test_explicit_no_link_is_not_plain_compile_only(self):
        for flags in (["-c", "-no-link"], ["-no-link", "-c"]):
            args = ["--make", *flags, "-fobject-code", "Main.hs"]
            with self.subTest(flags=flags):
                with self.assertRaisesRegex(ValueError, "-fobject-code"):
                    self.translate(args)
                with self.assertRaisesRegex(adapter.AdapterError, "-fobject-code"):
                    adapter.compile_arguments(args)

    def test_negative_final_byte_mode_refuses(self):
        for args in (["--make", "-fbyte-code", "-o", "a.jar", "Main.hs"],
                     ["--make", "-fobject-code", "-fbyte-code", "-o", "a.jar", "Main.hs"],
                     ["-c", "-fbyte-code-and-object-code", "Main.hs"],
                     ["-c", "-fbyte-code", "Main.hs"],
                     ["-c", "-fobject-code", "-fbyte-code", "Main.hs"],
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
    def test_real_c_object_code_builds_jvm_jar(self):
        # T12732 lane, positive: explicit -c -fobject-code is a
        # real compile-only JVM build (per-root JAR/classes),
        # never a refusal and never a native .o.
        land = self.workdir("objc"); boot = self.libexec / "boot.jar"
        args = argv_mod.production_argv(["-c", "-fobject-code", "Hello.hs"], boot)
        r = self.run_ghc(land, args)
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        jars = list(land.rglob("*.jar"))
        self.assertEqual(len(jars), 1, jars)
        import zipfile
        with zipfile.ZipFile(jars[0]) as z:
            self.assertIn("hs/main/Main.class", z.namelist())
        self.assertEqual(list(land.rglob("*.o")), [])
        # Raw --make -c door (no adapter translation) agrees.
        land2 = self.workdir("objcdirect")
        r = self.run_ghc(land2, [*PREFIX, str(boot), "-c", "-fobject-code", "Hello.hs"])
        self.assertEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertEqual(len(list(land2.rglob("*.jar"))), 1)
    def test_regression_t12732_frontend_diagnostic_owns_failure(self):
        # Failing-first shape: -c -fobject-code -fdefer-typed-holes
        # on an out-of-scope source must fail with the pinned
        # frontend's own diagnostic, not a flag refusal, no jar.
        land = self.workdir("objct12732"); boot = self.libexec / "boot.jar"
        (land / "Bad.hs").write_text(
            "module Bad where\nmain :: IO ()\nmain = print x\n")
        args = argv_mod.production_argv(
            ["-c", "Bad.hs", "-fobject-code", "-fdefer-typed-holes"], boot)
        r = self.run_ghc(land, args)
        self.assertNotEqual(r.returncode, 0, r.stderr[-1500:])
        self.assertIn(b"not in scope", r.stderr)
        self.assertNotIn(b"refuses compile-only", r.stderr)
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
