#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Backpack typechecking with the pinned driver and installed production compiler."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402
ALWAYS = ["-dcore-lint", "-dstg-lint", "-dcmm-lint", "-fno-dump-with-ways", "-no-user-package-db", "-rtsopts", "-fno-warn-missed-specialisations", "-fshow-warning-groups", "-fdiagnostics-color=never", "-fno-diagnostics-show-caret", "-fprint-error-index-links=never", "-Werror=compat", "-dno-debug-output"]
FORBIDDEN = ["-fplugin", "-fplugin=Foo", "-pgmF", "-pgmP", "-F", "-optPevil", "-optc-x", "-ghci-script", "-package-env=-", "-package-db", "-package-db=/tmp/x", "-fobject-code", "-fbyte-code", "-o", "-x", "--make", "-c", "--", "-i", "-unit", "-main-is", "-this-unit-id", "-with-rtsopts", "-e", "--interactive", "-shared"]
def tc_shape(stem):
    return ["--backpack", stem + ".bkp", "-O0"] + ALWAYS + ["-fno-code", "-fwrite-interface", "-outputdir", stem + ".out"]
def compile_shape(stem):
    return ["--backpack", stem + ".bkp", "-O0"] + ALWAYS + ["-outputdir", stem + ".out"]
def live_paths():
    root = Path(os.environ.get("GHC_SRC", "")) / "testsuite/tests/backpack/reexport"
    return os.getenv("GHC_JVM_EXE_GHC", ""), os.getenv("GHC_JVM_PRODUCTION_BOOT_JAR", ""), root
class Back121UnitTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="back121-"); self.addCleanup(tmp.cleanup)
        self.boot = Path(tmp.name) / "boot-archive.jar"; self.boot.write_bytes(b"jar")
    def adapter_tc(self, args):
        return adapter.compile_arguments(list(args), backpack_typecheck_lane=True)
    def produce(self, args):
        return argv_mod.production_argv(self.adapter_tc(args), self.boot)
    def test_regression_bkpreex02_exact_shape(self):
        self.assertEqual(self.adapter_tc(tc_shape("bkpreex02")), tc_shape("bkpreex02"))
        self.assertEqual(self.produce(tc_shape("bkpreex02")),
                         ["--backpack", "--target=jvm", "--rts-abi=production",
                          "--boot-jar", str(self.boot), "bkpreex02.bkp",
                          "-outputdir", "bkpreex02.out", "-fno-code", "-O0",
                          *ALWAYS, "-fwrite-interface"])
    def test_positive_synthetic_and_ext_toggle_native_lane(self):
        got = self.produce(tc_shape("syntheticfail99"))
        self.assertEqual(got[:9], ["--backpack", "--target=jvm", "--rts-abi=production",
                         "--boot-jar", str(self.boot), "syntheticfail99.bkp",
                         "-outputdir", "syntheticfail99.out", "-fno-code"])
        args = tc_shape("bkp31")[:-2] + ["-XOverloadedStrings"] + tc_shape("bkp31")[-2:]
        self.assertIn("-XOverloadedStrings", self.produce(args))
        self.assertEqual(adapter.compile_arguments(compile_shape("bkp12"), backpack_lane=True),
                         compile_shape("bkp12"))
        run_shape = ["-o", "bkp12"] + compile_shape("bkp12")
        self.assertEqual(adapter.compile_arguments(run_shape, backpack_lane=True), run_shape)
    def test_negative_compile_mode_rows_stay_refused(self):
        for stem in ("bkp31", "bkp12", "T13250", "bkpfail26"):  # compile-mode rows
            with self.subTest(stem=stem), self.assertRaises(adapter.AdapterError):
                self.adapter_tc(compile_shape(stem))
    def test_negative_installed_lane_refusals(self):
        cases = [
            ["-o", "bkp12"] + tc_shape("bkp12"), tc_shape("bkp12") + ["-o", "bkp12"],
            ["--make"] + tc_shape("bkp12"), tc_shape("bkp12")[:-1] + ["other.out"],
            ["--backpack", "sub/bkp12.bkp", "-O0"] + ALWAYS
            + ["-fno-code", "-outputdir", "sub/bkp12.out"],
            ["--backpack", "bkp12.bkp", "--backpack", "bkp12.bkp", "-O0"] + ALWAYS
            + ["-fno-code", "-outputdir", "bkp12.out"],
            ["--backpack", "bkp12.bkp", "-O0"] + ALWAYS + ["-fno-code"],
            tc_shape("bkp12")[:-2] + ["-outputdir=bkp12.out", "-fno-code"],
            tc_shape("bkp12") + ["bkp12.bkp"],
        ]
        for args in cases:
            with self.subTest(args=args), self.assertRaises(adapter.AdapterError):
                self.adapter_tc(args)
    def test_positive_bounded_package_operands(self):
        for extra in (["-package", "base"], ["-package=base"],
                      ["-hide-all-packages"], ["-O1"], ["-v0"]):
            with self.subTest(extra=extra):
                got = argv_mod.production_argv(tc_shape("bkp12") + extra, self.boot)
                self.assertEqual(got[-len(extra):], extra)
    def test_negative_production_argv_refusals(self):
        cases = [compile_shape("bkp12"),
            ["-fno-code", "--backpack", "bkp12.bkp", "-outputdir", "bkp12.out"],
            ["--backpack", "../bkp12.bkp", "-fno-code", "-outputdir", "../bkp12.out"],
            tc_shape("bkp12") + ["-outputdir", "bkp12.out"], tc_shape("bkp12") + ["-o", "bkp12"],
            tc_shape("bkp12") + ["extra.bkp"], tc_shape("bkp12") + ["-fno-code"],
            tc_shape("bkp12") + ["-package"], tc_shape("bkp12") + ["-package", "-fplugin"],
            tc_shape("bkp12") + ["-package", "../x"], tc_shape("bkp12") + ["-package=base;evil"],
        ] + [tc_shape("bkp12") + [bad] for bad in FORBIDDEN]
        for args in cases:
            with self.subTest(args=args), self.assertRaises(ValueError):
                argv_mod.production_argv(list(args), self.boot)
    def test_negative_adapter_unclassified_refusals(self):
        for bad in ("-fplugin", "-pgmF", "-F", "-optPevil", "-ghci-script",
                    "-package-env=-", "-package-db", "-x", "-shared"):
            with self.subTest(bad=bad), self.assertRaises(adapter.AdapterError):
                self.adapter_tc(tc_shape("bkp12") + [bad])
@unittest.skipUnless(all(live_paths()) and Path(live_paths()[0]).exists()
                     and Path(live_paths()[1]).is_file()
                     and Path(live_paths()[2], "bkpreex02.bkp").is_file(),
                     "requires installed ghc, its boot archive and the upstream Backpack fixture")
class Back121LiveTest(unittest.TestCase):
    def run_live(self, recipe_text, argv):
        ghc = live_paths()[0]
        with tempfile.TemporaryDirectory(prefix="back121-live-") as td:
            Path(td, "bkpreex02.bkp").write_text(recipe_text)
            r = subprocess.run([ghc, *argv], cwd=td, capture_output=True, text=True, timeout=300)
            return r, [str(p) for p in Path(td).rglob("*.o")]
    def production(self, extra=()):
        args = tc_shape("bkpreex02")[:-2] + list(extra) + tc_shape("bkpreex02")[-2:]
        return argv_mod.production_argv(adapter.compile_arguments(args, backpack_typecheck_lane=True), Path(live_paths()[1]))
    def pristine(self):
        return Path(live_paths()[2], "bkpreex02.bkp").read_text()
    def test_live_regression_bkpreex02_typechecks(self):
        r, objects = self.run_live(self.pristine(), self.production())
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        # Upstream combines the two compiler streams in .stderr. Direct
        # ghc --backpack writes MCOutput progress to stdout, including
        # the two endpoints and every intermediate compilation step.
        self.assertEqual(r.stdout, (live_paths()[2] / "bkpreex02.stderr").read_text())
        self.assertEqual(r.stderr, "")
        self.assertEqual(objects, [])
    def test_live_positive_comment_mention_and_x_toggle(self):
        text = "-- OPTIONS_GHC -fobject-code in a comment\n" + self.pristine()
        r, objects = self.run_live(text, self.production(["-XOverloadedStrings"]))
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout); self.assertEqual(objects, [])
    def test_live_negative_lowercase_pragma_refuses(self):
        text = "{-# options_ghc -fobject-code #-}\n" + self.pristine()
        r, objects = self.run_live(text, self.production())
        self.assertNotEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("flag-bearing pragmas", r.stderr + r.stdout); self.assertEqual(objects, [])
    def test_live_negative_compile_mode_no_fallback(self):
        argv = ["--backpack", "--target=jvm", "--rts-abi=production",
                "--boot-jar", live_paths()[1], "bkpreex02.bkp",
                "-outputdir", "bkpreex02.out"]
        r, objects = self.run_live(self.pristine(), argv)
        self.assertNotEqual(r.returncode, 0, r.stderr + r.stdout); self.assertEqual(objects, [])
    def direct(self, extra):
        return ["--backpack", "--target=jvm", "--rts-abi=production",
                "--boot-jar", live_paths()[1], "bkpreex02.bkp", "-fno-code",
                "-fwrite-interface", *extra, "-outputdir", "bkpreex02.out"]
    def test_live_positive_direct_package_and_opt(self):
        r, objects = self.run_live(self.pristine(), self.direct(["-package", "base", "-O1", "-v0"]))
        self.assertEqual((r.stdout, r.stderr), ("", ""))
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout); self.assertEqual(objects, [])
    def test_live_negative_path_to_existing_recipe(self):
        argv = ["./bkpreex02.bkp" if x == "bkpreex02.bkp" else x for x in self.direct([])]
        r, objects = self.run_live(self.pristine(), argv)
        self.assertNotEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(objects, [])
    def test_live_negative_direct_bad_flags_refuse(self):
        # Direct production argv (no Python layers): the Haskell
        # dispatch itself must refuse every tool/mode flag.
        for bad in ("-fplugin=Foo", "-pgmF=evil", "-F", "-optPevil",
                    "-ghci-script=x", "-package-env=-", "-package-db=/tmp/x",
                    "-fobject-code", "--make", "-c", "-x", "-i/tmp"):
            with self.subTest(bad=bad):
                r, objects = self.run_live(self.pristine(), self.direct([bad]))
                self.assertNotEqual(r.returncode, 0, r.stderr + r.stdout)
                self.assertIn("unsupported flag", r.stderr + r.stdout)
                self.assertEqual(objects, [])
if __name__ == "__main__":
    unittest.main()
