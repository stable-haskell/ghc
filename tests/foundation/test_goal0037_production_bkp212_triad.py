#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""bkpreex10 LANGUAGE-pragma gate on the Backpack typecheck-only door."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402
ALWAYS = ["-dcore-lint", "-dstg-lint", "-dcmm-lint", "-fno-dump-with-ways", "-no-user-package-db", "-rtsopts", "-fno-warn-missed-specialisations", "-fshow-warning-groups", "-fdiagnostics-color=never", "-fno-diagnostics-show-caret", "-fprint-error-index-links=never", "-Werror=compat", "-dno-debug-output"]
def tc_shape(stem):
    return ["--backpack", stem + ".bkp", "-O0"] + ALWAYS + ["-fno-code", "-fwrite-interface", "-outputdir", stem + ".out"]
def live_paths():
    root = Path(os.environ.get("GHC_SRC", "")) / "testsuite/tests/backpack/reexport"
    return os.getenv("GHC_JVM_EXE_GHC", ""), os.getenv("GHC_JVM_PRODUCTION_BOOT_JAR", ""), root
def native_session_src():
    return (ROOT / "native-hs/ghcd/GHC/Driver/NativeSession.hs").read_text()
class Bkp212UnitTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="bkp212-"); self.addCleanup(tmp.cleanup)
        self.boot = Path(tmp.name) / "boot-archive.jar"; self.boot.write_bytes(b"jar")
    def test_regression_bkpreex10_production_shape(self):
        # Exact upstream bkpreex10 argv shape (way normal, adapter -O0).
        shape = tc_shape("bkpreex10")
        self.assertEqual(adapter.compile_arguments(list(shape), backpack_typecheck_lane=True), shape)
        self.assertEqual(argv_mod.production_argv(shape, self.boot),
                         ["--backpack", "--target=jvm", "--rts-abi=production",
                          "--boot-jar", str(self.boot), "bkpreex10.bkp",
                          "-outputdir", "bkpreex10.out", "-fno-code", "-O0",
                          *ALWAYS, "-fwrite-interface"])
    def test_positive_allowlist_exact_reviewed_tokens(self):
        src = native_session_src()
        block = src.split("backpackAllowedPragmaOptions =\n", 1)[1].split("]", 1)[0]
        self.assertIn('"-XConstraintKinds"', block)
        self.assertIn("backpackPragmaOptionsAllowed (map unLoc srcOpts)", src)
        self.assertIn("getOptionsFromFile", src)  # pinned parser, no text scan
        for bad in ('"-XTemplateHaskell"', '"-XQuasiQuotes"', '"-XCApiFFI"',
                    '"-XMagicHash"', '"-XCPP"', '"-fobject-code"', '"-fplugin'):
            with self.subTest(bad=bad):
                self.assertNotIn(bad, block)
    def test_positive_gate_runs_before_plugin_init(self):
        seg = native_session_src().split("backpackSession ::", 1)[1]
        self.assertLess(seg.index("backpackPragmaOptionsAllowed (map unLoc srcOpts)"),
                        seg.index("initializeSessionPlugins"))
    def test_negative_compile_mode_shape_still_refused(self):
        compile_shape = ["--backpack", "bkpreex10.bkp", "-O0"] + ALWAYS + ["-outputdir", "bkpreex10.out"]
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(compile_shape, backpack_typecheck_lane=True)
@unittest.skipUnless(all(live_paths()) and Path(live_paths()[0]).exists()
                     and Path(live_paths()[1]).is_file()
                     and Path(live_paths()[2], "bkpreex10.bkp").is_file(),
                     "requires installed ghc, its boot archive and the upstream Backpack fixture")
class Bkp212LiveTest(unittest.TestCase):
    def run_live(self, recipe_text):
        with tempfile.TemporaryDirectory(prefix="bkp212-live-") as td:
            Path(td, "bkpreex10.bkp").write_text(recipe_text)
            cmd = [live_paths()[0], *self.production()]
            if sys.platform == "darwin":
                policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                          f'(allow file-write* (subpath "{Path(td).resolve()}") (literal "/dev/null"))')
                cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
            r = subprocess.run(cmd, cwd=td, env=dict(os.environ, TMPDIR=td),
                               capture_output=True, text=True, timeout=300)
            return r, [str(p) for p in Path(td).rglob("*.o")]
    def production(self):
        return argv_mod.production_argv(
            adapter.compile_arguments(tc_shape("bkpreex10"), backpack_typecheck_lane=True),
            Path(live_paths()[1]))
    def pristine(self):
        return Path(live_paths()[2], "bkpreex10.bkp").read_text()
    def golden(self):
        return Path(live_paths()[2], "bkpreex10.stderr").read_text()
    def test_live_regression_bkpreex10_exact_upstream(self):
        # Exact upstream .bkp (LANGUAGE ConstraintKinds) must typecheck
        # with full progress and no objects; previously refused by the
        # blanket non-empty-pragma gate.
        r, objects = self.run_live(self.pristine())
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(r.stdout, self.golden()); self.assertEqual(r.stderr, "")
        self.assertEqual(objects, [])
    def test_live_positive_more_allowlisted_extensions(self):
        text = self.pristine().replace("LANGUAGE ConstraintKinds",
                                       "LANGUAGE ConstraintKinds, TypeFamilies")
        r, objects = self.run_live(text)
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(r.stdout, self.golden()); self.assertEqual(objects, [])
    def test_live_negative_unsafe_pragmas_deny_entire_list(self):
        base = self.pristine()
        cases = {
            "template_haskell": base.replace("ConstraintKinds", "TemplateHaskell"),
            "quasi_quotes": base.replace("ConstraintKinds", "QuasiQuotes"),
            "mixed_language_and_backend": "{-# OPTIONS_GHC -fobject-code #-}\n" + base,
            "options_magic_hash": "{-# OPTIONS_GHC -XMagicHash #-}\n" + base,
            "options_preprocessor": "{-# OPTIONS_GHC -Fevil #-}\n" + base,
            "options_plugin": "{-# OPTIONS_GHC -fplugin=Foo #-}\n" + base,
            "options_codegen": "{-# OPTIONS_GHC -fobject-code #-}\n" + base.replace(
                "{-# LANGUAGE ConstraintKinds #-}\n", ""),
        }
        for name, text in cases.items():
            with self.subTest(name=name):
                r, objects = self.run_live(text)
                self.assertNotEqual(r.returncode, 0, r.stderr + r.stdout)
                self.assertIn("flag-bearing pragmas", r.stderr + r.stdout)
                self.assertEqual(objects, [])
if __name__ == "__main__":
    unittest.main()
