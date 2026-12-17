#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk ptd. ltd.
"""Triad (W302): Backpack progress/output-path parity on the concrete door.

Regression (pixel rev 893009f10, T13140/T13214/T13250/T13323/
RepPolyBackpack1/3): compile shapes rode the -fno-code typecheck
door (every object printed ``nothing``) and a Python aligner
rewrote Processing-section ``.hs, nothing`` to unhashed ``.o``
paths -- wrong for indefinite units (must stay ``nothing``) and
for instantiated units (must carry the ``p-HASH`` path). At HEAD
the concrete door (BackpackCapture over pinned doBackpack) prints
upstream progress itself; locally probe-verified exact-match for
all four should_compile goldens and RepPoly progress lines.
Positive: indefinite hs/hsig ``nothing``, definite and
instantiated ``.o`` (hashed for instantiated sig units), no
native ``.o``/``.s`` written by the capture stubs.
Negative/regression in the same fix: BackpackCapture's assembler
stubs returned their ``.s`` input as the phase result, planting
assembly paths where upstream returns the location object path;
they now return ``ml_obj_file``/``ml_dyn_obj_file`` (dynamic-aware),
mirroring the HsigFile branch. Behavioural leg: the installed
production shape below (env-gated like neighbouring triads).
"""
import os, re, subprocess, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import ghc_testsuite_compiler_adapter as ad  # noqa: E402
import unified_testsuite_argv as ua  # noqa: E402
CAP = (REPO / "native-hs/ghcd/GHC/Driver/BackpackCapture.hs").read_text()
NS = (REPO / "native-hs/ghcd/GHC/Driver/NativeSession.hs").read_text()
ADAPTER = (REPO / "scripts/ghc_testsuite_compiler_adapter.py").read_text()
INST_GHC = os.environ.get("G37_INSTALLED_GHC", "")
INST_BOOT = os.environ.get("G37_BOOT_JAR", "")
ELAB = dict(backpack_typecheck_lane=True, backpack_elaborate_lane=True)

SIG_INST = (
    "unit p where\n    signature A where\n        newtype F a = F { mkF :: a }\n"
    "unit q where\n    module A where\n        newtype F a = F { mkF :: a }\n"
    "unit r where\n    dependency p[A=q:A]\n")
INDEF_HS = (
    "unit p where\n    signature A where\n        x :: Int\n"
    "    module B where\n        import A\n        y = x + 1\n"
    "unit q where\n    module A where\n        x = 1\n")


class Source(unittest.TestCase):
    def test_regression_assembler_stub_returns_object_path(self):
        self.assertIn("T_As _ _ asEnv mLoc f -> pure (objPathOf asEnv mLoc f)", CAP)
        self.assertIn("T_LlvmAs _ _ asEnv mLoc f -> pure (objPathOf asEnv mLoc f)", CAP)
        self.assertIn("then ml_dyn_obj_file loc else ml_obj_file loc", CAP)
        self.assertIn("dynamicNow (hsc_dflags asEnv)", CAP)
        self.assertNotIn("T_As _ _ _ _ f -> pure f", CAP)
        self.assertNotIn("T_LlvmAs _ _ _ _ f -> pure f", CAP)

    def test_regression_no_python_progress_fabrication(self):
        self.assertNotIn("_align_backpack_elaborated_progress", ADAPTER)
        self.assertNotIn("_BACKPACK_CONCRETE_RE", ADAPTER)

    def test_positive_concrete_door_owns_progress(self):
        seg = NS[NS.index("backpackCompileSession ::"):]
        seg = seg[:seg.index("validBkpRecipe ::")]
        self.assertIn("installBackpackCapture", seg)
        self.assertIn("Opt_ForceRecomp", seg)
        self.assertNotIn("'-fno-code'", seg.split("dfForced")[0].split("parseDynamicFlags")[-1])

    def test_negative_capture_still_fail_closed(self):
        self.assertIn("no STG module captured (fail closed)", CAP)
        self.assertIn("indefiniteOnly = not (null kinds)", CAP)
        self.assertIn("recordBackpackUnitKinds", CAP)


class Shape(unittest.TestCase):
    def setUp(self):
        self.td = tempfile.TemporaryDirectory(); self.addCleanup(self.td.cleanup)
        self.root = Path(self.td.name); self.boot = self.root / "boot.jar"
        self.boot.write_bytes(b"x")
        self._cwd = os.getcwd(); os.chdir(self.root); self.addCleanup(os.chdir, self._cwd)

    def test_concrete_shape_no_fno_code_progress_kept(self):
        for stem in ("w302a", "w302b"):
            fwd = ad.compile_arguments(
                ["--backpack", stem + ".bkp", "-outputdir", stem + ".out"], **ELAB)
            self.assertNotIn("-fno-code", fwd)
            prod = ua.production_argv(fwd, self.boot)
            self.assertTrue(ad._is_production_backpack_typecheck(prod))
            self.assertTrue(ad._keep_make_progress(prod))


@unittest.skipUnless(INST_GHC and INST_BOOT, "needs G37_INSTALLED_GHC/G37_BOOT_JAR pair")
class Installed(unittest.TestCase):
    def run_recipe(self, stem, text):
        td = tempfile.TemporaryDirectory(); self.addCleanup(td.cleanup)
        root = Path(td.name); (root / (stem + ".bkp")).write_text(text)
        shape = ["--backpack", stem + ".bkp", "-outputdir", stem + ".out"]
        prod = ua.production_argv(ad.compile_arguments(shape, **ELAB), Path(INST_BOOT))
        proc = subprocess.run([INST_GHC, *prod], cwd=str(root),
                              capture_output=True, text=True, timeout=300)
        return root, proc

    def test_instantiated_sig_hashed_object_indefinite_nothing(self):
        root, proc = self.run_recipe("w302inst", SIG_INST)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        out = proc.stdout + proc.stderr
        self.assertIn("( p/A.hsig, nothing )", out)
        self.assertIn("( q/A.hs, w302inst.out/q/A.o )", out)
        self.assertRegex(out, r"\( p/A\.hsig, w302inst\.out/p/p-[^/]+/A\.o \)")

    def test_indefinite_hs_module_nothing_no_native_output(self):
        root, proc = self.run_recipe("w302indef", INDEF_HS)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        out = proc.stdout + proc.stderr
        self.assertRegex(out, r"Compiling B\s+\( p/B\.hs, nothing \)")
        self.assertIn("( q/A.hs, w302indef.out/q/A.o )", out)
        native = [p for p in root.rglob("*") if p.suffix in (".o", ".s")]
        self.assertEqual(native, [])


if __name__ == "__main__":
    unittest.main()
