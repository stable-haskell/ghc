#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production plankind165 triad: KindForwardFunction plan arms.

Regression: the strict (-Wall -Werror) build failed with
non-exhaustive 'LM.KindForwardFunction' pattern matches in
ModuleRequest (cfw161), and ModuleEnvelope encoded it by crash.
Positive (+): ordinary function requests validate, round-trip on
the legacy wire (no forwarded key) and place once; a produced
forwarded binding encodes in an envelope with forwarded:true.
Negative (-): forwarded rows refuse deterministically in
validation and placement, with or without a body, and the
forwarded marker refuses on the plan wire. The marker is never
dropped by aliasing to the ordinary function arm.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
HS = ROOT / "native-hs"
GHC = os.environ.get("GHC_JVM_HOST_GHC") or shutil.which("ghc")
CHECK = HS / "plan" / "ModuleBindingKindForwardPlan165Check.hs"
EXPECTED = [
    "PASS +ordinary-function-validates-roundtrips-places",
    "PASS R+forward-kind-refuses-deterministically",
    "PASS -forward-refuses-planless-and-marker-off-wire",
    "PASS +forward-envelope-carries-forwarded-marker",
    "ModuleBindingKindForwardPlan165Check ok",
]

class PlanKind165(unittest.TestCase):
    def test_line_budgets(self):
        self.assertLessEqual(len(CHECK.read_text().splitlines()), 150)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 150)

    @unittest.skipUnless(GHC, "requires host GHC")
    def test_behavioral_triad_strict_build_and_run(self):
        with tempfile.TemporaryDirectory(prefix="plankind165-") as td:
            binary = Path(td) / "check"
            includes = [f"-i{HS / part}" for part in
                        ("plan", "driver", "jstg", "codegen", "mstg")]
            packages = ["-package", "base", "-package", "containers",
                        "-package", "directory", "-package", "filepath",
                        "-package", "process", "-package", "unix",
                        "-package", "bytestring", "-package", "text"]
            cmd = [GHC, "--make", "-Wall", "-Werror", "-hide-all-packages",
                   *packages, "-outputdir", td, "-o", binary,
                   *includes, str(CHECK)]
            build = subprocess.run(cmd, cwd=ROOT, capture_output=True,
                                   text=True, timeout=900)
            self.assertEqual(build.returncode, 0, build.stderr[-4000:])
            run = subprocess.run([binary], cwd=td, capture_output=True,
                                 text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
            self.assertEqual(run.stdout.splitlines(), EXPECTED)

if __name__ == "__main__":
    unittest.main()
