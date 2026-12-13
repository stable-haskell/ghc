# SPDX-License-Identifier: Apache-2.0
"""Exercise the real link codec and cross-module archive planner."""
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
HS = ROOT / "native-hs"
GHC = os.environ.get("GHC_JVM_HOST_GHC") or shutil.which("ghc")


@unittest.skipUnless(GHC, "requires host GHC")
class ForwardingArchive(unittest.TestCase):
    def check(self, name, expected, summary):
        with tempfile.TemporaryDirectory(prefix="forwarding-") as td:
            binary = Path(td) / "check"
            includes = [f"-i{HS / part}" for part in ("codegen", "mstg", "driver", "jstg")]
            cmd = [GHC, "--make", "-O0", "-outputdir", td, "-o", binary, *includes,
                   HS / "mstg" / f"JvmProduction{name}Check.hs"]
            build = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=900)
            self.assertEqual(build.returncode, 0, build.stderr[-4000:])
            run = subprocess.run([binary], cwd=td, capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
            self.assertEqual(run.stdout.splitlines(), ["PASS " + e for e in expected.split()] + [summary])

    def test_link_records(self):
        self.check("Wire122", """
            regression-forwarded-roundtrip positive-forwarded-arity-above-physical
            positive-forwarded-arity-equals-physical-lifted positive-encode-forwarded
            positive-legacy-function-roundtrip positive-kindonly-function-roundtrip
            positive-encode-legacy-function negative-forwarded-false negative-forwarded-string
            negative-forwarded-number negative-forwarded-without-label
            negative-forwarded-label-wrong-type negative-forwarded-without-arity
            negative-forwarded-arity-zero negative-forwarded-arity-below-physical
            negative-forwarded-without-arg-reps positive-forwarded-void-formal
            negative-forwarded-empty-arg-reps-zero-arity negative-void-lane negative-bogus-lane
            negative-forwarded-with-result-reps
            negative-forwarded-with-null-result-reps negative-marker-on-caf
            negative-marker-on-static negative-marker-on-refused negative-marker-on-addr
            negative-marker-on-import negative-forwarded-with-dead-end negative-forwarded-with-bytes
            negative-unknown-key-on-forwarded negative-duplicate-forwarded
        """, "ALL PASS")

    def test_saturated_calls(self):
        self.check("Proof122", """
            R+tcrun044-T19288-archive-forward-ref +producer-stamps-forward-function
            +archive-forward-word +standalone-program-keeps-kind-function
            -hand-missing-stamp-refuses -spoof-result-reps-refuses -spoof-negative-label-refuses
        """, "JvmProductionProof122Check ok=7")
