# SPDX-License-Identifier: Apache-2.0
"""Exercise the GhcForwarders class-evidence producer half end to end."""
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
HS = ROOT / "native-hs"
GHC = os.environ.get("GHC_JVM_HOST_GHC") or shutil.which("ghc")

EXPECTED = """
    R+archive-forwarder-class-evidence
    +forwarding-evidence-canonical-order
    +forwarding-evidence-none-without-forwarders
    +plain-class-no-ghcforwarders
    +standalone-program-no-ghcforwarders
    +bootstrapmethods-unaffected
    -missing-label-refuses
    -missing-arity-refuses
    -missing-arg-reps-refuses
    -result-reps-refuses
    -negative-label-refuses
    -arity-zero-refuses
    -arity-below-physical-refuses
    -bogus-rep-refuses
    -duplicate-forwarder-refuses
"""


class ProductionClass125(unittest.TestCase):
    def test_line_budgets(self):
        check = HS / "mstg" / "JvmProductionClass125Check.hs"
        self.assertLessEqual(len(check.read_text().splitlines()), 150)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 150)

    def test_producer_wiring_present(self):
        lower = (HS / "mstg" / "JvmProductionLower.hs").read_text()
        meta = (HS / "driver" / "LinkMetadata.hs").read_text()
        self.assertIn("forwardingEvidence", meta)
        self.assertIn("GhcForwarders", lower)
        self.assertIn("assembleForwarders", lower)
        self.assertIn("utf8Encode", lower)

    @unittest.skipUnless(GHC, "requires host GHC")
    def test_class_evidence(self):
        with tempfile.TemporaryDirectory(prefix="class125-") as td:
            binary = Path(td) / "check"
            includes = [f"-i{HS / part}" for part in ("codegen", "mstg", "driver", "jstg")]
            cmd = [GHC, "--make", "-O0", "-outputdir", td, "-o", binary,
                   *includes, HS / "mstg" / "JvmProductionClass125Check.hs"]
            build = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=900)
            self.assertEqual(build.returncode, 0, build.stderr[-4000:])
            run = subprocess.run([binary], cwd=td, capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
            self.assertEqual(run.stdout.splitlines(),
                             ["PASS " + e for e in EXPECTED.split()]
                             + ["JvmProductionClass125Check ok=15"])


if __name__ == "__main__":
    unittest.main()
