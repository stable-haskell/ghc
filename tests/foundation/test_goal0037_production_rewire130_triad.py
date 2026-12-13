# SPDX-License-Identifier: Apache-2.0
"""Exercise class-bound forwarding evidence through the real archive path."""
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
class ImportedForwarder(unittest.TestCase):
    def test_forwarding_import_wiring(self):
        with tempfile.TemporaryDirectory(prefix="read125-") as td:
            binary = Path(td) / "check"
            includes = [f"-i{HS / part}" for part in ("codegen", "mstg", "driver", "jstg")]
            cmd = [GHC, "--make", "-O0", "-outputdir", td, "-o", binary, *includes,
                   HS / "mstg" / "JvmProductionRewire130Check.hs"]
            build = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=900)
            self.assertEqual(build.returncode, 0, build.stderr[-4000:])
            run = subprocess.run([binary], cwd=td, capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
            self.assertEqual(run.stdout.strip(), "PASS cross-module forwarding and import substitution refusal")
