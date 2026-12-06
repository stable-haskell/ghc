from __future__ import annotations
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 +/-/regression triad for ModSummary import in InTreeMstgPipeline."""

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TARGET = ROOT / "native-hs" / "mstg" / "InTreeMstgPipeline.hs"
PINNED_GHC = Path("/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc")


class InTreeMstgModSummaryTriad(unittest.TestCase):
    def test_regression_modsummary_import_present(self) -> None:
        text = TARGET.read_text(encoding="utf-8")
        m = re.search(r"^import\s+GHC\.Unit\.Module\.ModSummary\s*\(([^)]+)\)", text, re.M)
        self.assertIsNotNone(m, "missing explicit ModSummary import line")
        assert m is not None
        imported = {tok.strip() for tok in m.group(1).split(",") if tok.strip()}
        self.assertIn("ModSummary", imported)

    def test_positive_intree_pipeline_typechecks_clean(self) -> None:
        if not PINNED_GHC.exists():
            self.skipTest("pinned GHC 9.14.1 not present")
        objdir = ROOT / ".build" / "canonical-multibackend-obj"
        if not objdir.exists():
            self.skipTest("canonical-multibackend-obj not staged")
        proc = subprocess.run(
            [
                str(PINNED_GHC),
                "-fno-code", "-O0", "-Wall", "-Werror", "-hide-all-packages",
                "-package", "ghc", "-package", "ghc-boot", "-package", "ghc-boot-th",
                "-package", "base", "-package", "bytestring", "-package", "containers",
                "-package", "directory", "-package", "filepath",
                "-inative-hs/driver", "-inative-hs/mstg", "-inative-hs/clr",
                "-inative-hs/wasmgc", "-inative-hs/llvm", "-inative-hs/jstg",
                "-inative-hs/codegen", "-ifrontend/src",
                f"-hidir", str(objdir),
                str(TARGET),
            ],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])

    def test_negative_missing_modsummary_import_refused(self) -> None:
        if not PINNED_GHC.exists():
            self.skipTest("pinned GHC 9.14.1 not present")
        with tempfile.TemporaryDirectory() as td:
            bad_hs = Path(td) / "BadModSummary.hs"
            bad_hs.write_text(
                "module BadModSummary (f) where\n"
                "import GHC.Unit.Module.ModSummary (ms_mod_name)\n"
                "f :: [ModSummary] -> Int\n"
                "f = length\n",
                encoding="utf-8",
            )
            proc = subprocess.run(
                [
                    str(PINNED_GHC),
                    "-fno-code", "-hide-all-packages",
                    "-package", "ghc", "-package", "base",
                    str(bad_hs),
                ],
                cwd=td, capture_output=True, text=True, timeout=60,
            )
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("ModSummary", proc.stderr)


if __name__ == "__main__":
    unittest.main()
