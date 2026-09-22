#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Regressions for scripts/nix_gate_path_check.py (WAVE0-CLOSE SG-1)."""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "nix_gate_path_check.py"


class NixGatePathCheckTests(unittest.TestCase):
    def test_script_is_executable_entry(self) -> None:
        self.assertTrue(SCRIPT.is_file())
        text = SCRIPT.read_text(encoding="utf-8")
        self.assertIn("W0.3-NIX-OFFLINE-FALLBACK-", text)
        self.assertIn("W0.3j-nix-jvm-module-pin", text)

    def test_clean_build_root_passes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            env = {**os.environ, "BUILD_ROOT": str(root)}
            proc = subprocess.run(
                [sys.executable, str(SCRIPT)],
                cwd=ROOT,
                env=env,
                capture_output=True,
                text=True,
            )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("OK", proc.stdout)

    def test_fallback_marker_fails_and_lists(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            marker = root / "W0.3-NIX-OFFLINE-FALLBACK-ghc-jvm-rts.txt"
            marker.write_text(
                "attr=ghc-jvm-rts\nmodule=rts\ndetail=test\n",
                encoding="utf-8",
            )
            env = {**os.environ, "BUILD_ROOT": str(root)}
            proc = subprocess.run(
                [sys.executable, str(SCRIPT)],
                cwd=ROOT,
                env=env,
                capture_output=True,
                text=True,
            )
        self.assertEqual(proc.returncode, 1)
        self.assertIn("MARKER", proc.stderr)
        self.assertIn(str(marker), proc.stderr)
        self.assertIn("attr=ghc-jvm-rts", proc.stderr)


if __name__ == "__main__":
    unittest.main()
