#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
from run_oracle_0001 import CaptureError, write_expected_preflight  # noqa: E402


class OracleSmokeGuardTests(unittest.TestCase):
    def test_oracle_sources_exist(self) -> None:
        names = {p.stem for p in (ROOT / "oracle/src").glob("*.hs")}
        self.assertEqual(names, {"Hello", "Arith", "Seq", "Bottom", "Adt"})

    def test_missing_native_ghc_fails_closed(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(ROOT / "scripts/run_oracle_smoke.py"), "--ghc", "/no/such/ghc"],
            cwd=ROOT,
            capture_output=True,
            text=True,
        )
        self.assertEqual(proc.returncode, 2)
        self.assertIn("not found", proc.stderr)

    def test_oracle_0001_missing_compiler_fails_closed(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(ROOT / "scripts/run_oracle_0001.py"), "--ghc", "/no/such/ghc"],
            cwd=ROOT,
            capture_output=True,
            text=True,
        )
        self.assertEqual(proc.returncode, 2)
        self.assertIn("not found", proc.stderr)

    def test_write_expected_preflight_refuses_dirty_existing_and_failures(self) -> None:
        with self.assertRaises(CaptureError):
            write_expected_preflight(dirty=True, expected_exists=False, compile_failures=[])
        with self.assertRaises(CaptureError):
            write_expected_preflight(dirty=False, expected_exists=True, compile_failures=[])
        with self.assertRaises(CaptureError):
            write_expected_preflight(
                dirty=False, expected_exists=False, compile_failures=["WeakKeyDeadCycle"]
            )
        write_expected_preflight(dirty=False, expected_exists=False, compile_failures=[])


if __name__ == "__main__":
    unittest.main()
