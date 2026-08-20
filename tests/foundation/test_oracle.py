#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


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


if __name__ == "__main__":
    unittest.main()
