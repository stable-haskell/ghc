#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Drive shipped boundary.check: empty, inject, restore."""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import boundary  # noqa: E402


class BoundaryTests(unittest.TestCase):
    def test_missing_deny_root_fails(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            code = boundary.check(repo, ("backend/",))
            self.assertEqual(code, 2)

    def test_empty_deny_root_fails(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            (repo / "backend").mkdir()
            code = boundary.check(repo, ("backend/",))
            self.assertEqual(code, 2)

    def test_inject_then_restore(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            src = repo / "backend" / "src"
            src.mkdir(parents=True)
            clean = "package x;\npublic class P {}\n"
            (src / "P.java").write_text(clean, encoding="utf-8")
            self.assertEqual(boundary.check(repo, ("backend/",)), 0)
            dirty = "import GHC.Stg.Syntax;\n" + clean
            (src / "P.java").write_text(dirty, encoding="utf-8")
            self.assertEqual(boundary.check(repo, ("backend/",)), 2)
            (src / "P.java").write_text(clean, encoding="utf-8")
            self.assertEqual(boundary.check(repo, ("backend/",)), 0)

    def test_cmm_empty_inject_restore(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            emit = repo / "emit"
            self.assertEqual(
                boundary.check_scan(
                    repo, "emit", boundary.CMM_FORBIDDEN, "FORBIDDEN_CMM", "no Cmm"
                ),
                2,
            )
            emit.mkdir()
            clean = "ACCEPT module=C1Prim\n"
            (emit / "C1Prim.txt").write_text(clean, encoding="utf-8")
            self.assertEqual(
                boundary.check_scan(
                    repo, "emit", boundary.CMM_FORBIDDEN, "FORBIDDEN_CMM", "no Cmm"
                ),
                0,
            )
            (emit / "C1Prim.txt").write_text(clean + "Cmm.Reg.Sp\n", encoding="utf-8")
            self.assertEqual(
                boundary.check_scan(
                    repo, "emit", boundary.CMM_FORBIDDEN, "FORBIDDEN_CMM", "no Cmm"
                ),
                2,
            )
            (emit / "C1Prim.txt").write_text(clean, encoding="utf-8")
            self.assertEqual(
                boundary.check_scan(
                    repo, "emit", boundary.CMM_FORBIDDEN, "FORBIDDEN_CMM", "no Cmm"
                ),
                0,
            )


if __name__ == "__main__":
    unittest.main()
