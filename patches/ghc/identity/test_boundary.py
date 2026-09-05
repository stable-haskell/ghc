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


class GhcInternalAllowlistTests(unittest.TestCase):
    """2026-09-06 AC10 review, F4. RED until the check stops being a denylist.

    FORBIDDEN named twelve prefixes. GHC.Exts.Heap -- the canonical route to
    info tables and raw closures from ordinary Haskell, via getClosureData and
    StgInfoTable -- matched none of them, nor did GHC.Plugins,
    GHC.Runtime.Heap.Layout, GHC.Linker.Types or GHC.ByteCode.Types. A finite
    denylist cannot express "no GHC internals"; only an allowlist can.
    """

    MODULES = (
        "GHC.Exts.Heap",
        "GHC.Plugins",
        "GHC.Runtime.Heap.Layout",
        "GHC.Linker.Types",
        "GHC.ByteCode.Types",
        "GHC.Utils.Outputable",
    )

    def _repo_importing(self, tmp: str, module: str) -> Path:
        repo = Path(tmp)
        src = repo / "backend"
        src.mkdir(parents=True)
        (src / "B.hs").write_text(
            f"module B where\nimport {module}\n", encoding="utf-8")
        return repo

    def test_each_internal_import_is_caught(self) -> None:
        for module in self.MODULES:
            with tempfile.TemporaryDirectory() as tmp:
                repo = self._repo_importing(tmp, module)
                rc = boundary.check(repo)
            self.assertEqual(rc, 2, f"{module} not caught as a GHC internal")

    def test_clean_backend_still_passes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            src = repo / "backend"
            src.mkdir(parents=True)
            (src / "B.hs").write_text(
                "module B where\nimport Data.List (sort)\n", encoding="utf-8")
            self.assertEqual(boundary.check(repo), 0)


if __name__ == "__main__":
    unittest.main()
