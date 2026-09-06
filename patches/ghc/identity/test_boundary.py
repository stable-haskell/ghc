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


class EmitSuffixCoverageTests(unittest.TestCase):
    """2026-09-06 AC10 review, F9. RED until .refuse files are scanned.

    The AC3 Cmm scan reported scanned=6 over an emit tree of seven files. The
    six .txt files hold 20-21 bytes each ('ACCEPT module=Cn'); the only file
    with content is C7Reject.refuse, and '.refuse' was absent from
    SCAN_SUFFIX, so the scan skipped it. AC3 was demonstrated over near-empty
    templates.
    """

    def _emit(self, tmp: str, refuse_body: str) -> Path:
        repo = Path(tmp)
        emit = repo / "emit"
        emit.mkdir(parents=True)
        for mod in ("C1Prim", "C2Data"):
            (emit / f"{mod}.txt").write_text(f"ACCEPT module={mod}\n", encoding="utf-8")
        (emit / "C7Reject.refuse").write_text(refuse_body, encoding="utf-8")
        return repo

    def test_refuse_file_is_scanned(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = self._emit(tmp, "REFUSE module=C7Reject reason=INFO_TBL leak\n")
            rc = boundary.check_scan(
                repo, "emit", boundary.CMM_FORBIDDEN, "FORBIDDEN_CMM", "no Cmm")
        self.assertEqual(rc, 2, "a Cmm token in a .refuse file was not seen")

    def test_clean_refuse_file_passes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = self._emit(
                tmp,
                "REFUSE module=C7Reject form=unpackClosure# "
                "reason=info-table-pointer-and-raw-closure-payload\n")
            rc = boundary.check_scan(
                repo, "emit", boundary.CMM_FORBIDDEN, "FORBIDDEN_CMM", "no Cmm")
        self.assertEqual(rc, 0, "the real refusal reason must not trip the Cmm scan")


class BoundaryConstantsArePinnedTests(unittest.TestCase):
    """A class sweep found two live checks whose constants no test pins.

    `ALLOWED_GHC_MODULES` is EMPTY, and empty IS the policy: no GHC internal
    is an allowed import. Adding `"GHC.Stg"` SURVIVED all four suites, because
    the internal-import tests inject `GHC.Exts.Heap` and never assert the
    allowlist is empty.

    `SCAN_SUFFIX` decides which files are scanned at all. Dropping `".py"`
    SURVIVED, so a Python file carrying a forbidden token would not be looked
    at -- the existing tests inject `.hs`, `.txt` and `.refuse`.

    Both are the shape the sweep was looking for: a real check, a real
    constant, and no fixture over the constant itself.
    """

    def test_no_ghc_module_is_allowlisted(self) -> None:
        self.assertEqual(
            set(boundary.ALLOWED_GHC_MODULES), set(),
            "ALLOWED_GHC_MODULES gained an entry; the backend boundary "
            "forbids GHC internals, and an entry here admits one silently")

    def test_every_source_suffix_that_can_carry_a_token_is_scanned(self) -> None:
        for suffix in (".hs", ".py", ".java"):
            with self.subTest(suffix=suffix):
                self.assertIn(
                    suffix, boundary.SCAN_SUFFIX,
                    f"{suffix} left SCAN_SUFFIX; a file of that kind carrying "
                    "a forbidden token would not be scanned at all")


if __name__ == "__main__":
    unittest.main()
