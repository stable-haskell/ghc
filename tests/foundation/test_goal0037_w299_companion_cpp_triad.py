#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (w299): CPP symmetry for GhcdMain.hs Companion/IORef imports.

Pre-fix defect: ``GhcdMain.hs`` placed ``import qualified
GHC.Driver.CheckedCompanion as Companion`` and ``import Data.IORef`` under
``#if __GLASGOW_HASKELL__ >= 914`` while referencing ``Companion.loadBinding``
and ``newIORef``/``readIORef``/``writeIORef`` unconditionally, breaking
GHC 9.8.4 stage1 builds (job-1927/1928/1929).
"""

from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s  # noqa: E402

GHCD_MAIN = ROOT / "native-hs" / "ghcd" / "GhcdMain.hs"
STAGE1_GHC = ROOT / ".build" / "goal0037" / "stage1" / "ghc"


def unguarded_914_import_violations(src: str) -> list[str]:
    """Return unguarded uses of Companion/IORef symbols if imported under >=914."""
    depth = 0
    in_914 = False
    guarded: set[str] = set()
    unguarded_uses: list[str] = []
    for lineno, line in enumerate(src.splitlines(), start=1):
        s = line.strip()
        if s.startswith("#if"):
            depth += 1
            if "914" in s and "__GLASGOW_HASKELL__" in s:
                in_914 = True
            continue
        if s.startswith("#else") and depth == 1:
            in_914 = False
            continue
        if s.startswith("#endif") and depth > 0:
            depth -= 1
            if depth == 0:
                in_914 = False
            continue
        if in_914:
            if "as Companion" in s:
                guarded.add("Companion.")
            if "Data.IORef" in s:
                guarded.update(("newIORef", "readIORef", "writeIORef"))
            continue
        if s.startswith("--"):
            continue
        for sym in ("Companion.", "newIORef", "readIORef", "writeIORef"):
            if sym in s and not s.startswith("import "):
                unguarded_uses.append(f"L{lineno}:{sym}")
    return [u for u in unguarded_uses if any(u.endswith(g) for g in guarded)]


class TestCompanionCppSymmetry(unittest.TestCase):
    def test_regression_no_unguarded_914_imports(self) -> None:
        src = GHCD_MAIN.read_text(encoding="utf-8")
        self.assertIn("import qualified GHC.Driver.CheckedCompanion as Companion", src)
        self.assertIn("import Data.IORef", src)
        self.assertEqual(unguarded_914_import_violations(src), [])

    def test_plus_synthetic_guarded_vs_unguarded(self) -> None:
        clean = "import Data.IORef (newIORef)\nfoo = newIORef ()\n"
        self.assertEqual(unguarded_914_import_violations(clean), [])
        if STAGE1_GHC.is_file() and os.access(STAGE1_GHC, os.X_OK):
            r = subprocess.run(
                [str(STAGE1_GHC), "--version"],
                cwd=ROOT, capture_output=True, text=True, timeout=60,
            )
            self.assertEqual(r.returncode, 0, r.stderr)

    def test_minus_asymmetric_guard_detected_and_c_gate_refuses(self) -> None:
        broken = (
            "#if __GLASGOW_HASKELL__ >= 914\n"
            "import qualified GHC.Driver.CheckedCompanion as Companion\n"
            "#endif\n"
            "f p = Companion.loadBinding p\n"
        )
        self.assertTrue(unguarded_914_import_violations(broken))
        self.assertEqual(find_banned_git_log_s([Path(__file__), GHCD_MAIN]), [])
        if STAGE1_GHC.is_file() and os.access(STAGE1_GHC, os.X_OK):
            with tempfile.TemporaryDirectory() as tmp:
                hs = Path(tmp) / "Main.hs"
                cfile = Path(tmp) / "aux.c"
                hs.write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
                cfile.write_text("void f(void) {}\n")
                r = subprocess.run(
                    [str(STAGE1_GHC), "--make", "--target=jvm", "--rts-abi=production", str(hs), str(cfile)],
                    cwd=tmp, capture_output=True, text=True, timeout=60,
                )
                self.assertNotEqual(r.returncode, 0)
                self.assertIn("checked C:", r.stderr)


if __name__ == "__main__":
    unittest.main()
