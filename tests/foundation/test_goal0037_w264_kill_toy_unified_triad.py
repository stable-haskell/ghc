#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w264-04): kill the 9 toy ``native-hs/unified-ghc*``
packages and rewire stage1/stage2 onto the REAL unified GHC packages
(``native-hs/mstg/ghc-jvm-umbrella.cabal``, ``native-hs/mstg/pkg-cas.cabal``,
``native-hs/mstg/cas-ghc-lib.cabal``, ``native-hs/ghcd/ghcd.cabal``).

Regression: the toy dirs (``base``-only AST + ``rawSystem "ghc"`` facade)
are gone and no owned stage file names them. Positive (+): both project
files + makefile + drivers name exactly the real packages, ``make -n``
builds ``exe:ghcd`` plus the real libraries, the no-python/hadrian gate
scans clean, and the bundle packager accepts ``--ghcd-bin``. Negative (-):
toy-only project text reports every real package missing, and the gate
fails closed on a missing target / a hadrian token in a temp root.
"""
from __future__ import annotations

import importlib.util
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TOY_DIRS = (
    "unified-ghc", "unified-ghc-backend", "unified-ghc-targets",
    "unified-ghc-services", "unified-ghc-mcp", "unified-ghc-flags",
    "unified-ghc-pkgdb", "unified-ghc-frontend", "unified-ghc-cas",
)
REAL_CABALS = {
    "native-hs/mstg/ghc-jvm-umbrella.cabal": "ghc-jvm-umbrella",
    "native-hs/mstg/pkg-cas.cabal": "pkg-cas",
    "native-hs/mstg/cas-ghc-lib.cabal": "cas-ghc-lib",
    "native-hs/ghcd/ghcd.cabal": "ghcd",
}
# Project-file entries point at the per-package symlink farms the
# makefile prepares (one .cabal per directory; see mk/goal0037-stage12.mk).
STAGE_ENTRIES = (
    ".build/goal0037/stage-src/umbrella/ghc-jvm-umbrella.cabal",
    ".build/goal0037/stage-src/pkg-cas/pkg-cas.cabal",
    ".build/goal0037/stage-src/cas-ghc-lib/cas-ghc-lib.cabal",
    ".build/goal0037/stage-src/ghcd/ghcd.cabal",
)
OWNED = (
    "cabal.project.stage1", "cabal.project.stage2",
    "mk/goal0037-stage12.mk", "scripts/run_goal0037_linux9_stage12.py",
    "scripts/verify_no_python_or_hadrian_goal0037.py",
    "scripts/package_release_bundle.py",
)


def load(name: str, rel: str):
    spec = importlib.util.spec_from_file_location(name, ROOT / rel)
    assert spec and spec.loader
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class KillToyUnifiedTriad(unittest.TestCase):
    def test_regression_toy_dirs_gone(self) -> None:
        for name in TOY_DIRS:
            self.assertFalse((ROOT / "native-hs" / name).exists(), name)

    def test_positiveowned_files_name_only_real_packages(self) -> None:
        for rel in OWNED:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertNotIn("native-hs/unified-ghc", text, rel)
        for rel, pkg in REAL_CABALS.items():
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(pkg, text)
        for stage in ("cabal.project.stage1", "cabal.project.stage2"):
            text = (ROOT / stage).read_text(encoding="utf-8")
            for rel in STAGE_ENTRIES:
                self.assertIn(rel, text, f"{stage} misses {rel}")

    def test_positive_make_dry_run_builds_real_ghcd(self) -> None:
        proc = subprocess.run(
            ["make", "-f", "mk/goal0037-stage12.mk", "-n", "stage1"],
            cwd=ROOT, capture_output=True, text=True, timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("exe:ghcd", proc.stdout)
        for lib in ("lib:ghc-jvm-umbrella", "lib:pkg-cas", "lib:cas-ghc-lib"):
            self.assertIn(lib, proc.stdout)

    def test_positive_drivers_and_gate(self) -> None:
        driver = load("w264_driver", "scripts/run_goal0037_linux9_stage12.py")
        for stage in ("cabal.project.stage1", "cabal.project.stage2"):
            text = (ROOT / stage).read_text(encoding="utf-8")
            self.assertEqual(driver.find_missing_packages(text), [], stage)
        shell = driver.build_remote_shell("/build/x")
        self.assertIn(".build/goal0037/stage2/ghcd", shell)
        self.assertNotIn("unified-ghc", shell)
        gate = load("w264_gate", "scripts/verify_no_python_or_hadrian_goal0037.py")
        self.assertEqual(gate.scan(ROOT), [])
        bundle = subprocess.run(
            ["python3", "scripts/package_release_bundle.py", "--help"],
            cwd=ROOT, capture_output=True, text=True, timeout=60,
        )
        self.assertEqual(bundle.returncode, 0, bundle.stderr)
        self.assertIn("--ghcd-bin", bundle.stdout)

    def test_negative_toy_text_and_gate_fail_closed(self) -> None:
        driver = load("w264_driver_neg", "scripts/run_goal0037_linux9_stage12.py")
        missing = driver.find_missing_packages("packages: native-hs/unified-ghc\n")
        self.assertEqual(sorted(missing), sorted(STAGE_ENTRIES))
        gate = load("w264_gate_neg", "scripts/verify_no_python_or_hadrian_goal0037.py")
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.assertTrue(gate.scan(root))  # missing targets fail closed
            for rel in gate.REQUIRED_TOP:
                p = root / rel
                p.parent.mkdir(parents=True, exist_ok=True)
                p.write_text("hadrian build\n", encoding="utf-8")
            for rel in gate.REAL_CABALS:
                p = root / rel
                p.parent.mkdir(parents=True, exist_ok=True)
                p.write_text("name: x\n", encoding="utf-8")
            self.assertTrue(any("hadrian" in v for v in gate.scan(root)))


if __name__ == "__main__":
    unittest.main()
