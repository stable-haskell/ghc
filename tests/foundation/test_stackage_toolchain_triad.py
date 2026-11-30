# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for unmapped-variant toolchain discovery.

Regression: variant keys with no entry in ``VARIANT_TOOLCHAIN``
(``ghc-ng-wasmgc``, ``ghc-ng-clr`` until their drivers land) must never
execute the stock ``ghc`` probe and misattribute its telemetry. Before
the fix, ``run_cell`` fell back to ``"ghc"`` for any unknown key, so a
``ghc-ng-wasmgc`` cell reported ``PASS`` with stock-GHC build telemetry
(``INV-TEST-002`` violation: fabricated cross-variant evidence).

Positive (+): a mapped-but-absent toolchain program stays honestly
``PENDING``/``UNRUN`` with empty samples; an injected real child command
produces genuine sampled telemetry (non-empty ``samples``, finite wall
time); a real ``stock`` probe passes end-to-end when ``ghc`` is present.

Negative (-): unknown/future variant keys fail closed to ``PENDING``
(never ``PASS``/``FAIL``) with empty samples and ``UNRUN`` differential;
an injected failing command is honestly ``FAIL`` (never ``PENDING``).
"""

from __future__ import annotations

import importlib.util
import shutil
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_stackage_matrix")

GHC = shutil.which("ghc")

UNMAPPED_VARIANTS = ("ghc-ng-wasmgc", "ghc-ng-clr")


def _built_pkg(name="Diff"):
    for pkg in matrix.load_smoke_set(REPO):
        if pkg["name"] == name:
            return dict(pkg, buildStatus="built")
    raise AssertionError(f"package {name} missing from smoke set")


class RegressionTest(unittest.TestCase):
    """Unmapped variants must not reuse the stock ghc probe."""

    @unittest.skipUnless(GHC, "needs ghc on PATH to prove no stock reuse")
    def test_unmapped_variant_never_executes_stock_probe(self):
        for variant in UNMAPPED_VARIANTS + ("ghc-ng-future-xyz",):
            with self.subTest(variant=variant):
                cell = matrix.run_cell(_built_pkg(), variant, timeout=120.0)
                self.assertEqual(cell["status"], "PENDING")
                self.assertEqual(cell["telemetry"]["samples"], [])
                self.assertIsNone(cell["telemetry"]["wall_seconds"])
                self.assertEqual(cell["diff_vs_stock"], "UNRUN")
                # The stock probe must never have run for this cell.
                self.assertNotIn("ghc", list(cell["build"].get("command", [])))


class PositiveTest(unittest.TestCase):
    """Honest PENDING for absent toolchains; genuine telemetry when run."""

    def test_mapped_but_absent_prog_stays_unrun(self):
        cell = matrix.run_cell(_built_pkg(), "temurin-jar", timeout=30.0)
        if cell["status"] == "PENDING":
            self.assertEqual(cell["diff_vs_stock"], "UNRUN")
            self.assertEqual(cell["telemetry"]["samples"], [])
            self.assertIsNone(cell["compile_wall_s"])
            self.assertIsNone(cell["compile_peak_rss_mb"])

    def test_injected_real_command_yields_genuine_telemetry(self):
        cell = matrix.run_cell(
            _built_pkg(),
            "stock",
            timeout=120.0,
            build_argv=[sys.executable, "-c", "pass"],
            test_argv=None,
        )
        self.assertEqual(cell["status"], "PASS")
        tel = cell["telemetry"]
        self.assertTrue(tel["samples"],
                        "executed cells must carry real child samples")
        self.assertIsNotNone(tel["wall_seconds"])
        self.assertGreaterEqual(tel["wall_seconds"], 0.0)
        self.assertIsNotNone(cell["compile_wall_s"])

    @unittest.skipUnless(GHC, "needs ghc on PATH for the stock probe")
    def test_stock_probe_passes_with_real_toolchain(self):
        cell = matrix.run_cell(_built_pkg(), "stock", timeout=300.0)
        self.assertEqual(cell["status"], "PASS")
        self.assertTrue(cell["telemetry"]["samples"])
        fresh = [s for s in cell["suites"]
                 if isinstance(s, dict) and not s.get("legacy", False)]
        self.assertEqual(len(fresh), 1)
        self.assertEqual(fresh[0]["status"], "PASS")


class NegativeTest(unittest.TestCase):
    """Unknown keys fail closed; real failures stay FAIL."""

    def test_unknown_variant_key_fails_closed(self):
        cell = matrix.run_cell(_built_pkg(), "no-such-variant",
                               timeout=30.0)
        self.assertEqual(cell["status"], "PENDING")
        self.assertNotIn(cell["status"], ("PASS", "FAIL"))
        self.assertEqual(cell["telemetry"]["samples"], [])
        self.assertEqual(cell["diff_vs_stock"], "UNRUN")

    def test_injected_failing_command_is_fail_not_pending(self):
        cell = matrix.run_cell(
            _built_pkg(),
            "stock",
            timeout=120.0,
            build_argv=[sys.executable, "-c", "raise SystemExit(3)"],
            test_argv=None,
        )
        self.assertEqual(cell["status"], "FAIL")
        self.assertEqual(cell["exit_code"], 3)


if __name__ == "__main__":
    unittest.main()
