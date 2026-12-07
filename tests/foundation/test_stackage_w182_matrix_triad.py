# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the W182 layered matrix differential gate.

Regression: ``run_stackage_matrix.py`` had no ``--check`` preflight, so
there was no no-execution gate over the smoke set, the canonical
variant registry, or probe-kernel digest fidelity (``INV-TEST-004``);
``main(["--check"])`` died in argparse with exit code 2. It now
validates selection/registry/fidelity without executing any cell.

Positive (+): real paired differential ``L0``/``L1`` runs (injected
fixture ``build_argv``/``test_argv`` subprocesses, the no-toolchain
fixture path) produce identical stdout bytes on the ``stock`` oracle
and the target variant and compare ``MATCH``; the canonical 10-key
``VARIANT_ORDER`` is identical across the runner, the registry, and
the dashboard renderer.

Negative (-): tampered/mismatched stdout digests compare ``DIVERGED``
(never ``MATCH``); a missing oracle refuses with ``ORACLE_FAIL``;
unexecuted cells stay ``UNRUN``; unknown variants/layers fail closed;
a corrupt existing ``--out`` doc refuses the merge; timeouts report
``FAIL`` with ``timed_out`` set and no orphaned process group.
"""

from __future__ import annotations

import hashlib
import importlib.util
import io
import sys
import unittest
from contextlib import redirect_stdout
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
render = _load("render_stackage_dashboard")
registry = _load("compiler_variants")

EXPECTED_VARIANT_ORDER = (
    "stock",
    "stock-stable-ghc",
    "ghc-ng-ncg",
    "ghc-ng-llvm",
    "temurin-jar",
    "temurin-ncg",
    "temurin-llvm",
    "graal-jar",
    "ghc-ng-wasmgc",
    "ghc-ng-clr",
)

PROBE_LINE = "probe:424242\n"


def _pkg(name="Diff", layer="L0"):
    for pkg in matrix.load_smoke_set(REPO):
        if pkg["name"] == name:
            out = dict(pkg, buildStatus="built")
            out["layer"] = layer
            return out
    raise AssertionError(f"package {name} missing from smoke set")


def _run_fixture(pkg, variant, stdout_line, timeout=120.0):
    """One executed fixture cell printing exactly ``stdout_line``."""
    return matrix.run_cell(
        pkg,
        variant,
        timeout=timeout,
        build_argv=[sys.executable, "-c", "pass"],
        test_argv=[
            sys.executable, "-c",
            f"import sys; sys.stdout.write({stdout_line!r})",
        ],
        expected_stdout=stdout_line,
    )


def _annotate(oracle_cell, variant_cell):
    cells = {
        f"{oracle_cell['package']}\0stock": oracle_cell,
        f"{variant_cell['package']}\0{variant_cell['variant']}": variant_cell,
    }
    matrix.annotate_diff_vs_stock(cells)
    return cells


class RegressionTest(unittest.TestCase):
    """The --check preflight gate (failed pre-fix: exit code 2)."""

    def test_check_gate_passes_without_executing_cells(self):
        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = matrix.main(["--check"])
        self.assertEqual(rc, 0)
        out = buf.getvalue()
        self.assertIn("stackage-matrix --check OK", out)
        self.assertIn("probe-kernel digest fidelity", out)
        self.assertIn("71 smoke packages, 10 variants", out)

    def test_check_gate_honours_layer_and_variant_slice(self):
        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = matrix.main(
                ["--check", "--layer", "L0", "--variant", "stock"])
        self.assertEqual(rc, 0)
        self.assertIn("71 packages x 1 variants", buf.getvalue())

    def test_check_selection_clean_on_real_seed(self):
        smoke = matrix.load_smoke_set(REPO)
        selected = matrix.select_packages(
            smoke, packages=None, waves=None, shard=None, layer=None)
        problems = matrix.check_matrix_selection(
            smoke, selected, list(matrix.VARIANT_ORDER), None)
        self.assertEqual(problems, [])

    def test_check_selection_flags_empty_smoke_set(self):
        problems = matrix.check_matrix_selection(
            [], [], list(matrix.VARIANT_ORDER), None)
        self.assertTrue(any("empty" in p for p in problems))


class PositiveTest(unittest.TestCase):
    """Paired L0/L1 differential MATCH and exact variant naming."""

    def test_paired_l0_runs_match_stock_oracle(self):
        pkg = _pkg(layer="L0")
        oracle = _run_fixture(pkg, "stock", PROBE_LINE)
        variant = _run_fixture(pkg, "ghc-ng-ncg", PROBE_LINE)
        self.assertEqual(oracle["status"], "PASS")
        self.assertEqual(variant["status"], "PASS")
        self.assertEqual(oracle["layer"], "L0")
        self.assertEqual(variant["layer"], "L0")
        cells = _annotate(oracle, variant)
        got = {c["variant"]: c for c in cells.values()}
        self.assertEqual(got["stock"]["diff_vs_stock"], "MATCH")
        self.assertEqual(got["ghc-ng-ncg"]["diff_vs_stock"], "MATCH")
        # Both sides hashed the identical stdout bytes.
        self.assertEqual(
            got["stock"]["test_suite_stdout_sha256"],
            hashlib.sha256(PROBE_LINE.encode()).hexdigest())
        self.assertEqual(
            got["ghc-ng-ncg"]["test_suite_stdout_sha256"],
            got["stock"]["test_suite_stdout_sha256"])

    def test_paired_l1_closure_runs_match_stock_oracle(self):
        pkg = _pkg(layer="L1")
        oracle = _run_fixture(pkg, "stock", PROBE_LINE)
        variant = _run_fixture(pkg, "temurin-ncg", PROBE_LINE)
        self.assertEqual(oracle["layer"], "L1")
        self.assertEqual(variant["layer"], "L1")
        cells = _annotate(oracle, variant)
        got = {c["variant"]: c for c in cells.values()}
        self.assertEqual(got["temurin-ncg"]["diff_vs_stock"], "MATCH")

    def test_probe_kernel_source_is_deterministic(self):
        src_a, expected_a = matrix.probe_kernel_source("Diff", "1.0")
        src_b, expected_b = matrix.probe_kernel_source("Diff", "1.0")
        self.assertEqual((src_a, expected_a), (src_b, expected_b))
        self.assertTrue(expected_a.startswith("probe:"))
        self.assertIn("1103515245", src_a)

    def test_variant_order_exact_across_runner_registry_renderer(self):
        self.assertEqual(tuple(matrix.VARIANT_ORDER), EXPECTED_VARIANT_ORDER)
        self.assertEqual(
            tuple(registry.VARIANT_ORDER), EXPECTED_VARIANT_ORDER)
        self.assertEqual(tuple(render.VARIANT_ORDER), EXPECTED_VARIANT_ORDER)
        self.assertEqual(
            [v["key"] for v in registry.variant_dicts()],
            list(EXPECTED_VARIANT_ORDER))
        # Toolchain/backend maps cover exactly the executable subset.
        self.assertTrue(
            set(matrix.VARIANT_TOOLCHAIN) < set(matrix.VARIANT_ORDER))
        self.assertEqual(
            set(matrix.VARIANT_BACKEND), set(matrix.VARIANT_TOOLCHAIN))
        self.assertTrue(
            set(matrix.JAR_VARIANTS) <= set(matrix.VARIANT_TOOLCHAIN))
        # Canonical order survives parse dedup/slicing.
        self.assertEqual(
            matrix.parse_variants(["temurin-jar", "stock", "stock"]),
            ["stock", "temurin-jar"])

    def test_unmapped_variants_stay_honestly_pending(self):
        for key in ("ghc-ng-wasmgc", "ghc-ng-clr"):
            cell = matrix.run_cell(_pkg(), key, timeout=30.0)
            self.assertEqual(cell["status"], "PENDING")
            self.assertEqual(cell["diff_vs_stock"], "UNRUN")


class NegativeTest(unittest.TestCase):
    """Divergence, missing oracles, and fail-closed errors."""

    def test_tampered_stdout_diverges_never_matches(self):
        pkg = _pkg()
        oracle = _run_fixture(pkg, "stock", PROBE_LINE)
        tampered = _run_fixture(pkg, "ghc-ng-ncg", "probe:999999\n")
        self.assertEqual(oracle["status"], "PASS")
        # The tampered side passes on its own; the divergence only shows
        # against the oracle's bytes.
        self.assertEqual(tampered["status"], "PASS")
        cells = _annotate(oracle, tampered)
        got = {c["variant"]: c for c in cells.values()}
        self.assertEqual(got["ghc-ng-ncg"]["diff_vs_stock"], "DIVERGED")
        self.assertNotEqual(got["ghc-ng-ncg"]["diff_vs_stock"], "MATCH")
        self.assertNotEqual(
            got["ghc-ng-ncg"]["test_suite_stdout_sha256"],
            got["stock"]["test_suite_stdout_sha256"])

    def test_missing_oracle_refuses_with_oracle_fail(self):
        variant = _run_fixture(_pkg(), "ghc-ng-ncg", PROBE_LINE)
        self.assertEqual(
            matrix.diff_vs_stock_for_cell(
                variant, {"status": "PENDING", "suites": []}),
            "ORACLE_FAIL")
        self.assertEqual(
            matrix.diff_vs_stock_for_cell(variant, None), "ORACLE_FAIL")

    def test_unexecuted_variant_cell_never_matches(self):
        pending = matrix.run_cell(_pkg(), "ghc-ng-wasmgc", timeout=30.0)
        oracle = _run_fixture(_pkg(), "stock", PROBE_LINE)
        self.assertEqual(
            matrix.diff_vs_stock_for_cell(pending, oracle), "UNRUN")

    def test_unknown_variant_and_layer_fail_closed(self):
        with self.assertRaises(SystemExit) as ctx:
            matrix.parse_variants(["stockk"])
        self.assertIn("bad --variant", str(ctx.exception.code))
        with self.assertRaises(SystemExit) as ctx2:
            matrix.main(["--all", "--layer", "L9", "--dry-run"])
        self.assertNotEqual(ctx2.exception.code, 0)

    def test_corrupt_existing_out_refuses_merge(self):
        cells = {
            "Diff\0stock": _run_fixture(_pkg(), "stock", PROBE_LINE),
        }
        with self.assertRaises(ValueError):
            matrix.merge_slice_into_existing(
                {"not": "a matrix doc"}, {"cells": cells}, None)
        with self.assertRaises(ValueError):
            matrix.merge_slice_into_existing(
                {"cells": cells}, {"not": "a slice doc"}, None)

    def test_timeout_reports_fail_with_timed_out_set(self):
        cell = matrix.run_cell(
            _pkg(),
            "stock",
            timeout=1.0,
            build_argv=[sys.executable, "-c",
                        "import time; time.sleep(30)"],
            test_argv=None,
        )
        self.assertEqual(cell["status"], "FAIL")
        self.assertTrue(cell["timed_out"])
        self.assertTrue(cell["build"]["timed_out"])

    def test_check_selection_flags_noncanonical_layer(self):
        bad = dict(_pkg(), layer="L9-custom")
        problems = matrix.check_matrix_selection(
            [bad], [bad], ["stock"], "L9-custom")
        self.assertTrue(problems)


if __name__ == "__main__":
    unittest.main()
