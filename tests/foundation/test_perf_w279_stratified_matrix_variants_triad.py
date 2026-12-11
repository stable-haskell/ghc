# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: exact COMPILER-VARIANTS keys, no target aliases.

Defect: ``run_linux9_stratified_perf`` falsely rejected canonical
keys ``stock-stable-ghc``/``temurin-ncg``/``temurin-llvm``/
``ghc-ng-wasmgc``/``ghc-ng-clr`` while ``perf_dashboard`` had no
canonical-variant validator and silently dropped alias targets
(``llvm``) in ``canonical_backend_cell_maps``.
"""
from __future__ import annotations

import argparse
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import compiler_variants as cv  # noqa: E402
import perf_dashboard as dash  # noqa: E402
import run_linux9_stratified_perf as runner  # noqa: E402

ALIASES = ["jvm", "native", "temurin", "graal", "hotspot", "graalvm",
           "stock-stable", "ghc-ng", "stable-ghc-ng-9.14", "wasm",
           "llvm", "clr_net10", "temurin_jar", "Stock", " stock",
           "stock ", "", None, 42]


class RegressionTests(unittest.TestCase):
    def test_canonical_keys_not_falsely_rejected(self) -> None:
        for key in ("stock-stable-ghc", "temurin-ncg", "temurin-llvm",
                    "ghc-ng-wasmgc", "ghc-ng-clr"):
            runner.variant_kind(key)  # raised ValueError before fix
            self.assertEqual(runner.plan_matrix([key], ["tier1"]),
                             [{"variant": key, "tier": "tier1"}])

    def test_dashboard_alias_target_not_silently_dropped(self) -> None:
        cells = [{"benchmark": "fib", "variant": "default",
                  "target": "llvm", "status": "paired"}]
        with self.assertRaises(ValueError):
            dash.canonical_backend_cell_maps(
                cells, "llvm_phaseb", expected_hashes={})


class PositiveTests(unittest.TestCase):
    def test_all_registry_keys_exact_in_both_scripts(self) -> None:
        self.assertEqual(runner.CANONICAL_VARIANTS, cv.VARIANT_ORDER)
        self.assertEqual(dash.CANONICAL_VARIANT_KEYS, cv.VARIANT_ORDER)
        for key in cv.VARIANT_ORDER:
            self.assertEqual(runner.require_canonical_variant(key), key)
            self.assertEqual(dash.require_canonical_variant(key), key)
        self.assertEqual(runner.MATRIX_VARIANTS,
                         ("stock", "ghc-ng-ncg", "ghc-ng-llvm",
                          "temurin-jar", "graal-jar"))

    def test_native_flags_and_kinds_for_new_native_keys(self) -> None:
        self.assertIn("-fasm", runner.resolve_ghc_native_cmd(
            "temurin-ncg", "ghc", Path("x.hs"), Path("x")))
        self.assertIn("-fllvm", runner.resolve_ghc_native_cmd(
            "temurin-llvm", "ghc", Path("x.hs"), Path("x")))
        self.assertEqual(runner.variant_kind("stock-stable-ghc"),
                         "ghc-native")
        self.assertEqual(runner.variant_kind("ghc-ng-wasmgc"),
                         "unsupported")
        self.assertEqual(runner.parse_variants("stock,temurin-jar"),
                         ["stock", "temurin-jar"])

    def test_dashboard_exact_targets_map_to_backends(self) -> None:
        self.assertEqual(dash.require_canonical_target("clr"), "clr_net10")
        self.assertEqual(dash.require_canonical_target("llvm-pb"),
                         "llvm_phaseb")
        self.assertEqual(dash.require_canonical_target("wasmgc"),
                         "wasmgc_wasmtime47")

    def test_unsupported_canonical_variant_gaps_without_compiling(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w279-matrix-") as tmp:
            src = Path(tmp) / "fib.hs"
            src.write_text("main = print 1\n", encoding="utf-8")
            cell = {"source": str(src), "benchmark": "fib",
                    "tier": "tier1", "variant": "default"}
            args = argparse.Namespace(ghc="/nonexistent/ghc", libdir=None,
                                      seed=7, iterations=1, warmup=0,
                                      timeout=5,
                                      harness_dir="benchmarks/harness")
            rec = runner.run_cell(cell, "ghc-ng-wasmgc", args, Path(tmp))
            self.assertEqual(rec["status"], runner.cmb.STATUS_GAP)
            self.assertIn("ghc-ng-wasmgc", rec["note"])


class NegativeTests(unittest.TestCase):
    def test_aliases_rejected_everywhere(self) -> None:
        for bad in ALIASES:
            with self.assertRaises(ValueError, msg=repr(bad)):
                runner.require_canonical_variant(bad)  # type: ignore[arg-type]
            with self.assertRaises(ValueError, msg=repr(bad)):
                dash.require_canonical_variant(bad)  # type: ignore[arg-type]
            with self.assertRaises(ValueError, msg=repr(bad)):
                dash.require_canonical_target(bad)  # type: ignore[arg-type]

    def test_malformed_variant_specs_rejected(self) -> None:
        for spec in ("", "stock,,graal-jar", ",stock", "stock,",
                     "stock,stock", "stock, stock", "jvm"):
            with self.assertRaises(ValueError, msg=spec):
                runner.parse_variants(spec)
        with self.assertRaises(ValueError):
            runner.plan_matrix(["stock", "stock"], ["tier1"])
        with self.assertRaises(ValueError):
            runner.resolve_jar_cmd("ghc-ng-clr", Path("x.hs"), Path("x"))
        with self.assertRaises(ValueError):
            runner.resolve_ghc_native_cmd("jvm", "ghc", Path("x.hs"),
                                          Path("x"))


if __name__ == "__main__":
    unittest.main()
