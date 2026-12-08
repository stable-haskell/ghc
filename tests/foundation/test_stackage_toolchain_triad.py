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
import os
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


def _mini_cell(package, variant, status):
    return {
        "package": package,
        "variant": variant,
        "status": status,
        "suites": [],
        "telemetry": matrix.empty_telemetry(),
    }


def _mini_doc(cells):
    return {
        "schema": 1,
        "tool": "run_stackage_matrix.py",
        "shard": "test",
        "packages": sorted({c["package"] for c in cells}),
        "variants": sorted({c["variant"] for c in cells}),
        "cells": {f"{c['package']}\0{c['variant']}": dict(c)
                  for c in cells},
    }


class VariantSliceRegressionTest(unittest.TestCase):
    """``--variant`` slices must exist and never clobber executed cells.

    Regression: ``main()`` used to run every ``VARIANT_ORDER`` variant
    with no ``--variant`` filter, and a sliced run writing ``--out``
    directly overwrote the whole matrix doc, destroying the pre-existing
    stock oracle baseline. Slices now filter and merge additively.
    """

    def test_parse_variants_defaults_to_all_variants(self):
        self.assertEqual(matrix.parse_variants(None),
                         list(matrix.VARIANT_ORDER))
        self.assertEqual(matrix.parse_variants([]),
                         list(matrix.VARIANT_ORDER))

    def test_slice_merge_preserves_executed_stock_cells(self):
        existing = _mini_doc([
            _mini_cell("Diff", "stock", "PASS"),
            _mini_cell("Diff", "stock-stable-ghc", "PENDING"),
        ])
        # New slice executed only stock-stable-ghc; its stale stock
        # PENDING must not clobber the executed stock PASS.
        new_slice = _mini_doc([
            _mini_cell("Diff", "stock", "PENDING"),
            _mini_cell("Diff", "stock-stable-ghc", "PASS"),
        ])
        merged = matrix.merge_slice_into_existing(existing, new_slice, None)
        cells = merged["cells"]
        self.assertEqual(cells["Diff\0stock"]["status"], "PASS")
        self.assertEqual(cells["Diff\0stock-stable-ghc"]["status"], "PASS")
        self.assertIn("stock", merged["variants"])
        self.assertIn("stock-stable-ghc", merged["variants"])

    def test_reexecuted_cell_replaces_stale_pending(self):
        existing = _mini_doc([_mini_cell("Diff", "temurin-jar", "PENDING")])
        new_slice = _mini_doc([_mini_cell("Diff", "temurin-jar", "FAIL")])
        merged = matrix.merge_slice_into_existing(existing, new_slice, None)
        self.assertEqual(
            merged["cells"]["Diff\0temurin-jar"]["status"], "FAIL")


class VariantSlicePositiveTest(unittest.TestCase):
    """Subset parsing, env discovery, and CLI wiring for slices."""

    def test_parse_variants_subset_in_canonical_order_deduped(self):
        got = matrix.parse_variants(
            ["temurin-jar", "stock-stable-ghc,stock-stable-ghc"])
        self.assertEqual(got, ["stock-stable-ghc", "temurin-jar"])

    def test_toolchain_env_override_resolves_absolute_path(self):
        env = "RUN_STAMAGE_MATRIX_TOOLCHAIN_GHC_STABLE"
        old = os.environ.get(env)
        try:
            os.environ[env] = "  /abs/path/to/ghc-stable  "
            self.assertEqual(
                matrix.resolve_toolchain_prog(
                    "stock-stable-ghc", "ghc-stable"),
                "/abs/path/to/ghc-stable")
        finally:
            if old is None:
                os.environ.pop(env, None)
            else:
                os.environ[env] = old

    def test_toolchain_default_without_override(self):
        env = "RUN_STAMAGE_MATRIX_TOOLCHAIN_GHC_STABLE"
        old = os.environ.pop(env, None)
        try:
            self.assertEqual(
                matrix.resolve_toolchain_prog(
                    "stock-stable-ghc", "ghc-stable"),
                "ghc-stable")
        finally:
            if old is not None:
                os.environ[env] = old

    def test_main_accepts_variant_slice_dry_run(self):
        rc = matrix.main(["--all", "--dry-run", "--variant", "stock",
                          "--out", "/tmp/stackage-slice-dryrun.json"])
        self.assertEqual(rc, 0)


class VariantSliceNegativeTest(unittest.TestCase):
    """Bad slices and corrupt outputs fail closed, never clobber."""

    def test_unknown_variant_fails_closed(self):
        with self.assertRaises(SystemExit):
            matrix.parse_variants(["no-such-variant"])
        rc = matrix.main(["--all", "--dry-run", "--variant",
                          "no-such-variant",
                          "--out", "/tmp/stackage-slice-dryrun.json"])
        self.assertEqual(rc, 2)

    def test_blank_toolchain_override_is_ignored(self):
        env = "RUN_STAMAGE_MATRIX_TOOLCHAIN_GHC_STABLE"
        old = os.environ.get(env)
        try:
            os.environ[env] = "   "
            self.assertEqual(
                matrix.resolve_toolchain_prog(
                    "stock-stable-ghc", "ghc-stable"),
                "ghc-stable")
        finally:
            if old is None:
                os.environ.pop(env, None)
            else:
                os.environ[env] = old

    def test_corrupt_existing_doc_fails_closed(self):
        with self.assertRaises(ValueError):
            matrix.merge_slice_into_existing(
                {"not": "a matrix doc"},
                _mini_doc([_mini_cell("Diff", "stock", "PASS")]), None)
        with self.assertRaises(ValueError):
            matrix.merge_slice_into_existing(
                _mini_doc([_mini_cell("Diff", "stock", "PASS")]),
                {"cells": ["not", "a", "mapping"]}, None)


class LlvmBackendFlagsRegressionTest(unittest.TestCase):
    """LLVM variants must probe with ``-fllvm``, never NCG-identical argv.

    Regression: ``default_build_argv`` emitted the same plain ``-O1``
    probe for every native variant, so an executed ``ghc-ng-llvm`` (or
    ``temurin-llvm``) cell would silently re-measure the NCG path while
    reporting under the LLVM column (``INV-TEST-002`` misattribution,
    same class as the stock-probe-reuse bug above).
    """

    def test_llvm_variants_probe_with_fllvm(self):
        for variant in ("ghc-ng-llvm", "temurin-llvm"):
            with self.subTest(variant=variant):
                build, _ = matrix.default_build_argv(
                    variant, "ghc-fake", REPO / "tmp-probe", False)
                self.assertIn("-fllvm", build)
                self.assertEqual(build.index("-fllvm"),
                                 build.index("-O1") + 1)

    def test_ncg_variants_probe_without_fllvm(self):
        for variant in ("stock", "stock-stable-ghc", "ghc-ng-ncg",
                        "temurin-ncg"):
            with self.subTest(variant=variant):
                build, _ = matrix.default_build_argv(
                    variant, "ghc-fake", REPO / "tmp-probe", False)
                self.assertNotIn("-fllvm", build)
                self.assertIn("-O1", build)

    def test_jar_variants_unchanged(self):
        for variant in ("temurin-jar", "graal-jar"):
            with self.subTest(variant=variant):
                build, test = matrix.default_build_argv(
                    variant, "ghc-fake", REPO / "tmp-probe", True)
                self.assertNotIn("-fllvm", build)
                self.assertEqual(test[:2], ["java", "-jar"])

    def test_backend_map_covers_every_toolchain_key(self):
        self.assertEqual(set(matrix.VARIANT_BACKEND),
                         set(matrix.VARIANT_TOOLCHAIN))
        for variant in ("ghc-ng-llvm", "temurin-llvm"):
            self.assertEqual(matrix.VARIANT_BACKEND[variant], "llvm")


class LlvmBackendPositiveTest(unittest.TestCase):
    """Backend discovery is a pure PATH probe; injected runs bypass it."""

    def test_missing_llvm_tools_empty_when_helpers_present(self):
        import stat
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            for tool in matrix.LLVM_TOOLS:
                exe = Path(tmp) / tool
                exe.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
                exe.chmod(exe.stat().st_mode | stat.S_IXUSR)
            old = os.environ.get("PATH", "")
            try:
                os.environ["PATH"] = tmp + os.pathsep + old
                self.assertEqual(matrix.missing_llvm_tools(), [])
            finally:
                os.environ["PATH"] = old

    def test_injected_run_bypasses_llvm_preflight(self):
        # Injected child commands exercise the harness, not a real
        # ``-fllvm`` toolchain, so the opt/llc preflight must not gate
        # them even on hosts without LLVM installed.
        cell = matrix.run_cell(
            _built_pkg(),
            "ghc-ng-llvm",
            timeout=120.0,
            build_argv=[sys.executable, "-c", "pass"],
            test_argv=None,
        )
        self.assertEqual(cell["status"], "PASS")
        self.assertTrue(cell["telemetry"]["samples"])


class LlvmBackendNegativeTest(unittest.TestCase):
    """Present driver + absent opt/llc stays PENDING, never a bogus FAIL."""

    def _path_with_fake_driver_only(self, tmp: str) -> str:
        import stat
        exe = Path(tmp) / "ghc-ng-llvm"
        exe.write_text("#!/bin/sh\necho fake-ghc-ng-llvm\n", encoding="utf-8")
        exe.chmod(exe.stat().st_mode | stat.S_IXUSR)
        return tmp

    def test_present_driver_missing_helpers_stays_pending(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            self._path_with_fake_driver_only(tmp)
            old = os.environ.get("PATH", "")
            # Driver dir only: ``opt``/``llc`` resolve to nothing here.
            try:
                os.environ["PATH"] = tmp
                missing = matrix.missing_llvm_tools()
                self.assertEqual(sorted(missing), ["llc", "opt"])
                cell = matrix.run_cell(
                    _built_pkg(), "ghc-ng-llvm", timeout=30.0)
            finally:
                os.environ["PATH"] = old
        self.assertEqual(cell["status"], "PENDING")
        self.assertNotIn(cell["status"], ("PASS", "FAIL"))
        self.assertEqual(cell["telemetry"]["samples"], [])
        self.assertIsNone(cell["telemetry"]["wall_seconds"])
        self.assertEqual(cell["diff_vs_stock"], "UNRUN")
        self.assertIn("-fllvm", cell["note"])
        for tool in ("opt", "llc"):
            self.assertIn(tool, cell["note"])
        self.assertIn("-fllvm", cell["build"]["command"])


if __name__ == "__main__":
    unittest.main()
