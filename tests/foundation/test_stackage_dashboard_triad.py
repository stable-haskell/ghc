# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane 57 ``stackage-dashboard``.

Positive (+): all 71 smoke-set packages x all 10 canonical variants come
from ``scripts/compiler_variants.py``; exact oracle comparison ratios
(``wall``, ``rss``, ``artifact_bytes``) are computed vs the ``stock``
oracle; ``run_stackage_matrix.py`` executes a real synthetic mini-package
(real ``cc`` compile + run under the process-tree sampler) capturing real
telemetry samples, artifact sizes with SHA-256, and test-suite logs; the
executed cell renders a dual-axis SVG chart; sharding/merging round-trips
losslessly; ``--check`` and the external ``node`` JS gate pass.

Negative (-): corrupt/malformed JSON, unknown variant keys,
negative/NaN/unsorted telemetry samples, a missing ``stock`` oracle
denominator (no divide-by-zero), and timed-out build subprocesses all
fail closed cleanly with zero orphan processes.

Regression: unrun ``(package, variant)`` cells stay honestly ``PENDING``
with empty ``samples`` (never fabricated), and all 10 canonical variants
appear for every one of the 71 packages. Unexecuted WasmGC/CLR cells stay
honestly PENDING with empty samples.
"""

from __future__ import annotations

import importlib.util
import json
import shutil
import subprocess
import sys
import tempfile
import time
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


render = _load("render_stackage_dashboard")
matrix = _load("run_stackage_matrix")
telemetry = _load("flagship_telemetry")
variants_mod = _load("compiler_variants")
checker = _load("check_dashboard_js")

EXPECTED_VARIANTS = ("stock", "stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
                     "temurin-jar", "temurin-ncg", "temurin-llvm", "graal-jar",
                     "ghc-ng-wasmgc", "ghc-ng-clr")

SMOKE = json.loads(
    (REPO / "docs/reports/stackage-914-conformance.json").read_text(
        encoding="utf-8"))["packages"]
assert len(SMOKE) == 71, f"smoke set must hold 71 packages, got {len(SMOKE)}"


def _pkg(name="Diff"):
    for pkg in SMOKE:
        if pkg["name"] == name:
            return {
                "name": pkg["name"],
                "version": pkg.get("version", "unknown"),
                "profile": pkg.get("profile", "unknown"),
                "wave": pkg.get("wave", 0),
                "buildStatus": pkg.get("buildStatus", "unknown"),
                "suites": pkg.get("suites", []),
            }
    raise AssertionError(f"package {name} missing from smoke set")


def _executed_cell(pkg_name, variant, wall=4.0, rss=100.0, cpu=50.0,
                   cpu_peak=180.0, new_bytes=1200, status="PASS"):
    """Two fresh probe suites (1/1) plus well-formed sampled telemetry."""
    samples = [
        {"t": 0.0, "rss_mb": rss / 2.0, "cpu_pct": cpu / 2.0},
        {"t": wall / 2.0, "rss_mb": rss, "cpu_pct": cpu_peak},
        {"t": wall, "rss_mb": rss * 0.9, "cpu_pct": cpu},
    ]
    return {
        "package": pkg_name,
        "variant": variant,
        "status": status,
        "exit_code": 0 if status == "PASS" else 1,
        "timed_out": False,
        "build": {"command": ["ghc", "--make", "Main.hs"],
                  "exit_code": 0 if status == "PASS" else 1,
                  "timed_out": False,
                  "stdout": "built ok", "stderr": ""},
        "suites": [
            {"name": "matrix-probe", "origin": "driver", "status": status,
             "exit_code": 0 if status == "PASS" else 1,
             "wall_seconds": 0.5, "stdout": "probe:1\n", "stderr": "",
             "verdict_vs_stock": "PENDING_STOCK_COMPARE",
             "detail": "fresh"},
        ],
        "telemetry": {"wall_seconds": wall, "peak_rss_mb": rss,
                       "avg_cpu_pct": cpu, "peak_cpu_pct": cpu_peak,
                       "samples": samples, "truncated": False},
        "test_telemetry": {"wall_seconds": 0.5, "peak_rss_mb": 10.0,
                            "avg_cpu_pct": 5.0, "peak_cpu_pct": 20.0,
                            "samples": [], "truncated": False},
        "products": [{"path": "probe-bin", "kind": "native binary",
                      "size_bytes": new_bytes,
                      "sha256": "ab" * 32}],
        "artifact_bytes": new_bytes,
        "meta": {"modules": 1, "ghc_version": "9.14.1", "flags": ["-O1"]},
        "note": "synthetic test record",
    }


def _matrix_doc(cells):
    return {"schema": 1, "tool": "run_stackage_matrix.py",
            "tool_version": "1.0", "shard": None,
            "packages": sorted({k.split("\0")[0] for k in cells}),
            "variants": list(EXPECTED_VARIANTS), "cells": cells,
            "summary": {}}


def _write_repo(files):
    tmp = Path(tempfile.mkdtemp(prefix="stackage-dash-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")
    return tmp


def _real_records(extra_cells=None):
    """Full 71-package records from the real conformance seed."""
    repo = _write_repo({
        "docs/reports/stackage-matrix-runs.json":
            json.dumps(_matrix_doc(extra_cells or {})),
        "docs/reports/stackage-914-conformance.json":
            (REPO / "docs/reports/stackage-914-conformance.json").read_text(
                encoding="utf-8"),
    })
    try:
        _, records, summary, snapshot, html_text = render.build(repo)
    finally:
        shutil.rmtree(repo, ignore_errors=True)
    return records, summary, snapshot, html_text


class PositiveTest(unittest.TestCase):
    """Executed code paths render every required surface cleanly."""

    def test_ten_variants_from_registry_for_all_71_packages(self):
        self.assertEqual(tuple(matrix.VARIANT_ORDER), EXPECTED_VARIANTS)
        self.assertEqual(tuple(render.VARIANT_ORDER), EXPECTED_VARIANTS)
        self.assertEqual(tuple(variants_mod.VARIANT_ORDER), EXPECTED_VARIANTS)
        records, summary, snapshot, html_text = _real_records()
        self.assertEqual(len(records), 71)
        self.assertEqual(summary["packages_total"], 71)
        self.assertEqual(summary["cells_total"], 71 * 10)
        for rec in records:
            self.assertEqual([c["variant"] for c in rec["cells"]],
                             list(EXPECTED_VARIANTS))
            for cell in rec["cells"]:
                meta = variants_mod.VARIANT_BY_KEY[cell["variant"]]
                self.assertEqual(cell["short_label"], meta.short_label)
                self.assertEqual(cell["description"], meta.description)
        self.assertEqual(snapshot["variants"], variants_mod.variant_dicts())
        for key in EXPECTED_VARIANTS:
            meta = variants_mod.VARIANT_BY_KEY[key]
            self.assertIn(meta.short_label, html_text)
            self.assertIn(render._esc(meta.description), html_text)

    def test_exact_oracle_ratios_vs_stock(self):
        cells = {
            "Diff\0stock": _executed_cell("Diff", "stock", wall=4.0,
                                          rss=100.0, new_bytes=1000),
            "Diff\0ghc-ng-ncg": _executed_cell("Diff", "ghc-ng-ncg",
                                                wall=6.0, rss=150.0,
                                                new_bytes=1500),
        }
        records, _, _, _ = _real_records(cells)
        rec = next(r for r in records if r["name"] == "Diff")
        comp = rec["oracle"]["ghc-ng-ncg"]
        self.assertEqual(comp["parity"], "SAME_PASS")
        self.assertAlmostEqual(comp["wall_ratio"], 1.5)
        self.assertAlmostEqual(comp["rss_ratio"], 1.5)
        self.assertAlmostEqual(comp["bytes_ratio"], 1.5)
        self.assertEqual(comp["oracle_suites"], "1/1")
        self.assertEqual(comp["variant_suites"], "1/1")
        stock_comp = rec["oracle"]["stock"]
        self.assertEqual(stock_comp["parity"], "SAME_PASS")
        self.assertAlmostEqual(stock_comp["wall_ratio"], 1.0)
        # Regression direction: stock passes, variant fails.
        cells["Diff\0ghc-ng-ncg"] = _executed_cell(
            "Diff", "ghc-ng-ncg", status="FAIL")
        records2, _, _, _ = _real_records(cells)
        rec2 = next(r for r in records2 if r["name"] == "Diff")
        self.assertEqual(rec2["oracle"]["ghc-ng-ncg"]["parity"], "REGRESSION")

    def test_real_mini_package_run_captures_telemetry_and_artifacts(self):
        if shutil.which("cc") is None:
            self.skipTest("cc toolchain not available")
        pkg = _pkg("Diff")
        build_sh = ("printf '%s\\n' '#include <stdio.h>' "
                    "'int main(void){puts(\"mini-ok\");return 0;}' > mini.c "
                    "&& cc -O1 -o mini-bin mini.c && echo built")
        cell = matrix.run_cell(
            pkg, "stock", timeout=120.0,
            build_argv=["sh", "-c", build_sh],
            test_argv=["./mini-bin"], expected_stdout="mini-ok\n")
        self.assertEqual(cell["status"], "PASS")
        self.assertEqual(cell["exit_code"], 0)
        tel = cell["telemetry"]
        self.assertGreater(tel["wall_seconds"], 0.0)
        self.assertGreater(tel["peak_rss_mb"], 0.0)
        self.assertTrue(len(tel["samples"]) >= 1)
        self.assertEqual(telemetry.validate_telemetry(
            {"wall_seconds": tel["wall_seconds"],
             "peak_rss_mb": tel["peak_rss_mb"],
             "avg_cpu_pct": tel["avg_cpu_pct"],
             "peak_cpu_pct": tel["peak_cpu_pct"],
             "samples": tel["samples"]}), [])
        self.assertGreater(cell["artifact_bytes"], 0)
        kinds = [p["kind"] for p in cell["products"]]
        self.assertIn("native binary", kinds)
        for prod in cell["products"]:
            self.assertEqual(len(prod["sha256"]), 64)
            self.assertGreater(prod["size_bytes"], 0)
        suites = [s for s in cell["suites"]
                  if not s.get("legacy", False)]
        self.assertEqual(len(suites), 1)
        self.assertEqual(suites[0]["status"], "PASS")
        self.assertIn("mini-ok", suites[0]["stdout"])
        self.assertEqual(suites[0]["verdict_vs_stock"], "ORACLE_SELF")
        norm = render._normalize_cell(pkg, "stock", cell)
        self.assertEqual(norm["status"], "PASS")
        self.assertTrue(norm["samples"])
        chart = render.render_telemetry_chart(norm)
        self.assertIn("<svg", chart)
        self.assertIn("data-t=", chart)

    def test_runner_shard_partition_and_merge_roundtrip(self):
        smoke = matrix.load_smoke_set(REPO)
        self.assertEqual(len(smoke), 71)
        waves = matrix.parse_waves(["0..2", "5"])
        self.assertEqual(waves, {0, 1, 2, 5})
        self.assertEqual(matrix.parse_shard("2/4"), (2, 4))
        seen, counts = set(), []
        for k in (1, 2, 3, 4):
            part = matrix.select_packages(smoke, packages=None, waves=None,
                                           shard=(k, 4))
            counts.append(len(part))
            for pkg in part:
                self.assertNotIn(pkg["name"], seen)
                seen.add(pkg["name"])
        self.assertEqual(seen, {p["name"] for p in smoke})
        # Round-robin over wave-sorted order keeps shards balanced.
        self.assertLessEqual(max(counts) - min(counts), 1)
        # Merge is deterministic and additive across fake host shards.
        docs = []
        for k in (1, 2):
            part = matrix.select_packages(smoke, packages=None, waves=None,
                                           shard=(k, 2))
            doc = matrix.run_shard(part, ["stock", "ghc-ng-ncg"],
                                   timeout=60.0, jobs=2,
                                   shard_label=f"{k}/2")
            docs.append(doc)
        merged, summary = matrix.merge_shards(docs)
        self.assertEqual(summary["cells_total"], 71 * 2)
        self.assertEqual(summary["conflicts_resolved"], 0)
        merged2, _ = matrix.merge_shards(list(reversed(docs)))
        self.assertEqual(merged, merged2)

    def test_check_and_js_lint_pass_on_real_seed(self):
        records, summary, snapshot, html_text = _real_records()
        problems = render.check_outputs(html_text, snapshot, records)
        self.assertEqual(problems, [])
        errors = checker.lint_html_js(html_text,
                                      label="stackage-dashboard.html")
        self.assertEqual(errors, [])
        # --check entry point passes deterministically on the real seed.
        repo = _write_repo({
            "docs/reports/stackage-matrix-runs.json":
                json.dumps(_matrix_doc({})),
            "docs/reports/stackage-914-conformance.json":
                (REPO / "docs/reports/stackage-914-conformance.json"
                 ).read_text(encoding="utf-8"),
        })
        try:
            self.assertEqual(render.main(["--repo-root", str(repo),
                                          "--check"]), 0)
            first = render.build(repo)
            second = render.build(repo)
            self.assertEqual(first[4], second[4])
            self.assertEqual(first[2], second[2])
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_telemetry_chart_gridlines_show_real_axis_values(self):
        pkg = _pkg("Diff")
        norm = render._normalize_cell(
            pkg, "stock",
            _executed_cell("Diff", "stock", wall=4.0, rss=100.0,
                           cpu=50.0, cpu_peak=180.0))
        chart = render.render_telemetry_chart(norm)
        self.assertIn("<svg", chart)
        # Left axis spans 0..peak_rss_mb (100 MiB): gridlines at 0/50/100.
        self.assertIn("50</text>", chart)
        self.assertIn("100</text>", chart)
        # Right axis spans 0..peak_cpu_pct (180%): gridlines at 0/90/180.
        self.assertIn("90</text>", chart)
        self.assertIn("180</text>", chart)


class NegativeTest(unittest.TestCase):
    """Malformed, hostile, and missing inputs fail closed."""

    def test_corrupt_json_and_unknown_variants_fail_closed(self):
        repo = _write_repo({
            "docs/reports/stackage-matrix-runs.json": "{not json",
            "docs/reports/stackage-914-conformance.json":
                (REPO / "docs/reports/stackage-914-conformance.json"
                 ).read_text(encoding="utf-8"),
        })
        try:
            _, records, summary, _, _ = render.build(repo)
            self.assertEqual(len(records), 71)
            # A corrupt matrix doc degrades every cell to PENDING.
            self.assertEqual(summary["cells_pending"], 71 * 10)
        finally:
            shutil.rmtree(repo, ignore_errors=True)
        cells = {"Diff\0stock": _executed_cell("Diff", "stock"),
                 "Diff\0nope-llvm": _executed_cell("Diff", "nope-llvm")}
        records, _, _, _ = _real_records(cells)
        rec = next(r for r in records if r["name"] == "Diff")
        self.assertEqual([c["variant"] for c in rec["cells"]],
                         list(EXPECTED_VARIANTS))

    def test_negative_nan_unsorted_samples_degrade_to_pending(self):
        bad_samples = [{"t": 0.0, "rss_mb": 5.0, "cpu_pct": 1.0},
                       {"t": -1.0, "rss_mb": 6.0, "cpu_pct": 2.0}]
        cell = _executed_cell("Diff", "stock")
        cell["telemetry"]["samples"] = bad_samples
        norm = render._normalize_cell(_pkg("Diff"), "stock", cell)
        self.assertEqual(norm["status"], "PENDING")
        self.assertEqual(norm["samples"], [])
        nan_cell = _executed_cell("Diff", "stock")
        nan_cell["telemetry"]["samples"] = [
            {"t": 0.0, "rss_mb": float("nan"), "cpu_pct": 1.0}]
        norm = render._normalize_cell(_pkg("Diff"), "stock", nan_cell)
        self.assertEqual(norm["status"], "PENDING")
        weird = render._normalize_cell(_pkg("Diff"), "stock",
                                       {"status": "WAT"})
        self.assertEqual(weird["status"], "PENDING")

    def test_missing_stock_oracle_never_divides_by_zero(self):
        cells = {"Diff\0ghc-ng-ncg": _executed_cell("Diff", "ghc-ng-ncg")}
        records, _, _, _ = _real_records(cells)
        rec = next(r for r in records if r["name"] == "Diff")
        comp = rec["oracle"]["ghc-ng-ncg"]
        self.assertEqual(comp["parity"], "ORACLE_PENDING")
        self.assertIsNone(comp["wall_ratio"])
        self.assertIsNone(comp["rss_ratio"])
        self.assertIsNone(comp["bytes_ratio"])
        # Zero denominator also yields None, never an exception.
        zero = _executed_cell("Diff", "stock", wall=0.0, rss=0.0)
        zero["telemetry"]["wall_seconds"] = 0.0
        zero["telemetry"]["peak_rss_mb"] = 0.0
        other = _executed_cell("Diff", "ghc-ng-ncg")
        oracle_norm = render._normalize_cell(_pkg("Diff"), "stock", zero)
        other_norm = render._normalize_cell(_pkg("Diff"), "ghc-ng-ncg", other)
        comp = render.compare_cells(oracle_norm, other_norm)
        self.assertIsNone(comp["wall_ratio"])
        self.assertIsNone(comp["rss_ratio"])

    def test_timed_out_child_cleans_up_zero_orphans(self):
        import os
        marker = f"lane57orphan{os.getpid()}"
        pkg = _pkg("Diff")
        cell = matrix.run_cell(
            pkg, "stock", timeout=2.0,
            build_argv=["sh", "-c", f"exec sleep 60 # {marker}"],
            test_argv=["./mini-bin"])
        self.assertEqual(cell["status"], "FAIL")
        self.assertTrue(cell["timed_out"])
        time.sleep(0.5)
        ps = subprocess.run(["ps", "-A", "-o", "args="],
                            capture_output=True, text=True, timeout=15)
        self.assertNotIn(marker, ps.stdout)

    def test_missing_toolchain_cell_without_toolchain_has_no_telemetry(self):
        pkg = _pkg("Diff")
        cell = matrix.run_cell(pkg, "temurin-jar", timeout=30.0)
        # Lane 58: no ghc-* toolchain exists on this host, so the cell
        # was never executed: PENDING (never BLOCKED), not fabricated.
        self.assertEqual(cell["status"], "PENDING")
        self.assertNotEqual(cell["status"], "BLOCKED")
        self.assertEqual(cell["telemetry"]["samples"], [])
        self.assertIsNone(cell["telemetry"]["wall_seconds"])
        self.assertEqual(cell["artifact_bytes"], 0)
        self.assertIn("unavailable on this host", cell["note"])
        norm = render._normalize_cell(pkg, "temurin-jar", cell)
        self.assertEqual(norm["status"], "PENDING")
        self.assertEqual(norm["samples"], [])

    def test_genuine_missing_sdist_stays_missing_sdist(self):
        # All 71 L0 sdists are SHA-256-pinned in
        # ``nix/stackage-914-snapshot.nix`` (71/71 pinned, 0 MISSING_SDIST
        # in the live matrix), so no real smoke-set package reaches the
        # missing-sdist gate anymore. Exercise the gate with a synthetic
        # unpinned package that keeps the legacy ``missing-sdist``
        # campaign label: it must stay honestly MISSING_SDIST (never
        # PENDING, never an executed PASS/FAIL).
        pkg = _pkg("Diff")
        pkg = dict(
            pkg,
            name="missing-sdist-unpinned-probe",
            version="0",
            buildStatus="missing-sdist:pure:pure Haskell",
        )
        cell = matrix.run_cell(pkg, "stock", timeout=30.0)
        self.assertEqual(cell["status"], "MISSING_SDIST")
        self.assertEqual(cell["telemetry"]["samples"], [])
        norm = render._normalize_cell(pkg, "stock", cell)
        self.assertEqual(norm["status"], "MISSING_SDIST")
        self.assertEqual(norm["samples"], [])

    def test_genuine_nonzero_build_still_fails(self):
        pkg = _pkg("Diff")
        cell = matrix.run_cell(
            pkg, "stock", timeout=30.0,
            build_argv=["sh", "-c", "exit 3"], test_argv=[])
        self.assertEqual(cell["status"], "FAIL")
        norm = render._normalize_cell(pkg, "stock", cell)
        # A genuinely executed non-zero build stays FAIL end-to-end
        # (never degraded to PENDING or BLOCKED).
        self.assertEqual(norm["status"], "FAIL")

    def test_telemetry_chart_empty_samples_renders_honest_empty_state(self):
        pkg = _pkg("Diff")
        cell = _executed_cell("Diff", "stock")
        cell["telemetry"]["samples"] = []
        norm = render._normalize_cell(pkg, "stock", cell)
        self.assertEqual(norm["samples"], [])
        chart = render.render_telemetry_chart(norm)
        # No samples: honest empty-state box, never a broken half-SVG.
        self.assertNotIn("<svg", chart)
        self.assertIn("No build telemetry recorded yet", chart)
        self.assertNotIn("{_", chart)

    def test_package_blocker_status_preserved_by_renderer(self):
        # Lane 58 reserves BLOCKED for actual package-level blockers
        # encountered during execution; the renderer must preserve it.
        pkg = _pkg("Diff")
        norm = render._normalize_cell(
            pkg, "temurin-jar",
            {"status": "BLOCKED",
             "note": "package-level blocker: libfoo needs network",
             "build": {"command": [], "exit_code": None,
                       "timed_out": False, "stdout": "", "stderr": ""},
             "suites": []})
        self.assertEqual(norm["status"], "BLOCKED")


class RegressionTest(unittest.TestCase):
    """Unrun cells stay PENDING; the 71x10 matrix is total."""

    def test_unrun_cells_stay_honestly_pending(self):
        records, summary, snapshot, html_text = _real_records()
        self.assertEqual(summary["cells_pending"], 71 * 10)
        self.assertEqual(summary["cells_executed"], 0)
        for rec in records:
            self.assertEqual(len(rec["cells"]), 10)
            wasmgc = next(c for c in rec["cells"]
                          if c["variant"] == "ghc-ng-wasmgc")
            clr = next(c for c in rec["cells"]
                       if c["variant"] == "ghc-ng-clr")
            for pending in (wasmgc, clr):
                self.assertEqual(pending["status"], "PENDING")
                self.assertEqual(pending["samples"], [])
            for cell in rec["cells"]:
                self.assertEqual(cell["status"], "PENDING")
                self.assertEqual(cell["samples"], [])
                self.assertIsNone(cell["wall_seconds"])
                self.assertIsNone(cell["peak_rss_mb"])
                self.assertIsNone(cell["artifact_bytes"])
            for variant in EXPECTED_VARIANTS:
                self.assertEqual(rec["oracle"][variant]["parity"],
                                 "ORACLE_PENDING")
        self.assertIn("No build telemetry recorded yet for this cell",
                      html_text)
        self.assertIn("no telemetry", html_text)
        snap_pkg = snapshot["packages"][0]
        self.assertEqual(len(snap_pkg["cells"]), 10)
        self.assertTrue(all(c["samples"] == []
                            for c in snap_pkg["cells"]))
        problems = render.check_outputs(html_text, snapshot, records)
        self.assertEqual(problems, [])

    def test_real_conformance_seed_renders_all_variants_all_packages(self):
        records, summary, snapshot, html_text = _real_records()
        self.assertEqual([c["variant"] for c in records[0]["cells"]],
                         list(EXPECTED_VARIANTS))
        problems = render.check_outputs(html_text, snapshot, records)
        self.assertEqual(problems, [])
        errors = checker.lint_html_js(html_text,
                                      label="stackage-dashboard.html")
        self.assertEqual(errors, [])

    def test_telemetry_chart_gridlines_fully_interpolated(self):
        # Missing f-string prefixes on the SVG y-axis gridline labels
        # emitted literal ``{_esc(lab_l)}`` / ``{_esc(lab_r)}`` tokens
        # into every executed cell's chart, which
        # ``scripts/check_all_dashboards.py`` rejects as an
        # uninterpolated template token. Executed charts must carry
        # zero ``{_`` tokens.
        pkg = _pkg("Diff")
        norm = render._normalize_cell(
            pkg, "stock", _executed_cell("Diff", "stock"))
        chart = render.render_telemetry_chart(norm)
        self.assertIn("<svg", chart)
        self.assertNotIn("{_", chart)
        self.assertNotIn("{_esc(", chart)
        cells = {"Diff\0stock": _executed_cell("Diff", "stock"),
                 "Diff\0ghc-ng-ncg": _executed_cell("Diff", "ghc-ng-ncg")}
        _, _, _, html_text = _real_records(cells)
        self.assertNotIn("{_", html_text)


if __name__ == "__main__":
    unittest.main()
