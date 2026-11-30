# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane 56 ``flagship-dashboard`` (Lane 88: 10 variants).

Positive (+): the 10-variant matrix columns come from
``scripts/compiler_variants.py`` (keys, short labels, hover descriptions)
for all 9 flagship apps; the real process-tree sampler
(``scripts/flagship_telemetry.py``) captures ``wall_seconds``,
``peak_rss_mb``, ``peak_cpu_pct`` and non-empty ``samples`` on a real
child subprocess; executed targets emit a dual-axis SVG memory/CPU chart;
``--check`` and the external ``node`` JS gate in
``scripts/check_dashboard_js.py`` pass deterministically.

Negative (-): malformed/truncated telemetry JSON, negative/NaN samples,
missing target keys, a bad status word, and fabricated PENDING telemetry
all fail closed (PENDING with empty samples, or validator problems) —
never a crash, never invented numbers, never an orphan process.

Regression: targets with no recorded run stay honestly PENDING with
empty ``samples`` (never fabricated), and all 10 canonical variants appear
for all 9 flagship apps in the matrix, the dossiers, and the snapshot.
Unexecuted WasmGC/CLR cells stay honestly PENDING with empty samples.
"""

from __future__ import annotations

import importlib.util
import json
import math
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


render = _load("render_flagship_dashboard")
telemetry = _load("flagship_telemetry")
variants_mod = _load("compiler_variants")
matrix = _load("run_flagship_apps_matrix")

NAMES = list(render.EXPECTED_APPS)
VARIANT_KEYS = list(variants_mod.VARIANT_ORDER)
EXPECTED_VARIANTS = ("stock", "stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
                     "temurin-jar", "temurin-ncg", "temurin-llvm", "graal-jar",
                     "ghc-ng-wasmgc", "ghc-ng-clr")


def _probe(name, verdict="pass", detail="byte-identical stdout"):
    return {
        "probe": name,
        "verdict": verdict,
        "detail": detail,
        "compile_rc": 0,
        "run_rc": 0,
        "source_sha256": "ab" * 32,
        "stdout": f"{name} ok vectors=4\n",
    }


def _synthetic_doc(hostile: bool = False):
    """Nine apps: six live probes, three drivers; optionally hostile logs."""
    log_extra = "<script>alert('xss')</script>" if hostile else ""
    probes = [
        _probe("cabal-solver"),
        _probe("ghcup-plan"),
        _probe("pandoc-render"),
        _probe("simplex-stm-queue"),
        _probe("simplex-smp-frame"),
        _probe("simplex-ratchet"),
        _probe("cardano-cbor-frame"),
        _probe("cardano-whnf"),
        _probe("cardano-ledger"),
        _probe("shellcheck-lint"),
    ]
    if hostile:
        probes[0] = dict(probes[0], stdout="cabal-solver ok\n" + log_extra)
        probes[-1] = dict(probes[-1], stdout=log_extra + "\nshellcheck ok\n")
    by_app = {
        "cabal-install": ["cabal-solver"],
        "ghcup": ["ghcup-plan"],
        "pandoc": ["pandoc-render"],
        "simplex-chat": ["simplex-stm-queue", "simplex-smp-frame",
                         "simplex-ratchet"],
        "cardano-node": ["cardano-cbor-frame", "cardano-whnf",
                         "cardano-ledger"],
        "alex": [],
        "happy": [],
        "hscolour": [],
        "ShellCheck": ["shellcheck-lint"],
    }
    apps = [
        {
            "name": name,
            "package": name,
            "version": "9.9",
            "kind": ("live-probe" if by_app[name] else "library-driver"),
            "status": ("probed-pass" if by_app[name] else "driver-evidence"),
            "blocker": f"honest blocker for {name}",
            "probes": by_app[name],
        }
        for name in NAMES
    ]
    return {"apps": apps, "probes": probes}


def _executed_raw_target(app: str, key: str, tel: dict) -> dict:
    """Wrap real sampler output as one executed target record."""
    ok = tel["exit_code"] == 0 and not tel["timed_out"]
    return {
        "app": app,
        "variant": key,
        "status": "PROBED" if ok else "FAIL",
        "wall_seconds": tel["wall_seconds"],
        "peak_rss_mb": tel["peak_rss_mb"],
        "avg_cpu_pct": tel["avg_cpu_pct"],
        "peak_cpu_pct": tel["peak_cpu_pct"],
        "samples": tel["samples"],
        "truncated": tel["truncated"],
        "build": {"command": tel["command"], "exit_code": tel["exit_code"],
                  "timed_out": tel["timed_out"], "stdout": tel["stdout"],
                  "stderr": tel["stderr"]},
        "tests": {"command": tel["command"], "exit_code": tel["exit_code"],
                  "passed": 1 if ok else 0, "failed": 0 if ok else 1,
                  "total": 1, "stdout": tel["stdout"],
                  "stderr": tel["stderr"]},
        "products": [],
        "note": "synthetic test record wrapping real sampler output",
    }


def _write_repo(files: dict[str, str]) -> Path:
    """Create a scratch repo dir with the given relative files; return it."""
    tmp = Path(tempfile.mkdtemp(prefix="flagship-dash-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")
    return tmp


def _run_short_build() -> dict:
    """One real sampled build (~0.5s) shared by the positive legs."""
    return telemetry.sample_build(
        ["sh", "-c", "echo lane56-probe; sleep 0.5; echo done"],
        cwd=str(REPO), timeout=60.0)


class PositiveTest(unittest.TestCase):
    """Executed code paths render every required surface cleanly."""

    def test_ten_variants_from_registry_for_all_nine_apps(self):
        self.assertEqual(tuple(VARIANT_KEYS), EXPECTED_VARIANTS)
        self.assertEqual(tuple(render.VARIANT_ORDER), EXPECTED_VARIANTS)
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json":
                json.dumps(_synthetic_doc()),
        })
        try:
            _, records, summary, snapshot, html_text = render.build(repo)
            self.assertEqual([r["name"] for r in records], NAMES)
            for rec in records:
                self.assertEqual(
                    [t["variant"] for t in rec["targets"]],
                    list(EXPECTED_VARIANTS))
                for target in rec["targets"]:
                    meta = variants_mod.VARIANT_BY_KEY[target["variant"]]
                    self.assertEqual(target["short_label"], meta.short_label)
                    self.assertEqual(target["description"], meta.description)
                    self.assertIn(target["status"],
                                  ("PASS", "PROBED", "FAIL", "BLOCKED",
                                   "PENDING"))
            self.assertEqual(summary["target_cells_total"], 9 * 10)
            self.assertEqual(snapshot["variants"],
                             variants_mod.variant_dicts())
            for key in EXPECTED_VARIANTS:
                meta = variants_mod.VARIANT_BY_KEY[key]
                self.assertIn(meta.short_label, html_text)
            wasmgc = next(t for t in records[0]["targets"]
                          if t["variant"] == "ghc-ng-wasmgc")
            clr = next(t for t in records[0]["targets"]
                       if t["variant"] == "ghc-ng-clr")
            for target in (wasmgc, clr):
                self.assertEqual(target["status"], "PENDING")
                self.assertEqual(target["samples"], [])
                self.assertIn(f'title="{render._esc(meta.description)}"',
                                html_text)
            for rec in records:
                for target in rec["targets"]:
                    anchor = render._target_anchor(rec["name"],
                                                   target["variant"])
                    self.assertIn(f'id="{anchor}"', html_text)
                    self.assertIn(f'href="#{anchor}"', html_text)
            self.assertIn("Conformance &amp; Target Matrix", html_text)
            self.assertIn("All apps (aggregate)", html_text)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_real_sampler_captures_telemetry(self):
        tel = _run_short_build()
        self.assertEqual(telemetry.validate_telemetry(tel), [])
        self.assertGreater(tel["wall_seconds"], 0.2)
        self.assertGreater(tel["peak_rss_mb"], 0.0)
        self.assertGreaterEqual(tel["peak_cpu_pct"], 0.0)
        self.assertTrue(len(tel["samples"]) >= 1)
        self.assertEqual(tel["exit_code"], 0)
        self.assertFalse(tel["timed_out"])
        self.assertIn("lane56-probe", tel["stdout"])

    def test_executed_target_emits_dual_axis_svg_chart(self):
        tel = _run_short_build()
        doc = _synthetic_doc()
        doc["targets"] = {
            name: {} for name in NAMES
        }
        doc["targets"]["pandoc"] = {
            "stock": _executed_raw_target("pandoc", "stock", tel),
        }
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json": json.dumps(doc),
        })
        try:
            _, records, _, _, html_text = render.build(repo)
            pandoc = next(r for r in records if r["name"] == "pandoc")
            stock = next(t for t in pandoc["targets"]
                         if t["variant"] == "stock")
            self.assertEqual(stock["status"], "PROBED")
            self.assertTrue(stock["samples"])
            chart = render.render_telemetry_chart(stock)
            self.assertIn("<svg", chart)
            self.assertIn("MiB", chart)
            self.assertIn("data-t=", chart)
            self.assertIn("data-r=", chart)
            self.assertIn("data-c=", chart)
            self.assertIn(chart.split('data-t="')[1].split('"')[0][:8],
                          html_text)
            for chip in ("Build Time", "Peak RSS", "Avg CPU", "Peak CPU",
                         "Product Size", "Test Suite",
                         "Memory &amp; CPU over time"):
                self.assertIn(chip, html_text)
            problems = render.check_outputs(
                html_text,
                render.render_snapshot("t", records, render.summarize(
                    records)), records)
            self.assertEqual(problems, [])
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_check_and_js_lint_pass(self):
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json":
                json.dumps(_synthetic_doc()),
        })
        try:
            self.assertEqual(render.main(["--repo-root", str(repo),
                                          "--check"]), 0)
            first = render.build(repo)
            second = render.build(repo)
            self.assertEqual(first[4], second[4])
            checker = _load("check_dashboard_js")
            errors = checker.lint_html_js(first[4],
                                          label="flagship-dashboard.html")
            self.assertEqual(errors, [])
        finally:
            shutil.rmtree(repo, ignore_errors=True)


class NegativeTest(unittest.TestCase):
    """Corrupt inputs and wedged children fail closed; never crash."""

    def test_missing_json_fails_closed(self):
        repo = _write_repo({})
        try:
            self.assertEqual(render.main(["--repo-root", str(repo),
                                          "--check"]), 1)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_truncated_json_fails_closed(self):
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json":
                json.dumps(_synthetic_doc())[:120],
        })
        try:
            self.assertEqual(render.main(["--repo-root", str(repo),
                                          "--check"]), 1)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_hostile_logs_escape_cleanly(self):
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json":
                json.dumps(_synthetic_doc(hostile=True)),
        })
        try:
            _, records, summary, snapshot, html_text = render.build(repo)
            self.assertNotIn("<script>alert('xss')</script>", html_text)
            self.assertIn("&lt;script&gt;alert(", html_text)
            self.assertEqual(render.check_inline_js(html_text), [])
            self.assertEqual(render.main(["--repo-root", str(repo),
                                          "--check"]), 0)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_negative_nan_unsorted_samples_degrade_to_pending(self):
        bad_samples = [
            {"t": 0.0, "rss_mb": 4.0, "cpu_pct": 1.0},
            {"t": -1.0, "rss_mb": 5.0, "cpu_pct": 2.0},
        ]
        rec = render._normalize_target(
            "pandoc", "stock",
            {"status": "PROBED", "wall_seconds": 1.0, "peak_rss_mb": 5.0,
             "avg_cpu_pct": 1.5, "peak_cpu_pct": 2.0,
             "samples": bad_samples, "build": {}, "tests": {}})
        self.assertEqual(rec["status"], "PENDING")
        self.assertEqual(rec["samples"], [])
        self.assertIsNone(rec["peak_rss_mb"])
        nan_rec = render._normalize_target(
            "pandoc", "stock",
            {"status": "PROBED", "wall_seconds": float("nan"),
             "peak_rss_mb": 5.0, "avg_cpu_pct": 1.5, "peak_cpu_pct": 2.0,
             "samples": [{"t": 0.0, "rss_mb": 5.0, "cpu_pct": 1.0}],
             "build": {}, "tests": {}})
        self.assertEqual(nan_rec["status"], "PENDING")
        self.assertEqual(nan_rec["samples"], [])
        neg = render._normalize_target(
            "pandoc", "temurin-jar",
            {"status": "PROBED", "wall_seconds": 0.5,
             "peak_rss_mb": -3.0, "avg_cpu_pct": 0.0, "peak_cpu_pct": 0.0,
             "samples": [{"t": 0.0, "rss_mb": -3.0, "cpu_pct": 0.0}],
             "build": {}, "tests": {}})
        self.assertEqual(neg["status"], "PENDING")

    def test_missing_target_keys_and_bad_status_fail_closed(self):
        doc = _synthetic_doc()
        doc["targets"] = {"pandoc": {"stock": {"status": "PROBED"}}}
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json": json.dumps(doc),
        })
        try:
            _, records, _, _, html_text = render.build(repo)
            for rec in records:
                self.assertEqual([t["variant"] for t in rec["targets"]],
                                 list(EXPECTED_VARIANTS))
                for target in rec["targets"]:
                    self.assertEqual(target["status"], "PENDING")
                    self.assertEqual(target["samples"], [])
            # Malformed executed record (missing peaks) also degrades.
            weird = render._normalize_target("x", "stock", {"status": "WAT"})
            self.assertEqual(weird["status"], "PENDING")
            # The runner validator rejects fabricated/ragged matrices.
            bad_matrix = {
                name: {key: dict(matrix._pending_target(
                    name, key, "r", None),
                    samples=[{"t": 0.0, "rss_mb": 1.0,
                              "cpu_pct": 1.0}] if key == "stock"
                    else [])
                    for key in EXPECTED_VARIANTS}
                for name in matrix.EXPECTED_APP_NAMES}
            problems = matrix.validate_targets(bad_matrix)
            self.assertTrue(any("never fabricated" in p for p in problems),
                            problems)
            self.assertTrue(matrix.validate_targets(
                {n: {} for n in matrix.EXPECTED_APP_NAMES}))
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_timed_out_child_cleans_up_no_orphans(self):
        tel = telemetry.sample_build(["sh", "-c", "exec sleep 47"],
                                     cwd=str(REPO), timeout=1.0)
        self.assertTrue(tel["timed_out"])
        self.assertNotEqual(tel["exit_code"], 0)
        self.assertEqual(telemetry.validate_telemetry(tel), [])
        time.sleep(0.5)
        ps = subprocess.run(["ps", "-A", "-o", "command="],
                            capture_output=True, text=True, timeout=30)
        self.assertNotIn("sleep 47", ps.stdout)


class MissingToolchainHygieneTest(unittest.TestCase):
    """Lane 58: missing local toolchains are PENDING, never FAIL.

    Regression: a non-zero (or timed-out) toolchain availability probe
    means the launcher is unusable on this host (e.g. a stub ``java``
    with no runtime), so ``collect_target_telemetry`` must record
    ``PENDING`` with empty ``samples`` — never a ``FAIL``.
    Positive (+): a genuinely executed failing build still classifies
    as ``FAIL`` end-to-end. Negative (-): the honest PENDING record
    validates cleanly while a fabricated one still fails closed.
    """

    def test_probe_failure_classifies_pending_not_fail(self):
        failing_probe = {
            "command": ["/usr/bin/java", "-version"],
            "exit_code": 1, "timed_out": False,
            "wall_seconds": 0.05, "peak_rss_mb": 3.0,
            "avg_cpu_pct": 0.0, "peak_cpu_pct": 0.0,
            "samples": [{"t": 0.0, "rss_mb": 3.0, "cpu_pct": 0.0}],
            "truncated": False,
            "stdout": "",
            "stderr": "Unable to locate a Java Runtime.\n",
        }
        real_sample = matrix._telemetry.sample_build
        matrix._telemetry.sample_build = (
            lambda *a, **k: dict(failing_probe))
        try:
            targets = matrix.collect_target_telemetry("/fake/ghc")
        finally:
            matrix._telemetry.sample_build = real_sample
        self.assertEqual(set(targets), set(matrix.EXPECTED_APP_NAMES))
        for app_name, per_app in targets.items():
            self.assertEqual(set(per_app), set(VARIANT_KEYS))
            for key, rec in per_app.items():
                with self.subTest(app=app_name, variant=key):
                    self.assertEqual(rec["status"], "PENDING")
                    self.assertEqual(rec["samples"], [])
                    self.assertIsNone(rec["wall_seconds"])
                    self.assertIsNone(rec["peak_rss_mb"])
                    self.assertIn("toolchain unavailable on this host",
                                  rec["note"])
        self.assertEqual(matrix.validate_targets(targets), [])

    def test_absent_launcher_classifies_pending(self):
        self.assertIsNone(matrix.variant_probe_command(
            "temurin-jar", ghc="/fake/ghc", java=None))
        rec = matrix._pending_target("pandoc", "temurin-jar",
                                     "toolchain unavailable on this host",
                                     None)
        self.assertEqual(rec["status"], "PENDING")
        self.assertEqual(rec["samples"], [])

    def test_genuine_nonzero_build_still_fails(self):
        tel = telemetry.sample_build(["sh", "-c", "exit 3"],
                                     cwd=str(REPO), timeout=60.0)
        self.assertNotEqual(tel["exit_code"], 0)
        raw = _executed_raw_target("pandoc", "stock", tel)
        self.assertEqual(raw["status"], "FAIL")
        norm = render._normalize_target("pandoc", "stock", raw)
        self.assertEqual(norm["status"], "FAIL")
        self.assertTrue(norm["samples"])

    def test_fabricated_pending_still_fails_closed(self):
        bad_matrix = {
            name: {key: dict(matrix._pending_target(
                name, key, "toolchain unavailable on this host", None),
                samples=[{"t": 0.0, "rss_mb": 1.0, "cpu_pct": 1.0}])
                if key == "stock" else matrix._pending_target(
                    name, key, "toolchain unavailable on this host", None)
                for key in EXPECTED_VARIANTS}
            for name in matrix.EXPECTED_APP_NAMES}
        problems = matrix.validate_targets(bad_matrix)
        self.assertTrue(any("never fabricated" in p for p in problems),
                        problems)


class RegressionTest(unittest.TestCase):
    """No-run targets stay PENDING; the 10x9 matrix is total."""

    def test_no_run_targets_stay_honestly_pending(self):
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json":
                json.dumps(_synthetic_doc()),
        })
        try:
            _, records, summary, snapshot, html_text = render.build(repo)
            self.assertEqual(summary["target_cells_total"], 9 * 10)
            self.assertEqual(summary["target_pending"], 9 * 10)
            for rec in records:
                for target in rec["targets"]:
                    self.assertEqual(target["status"], "PENDING")
                    self.assertEqual(target["samples"], [])
                    self.assertIsNone(target["wall_seconds"])
                    self.assertIsNone(target["peak_rss_mb"])
            self.assertIn("No build telemetry recorded yet for this target",
                          html_text)
            self.assertIn("no telemetry", html_text)
            self.assertNotIn("<svg", html_text.split("tchart")[0]
                             if "tchart" in html_text else html_text)
            snap_targets = snapshot["apps"][0]["targets"]
            self.assertEqual(len(snap_targets), 10)
            self.assertTrue(all(t["samples"] == [] for t in snap_targets))
            problems = render.check_outputs(html_text, snapshot, records)
            self.assertEqual(problems, [])
            self.assertEqual(render.main(["--repo-root", str(repo),
                                          "--check"]), 0)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_real_status_renders_all_variants_all_apps(self):
        status = REPO / "docs/reports/flagship-apps-status.json"
        self.assertTrue(status.is_file(), "real status JSON must exist")
        first = render.build(REPO)
        second = render.build(REPO)
        self.assertEqual(first[4], second[4])
        _, records, summary, snapshot, html_text = first
        self.assertEqual([r["name"] for r in records], NAMES)
        for rec in records:
            self.assertEqual([t["variant"] for t in rec["targets"]],
                             list(EXPECTED_VARIANTS))
        self.assertEqual(summary["target_cells_total"], 9 * 10)
        problems = render.check_outputs(html_text, snapshot, records)
        self.assertEqual(problems, [])
        self.assertEqual(render.main(["--repo-root", str(REPO),
                                      "--check"]), 0)

    def test_real_html_passes_node_gate(self):
        _, _, _, _, html_text = render.build(REPO)
        checker = _load("check_dashboard_js")
        errors = checker.lint_html_js(html_text,
                                      label="flagship-dashboard.html")
        self.assertEqual(errors, [])

    def test_svg_chart_labels_have_no_uninterpolated_python_tokens(self):
        _, _, _, _, html_text = render.build(REPO)
        self.assertNotIn("{_esc(", html_text)
        self.assertNotIn("{lab_l}", html_text)
        self.assertNotIn("{lab_r}", html_text)
        # Verify real numeric Y-axis zero ticks render in SVG chart text nodes.
        self.assertIn('text-anchor="end" font-size="10" style="fill:var(--text-muted)">0</text>', html_text)
        self.assertIn('text-anchor="start" font-size="10" style="fill:var(--text-muted)">0</text>', html_text)


if __name__ == "__main__":
    unittest.main()
