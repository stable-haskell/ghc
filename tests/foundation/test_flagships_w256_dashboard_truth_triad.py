# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-TEST-005 triad (w256-13): flagship cards show probe truth, never a
full upstream build (INV-TEST-001/003).

The real matrix (``scripts/run_flagship_apps_matrix.py``) only ever emits
per-(app, variant) target statuses PROBED / FAIL / BLOCKED / PENDING — a
toolchain availability probe is the strongest per-cell claim, and every
app stays a probe closure or admission-evidence slice until its blocker
links. The dashboard must therefore refuse to promote a synthetic
``PASS`` target record to a full-build pass.

Positive (+): all nine flagship apps render truthful per-app cards —
live-probe apps (``cabal-install``, ``ghcup``, ``pandoc``,
``simplex-chat``, ``cardano-node``, ``ShellCheck``) show ``PROBE_PASS``
with a ``Probe Closure`` scope, library-driver apps (``alex``,
``happy``, ``hscolour``) show driver admission with an
``Admission Evidence`` scope, the machine-readable snapshot carries the
per-app ``kind`` receipt, and ``--check`` plus the external ``node``
gate in ``scripts/check_dashboard_js.py`` pass cleanly.

Negative (-): a synthetic ``status.json`` claiming target ``PASS``
(upper- or lower-case) is refused — PENDING with empty samples and a
refusal note, never a green PASS pill, never counted in KPIs; unknown
app kinds/statuses and hostile probe stdout fail closed (escaped, valid
JS, ``--check`` still green).

Regression: the 9 x 10 (app x canonical variant) matrix stays total,
no-run cells stay honestly PENDING, and no full-upstream-build claim
can appear in any artifact.
"""

from __future__ import annotations

import importlib.util
import json
import shutil
import subprocess
import sys
import tempfile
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
variants_mod = _load("compiler_variants")

NAMES = list(render.EXPECTED_APPS)
VARIANT_KEYS = list(variants_mod.VARIANT_ORDER)

LIVE_PROBE_APPS = (
    "cabal-install", "ghcup", "pandoc", "simplex-chat", "cardano-node",
    "ShellCheck",
)
DRIVER_APPS = ("alex", "happy", "hscolour")


def _probe(name, verdict="pass", detail="byte-identical stdout"):
    return {
        "probe": name,
        "verdict": verdict,
        "detail": detail,
        "compile_rc": 0,
        "run_rc": 0,
        "source_sha256": "cd" * 32,
        "stdout": f"{name} ok vectors=4\n",
    }


def _truthful_doc():
    """Nine apps mirroring the real matrix manifest: six live probes,
    three library drivers."""
    probes = [
        _probe("cabal-solver"),
        _probe("ghcup-plan"),
        _probe("pandoc-render"),
        _probe("simplex-stm-queue"),
        _probe("cardano-cbor-frame"),
        _probe("shellcheck-lint"),
    ]
    by_app = {
        "cabal-install": ["cabal-solver"],
        "ghcup": ["ghcup-plan"],
        "pandoc": ["pandoc-render"],
        "simplex-chat": ["simplex-stm-queue"],
        "cardano-node": ["cardano-cbor-frame"],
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


def _executed_target(status="PROBED"):
    return {
        "status": status,
        "wall_seconds": 1.25,
        "peak_rss_mb": 8.0,
        "avg_cpu_pct": 12.0,
        "peak_cpu_pct": 40.0,
        "samples": [
            {"t": 0.0, "rss_mb": 4.0, "cpu_pct": 10.0},
            {"t": 1.25, "rss_mb": 8.0, "cpu_pct": 12.0},
        ],
        "build": {"command": ["sh", "-c", "true"], "exit_code": 0,
                  "timed_out": False, "stdout": "ok\n", "stderr": ""},
        "tests": {"command": ["sh", "-c", "true"], "exit_code": 0,
                  "passed": 1, "failed": 0, "total": 1,
                  "stdout": "ok\n", "stderr": ""},
        "products": [],
        "note": "synthetic executed record",
    }


def _write_repo(files: dict[str, str]) -> Path:
    tmp = Path(tempfile.mkdtemp(prefix="flagship-w256-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")
    return tmp


class PositiveTest(unittest.TestCase):
    """Cards display real probe-vs-driver truth per app; gates pass."""

    def test_cards_distinguish_live_probe_vs_driver_per_app(self):
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json":
                json.dumps(_truthful_doc()),
        })
        try:
            _, records, summary, snapshot, html_text = render.build(repo)
            self.assertEqual([r["name"] for r in records], NAMES)
            by_rec = {r["name"]: r for r in records}
            for name in LIVE_PROBE_APPS:
                with self.subTest(app=name):
                    rec = by_rec[name]
                    self.assertEqual(rec["kind"], "live-probe")
                    self.assertEqual(rec["verdict"], "PROBE_PASS")
                    self.assertEqual(rec["scope"], "Probe Closure")
            for name in DRIVER_APPS:
                with self.subTest(app=name):
                    rec = by_rec[name]
                    self.assertEqual(rec["kind"], "library-driver")
                    self.assertEqual(rec["verdict"], "PROBE_PASS (driver)")
                    self.assertEqual(rec["scope"], "Admission Evidence")
                    self.assertEqual(rec["probes_total"], 0)
            # Machine-readable receipt sync: snapshot carries kind,
            # verdict and scope per app.
            snap_by_name = {a["name"]: a for a in snapshot["apps"]}
            for name in NAMES:
                with self.subTest(app=name):
                    self.assertEqual(snap_by_name[name]["kind"],
                                     by_rec[name]["kind"])
                    self.assertEqual(snap_by_name[name]["verdict"],
                                     by_rec[name]["verdict"])
                    self.assertEqual(snap_by_name[name]["scope"],
                                     by_rec[name]["scope"])
            self.assertIn("Probe Closure", html_text)
            self.assertIn("Admission Evidence", html_text)
            for name in NAMES:
                self.assertIn(f"honest blocker for {name}", html_text)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_no_full_upstream_build_claimed_and_check_green(self):
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json":
                json.dumps(_truthful_doc()),
        })
        try:
            _, records, summary, snapshot, html_text = render.build(repo)
            self.assertEqual(summary["target_pass"], 0)
            self.assertIn("Full upstream builds passing (none claimed)",
                          html_text)
            self.assertIn("No full-executable upstream build is claimed",
                          html_text)
            self.assertNotIn("Full Upstream", html_text)
            md = render.render_markdown("t", records, summary)
            self.assertNotIn("Full Upstream", md)
            self.assertNotIn("Full Upstream",
                             json.dumps(snapshot, sort_keys=True))
            problems = render.check_outputs(html_text, snapshot, records)
            self.assertEqual(problems, [])
            self.assertEqual(render.main(["--repo-root", str(repo),
                                          "--check"]), 0)
            # Deterministic re-render with a pinned timestamp.
            again = render.build(
                repo, generated="2026-01-01 00:00 UTC")[4]
            pinned = render.build(
                repo, generated="2026-01-01 00:00 UTC")[4]
            self.assertEqual(again, pinned)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_check_dashboard_js_passes_on_rendered_dashboard(self):
        checker = _load("check_dashboard_js")
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json":
                json.dumps(_truthful_doc()),
        })
        try:
            _, _, _, _, html_text = render.build(repo)
            self.assertEqual(render.check_inline_js(html_text), [])
            html_path = repo / "flagship-dashboard.html"
            html_path.write_text(html_text, encoding="utf-8")
            proc = subprocess.run(
                [sys.executable, str(SCRIPTS / "check_dashboard_js.py"),
                 str(html_path)],
                capture_output=True, text=True, timeout=120, cwd=str(REPO))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("js-lint OK", proc.stdout)
        finally:
            shutil.rmtree(repo, ignore_errors=True)


class NegativeTest(unittest.TestCase):
    """Synthetic promotion attempts and corrupt inputs fail closed."""

    def test_synthetic_pass_target_refused_upper_and_lower(self):
        for raw_status in ("PASS", "pass"):
            with self.subTest(status=raw_status):
                norm = render._normalize_target(
                    "pandoc", "stock", _executed_target(status=raw_status))
                self.assertEqual(norm["status"], "PENDING")
                self.assertEqual(norm["samples"], [])
                self.assertIsNone(norm["wall_seconds"])
                self.assertIsNone(norm["peak_rss_mb"])
                self.assertIn("refused", norm["note"])
        doc = _truthful_doc()
        doc["targets"] = {
            name: {} for name in NAMES
        }
        doc["targets"]["pandoc"] = {
            "stock": _executed_target(status="PASS"),
            "temurin-jar": _executed_target(status="pass"),
        }
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json": json.dumps(doc),
        })
        try:
            _, records, summary, snapshot, html_text = render.build(repo)
            pandoc = next(r for r in records if r["name"] == "pandoc")
            for key in ("stock", "temurin-jar"):
                cell = next(t for t in pandoc["targets"]
                            if t["variant"] == key)
                with self.subTest(variant=key):
                    self.assertEqual(cell["status"], "PENDING")
                    self.assertEqual(cell["samples"], [])
            # No green PASS pill anywhere; KPI stays at zero full builds.
            self.assertNotIn('class="pill green">PASS<', html_text)
            self.assertEqual(summary["target_pass"], 0)
            self.assertIn("Full upstream builds passing (none claimed)",
                          html_text)
            problems = render.check_outputs(html_text, snapshot, records)
            self.assertEqual(problems, [])
            self.assertEqual(render.main(["--repo-root", str(repo),
                                          "--check"]), 0)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_unknown_app_kind_and_status_fail_closed(self):
        doc = _truthful_doc()
        doc["apps"][0] = dict(doc["apps"][0], kind="mock-full-build",
                              status="shipped")
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json": json.dumps(doc),
        })
        try:
            _, records, _, _, html_text = render.build(repo)
            rec = next(r for r in records
                       if r["name"] == "cabal-install")
            self.assertEqual(rec["verdict"], "UNRUN")
            self.assertEqual(rec["verdict_class"], "slate")
            self.assertEqual(rec["scope"], "Unknown scope")
            self.assertEqual(rec["scope_class"], "slate")
            self.assertIn("Unknown scope", html_text)
            self.assertNotIn("Full Upstream", html_text)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_hostile_probe_stdout_escapes_and_js_stays_valid(self):
        doc = _truthful_doc()
        doc["probes"][0] = dict(
            doc["probes"][0],
            stdout="cabal-solver ok\n<script>alert('xss')</script>\n")
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json": json.dumps(doc),
        })
        try:
            _, records, summary, snapshot, html_text = render.build(repo)
            self.assertNotIn("<script>alert('xss')</script>", html_text)
            self.assertIn("&lt;script&gt;alert(", html_text)
            self.assertEqual(render.check_inline_js(html_text), [])
            self.assertEqual(
                render.check_outputs(html_text, snapshot, records), [])
        finally:
            shutil.rmtree(repo, ignore_errors=True)


class RegressionTest(unittest.TestCase):
    """The 9 x 10 matrix stays total; no-run stays honestly PENDING."""

    def test_nine_apps_ten_variants_total_and_pending_honest(self):
        repo = _write_repo({
            "docs/reports/flagship-apps-status.json":
                json.dumps(_truthful_doc()),
        })
        try:
            _, records, summary, snapshot, html_text = render.build(repo)
            self.assertEqual(summary["target_cells_total"], 9 * 10)
            self.assertEqual(summary["target_pending"], 9 * 10)
            self.assertEqual(summary["target_pass"], 0)
            for rec in records:
                self.assertEqual([t["variant"] for t in rec["targets"]],
                                 VARIANT_KEYS)
                for target in rec["targets"]:
                    self.assertEqual(target["status"], "PENDING")
                    self.assertEqual(target["samples"], [])
                    self.assertIsNone(target["wall_seconds"])
                    anchor = render._target_anchor(rec["name"],
                                                   target["variant"])
                    self.assertIn(f'id="{anchor}"', html_text)
                    self.assertIn(f'href="#{anchor}"', html_text)
            self.assertIn("No build telemetry recorded yet for this target",
                          html_text)
            snap_targets = snapshot["apps"][0]["targets"]
            self.assertEqual(len(snap_targets), 10)
            self.assertTrue(all(t["samples"] == [] for t in snap_targets))
            problems = render.check_outputs(html_text, snapshot, records)
            self.assertEqual(problems, [])
        finally:
            shutil.rmtree(repo, ignore_errors=True)


if __name__ == "__main__":
    unittest.main()
