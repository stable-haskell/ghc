#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 59 INV-QUAL-007 triad: unified cross-dashboard gate + refresh driver.

Positive (+): ``check_all_dashboards.py`` exits 0 on the real repo, and the
reproducible ``-jN`` TODO item is auto-promoted UNSTARTED -> IN PROGRESS by
real commit evidence (``03d0eb5ec``).

Negative (-): synthetic temp fixtures verify the gate fails closed on
(a) trailing ``\\\\n`` corrupt JSON, (b) a literal ``{_esc(lab_l)}`` token in
HTML, (c) a ``> 100%`` percentage in visible HTML, (d) mismatched 6-tab nav
order, (e) a DONE track contradicting an unchecked TODO.md item.

Regression: ``refresh_all_dashboards.py --check-only`` succeeds cleanly on
the real repo.
"""

from __future__ import annotations

import hashlib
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
REPORTS = REPO / "docs" / "reports"

GATE = SCRIPTS / "check_all_dashboards.py"
REFRESH = SCRIPTS / "refresh_all_dashboards.py"


def _load(name: str):
    import sys as _sys

    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    _sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


compiler_variants = _load("compiler_variants")
dashboard_chrome = _load("dashboard_chrome")

NAV_HREFS = [page[2] for page in dashboard_chrome.DASHBOARD_PAGES]
HTML_PAGES = (
    "project-dashboard.html",
    "perf-dashboard.html",
    "testsuite-pixel-normal.html",
    "estimation-dashboard.html",
    "flagship-dashboard.html",
    "stackage-dashboard.html",
)

CATALOG_TESTS = ["t%d" % i for i in range(5)]


def _nav_html() -> str:
    links = "".join(
        f'<a href="{href}">{href}</a>' for href in NAV_HREFS)
    return (f'<div class="cockpit-nav-wrap"><nav class="cockpit-nav">'
            f"{links}</nav></div>")


def _fixture_html(extra: str = "") -> str:
    return ("<html><head><title>t</title></head><body>"
            + _nav_html()
            + "<script>var x = 1;</script>"
            + "<table><tr><td>ok</td><td>1 / 2</td></tr></table>"
            + extra + "</body></html>")


def _fixture_tree(root: Path) -> dict[str, Path]:
    """Minimal valid dashboard tree; returns paths by report name."""
    reports = root / "docs" / "reports"
    testing = root / "docs" / "testing"
    reports.mkdir(parents=True)
    testing.mkdir(parents=True)
    catalog = {"schema": 1, "tests": [{"id": t} for t in CATALOG_TESTS]}
    (testing / "testsuite-catalog.json").write_text(
        json.dumps(catalog), encoding="utf-8")
    digest = hashlib.sha256(
        (testing / "testsuite-catalog.json").read_bytes()).hexdigest()
    variants = [{"key": key} for key in compiler_variants.VARIANT_ORDER]
    project = {
        "tracks": [],
        "todo": {"open_items": []},
        "remotes": {"probed": True},
        "ground_truth_audit": {
            "full_100_non_done": [],
            "done_below_100": [],
            "done_todo_contradictions": [],
            "unstarted_with_live_evidence": [],
            "inputs": {},
        },
    }
    payloads = {
        "project-dashboard.json": project,
        "estimation-dashboard.json": {"rows": []},
        "flagship-dashboard.json": {
            "variants": variants,
            "apps": [{"targets": [
                {"status": "PENDING", "samples": [], "label": "t1"},
                {"status": "PROBED", "samples": [{"t": 0.0}],
                 "label": "t2"},
            ]}],
        },
        "stackage-dashboard.json": {
            "variants": variants,
            "packages": [{"cells": [
                {"status": "PENDING", "samples": [], "label": "p1"},
            ]}],
        },
        "testsuite-pixel-normal.json": {
            "schema": 1, "catalog_sha256": digest,
            "runs": [{"run_id": "r1"}],
        },
        "remediation-backlog.json": {"items": []},
        "stackage-matrix-runs.json": {},
        "flagship-apps-status.json": {},
    }
    paths = {}
    for name, payload in payloads.items():
        path = reports / name
        path.write_text(json.dumps(payload), encoding="utf-8")
        paths[name] = path
    (reports / "perf-history.json").write_text(json.dumps({"snapshots": []}),
                                               encoding="utf-8")
    pixel_html = _fixture_html(
        "<b>80.0%</b><span>4 / 5 catalog tests</span>")
    for page in HTML_PAGES:
        body = pixel_html if page == "testsuite-pixel-normal.html" \
            else _fixture_html()
        (reports / page).write_text(body, encoding="utf-8")
    return paths


def _run_gate(root: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [sys.executable, str(GATE), "--repo-root", str(root)],
        capture_output=True, text=True, timeout=120)


class GatePositiveTest(unittest.TestCase):
    """The gate passes on the real repo; ground truth promotes -jN."""

    def test_gate_passes_on_real_repo(self):
        proc = subprocess.run(
            [sys.executable, str(GATE), "--repo-root", str(REPO)],
            capture_output=True, text=True, timeout=120)
        self.assertEqual(
            proc.returncode, 0,
            f"gate failed on real repo:\n{proc.stdout}\n{proc.stderr}")
        self.assertIn("check_all_dashboards OK", proc.stdout)

    def test_reproducible_jn_auto_promoted_by_commit_evidence(self):
        renderer = _load("render_project_dashboard")
        todo = renderer.collect_todo(REPO)
        tracks = json.loads(
            (REPORTS / "project-tracks.json").read_text(
                encoding="utf-8"))["tracks"]
        evidence = renderer.collect_ground_truth_evidence(REPO, tracks)
        items, _promoted = renderer.reconcile_todo_with_ground_truth(
            todo["open_items"], evidence)
        repro = [item for item in items
                 if "Reproducible" in str(item.get("title", ""))
                 and "-jN" in str(item.get("title", ""))]
        self.assertTrue(repro, "reproducible -jN TODO item not found")
        self.assertEqual(repro[0]["status"], "IN PROGRESS")
        hits = repro[0].get("ground_truth_evidence", [])
        self.assertTrue(
            any("03d0eb5ec" in hit for hit in hits),
            f"03d0eb5ec evidence missing: {hits}")

    def test_canonical_variants_include_wasmgc_and_clr(self):
        self.assertEqual(len(compiler_variants.VARIANT_ORDER), 10)
        self.assertEqual(
            tuple(compiler_variants.VARIANT_ORDER),
            ("stock", "stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
             "temurin-jar", "temurin-ncg", "temurin-llvm", "graal-jar",
             "ghc-ng-wasmgc", "ghc-ng-clr"))
        by_key = compiler_variants.VARIANT_BY_KEY
        self.assertEqual(by_key["ghc-ng-wasmgc"].short_label, "WasmGC")
        self.assertEqual(by_key["ghc-ng-clr"].short_label, "CLR .NET 10")

    def test_committed_audit_sections_are_clean(self):
        snapshot = json.loads(
            (REPORTS / "project-dashboard.json").read_text(
                encoding="utf-8"))
        audit = snapshot.get("ground_truth_audit", {})
        self.assertEqual(audit.get("full_100_non_done"), [])
        self.assertEqual(audit.get("done_todo_contradictions"), [])
        promoted = audit.get("unstarted_with_live_evidence", [])
        titles = [entry.get("title", "") for entry in promoted]
        self.assertTrue(
            any("Reproducible" in title and "-jN" in title
                for title in titles),
            "committed audit does not flag the reproducible -jN promotion")


class GateNegativeTest(unittest.TestCase):
    """Each corruption class fails the gate closed on synthetic fixtures."""

    def _assert_gate_fails(self, mutate, needle: str) -> str:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            paths = _fixture_tree(root)
            mutate(root, paths)
            proc = _run_gate(root)
        self.assertNotEqual(
            proc.returncode, 0,
            f"gate passed corrupt fixture (expected {needle!r}):\n"
            f"{proc.stdout}")
        self.assertIn(needle, proc.stdout)
        return proc.stdout

    def test_trailing_backslash_n_corrupt_json(self):
        def mutate(_root, paths):
            with open(paths["project-dashboard.json"], "a",
                      encoding="utf-8") as fh:
                fh.write("\\n")
        self._assert_gate_fails(mutate, "invalid JSON")

    def test_uninterpolated_template_token(self):
        def mutate(root, _paths):
            page = root / "docs" / "reports" / "project-dashboard.html"
            page.write_text(_fixture_html("{_esc(lab_l)}"),
                            encoding="utf-8")
        self._assert_gate_fails(mutate, "uninterpolated")

    def test_unsigned_over_100_percent(self):
        def mutate(root, _paths):
            page = root / "docs" / "reports" / "perf-dashboard.html"
            page.write_text(_fixture_html("<td>150%</td>"),
                            encoding="utf-8")
        self._assert_gate_fails(mutate, "> 100%")

    def test_mismatched_nav_order(self):
        def mutate(root, _paths):
            page = (root / "docs" / "reports"
                    / "flagship-dashboard.html")
            swapped = list(NAV_HREFS)
            swapped[0], swapped[1] = swapped[1], swapped[0]
            links = "".join(f'<a href="{h}">{h}</a>' for h in swapped)
            page.write_text(
                "<html><body>"
                f'<div class="cockpit-nav-wrap"><nav class="cockpit-nav">'
                f"{links}</nav></div>"
                "<script>var x = 1;</script></body></html>",
                encoding="utf-8")
        self._assert_gate_fails(mutate, "link order")

    def test_done_track_contradicting_unchecked_todo(self):
        def mutate(_root, paths):
            snapshot = json.loads(
                paths["project-dashboard.json"].read_text(
                    encoding="utf-8"))
            snapshot["tracks"] = [{
                "id": "demo-track", "status": "DONE", "priority": "DONE",
                "engine_pct": 100, "prod_pct": 100}]
            snapshot["todo"] = {"open_items": [{
                "section": "Demo", "status": "UNSTARTED",
                "title": "Finish demo-track follow-up work"}]}
            # A stale audit claiming clean must not hide the contradiction.
            snapshot["ground_truth_audit"][
                "done_todo_contradictions"] = []
            paths["project-dashboard.json"].write_text(
                json.dumps(snapshot), encoding="utf-8")
        self._assert_gate_fails(mutate, "contradicts")


class RefreshRegressionTest(unittest.TestCase):
    """--check-only succeeds cleanly on the real repo."""

    def test_refresh_check_only(self):
        proc = subprocess.run(
            [sys.executable, str(REFRESH), "--check-only",
             "--repo-root", str(REPO)],
            capture_output=True, text=True, timeout=300)
        self.assertEqual(
            proc.returncode, 0,
            f"refresh --check-only failed:\n{proc.stdout}\n{proc.stderr}")
        for page in ("project", "perf", "testsuite", "estimation",
                     "flagship", "stackage"):
            self.assertIn(page, proc.stdout)


if __name__ == "__main__":
    unittest.main()
