# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Unit tests for the project progress dashboard (WO-PROJECT-PROGRESS-DASHBOARD).

Triad discipline (INV-QUAL-007):
- Positive (+): real repo renders cleanly; KPIs match live sources; every
  track shows BOTH Engine and Prod bars; CSS/JS/Markdown contracts hold.
- Negative (-): malformed tracks fail closed; emoji/external-URL injection
  fails --check; absent optional inputs degrade gracefully.
- Regression: partial <35-cell A/B micro-slices never clobber the canonical
  35/35 warm geomean headline.
"""

import copy
import datetime
import importlib.util
import json
import re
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


render = _load("render_project_dashboard")


# Lane 71: the outer card-level star crown is gone (per-bar corner crowns
# instead, see Note [Gantt per-bar corner crowns]); no absolutely-positioned
# overlay remains on the dashboard and every tooltip stays
# ``position: fixed``.
#
# The page DOES intentionally use ``position: absolute`` in exactly one
# place: the Agent Quotas hover popover (``.quota-pop``, Lane 82+). The
# tooltip ban is therefore scoped to the three tooltip rules -- a
# page-wide ban would mistake that documented popover for a tooltip
# regression.
_TIP_IDS = ("hm-tip", "gantt-tip", "commit-tip")


#: Flight-bar geometry capture. The ``\s`` before ``width`` is load-bearing:
#: bar rects carry a ``stroke-width`` selection outline, and a bare
#: ``width=`` alternative greedily matches that attribute instead of the
#: geometry width (measured: captured 1.4 instead of 135.0, failing the
#: straddle assertion on a bar that truthfully straddles Now).
_FLIGHT_SPAN_RE = re.compile(
    r'class="gantt-bar gb-flight" x="([\d.]+)"[^>]*\swidth="([\d.]+)"')


def _assert_tips_fixed(tc, html):
    """The three hover tooltips stay ``position: fixed``, never absolute."""
    flat = html.replace(" ", "")
    for tip in _TIP_IDS:
        tc.assertIn(f'id="{tip}"', html)
        m = re.search(r"#" + tip + r"\{[^}]*\}", flat)
        tc.assertIsNotNone(m, f"no CSS rule for #{tip}")
        tc.assertIn("position:fixed", m.group(0), tip)
        tc.assertNotIn("position:absolute", m.group(0), tip)
    tc.assertGreaterEqual(html.count("position: fixed"), 3)


def _live_context():
    return render.build_context(REPO, probe=False)


class PositiveRenderTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ctx = _live_context()
        cls.html = render.render_html(cls.ctx)
        cls.md = render.render_md(cls.ctx)
        cls.snapshot = render.render_snapshot(cls.ctx)

    def test_check_mode_passes_on_real_repo(self):
        rc = render.main(["--repo-root", str(REPO), "--check"])
        self.assertEqual(rc, 0)

    def test_all_five_kpi_cards_render(self):
        # Lane 74: INV-QUAL-001 Island Consolidation left the top strip for
        # Ecosystem Readiness (qual-consolidation stays a regular track).
        for label in ("JVM Warm Geomean (Temurin 25)",
                      "Upstream GHC 9.14 Testsuite",
                      "Ecosystem Readiness",
                      "Flag Sprawl and Roadmap Closure",
                      "Live Fleet and 24h Velocity"):
            self.assertIn(label, self.html)

    def test_kpi_values_match_live_sources(self):
        perf = self.ctx["perf"]
        self.assertIsNotNone(perf["warm_geomean"])
        self.assertGreaterEqual(perf["paired_cells"], 35)
        self.assertIn(f"{perf['warm_geomean']:.2f}x", self.html)
        px = self.ctx["pixel"]
        self.assertGreater(px["stock_pass"], 0)
        self.assertIn(f"{px['jvm_pass']:,}/{px['stock_pass']:,}", self.html)
        self.assertIn(f"{px['parity_pct']:.1f}%", self.html)
        isl = self.ctx["islands"]
        live_dirs = sum(1 for p in (REPO / "native-hs").iterdir() if p.is_dir())
        self.assertEqual(isl["current"], live_dirs)
        self.assertIn(f"{isl['peak']} -&gt; {isl['current']} dirs", self.html)

    def test_all_tracks_render_both_engine_and_prod_bars(self):
        self.assertGreaterEqual(len(self.ctx["tracks"]), 11)
        rows = self.html.count('class="track-row"')
        self.assertEqual(rows, len(self.ctx["tracks"]))
        for track in self.ctx["tracks"]:
            if track["status"] == "ISOLATED":
                continue
            marker = f'data-eng="{float(track["engine_pct"]):.1f}"'
            self.assertIn(marker, self.html)
            marker_p = f'data-prod="{float(track["prod_pct"]):.1f}"'
            self.assertIn(marker_p, self.html)
        # Every summary row carries one teal engine bar and one prod bar.
        self.assertGreaterEqual(self.html.count('class="bar engine"'),
                                len(self.ctx["tracks"]))
        self.assertGreaterEqual(self.html.count('class="bar prod'),
                                len(self.ctx["tracks"]) - 1)

    def test_visual_contracts(self):
        self.assertIn("--accent-engine: #0d9488", self.html)
        self.assertIn('[data-theme="dark"]', self.html)
        self.assertIn("ghc_jvm_theme", self.html)
        self.assertIn("font-variant-numeric: tabular-nums", self.html)
        self.assertIn("<svg", self.html)
        self.assertIn("viewBox=\"0 0 120 26\"", self.html)
        self.assertIn("<details", self.html)
        self.assertLessEqual(len(render.JS.splitlines()), 80)
        self.assertNotIn("http://", self.html)
        self.assertNotIn("https://", self.html)
        self.assertIn("| Track | Status | Engine | Prod | Evidence | Blocker |",
                      self.md)
        for track in self.ctx["tracks"]:
            self.assertIn(track["title"], self.md)

    def test_breakdown_audit_strip(self):
        b = self.ctx["breakdown"]
        self.assertIn(f"{b['in_flight']} IN_FLIGHT", self.html)
        self.assertIn(f"{b['ready_parallel']} READY_PARALLEL", self.html)
        self.assertIn(f"{b['dep_gated']} DEP_GATED", self.html)
        self.assertEqual(render.breakdown_audit(self.ctx["tracks"]), [])

    def test_live_ops_zones_present(self):
        self.assertIn("Remote Hosts", self.html)
        self.assertIn("Local Worktrees", self.html)
        self.assertIn("Recent master Landings", self.html)
        self.assertIn("aarch64-darwin-3.lan", self.html)
        self.assertIn("aarch64-darwin-4.lan", self.html)
        self.assertIn("Currently In Progress", self.html)


class NegativeValidationTest(unittest.TestCase):
    def _base_track(self):
        return {"id": "t1", "title": "T", "status": "ACTIVE", "engine_pct": 10,
                "prod_pct": 20, "evidence": "e", "blocker": "b",
                "priority": "P1",
                "missing_to_100": [{"id": "s1", "title": "S",
                                    "state": "IN_FLIGHT",
                                    "resource_class": "M", "est_min": 30}]}

    def test_missing_prod_pct_fails_closed(self):
        track = self._base_track()
        del track["prod_pct"]
        self.assertTrue(render.validate_tracks([track]))

    def test_out_of_range_pct_fails_closed(self):
        for bad in (-1, 101, "50", None, True):
            track = self._base_track()
            track["engine_pct"] = bad
            self.assertTrue(render.validate_tracks([track]),
                            f"engine_pct={bad!r} must fail")

    def test_duplicate_ids_fail_closed(self):
        self.assertTrue(
            render.validate_tracks([self._base_track(), self._base_track()]))

    def test_unknown_status_fails_closed(self):
        track = self._base_track()
        track["status"] = "BOGUS_STATUS"
        self.assertTrue(render.validate_tracks([track]))

    def test_unknown_slice_state_fails_closed(self):
        track = self._base_track()
        track["missing_to_100"] = [{"id": "s", "title": "S", "state": "SOON"}]
        self.assertTrue(render.validate_tracks([track]))

    def test_emoji_injection_fails_check(self):
        ctx = _live_context()
        html_text = render.render_html(ctx) + "\U0001F680"
        problems = render.check_outputs(
            html_text, render.render_md(ctx), render.render_snapshot(ctx))
        self.assertTrue(any("emoji" in p for p in problems))

    def test_external_script_url_fails_check(self):
        ctx = _live_context()
        html_text = render.render_html(ctx).replace(
            "</body>", '<script src="https://example.com/x.js"></script></body>')
        problems = render.check_outputs(
            html_text, render.render_md(ctx), render.render_snapshot(ctx))
        self.assertTrue(any("external" in p for p in problems))

    def test_absent_optional_inputs_degrade_gracefully(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            remotes = render.collect_remotes(repo, probe=False)
            self.assertEqual(
                [h["state"] for h in remotes["hosts"]],
                ["not probed"] * len(render.REMOTE_HOSTS))
            perf = render.collect_perf(repo)
            self.assertIsNone(perf["warm_geomean"])
            pixel = render.collect_pixel(repo)
            self.assertIsNone(pixel["parity_pct"])
            todo = render.collect_todo(repo)
            self.assertIsNone(todo["pct"])

    def test_audit_breakdown_flags_empty_slices(self):
        track = self._base_track()
        track["missing_to_100"] = []
        problems = render.breakdown_audit([track])
        self.assertEqual(len(problems), 1)
        isolated = self._base_track()
        isolated.update({"status": "ISOLATED", "engine_pct": 90,
                         "prod_pct": 90, "missing_to_100": []})
        self.assertEqual(render.breakdown_audit([isolated]), [])


class CanonicalHeadlineRegressionTest(unittest.TestCase):
    """Partial A/B micro-slices must never clobber the canonical headline."""

    def _fixture_repo(self, snapshots):
        tmp = tempfile.TemporaryDirectory()
        repo = Path(tmp.name)
        reports = repo / "docs" / "reports"
        reports.mkdir(parents=True)
        history = {"schema_version": 1, "snapshots": snapshots}
        (reports / "perf-history.json").write_text(json.dumps(history))
        self.addCleanup(tmp.cleanup)
        return repo

    def _snapshot(self, snap_id, paired, geomean):
        cells = {f"cell-{i}": {"warm_ratio": geomean} for i in range(paired)}
        return {"id": snap_id, "suite_summary": {
            "paired_cells": paired, "geomean_warm_ratio": geomean,
            "geomean_cold_ratio": 6.0}, "cells": cells}

    def test_partial_slice_does_not_clobber_canonical(self):
        repo = self._fixture_repo([
            self._snapshot("2026-11-24-post-wave39-darwin4", 35, 1.25),
            self._snapshot("2026-11-25-post-wave40-darwin4", 34, 1.54),
        ])
        perf = render.collect_perf(repo)
        self.assertEqual(perf["snapshot_id"], "2026-11-24-post-wave39-darwin4")
        self.assertAlmostEqual(perf["warm_geomean"], 1.25)
        self.assertEqual(perf["paired_cells"], 35)

    def test_newer_full_snapshot_wins(self):
        repo = self._fixture_repo([
            self._snapshot("2026-11-24-post-wave39-darwin4", 35, 1.25),
            self._snapshot("2026-11-26-post-wave41-darwin4", 35, 1.18),
        ])
        perf = render.collect_perf(repo)
        self.assertEqual(perf["snapshot_id"], "2026-11-26-post-wave41-darwin4")
        self.assertAlmostEqual(perf["warm_geomean"], 1.18)

    def test_live_headline_is_canonical_not_partial(self):
        ctx = _live_context()
        perf = ctx["perf"]
        data = json.loads((REPO / "docs/reports/perf-history.json")
                           .read_text(encoding="utf-8"))
        partial = [s for s in data["snapshots"]
                   if (s.get("suite_summary", {}).get("paired_cells") or 0) < 35]
        canonical_ids = [s["id"] for s in data["snapshots"]
                         if (s.get("suite_summary", {}).get("paired_cells")
                             or 0) >= 35]
        self.assertIn(perf["snapshot_id"], canonical_ids)
        self.assertGreaterEqual(perf["paired_cells"], 35)
        self.assertIn(f"{perf['warm_geomean']:.2f}x", render.render_html(ctx))
        _ = partial  # partial slices exist only as A/B context, never headline


class RemoteProbeTriadTest(unittest.TestCase):
    """+ / - / regression triad for probe_remote (INV-QUAL-007)."""

    def _make_stub_repo(self, script_body: str) -> Path:
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        repo = Path(tmp.name)
        scripts = repo / "scripts"
        scripts.mkdir(parents=True)
        ssh = scripts / "remote_ssh.sh"
        ssh.write_text(script_body, encoding="utf-8")
        ssh.chmod(0o755)
        return repo

    def test_regression_zsh_host_without_pixel_dir_is_not_offline(self):
        # Regression: darwin-4 login shell is zsh and lacks /private/tmp/pixel-runs;
        # previously an unmatched glob / false `[ -f "$f" ]` exited 1 -> "offline".
        repo = self._make_stub_repo(
            "#!/bin/zsh\n"
            "shift\n"
            "eval \"$@\"\n"
        )
        res = render.probe_remote(repo, "aarch64-darwin-4.lan")
        self.assertIsNotNone(res)
        self.assertIn(res["state"], ("active", "idle"))
        self.assertNotEqual(res["state"], "offline")

    def test_positive_newest_pixel_facet_and_bench_job_parsed(self):
        repo = self._make_stub_repo(
            "#!/bin/sh\n"
            "echo HOST_UP\n"
            "echo 'angerman 68672 0.0 0.2 python3 -B scripts/run_full_testsuite_matrix.py --way optasm'\n"
            "echo 'PIXEL_OUT:/private/tmp/pixel-runs/jvm-temurin-optasm/outcomes.jsonl:  6579'\n"
        )
        res = render.probe_remote(repo, "aarch64-darwin-3.lan")
        self.assertEqual(res["state"], "active")
        self.assertIn("jvm-temurin-optasm: 6,579/10,796 (60.9%)", res["detail"])
        self.assertAlmostEqual(res["progress_pct"], 60.9)

    def test_negative_unreachable_ssh_fails_closed_to_offline(self):
        repo = self._make_stub_repo("#!/bin/sh\nexit 255\n")
        res = render.probe_remote(repo, "aarch64-darwin-4.lan")
        self.assertEqual(res["state"], "offline")
        self.assertIsNone(res["progress_pct"])


class DoneFilterAndStaleWorktreeTest(unittest.TestCase):
    """+ / - / regression triad for DONE filter and stale cherry-pick suppression."""

    def test_done_filter_and_running_task_rendered(self):
        ctx = _live_context()
        ctx["worktrees"] = [
            {"path": "/repo/.worktrees/wt-live", "branch": "feat/live", "head": "123456789",
             "running": True, "task": "b7_5b_codegen_c2_budget", "isolated": False,
             "ahead": 0, "behind": 0, "dirty": True, "stale": False},
            {"path": "/repo/.worktrees/wt-old", "branch": "feat/old-merged", "head": "abcdef123",
             "running": False, "task": "", "isolated": False,
             "ahead": 1, "behind": 80, "dirty": False, "stale": True},
        ]
        html = render.render_html(ctx)
        n_done = sum(1 for t in ctx["tracks"] if t.get("status") == "DONE")
        self.assertGreaterEqual(n_done, 8)
        self.assertIn(f'data-f="done">Done ({n_done})<', html)
        self.assertIn("b7_5b_codegen_c2_budget", html)
        self.assertNotIn("wt-old", html)
        self.assertIn("idle/historical worktrees on disk", html)

    def test_done_status_validates_and_counts(self):
        ctx = _live_context()
        t = dict(ctx["tracks"][0])
        t["id"] = "synthetic-done"
        t["depends_on"] = []
        t["status"] = "DONE"
        t["engine_pct"] = 100
        t["prod_pct"] = 100
        t["missing_to_100"] = []
        self.assertEqual(render.validate_tracks([t]), [])
        ctx["tracks"] = [t]
        html = render.render_html(ctx)
        self.assertIn('data-f="done">Done (1)<', html)
        self.assertIn(">DONE<", html)


class DependencyGraphTriadTest(unittest.TestCase):
    """+ / - / regression triad for WO-DASHBOARD-DEP-GRAPH (INV-QUAL-007)."""

    @staticmethod
    def _track(tid, deps, status="ACTIVE", short=None):
        return {"id": tid, "title": f"Title {tid}", "short_title": short or tid[:12],
                "status": status, "engine_pct": 50, "prod_pct": 40,
                "evidence": "e", "blocker": "b", "depends_on": list(deps),
                "missing_to_100": []}

    def test_positive_track_dag_and_slices_render(self):
        ctx = _live_context()
        self.assertEqual(render.validate_tracks(ctx["tracks"]), [])
        layers = render.dep_layers(ctx["tracks"])
        self.assertEqual(len(layers), len(ctx["tracks"]))
        # 5 readable columns: foundation + compiler + runtime + ecosystem + release.
        cols = {render.dep_column(v) for v in layers.values()}
        self.assertEqual(cols, set(range(len(render.DEP_COL_HEADERS))))
        html = render.render_html(ctx)
        self.assertIn('id="dag-tracks"', html)
        self.assertIn('id="dag-slices"', html)
        self.assertIn(f'viewBox="0 0 {render.DEP_TOTAL_W} ', html)
        self.assertIn("L4 · RELEASE &amp; DISTRIBUTION", html)
        self.assertIn("<path", html)
        self.assertIn("WORKING NOW", html)
        self.assertIn('data-dag="tracks"', html)
        self.assertIn('data-dag="slices"', html)
        for t in ctx["tracks"]:
            self.assertIn(f'id="track-{t["id"]}"', html)
        # Live worktree cross-linkage: synthetic RUNNING ghcd worktree.
        ctx2 = _live_context()
        ctx2["worktrees"] = [{"path": "/repo/.worktrees/wt-w29c",
                              "branch": "feat/b7_2a_ghcd_fuzz_litmus",
                              "head": "abc123456", "running": True,
                              "task": "b7_2a_ghcd_fuzz_litmus",
                              "isolated": False, "ahead": 0, "behind": 0,
                              "dirty": True, "stale": False}]
        live = render.live_working_map(ctx2)
        self.assertIn("ghcd-daemon", live)
        html2 = render.render_html(ctx2)
        self.assertIn("b7_2a_ghcd_fuzz_litmus", html2)
        self.assertIn("WORKING NOW", html2)
        md = render.render_md(ctx)
        self.assertIn("## Dependency Graph", md)
        self.assertIn("flowchart LR", md)

    def test_negative_cycle_dangling_and_self_dep_fail_closed(self):
        cyc = [self._track("a", ["b"]), self._track("b", ["a"])]
        errs = render.validate_tracks(cyc)
        self.assertTrue(any("cycle" in e for e in errs), errs)
        dang = [self._track("a", ["ghost-track"]), self._track("b", [])]
        errs = render.validate_tracks(dang)
        self.assertTrue(any("dangling" in e for e in errs), errs)
        selfe = [self._track("a", ["a"])]
        errs = render.validate_tracks(selfe)
        self.assertTrue(any("self-dependency" in e for e in errs), errs)

    def test_regression_check_audit_and_determinism(self):
        self.assertEqual(
            render.main(["--repo-root", str(REPO), "--check",
                         "--audit-breakdown"]), 0)
        ctx = _live_context()
        html = render.render_html(ctx)
        md = render.render_md(ctx)
        snap = render.render_snapshot(ctx)
        problems = render.check_outputs(html, md, snap)
        self.assertEqual(problems, [])
        self.assertNotIn("linear-gradient", html)
        self.assertNotIn("radial-gradient", html)
        self.assertNotIn("http://", html)
        self.assertNotIn("https://", html)
        self.assertEqual(render.render_html(ctx), html)
        self.assertEqual(render.render_md(ctx), md)


class SugiyamaCrossingMinimizationTest(unittest.TestCase):
    """+ / - / regression triad for WO-DASHBOARD-SUGIYAMA-DAG (INV-QUAL-007)."""

    @staticmethod
    def _track_layers_edges(tracks):
        by_id = {t["id"]: t for t in tracks}
        live = [t for t in tracks if t.get("status") != "ISOLATED"]
        depths = render.dep_layers(tracks)
        ncols = len(render.DEP_COL_HEADERS)
        cols = {ci: [] for ci in range(ncols)}
        for t in live:
            cols[render.dep_column(depths.get(t["id"], 0))].append(t["id"])
        depmap = {t["id"]: [d for d in (t.get("depends_on") or [])
                            if d in by_id
                            and by_id[d].get("status") != "ISOLATED"]
                  for t in live}
        edges = [(d, tid) for tid in sorted(depmap)
                 for d in sorted(depmap[tid])]
        rank = {}
        for t in live:
            pri = {"P0": 0, "P1": 1, "P2": 2}.get(t.get("priority"), 3)
            stat = {"DONE": 0, "ACTIVE": 1, "PROD CUTOVER": 2,
                    "QUALIFYING": 3, "ISOLATED": 4, "UNSTARTED": 5}.get(t.get("status"), 6)
            rank[t["id"]] = (stat, pri)
        return [cols[i] for i in range(ncols)], edges, rank

    def test_positive_inverted_pairs_reach_zero(self):
        layers = [["a1", "a2"], ["b1", "b2"], ["c1", "c2"]]
        edges = [("a1", "b2"), ("a2", "b1"),
                 ("b1", "c2"), ("b2", "c1")]
        before = render.count_layer_crossings(layers, edges)
        self.assertEqual(before, 2)
        ordered = render.minimize_dag_crossings(
            [list(layer) for layer in layers], list(edges))
        self.assertEqual(render.count_layer_crossings(ordered, edges), 0)
        # K_{2,2} bipartite tangle untangles completely.
        k_layers, k_edges = [["a1", "a2"], ["b1", "b2"]], [
            ("a1", "b2"), ("a2", "b1")]
        self.assertEqual(render.count_layer_crossings(k_layers, k_edges), 1)
        k_ordered = render.minimize_dag_crossings(
            [list(layer) for layer in k_layers], k_edges)
        self.assertEqual(
            render.count_layer_crossings(k_ordered, k_edges), 0)

    def test_positive_span_edge_projection_reaches_zero(self):
        layers = [["s"], ["m1", "m2"], ["t1", "t2"]]
        edges = [("s", "m1"), ("s", "m2"), ("m1", "t2"),
                 ("m2", "t1"), ("s", "t1")]
        before = render.count_layer_crossings(layers, edges)
        self.assertEqual(before, 1)
        ordered = render.minimize_dag_crossings(
            [list(layer) for layer in layers], list(edges))
        self.assertEqual(render.count_layer_crossings(ordered, edges), 0)

    def test_positive_real_dag_strictly_reduced_and_deterministic(self):
        ctx = _live_context()
        layers, edges, rank = self._track_layers_edges(ctx["tracks"])
        snapshot = [list(layer) for layer in layers]
        before = render.count_layer_crossings(layers, edges)
        self.assertGreater(before, 0)
        first = render.minimize_dag_crossings(layers, edges, rank)
        after = render.count_layer_crossings(first, edges)
        self.assertLess(after, before)
        # Deterministic: repeated calls return identical node ordering,
        # and inputs are never mutated.
        self.assertEqual(first,
                         render.minimize_dag_crossings(layers, edges, rank))
        self.assertEqual(layers, snapshot)
        self.assertEqual(
            first, render.minimize_dag_crossings(
                [list(layer) for layer in layers], list(edges), dict(rank)))

    def test_negative_degenerate_inputs_fail_closed(self):
        self.assertEqual(render.count_layer_crossings([], []), 0)
        self.assertEqual(render.count_layer_crossings(None, None), 0)
        self.assertEqual(render.minimize_dag_crossings([], []), [])
        self.assertEqual(render.minimize_dag_crossings(None, None), [])
        self.assertEqual(render.minimize_dag_crossings([["only"]], []),
                         [["only"]])
        # Disconnected components: no edges, every node preserved exactly.
        disc = [["a", "b"], ["c", "d"]]
        ordered = render.minimize_dag_crossings(
            [list(layer) for layer in disc], [])
        self.assertEqual(render.count_layer_crossings(ordered, []), 0)
        self.assertEqual(
            sorted(n for layer in ordered for n in layer),
            ["a", "b", "c", "d"])
        self.assertEqual(
            ordered, render.minimize_dag_crossings(disc, []))
        # Self-loops, dangling endpoints, and malformed entries are
        # ignored without crashing or dropping nodes.
        layers = [["a"], ["b"]]
        junk = [("a", "a"), ("a", "ghost"), ("ghost", "b"),
                ("a",), None, "abc", 42]
        self.assertEqual(render.count_layer_crossings(layers, junk), 0)
        ordered = render.minimize_dag_crossings(
            [list(layer) for layer in layers], list(junk))
        self.assertEqual(
            sorted(n for layer in ordered for n in layer), ["a", "b"])

    def test_regression_all_tracks_and_slices_preserved(self):
        ctx = _live_context()
        layers, edges, rank = self._track_layers_edges(ctx["tracks"])
        want_tracks = {t["id"] for t in ctx["tracks"]
                       if t.get("status") != "ISOLATED"}
        self.assertGreaterEqual(len(want_tracks), 20)
        self.assertEqual(len(want_tracks), len(ctx["tracks"]) - sum(
            1 for t in ctx["tracks"] if t.get("status") == "ISOLATED"))
        ordered = render.minimize_dag_crossings(layers, edges, rank)
        got_tracks = [n for layer in ordered for n in layer]
        self.assertEqual(len(got_tracks), len(set(got_tracks)))
        self.assertEqual(set(got_tracks), want_tracks)
        slices = [m for t in ctx["tracks"]
                  if t.get("status") != "ISOLATED"
                  for m in t.get("missing_to_100", []) or []
                  if isinstance(m, dict) and m.get("id")]
        want_slices = {m["id"] for m in slices}
        by_state = {"READY_PARALLEL": 0, "IN_FLIGHT": 1, "DEP_GATED": 2}
        cols = {0: [], 1: [], 2: []}
        for m in slices:
            cols[by_state.get(m.get("state"), 2)].append(m["id"])
        in_layers = [[sid for sid in cols[ci]] for ci in range(3)]
        out_layers = render.minimize_dag_crossings(in_layers, [])
        got_slices = [n for layer in out_layers for n in layer]
        self.assertEqual(len(got_slices), len(set(got_slices)))
        self.assertEqual(set(got_slices), want_slices)
        # Rendered DAGs still carry every node exactly once with the
        # restrained resting opacity and hover-highlight wiring.
        tracks_svg = render.render_dep_tracks_svg(ctx)
        slices_svg = render.render_dep_slices_svg(ctx)
        for tid in want_tracks:
            self.assertIn(f'data-id="{tid}"', tracks_svg)
        # All 20 tracks render, including the isolated add-on box.
        for t in ctx["tracks"]:
            self.assertIn(f'data-id="{t["id"]}"', tracks_svg)
        for sid in want_slices:
            self.assertIn(f'data-id="{sid}"', slices_svg)
        self.assertNotIn('opacity="0.65"', tracks_svg + slices_svg)
        self.assertIn('opacity="0.42"', tracks_svg)
        self.assertIn(".edge.hl", render.CSS)
        self.assertIn("classList.toggle('hl'", render.JS)


class PriorityResourceTriadTest(unittest.TestCase):
    """+ / - / regression triad for Lane 8 priority + resource-class
    metadata (INV-QUAL-007)."""

    def _live_tracks(self):
        return _live_context()["tracks"]

    def test_positive_live_priorities_resources_and_pills_render(self):
        ctx = _live_context()
        tracks = ctx["tracks"]
        self.assertEqual(render.breakdown_audit(tracks), [])
        for t in tracks:
            if t.get("status") == "DONE":
                self.assertIn(t.get("priority", "DONE"), (None, "DONE"))
            else:
                self.assertIn(t.get("priority"), ("P0", "P1", "P2"))
            for m in t.get("missing_to_100", []) or []:
                self.assertIn(m.get("resource_class"), ("L", "M", "H", "X"))
                self.assertIsInstance(m.get("est_min"), int)
                self.assertGreater(m["est_min"], 0)
        html = render.render_html(ctx)
        # Track-card priority pills render exactly for the priorities the
        # live tracks carry (P0 amber, P1 sky-blue, P2 slate). P0 coverage
        # with the unblocker tip lives in the synthetic regression test
        # below, so this stays green as P0 work completes.
        live_priorities = {t.get("priority") for t in tracks
                           if t.get("status") != "DONE"}
        self.assertTrue(live_priorities)
        for pri in live_priorities:
            self.assertIn(f'>{pri}<', html, pri)
        if "P0" in live_priorities:
            self.assertIn("Priority P0 - critical-path unblocker", html)
        # Slice resource pills with CPU/RAM/est tooltip.
        self.assertIn("Resource class M \u00b7 1-2c / 1.0 GB \u00b7 ~", html)
        self.assertIn("Resource class X \u00b7 8c / 3.0 GB \u00b7 ~", html)
        # Dependency Graph header strip + legend.
        self.assertIn("Capacity &amp; Priority Summary:", html)
        self.assertIn("P0 Unblockers:", html)
        self.assertIn("H/X serialized on build lock", html)
        # DAG nodes carry priority (track DAG) and class (slice DAG) pills.
        self.assertIn('id="dag-tracks"', html)
        self.assertIn('id="dag-slices"', html)
        tracks_svg = render.render_dep_tracks_svg(ctx)
        slices_svg = render.render_dep_slices_svg(ctx)
        for pri in live_priorities:
            self.assertIn(f">{pri}<", tracks_svg, pri)
        self.assertIn("\u00b7 M", slices_svg)
        md = render.render_md(ctx)
        self.assertIn("Capacity and priority:", md)
        # Every live track's priority is listed in the markdown ledger.
        for t in tracks:
            if t.get("status") == "DONE":
                continue
            self.assertIn(f"{t['id']}: {t.get('priority')}", md)
        snap = render.render_snapshot(ctx)
        cap = snap["capacity"]
        # Mirrors capacity_summary: non-ISOLATED tracks, only
        # IN_FLIGHT / READY_PARALLEL slices (DEP_GATED excluded).
        live_p0_slices = sum(
            1 for t in tracks
            if t.get("priority") == "P0"
            and t.get("status") != "ISOLATED"
            for m in (t.get("missing_to_100", []) or [])
            if isinstance(m, dict)
            and m.get("state") in ("IN_FLIGHT", "READY_PARALLEL"))
        self.assertEqual(cap["p0_unblockers"], live_p0_slices)
        self.assertEqual(
            sum(cap["class_counts"].values()),
            sum(len(t.get("missing_to_100", []) or []) for t in tracks
                if t.get("status") != "ISOLATED"))
        self.assertGreater(cap["est_min_total"], 0)

    def test_negative_unknown_priority_or_resource_fails_closed(self):
        base = {"id": "t1", "title": "T", "status": "ACTIVE", "engine_pct": 10,
                "prod_pct": 20, "evidence": "e", "blocker": "b",
                "priority": "P1",
                "missing_to_100": [{"id": "s1", "title": "S",
                                    "state": "READY_PARALLEL",
                                    "resource_class": "M", "est_min": 30}]}
        cases = []
        bad_pri = dict(base, priority="P3")
        cases.append((bad_pri, "priority"))
        bad_missing_pri = dict(base)
        del bad_missing_pri["priority"]
        cases.append((bad_missing_pri, "priority"))
        bad_rc = copy.deepcopy(base)
        bad_rc["missing_to_100"][0]["resource_class"] = "Z"
        cases.append((bad_rc, "resource_class"))
        for bad_est in (0, -5, "30", 30.0, True, None):
            bad = copy.deepcopy(base)
            bad["missing_to_100"][0]["est_min"] = bad_est
            cases.append((bad, "est_min"))
        bad_missing_rc = copy.deepcopy(base)
        del bad_missing_rc["missing_to_100"][0]["resource_class"]
        cases.append((bad_missing_rc, "resource_class"))
        for track, needle in cases:
            problems = render.breakdown_audit([track])
            self.assertTrue(any(needle in p for p in problems),
                            f"{needle} must fail closed, got {problems}")
        # DONE tracks must omit priority (or carry DONE); P0 on DONE fails.
        done = dict(base, status="DONE", engine_pct=100, prod_pct=100,
                    missing_to_100=[], priority="P0")
        self.assertTrue(any("DONE" in p
                            for p in render.breakdown_audit([done])))
        done_ok = dict(done, priority="DONE")
        self.assertEqual(render.breakdown_audit([done_ok]), [])
        done_omitted = dict(done)
        del done_omitted["priority"]
        self.assertEqual(render.breakdown_audit([done_omitted]), [])

    def test_regression_legacy_tracks_without_metadata_fail_audit(self):
        # Pre-Lane-8 track data (no priority/resource_class/est_min) must
        # fail the audit gate instead of rendering silently unprioritized.
        legacy = copy.deepcopy(self._live_tracks())
        for t in legacy:
            t.pop("priority", None)
            for m in t.get("missing_to_100", []) or []:
                if isinstance(m, dict):
                    m.pop("resource_class", None)
                    m.pop("est_min", None)
        problems = render.breakdown_audit(legacy)
        self.assertTrue(any("priority" in p for p in problems))
        self.assertTrue(any("resource_class" in p for p in problems))
        self.assertTrue(any("est_min" in p for p in problems))

    def test_regression_synthetic_p0_renders_both_dag_and_card(self):
        ctx = _live_context()
        synth = {"id": "synth-prio", "title": "Synthetic P0",
                 "short_title": "Synth P0", "status": "ACTIVE",
                 "engine_pct": 10, "prod_pct": 5, "evidence": "e",
                 "blocker": "b", "depends_on": [], "priority": "P0",
                 "missing_to_100": [{"id": "synth-slice", "title": "Synth work",
                                     "state": "READY_PARALLEL", "dep": "none",
                                     "resource_class": "H", "est_min": 90}]}
        ctx["tracks"] = [t for t in ctx["tracks"]
                         if t.get("status") != "ISOLATED"] + [synth]
        ctx["capacity"] = render.capacity_summary(ctx["tracks"])
        self.assertEqual(render.breakdown_audit(ctx["tracks"]), [])
        tracks_svg = render.render_dep_tracks_svg(ctx)
        self.assertIn('data-id="synth-prio"', tracks_svg)
        self.assertIn(">P0<", tracks_svg)
        slices_svg = render.render_dep_slices_svg(ctx)
        self.assertIn('data-id="synth-slice"', slices_svg)
        self.assertIn("H \u00b7 90m", slices_svg)
        html = render.render_html(ctx)
        self.assertIn('id="track-synth-prio"', html)
        self.assertIn("Priority P0 - critical-path unblocker", html)
        self.assertIn("Resource class H \u00b7 4-6c / 3.0 GB \u00b7 ~90 min",
                      html)
        self.assertIn("P0 Unblockers:", html)
        md = render.render_md(ctx)
        self.assertIn("synth-prio: P0", md)


class GanttAndCommitHoverTest(unittest.TestCase):
    """+ / - / regression triad for WO-DASHBOARD-GANTT-COMMIT-HOVER (INV-QUAL-007)."""

    @staticmethod
    def _slice(sid, state="READY_PARALLEL", rc="M", est=30, dep="none"):
        return {"id": sid, "title": f"Slice {sid}", "state": state,
                "resource_class": rc, "est_min": est, "dep": dep}

    @staticmethod
    def _track(tid, deps=(), status="ACTIVE", priority="P1", slices=()):
        return {"id": tid, "title": f"Title {tid}",
                "short_title": tid[:12], "status": status,
                "engine_pct": 50, "prod_pct": 40,
                "evidence": "e", "blocker": "b",
                "depends_on": list(deps), "priority": priority,
                "missing_to_100": [dict(s) for s in slices]}

    @staticmethod
    def _by_id(gantt):
        return {i["id"]: i for i in gantt["items"]}

    def test_positive_intra_track_dep_ordering(self):
        tracks = [self._track("t1", slices=[
            self._slice("a1", est=30), self._slice("a2", est=20, dep="a1")])]
        by = self._by_id(render.compute_gantt_schedule(tracks))
        self.assertGreaterEqual(by["a2"]["start_min"], by["a1"]["end_min"])
        self.assertEqual(by["a2"]["end_min"] - by["a2"]["start_min"], 20)

    def test_positive_inter_track_depends_on_ordering(self):
        # Note [Gantt honest dependencies]: a DEP_GATED slice with no
        # slice-level dep inherits the parent track's `depends_on` barrier,
        # while READY_PARALLEL / IN_FLIGHT slices with dep "none" start in
        # parallel (see GanttPriorityAndParallelismTest below).
        parent = self._track("pa", priority="P0", slices=[
            self._slice("p1", rc="L", est=60)])
        child = self._track("ch", deps=["pa"], priority="P1", slices=[
            self._slice("c1", rc="L", est=30, state="DEP_GATED")])
        by = self._by_id(render.compute_gantt_schedule([parent, child]))
        self.assertGreaterEqual(by["c1"]["start_min"], by["p1"]["end_min"])

    def test_positive_h_build_lock_serialized(self):
        tracks = [self._track("t1", priority="P0", slices=[
            self._slice("h1", rc="H", est=60),
            self._slice("h2", rc="H", est=45)])]
        items = render.compute_gantt_schedule(tracks)["items"]
        self.assertEqual(len(items), 2)
        for it in items:
            self.assertEqual(it["lane"], "BuildLock-1")
        a, b = items
        self.assertTrue(a["end_min"] <= b["start_min"]
                        or b["end_min"] <= a["start_min"])

    def test_positive_lm_packs_concurrently(self):
        tracks = [self._track("t1", slices=[
            self._slice(f"l{i}", rc="L", est=30) for i in range(6)])]
        items = render.compute_gantt_schedule(tracks)["items"]
        self.assertEqual(len(items), 6)
        self.assertTrue(all(i["start_min"] == 0 for i in items))
        self.assertEqual(len({i["lane"] for i in items}), 6)
        self.assertTrue(all(i["lane"].startswith("Local-") for i in items))

    def test_positive_in_flight_first(self):
        tracks = [self._track("t1", slices=[
            self._slice("ready", state="READY_PARALLEL", est=30),
            self._slice("hot", state="IN_FLIGHT", est=30)])]
        by = self._by_id(
            render.compute_gantt_schedule(tracks, local_lm_slots=1))
        self.assertEqual(by["hot"]["start_min"], 0)
        self.assertGreaterEqual(by["ready"]["start_min"], by["hot"]["end_min"])

    def test_positive_rendered_cards_and_hover(self):
        ctx = _live_context()
        html = render.render_html(ctx)
        flat = html.replace(" ", "")
        for token in (".gantt-card", ".gantt-bar", 'id="commit-tip"',
                      'id="gantt-tip"', "ByLane", "Est.Makespan:",
                      "EffectiveParallelism:", "BuildLock-1", "Local-6",
                      "Remote-2", "position:fixed", "text-overflow:ellipsis"):
            self.assertIn(token.replace(" ", ""), flat, token)
        _assert_tips_fixed(self, html)
        self.assertNotIn("<lititle=", flat)
        self.assertIn('class="feed"', html)
        self.assertIn("data-full-sha", html)
        recent = ctx["commits"]["recent"]
        self.assertTrue(recent)
        first = recent[0]
        for key in ("full_sha", "author", "body"):
            self.assertIn(key, first, key)
        self.assertEqual(len(first["full_sha"]), 40)
        self.assertLessEqual(len(first["body"]), 1200)
        self.assertIn(f'data-full-sha="{first["full_sha"]}"', html)
        snap = render.render_snapshot(ctx)
        self.assertIn("gantt", snap)
        self.assertIn("makespan_min", snap["gantt"])
        self.assertIn("items", snap["gantt"])

    def test_negative_cycle_and_bad_est_fail_closed(self):
        import math
        tracks = [
            self._track("a", deps=["b"], slices=[
                self._slice("a1", est=0),
                self._slice("a2", est=-5)]),
            self._track("b", deps=["a"], slices=[
                self._slice("b1", est=None),
                self._slice("b2", est="30"),
                self._slice("b3", est=True)]),
        ]
        gantt = render.compute_gantt_schedule(tracks)
        self.assertEqual(len(gantt["items"]), 5)
        self.assertGreaterEqual(gantt["makespan_min"], 0)
        self.assertTrue(math.isfinite(gantt["parallelism_factor"]))
        # Zero-work schedule must not divide by zero.
        empty = render.compute_gantt_schedule(
            [self._track("z", slices=[self._slice("z1", est=0)])])
        self.assertEqual(empty["makespan_min"], 0)
        self.assertEqual(empty["parallelism_factor"], 1.0)

    def test_negative_hostile_commit_body_escaped(self):
        ctx = _live_context()
        ctx["commits"]["recent"][0]["body"] = "<script>alert(1)</script>"
        ctx["commits"]["recent"][0]["subject"] = 'XSS <img src=x onerror=alert(2)>'
        html = render.render_html(ctx)
        self.assertNotIn("<script>alert", html)
        self.assertIn("&lt;script&gt;alert(1)&lt;/script&gt;", html)
        self.assertIn("&lt;img", html)
        self.assertNotIn("<lititle=", html.replace(" ", ""))
        problems = render.check_outputs(
            html, render.render_md(ctx), render.render_snapshot(ctx))
        self.assertEqual(problems, [])

    def test_regression_check_audit_and_gantt_determinism(self):
        self.assertEqual(
            render.main(["--repo-root", str(REPO), "--check",
                         "--audit-breakdown"]), 0)
        ctx = _live_context()
        html = render.render_html(ctx)
        self.assertEqual(render.render_html(ctx), html)
        self.assertLessEqual(len(render.JS.splitlines()), 80)
        gantt = render.render_snapshot(ctx)["gantt"]
        for key in ("makespan_min", "total_work_min", "parallelism_factor",
                    "projected_done_utc", "lanes", "items", "slots"):
            self.assertIn(key, gantt, key)
        # Default capacity raised (commit 4d371a510): local_lm=12,
        # local_h=1, remote_x=3 for 16 lanes total.
        self.assertEqual(len(gantt["lanes"]), 16)
        self.assertEqual(gantt["lanes"],
                         [f"Local-{i + 1}" for i in range(12)]
                         + ["BuildLock-1"]
                         + [f"Remote-{i + 1}" for i in range(3)])
        self.assertEqual(gantt["slots"],
                         {"local_lm": 12, "local_h": 1, "remote_x": 3})
        crit = [i for i in gantt["items"] if i["is_critical"]]
        self.assertTrue(crit)


class GanttPriorityAndParallelismTest(unittest.TestCase):
    """+ / - / regression triad for WO-GANTT-SCHEDULER-FIX (INV-QUAL-007).

    The list scheduler must honor strict priority ordering (P0 > P1 > P2,
    IN_FLIGHT first) with zero priority inversion, must not impose an
    artificial track barrier on READY_PARALLEL slices, and must keep the
    live schedule at >= 1.6x effective parallelism.
    """

    @staticmethod
    def _slice(sid, state="READY_PARALLEL", rc="M", est=30, dep="none"):
        return {"id": sid, "title": f"Slice {sid}", "state": state,
                "resource_class": rc, "est_min": est, "dep": dep}

    @staticmethod
    def _track(tid, deps=(), status="ACTIVE", priority="P1", slices=()):
        return {"id": tid, "title": f"Title {tid}",
                "short_title": tid[:12], "status": status,
                "engine_pct": 50, "prod_pct": 40,
                "evidence": "e", "blocker": "b",
                "depends_on": list(deps), "priority": priority,
                "missing_to_100": [dict(s) for s in slices]}

    @staticmethod
    def _by_id(gantt):
        return {i["id"]: i for i in gantt["items"]}

    def test_positive_zero_priority_inversion_on_build_lock(self):
        # P2 is listed first in input order; the ready P0 H slice must
        # still schedule strictly before the P2 H slice on BuildLock-1.
        tracks = [
            self._track("t-p2", priority="P2", slices=[
                self._slice("lo", rc="H", est=60)]),
            self._track("t-p0", priority="P0", slices=[
                self._slice("hi", rc="H", est=30)]),
        ]
        by = self._by_id(render.compute_gantt_schedule(tracks))
        self.assertEqual(by["hi"]["lane"], "BuildLock-1")
        self.assertEqual(by["lo"]["lane"], "BuildLock-1")
        self.assertLessEqual(by["hi"]["end_min"], by["lo"]["start_min"])

    def test_positive_no_artificial_track_barrier_on_ready_parallel(self):
        # A READY_PARALLEL slice with dep "none" starts at t = 0 even
        # though its track depends on an upstream track; only the
        # DEP_GATED slice waits for the upstream dependency.
        parent = self._track("up", slices=[
            self._slice("u1", rc="L", est=120)])
        child = self._track("ch", deps=["up"], priority="P1", slices=[
            self._slice("r1", dep="none"),
            self._slice("w1", state="DEP_GATED")])
        by = self._by_id(render.compute_gantt_schedule([parent, child]))
        self.assertEqual(by["r1"]["start_min"], 0)
        self.assertEqual(by["r1"]["ready_min"], 0)
        self.assertGreaterEqual(by["w1"]["start_min"], by["u1"]["end_min"])
        self.assertGreater(by["w1"]["ready_min"], 0)

    def test_positive_live_parallelism_and_no_p0_preemption(self):
        ctx = _live_context()
        gantt = ctx["gantt"]
        # Floor is 1.6x (was 3.0x, then 2.0x): with 18/25 tracks DONE the
        # remaining work is a serial tail -- stackage L1 -> L2 -> L3 on one
        # remote lane feeding the release cutover -- so total/makespan
        # honestly settles at ~1.7x. The floor still bites: forcing any
        # remaining parallel lane (flagship X runs, Local-1..6) serial
        # drops the factor below 1.6x and goes red.
        self.assertGreaterEqual(gantt["parallelism_factor"], 1.6)
        # No P2 slice may preempt an already-ready P0 slice: on each lane,
        # a P2 item starting at/after a P0 item's ready time must not push
        # that P0 item behind it. The scheduler's IN_FLIGHT head-start
        # (in-flight work keeps its lane) is the only sanctioned excuse.
        by_lane: dict[str, list[dict]] = {}
        for it in gantt["items"]:
            by_lane.setdefault(it["lane"], []).append(it)
        for lane, items in by_lane.items():
            items.sort(key=lambda i: (i["start_min"], i["end_min"]))
            for idx, early in enumerate(items):
                if early["priority"] != "P2":
                    continue
                for late in items[idx + 1:]:
                    if late["priority"] != "P0":
                        continue
                    if late["ready_min"] > early["start_min"]:
                        continue
                    self.assertTrue(
                        early["state"] == "IN_FLIGHT"
                        and late["state"] != "IN_FLIGHT",
                        f"P2 {early['id']} preempts ready P0 "
                        f"{late['id']} on {lane}")

    def test_negative_cyclic_unknown_and_malformed_fail_closed(self):
        import math
        cyc = self._track("c", slices=[
            self._slice("k1", dep="k2"),
            self._slice("k2", dep="k1")])
        unknown = self._track("u", slices=[
            self._slice("g1", dep="ghost-slice"),
            self._slice("g2", state="DEP_GATED", dep="ghost-slice")])
        malformed = self._track("m", slices=[
            {"id": "b1", "title": "B1", "state": "SOON",
             "resource_class": "M", "est_min": 30}])
        gantt = render.compute_gantt_schedule([cyc, unknown, malformed])
        self.assertEqual(len(gantt["items"]), 5)
        self.assertGreaterEqual(gantt["makespan_min"], 0)
        self.assertTrue(math.isfinite(gantt["parallelism_factor"]))
        for it in gantt["items"]:
            self.assertGreaterEqual(it["end_min"], it["start_min"])
            self.assertGreaterEqual(it["ready_min"], 0)
            self.assertLessEqual(it["ready_min"], it["start_min"])

    def test_regression_ready_min_monotone_and_documented(self):
        gantt = render.compute_gantt_schedule([
            self._track("t1", priority="P0", slices=[
                self._slice("a1", rc="H", est=30),
                self._slice("a2", rc="H", est=20, dep="a1")])])
        by = self._by_id(gantt)
        self.assertEqual(by["a1"]["ready_min"], 0)
        self.assertEqual(by["a2"]["ready_min"], by["a1"]["end_min"])
        self.assertGreaterEqual(by["a2"]["start_min"], by["a1"]["end_min"])


class HourlyCommitChartTest(unittest.TestCase):
    """+ / - / regression triad for hourly commit heatmap (INV-QUAL-007).

    Day-1 window: every bucket range starts on PROJECT_START_DATE
    (2026-08-20) and runs through today inclusive; pre-Day-1 stamps are
    strictly excluded.
    """

    def _anchor(self):
        return datetime.datetime(2026, 11, 20, 12, 0)

    def _span(self):
        # 2026-08-20 .. 2026-11-20 inclusive.
        return (datetime.date(2026, 11, 20)
                - datetime.date(2026, 8, 20)).days + 1

    def test_positive_buckets_levels_and_svg(self):
        # Multi-day/multi-hour timestamps across all 5 intensity levels.
        anchor = self._anchor()
        span = self._span()
        self.assertEqual(span, 93)
        lines = (
            ["2026-08-20T00"] * 3        # Day 1 itself (outside trailing 90d)
            + ["2026-11-07T03"] * 1      # level 1 (1-2)
            + ["2026-11-08T14"] * 4      # level 2 (3-5)
            + ["2026-11-09T09"] * 8      # level 3 (6-10)
            + ["2026-11-10T22"] * 12     # level 4 (11+)
            + ["2026-11-20T11"] * 2      # inside 72h window
            + ["2026-11-20T10"] * 5      # inside 72h window
        )
        buckets = render.bucket_hourly_commits(lines, now=anchor)
        hourly = buckets["hourly_90d"]
        self.assertEqual(len(hourly), span * 24)
        self.assertEqual(len(buckets["hourly_14d"]), span * 24)
        self.assertEqual(buckets["start_date"], "2026-08-20")
        self.assertEqual(buckets["days_since_start"], span)
        self.assertEqual(hourly["2026-08-20T00"], 3)
        self.assertEqual(hourly["2026-11-07T03"], 1)
        self.assertEqual(hourly["2026-11-08T14"], 4)
        self.assertEqual(hourly["2026-11-09T09"], 8)
        self.assertEqual(hourly["2026-11-10T22"], 12)
        total = 3 + 1 + 4 + 8 + 12 + 2 + 5
        self.assertEqual(buckets["commits_since_start"], total)
        # Day-1 commits fall outside the trailing 90d slice (08-22..11-20).
        self.assertEqual(buckets["commits_90d"], total - 3)
        self.assertEqual(buckets["commits_56d"], total - 3)
        self.assertEqual(buckets["commits_28d"], total - 3)
        self.assertEqual(buckets["commits_14d"], total - 3)
        self.assertEqual(buckets["commits_7d"], 2 + 5)
        self.assertEqual(buckets["commits_72h"], 2 + 5)
        self.assertEqual(len(buckets["daily_all"]), span)
        self.assertEqual(len(buckets["daily_90d"]), 90)
        self.assertEqual(len(buckets["daily_56d"]), 56)
        self.assertEqual(buckets["daily_all"][0],
                         {"day": "2026-08-20", "count": 3})
        self.assertEqual(buckets["daily_all"][-1],
                         {"day": "2026-11-20", "count": 7})
        self.assertIn({"day": "2026-11-10", "count": 12},
                      buckets["daily_all"])
        self.assertEqual(sum(d["count"] for d in buckets["daily_all"]),
                         buckets["commits_since_start"])
        self.assertEqual(len(buckets["hours_72h"]), 72)
        self.assertEqual(buckets["hours_72h"][-1]["hour"], "2026-11-20T12")
        self.assertEqual(buckets["hours_72h"][-2], {"hour": "2026-11-20T11", "count": 2})
        self.assertEqual(buckets["peak_hour"], {"hour": "2026-11-10T22", "count": 12})
        for raw, want in ((0, 0), (1, 1), (2, 1), (3, 2), (5, 2),
                          (6, 3), (10, 3), (11, 4), (99, 4)):
            self.assertEqual(render.hourly_level(raw), want)
        ctx = _live_context()
        ctx["commits"] = dict(ctx["commits"], **buckets,
                              commits_24h=ctx["commits"]["commits_24h"])
        html_text = render.render_html(ctx)
        self.assertIn("Commit Activity Over Time (Hourly Buckets)", html_text)
        self.assertIn("<title>2026-11-10 22:00-22:59 \u00b7 12 commits</title>",
                      html_text)
        self.assertIn('data-tip="2026-11-10 22:00-22:59 \u00b7 12 commits"',
                      html_text)
        self.assertIn('class="hm-cell hm-l4"', html_text)
        self.assertIn('class="hm-cell hm-l0"', html_text)
        # Unified Nx24 grid: span*24 crisp 4x4 cells, span columns, 24 rows.
        cells = re.findall(
            r'<rect class="hm-cell hm-l\d" x="(\d+)" y="(\d+)" '
            r'width="4" height="4" rx="1"', html_text)
        self.assertEqual(len(cells), span * 24)
        self.assertEqual(len({x for x, _y in cells}), span)
        self.assertEqual(len({y for _x, y in cells}), 24)
        start = html_text.find("Commit Activity Over Time")
        end = html_text.find('id="hm-tip"', start)
        card = html_text[start:end]
        self.assertNotIn("Last 72 Hours", card)
        self.assertNotIn('aria-label="last 72 hours commits sparkline"',
                         html_text)
        self.assertNotIn('<circle class="hm-cell"', html_text)
        self.assertIn('<polyline class="hm-trend"', html_text)
        self.assertIn("pointer-events:none", html_text.replace(" ", ""))
        self.assertIn("24h:", html_text)
        self.assertIn("7d: 7", html_text)
        self.assertIn(f"Since 2026-08-20: {total}", html_text)
        self.assertIn("Peak:", html_text)
        self.assertIn(f"{span} days x 24 hours "
                      "(since 2026-08-20 \u00b7 3b26349e4)", html_text)
        md = render.render_md(ctx)
        self.assertIn("## Commit Velocity (Hourly)", md)
        self.assertIn(f"Since 2026-08-20: {total} commits", md)
        snap = render.render_snapshot(ctx)
        self.assertEqual(len(snap["hourly_56d"]), span * 24)
        self.assertEqual(len(snap["daily_56d"]), 56)
        self.assertEqual(snap["commits_56d"], total - 3)
        self.assertEqual(snap["commits_since_start"], total)
        self.assertEqual(snap["days_since_start"], span)
        self.assertEqual(snap["start_date"], "2026-08-20")
        self.assertEqual(len(snap["daily_all"]), span)

    def test_negative_empty_and_malformed_fail_closed(self):
        anchor = self._anchor()
        span = self._span()
        for bad in (None, [], ["", "not-a-date", "2026-13-99T99",
                               "2026-11-20 12:00", "2026/11/20T12", 123,
                               # Strictly before Day 1: never counted.
                               "2026-08-19T23", "2026-08-19T00",
                               "2026-01-01T00", "2025-12-31T23"]):
            buckets = render.bucket_hourly_commits([bad] if isinstance(
                bad, str) else bad, now=anchor)
            self.assertEqual(len(buckets["hourly_90d"]), span * 24)
            self.assertEqual(len(buckets["hourly_14d"]), span * 24)
            self.assertEqual(len(buckets["daily_all"]), span)
            self.assertTrue(all(d["count"] == 0 for d in buckets["daily_all"]))
            self.assertEqual(buckets["commits_72h"], 0)
            self.assertEqual(buckets["commits_7d"], 0)
            self.assertEqual(buckets["commits_14d"], 0)
            self.assertEqual(buckets["commits_28d"], 0)
            self.assertEqual(buckets["commits_56d"], 0)
            self.assertEqual(buckets["commits_90d"], 0)
            self.assertEqual(buckets["commits_since_start"], 0)
            self.assertEqual(buckets["days_since_start"], span)
            self.assertEqual(buckets["start_date"], "2026-08-20")
            self.assertEqual(buckets["peak_hour"], {"hour": "", "count": 0})
            self.assertEqual(len(buckets["hours_72h"]), 72)

    def test_negative_pre_day1_mixed_with_valid_fails_closed(self):
        # Adversarial mix: pre-Day-1 stamps beside valid ones; only the
        # valid Day-1..today stamps survive.
        anchor = self._anchor()
        buckets = render.bucket_hourly_commits(
            ["2026-08-19T23"] * 50 + ["2026-08-18T00"] * 7
             + ["2026-08-20T00"] * 3 + ["2026-11-20T11"] * 2,
            now=anchor)
        self.assertEqual(buckets["commits_since_start"], 5)
        self.assertEqual(buckets["daily_all"][0],
                         {"day": "2026-08-20", "count": 3})
        self.assertEqual(buckets["peak_hour"],
                         {"hour": "2026-08-20T00", "count": 3})
        ctx = _live_context()
        empty = render.bucket_hourly_commits([], now=anchor)
        ctx["commits"] = dict(ctx["commits"], **empty, commits_24h=0)
        html_text = render.render_html(ctx)
        self.assertIn("Commit Activity Over Time (Hourly Buckets)", html_text)
        self.assertIn('class="hm-cell hm-l0"', html_text)
        # NaN/Infinity must be absent from the heatmap card itself; the
        # whole page legitimately carries commit text "incl. Inf/NaN".
        start = html_text.find("Commit Activity Over Time")
        end = html_text.find('id="hm-tip"', start)
        card = html_text[start:end]
        self.assertNotIn("NaN", card)
        self.assertNotIn("Infinity", card)
        problems = render.check_outputs(
            html_text, render.render_md(ctx), render.render_snapshot(ctx))
        self.assertEqual(problems, [])

    def test_regression_tooltip_uses_fixed_positioning(self):
        ctx = _live_context()
        html_text = render.render_html(ctx)
        _assert_tips_fixed(self, html_text)


class CompactHeatmapAndCalibrationTest(unittest.TestCase):
    """+ / - / regression triad for WO-DASHBOARD-COMPACT-CALIBRATION (INV-QUAL-007)."""

    def _day1_span(self, ctx):
        start = ctx["commits"].get("start_date", "2026-08-20")
        self.assertEqual(start, "2026-08-20")
        span = int(ctx["commits"].get("days_since_start", 0))
        self.assertGreaterEqual(span, 90)
        self.assertEqual(span, len(ctx["commits"].get("daily_all", [])))
        return span

    def test_positive_compact_heatmap_geometry(self):
        ctx = _live_context()
        span = self._day1_span(ctx)
        html_text = render.render_html(ctx)
        match = re.search(
            r'<svg viewBox="0 0 (\d+) (\d+)"[^>]*'
            r'aria-label="hourly commit activity heatmap"', html_text)
        self.assertIsNotNone(match)
        width, height = int(match.group(1)), int(match.group(2))
        # Single unified Nx24 grid with one-line top sparkline + rotated X labels:
        # 36 + (N*5-1) wide, 25 + (24*5-1) + 34 = 178 tall.
        self.assertEqual((width, height), (36 + span * 5 - 1, 178))
        self.assertIn(f'width="{36 + span * 5 - 1}" height="178"', html_text)
        self.assertIn('transform="rotate(-45 ', html_text)
        self.assertIn('class="gantt-now"', html_text)
        self.assertIn('stroke="#ef4444"', html_text)
        # Tight header pills + sparse row/day labels + inline legend.
        for token in ("pace", "00h", "06h", "12h", "18h", "23h", "Less", "More",
                      'class="hm-head"', 'class="hm-sub"',
                      f"{span} days x 24 hours", 'class="hm-grid-wrap"',
                      "24h:", "7d:", "Since 2026-08-20:", "Peak:"):
            self.assertIn(token, html_text)
        # First tick is Day 1 (08-20), then ~every 14 days, plus today last.
        days = re.findall(r'class="hm-day"[^>]*>(\d{2}-\d{2})</text>',
                          html_text)
        self.assertEqual(days[0], "08-20")
        today_label = datetime.datetime.now().strftime("%m-%d")
        self.assertEqual(days[-1], today_label)
        self.assertNotIn('class="hm-total"', html_text)
        self.assertNotIn('class="hm-strip"', html_text)

    def test_positive_no_separate_72h_panel_trend_overlaid(self):
        ctx = _live_context()
        span = self._day1_span(ctx)
        html_text = render.render_html(ctx)
        # The Last 72 Hours sparkline panel is gone from the heatmap card.
        start = html_text.find("Commit Activity Over Time")
        end = html_text.find('id="hm-tip"', start)
        card = html_text[start:end]
        self.assertNotIn("Last 72 Hours", card)
        self.assertNotIn(
            'aria-label="last 72 hours commits sparkline"', html_text)
        self.assertNotIn('<circle class="hm-cell"', html_text)
        # One-line daily-pace sparkline sits cleanly ABOVE the Nx24 grid
        # (y in [3, 19], never overlapping the y >= 25 heatmap cells).
        trend = re.search(
            r'<polyline class="hm-trend" points="([^"]+)"[^>]*'
            r'style="pointer-events:none"', html_text)
        self.assertIsNotNone(trend)
        pts = [tuple(map(float, p.split(",")))
               for p in trend.group(1).split(" ")]
        self.assertEqual(len(pts), span)
        for x, y in pts:
            self.assertGreaterEqual(y, 3.0)
            self.assertLessEqual(y, 19.0)
        # Pills stay tabular-nums callouts.
        for token in ("24h:", "7d:", "Since 2026-08-20:", "Peak:", 'hm-stats',
                      "font-variant-numeric: tabular-nums"):
            self.assertIn(token, html_text)

    def test_positive_calibration_math_and_surfaces(self):
        # Re-pinned 2026-12-08 (task-87240 RCA): exact collector-math pins
        # run against the FROZEN committed calibration blob, immune to
        # queue auto-ingestion appends (live 272 vs 274 broke the old
        # live-pinned assertEqual). Same assertions, same real 272-record
        # corpus, recomputed from the collector (never copied). The live
        # legs keep the 217 floor, require monotone growth vs the frozen
        # snapshot, and check surfaces self-consistently from live data.
        proc = subprocess.run(
            ["git", "-C", str(REPO), "show",
             "HEAD:docs/reports/estimate-calibration.json"],
            capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0,
                         "committed calibration blob must exist for the "
                         "frozen snapshot leg")
        with tempfile.TemporaryDirectory() as tmp:
            reports = Path(tmp) / "docs" / "reports"
            reports.mkdir(parents=True)
            (reports / "estimate-calibration.json").write_text(
                proc.stdout, encoding="utf-8")
            frozen = render.collect_estimate_calibration(Path(tmp))
        self.assertGreaterEqual(frozen["samples"], 217)
        self.assertEqual(frozen["samples"], 272)
        self.assertAlmostEqual(frozen["median_ratio"], 0.622, places=3)
        self.assertAlmostEqual(frozen["mae_min"], 25.39, places=2)
        self.assertEqual(frozen["over_estimated"], 207)
        self.assertEqual(frozen["under_estimated"], 60)
        per = frozen["per_class"]
        self.assertEqual(set(per), {"L", "M", "H", "X"})
        self.assertEqual(
            (per["L"]["samples"], per["M"]["samples"],
             per["H"]["samples"], per["X"]["samples"]), (38, 216, 7, 11))
        self.assertAlmostEqual(per["L"]["median_ratio"], 0.7417, places=4)
        self.assertAlmostEqual(per["M"]["median_ratio"], 0.6, places=4)
        self.assertAlmostEqual(per["H"]["median_ratio"], 0.6167, places=4)
        self.assertAlmostEqual(per["X"]["median_ratio"], 0.4889, places=4)
        self.assertAlmostEqual(per["L"]["mae_min"], 12.97, places=2)
        self.assertAlmostEqual(per["M"]["mae_min"], 24.76, places=2)
        # H/X stay guarded (under 15 samples Lane 93 trusts no multiplier).
        self.assertTrue(per["H"]["guarded_fallback"])
        self.assertTrue(per["X"]["guarded_fallback"])
        self.assertIsNone(per["H"]["applied_ratio"])
        self.assertIsNone(per["X"]["applied_ratio"])
        self.assertEqual(frozen["biggest_over"]["slice_id"],
                         "ccs-prof-ways")
        self.assertEqual(frozen["biggest_under"]["slice_id"],
                         "job-1461")
        # Live legs: floor holds, the file only grows, and every surface
        # renders self-consistently from live data (never re-pinned).
        calib = render.collect_estimate_calibration(REPO)
        self.assertGreaterEqual(calib["samples"], 217)
        self.assertGreaterEqual(calib["samples"], frozen["samples"])
        ctx = _live_context()
        html_text = render.render_html(ctx)
        makespan = ctx["gantt"]["makespan_min"]
        cal_eta = makespan * calib["median_ratio"] / 60.0
        self.assertIn("Calibration:", html_text)
        self.assertIn(f"{calib['median_ratio']:.2f}x median", html_text)
        self.assertIn(f"Calibrated ETA: ~{cal_eta:.1f}h", html_text)
        # Breakdown is closed by default and names both live biggest
        # misses (read from the live collector output, not literals).
        self.assertIn('<details class="calib">', html_text)
        self.assertNotIn('<details class="calib" open', html_text)
        self.assertIn(calib["biggest_over"]["slice_id"], html_text)
        self.assertIn(calib["biggest_under"]["slice_id"], html_text)
        # The page still renders live Gantt slices alongside calibration.
        items = ctx["gantt"]["items"]
        self.assertTrue(items)
        self.assertIn(items[0]["id"], html_text)
        self.assertIn("Estimate calibration:", render.render_md(ctx))
        snap = render.render_snapshot(ctx)
        self.assertIn("calibration", snap)
        self.assertGreaterEqual(snap["calibration"]["samples"], 217)
        self.assertEqual(snap["calibration"]["samples"], calib["samples"])

    def test_negative_malformed_calibration_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            # Missing file degrades to zero samples without raising.
            empty = render.collect_estimate_calibration(repo)
            self.assertEqual(empty["samples"], 0)
            self.assertIsNone(empty["median_ratio"])
            self.assertIsNone(empty["mae_min"])
            # Malformed JSON degrades the same way.
            reports = repo / "docs" / "reports"
            reports.mkdir(parents=True)
            (reports / "estimate-calibration.json").write_text(
                "{not json", encoding="utf-8")
            self.assertEqual(
                render.collect_estimate_calibration(repo)["samples"], 0)
            # Zero/negative/non-numeric est_min rows are skipped, never crash.
            (reports / "estimate-calibration.json").write_text(json.dumps({
                "schema": "estimate-calibration.v1",
                "records": [
                    {"slice_id": "zero", "resource_class": "M",
                     "est_min": 0, "actual_min": 5},
                    {"slice_id": "neg", "resource_class": "M",
                     "est_min": -10, "actual_min": 5},
                    {"slice_id": "str", "resource_class": "M",
                     "est_min": "30", "actual_min": "x"},
                    {"slice_id": "bool", "resource_class": "M",
                     "est_min": True, "actual_min": 5},
                    {"slice_id": "bogus", "resource_class": "Q",
                     "est_min": 30, "actual_min": 15},
                    "not-a-dict",
                    {"slice_id": "ok", "resource_class": "M",
                     "est_min": 10, "actual_min": 5},
                ]}), encoding="utf-8")
            calib = render.collect_estimate_calibration(repo)
            self.assertEqual(calib["samples"], 1)
            self.assertAlmostEqual(calib["median_ratio"], 0.5)
            self.assertAlmostEqual(calib["mae_min"], 5.0)
        # Empty calibration renders no pill or breakdown, without raising.
        ctx = _live_context()
        with tempfile.TemporaryDirectory() as tmp2:
            ctx["calibration"] = render.collect_estimate_calibration(
                Path(tmp2))
        gantt_html = render.render_gantt_section(ctx)
        self.assertNotIn("Calibration:", gantt_html)
        self.assertNotIn('<details class="calib">', gantt_html)
        self.assertIn("no completed samples yet", render.render_md(ctx))

    def test_regression_js_budget_and_fixed_tooltips(self):
        self.assertLessEqual(len(render.JS.splitlines()), 80)
        ctx = _live_context()
        html_text = render.render_html(ctx)
        _assert_tips_fixed(self, html_text)


class SelfCalibratingGanttTest(unittest.TestCase):
    """+ / - / regression triad for WO-GANTT-SELF-CALIBRATE (INV-QUAL-007).

    Future slices scale by their resource class's median actual/est ratio
    (clamped to 0.40x..2.50x, 5-minute floor) once the class has >= 3
    samples; smaller or malformed classes stay at 1.0x.
    """

    @staticmethod
    def _slice(sid, state="READY_PARALLEL", rc="M", est=30, dep="none"):
        return {"id": sid, "title": f"Slice {sid}", "state": state,
                "resource_class": rc, "est_min": est, "dep": dep}

    @staticmethod
    def _track(tid, deps=(), status="ACTIVE", priority="P1", slices=()):
        return {"id": tid, "title": f"Title {tid}",
                "short_title": tid[:12], "status": status,
                "engine_pct": 50, "prod_pct": 40,
                "evidence": "e", "blocker": "b",
                "depends_on": list(deps), "priority": priority,
                "missing_to_100": [dict(s) for s in slices]}

    @staticmethod
    def _calib(median_m=0.65, n_m=24, median_h=0.5, n_h=2):
        def entry(median, n):
            return {"samples": n, "median_ratio": median, "mae_min": 1.0}
        return {"samples": n_m + 6, "median_ratio": 0.7, "mae_min": 5.0,
                "over_estimated": n_m + 5, "under_estimated": 1,
                "per_class": {"L": entry(0.75, 4),
                              "M": entry(median_m, n_m),
                              "H": entry(median_h, n_h),
                              "X": entry(2.08, 4)},
                "biggest_over": None, "biggest_under": None}

    def test_positive_scales_m_and_leaves_thin_classes_unscaled(self):
        calib = self._calib()
        tracks = [self._track("t1", slices=[
            self._slice("m1", rc="M", est=45),
            self._slice("h1", rc="H", est=60)])]
        by = {i["id"]: i for i in
              render.compute_gantt_schedule(
                  tracks, calibration=calib)["items"]}
        # M has 24 samples at 0.65x: 45m -> 29m, raw + factor recorded.
        self.assertEqual(by["m1"]["raw_est_min"], 45)
        self.assertEqual(by["m1"]["est_min"], 29)
        self.assertAlmostEqual(by["m1"]["cal_factor"], 0.65)
        # H has only 2 samples: unscaled at 1.0x.
        self.assertEqual(by["h1"]["raw_est_min"], 60)
        self.assertEqual(by["h1"]["est_min"], 60)
        self.assertEqual(by["h1"]["cal_factor"], 1.0)
        # Clamp guards: 0.2x floors to 0.40x, 9.0x caps to 2.50x.
        for median, want_est in ((0.2, 18), (9.0, 112)):
            by = {i["id"]: i for i in
                  render.compute_gantt_schedule(
                      [self._track("t1", slices=[
                          self._slice("m1", rc="M", est=45)])],
                      calibration=self._calib(median_m=median))["items"]}
            self.assertEqual(by["m1"]["est_min"], want_est)
            self.assertAlmostEqual(
                by["m1"]["cal_factor"],
                max(0.40, min(2.50, median)))
        # Bar metadata + tooltip surface calibrated vs raw durations.
        gantt = render.compute_gantt_schedule(tracks, calibration=calib)
        section = render.render_gantt_section(
            {"tracks": tracks, "gantt": gantt, "calibration": calib})
        self.assertIn("Self-Calibrated Makespan", section)
        self.assertIn("29m (raw 45m", section)
        self.assertIn('data-raw="45"', section)
        self.assertIn('data-cf="0.65"', section)
        # Without calibration the pill and raw markers stay out.
        plain = render.render_gantt_section(
            {"tracks": tracks,
             "gantt": render.compute_gantt_schedule(tracks),
             "calibration": {}})
        self.assertNotIn("Self-Calibrated Makespan", plain)
        self.assertNotIn("data-cf=", plain.replace('data-cf="1.00"', ""))

    def test_positive_record_cli_appends_and_upserts(self):
        import subprocess
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp) / "calib.json"
            base = [sys.executable, str(SCRIPTS / "record_estimate_calibration.py"),
                    "--slice-id", "m1", "--track-id", "t1",
                    "--resource-class", "M", "--file", str(target)]
            run = lambda *extra: subprocess.run(
                base + list(extra), capture_output=True, text=True,
                timeout=30)
            first = run("--est-min", "45", "--actual-min", "29",
                        "--completed-at", "2026-11-27T12:00:00+09:00")
            self.assertEqual(first.returncode, 0, first.stderr)
            data = json.loads(target.read_text(encoding="utf-8"))
            self.assertEqual(len(data["records"]), 1)
            row = data["records"][0]
            self.assertEqual((row["delta_min"], row["ratio"]), (-16, 0.64))
            self.assertEqual(row["status"], "completed")
            # Upsert with a new actual: idempotent, still one row.
            second = run("--est-min", "45", "--actual-min", "24",
                         "--completed-at", "2026-11-27T12:00:00+09:00")
            self.assertEqual(second.returncode, 0, second.stderr)
            data = json.loads(target.read_text(encoding="utf-8"))
            self.assertEqual(len(data["records"]), 1)
            self.assertEqual(
                (data["records"][0]["actual_min"],
                 data["records"][0]["ratio"]), (24, 0.53))
            # A second slice sorts before the first by timestamp.
            third = run("--slice-id", "a0", "--est-min", "30",
                        "--actual-min", "27",
                        "--completed-at", "2026-11-27T11:00:00+09:00")
            self.assertEqual(third.returncode, 0, third.stderr)
            data = json.loads(target.read_text(encoding="utf-8"))
            self.assertEqual([r["slice_id"] for r in data["records"]],
                             ["a0", "m1"])

    def test_negative_malformed_median_fails_closed_to_unit(self):
        tracks = [self._track("t1", slices=[
            self._slice("m1", rc="M", est=45),
            self._slice("z1", rc="M", est=0)])]
        for bad in (0, -0.5, float("nan"), float("inf"), None, "x", True):
            calib = {"per_class":
                     {"M": {"samples": 10, "median_ratio": bad}}}
            by = {i["id"]: i for i in
                  render.compute_gantt_schedule(
                      tracks, calibration=calib)["items"]}
            self.assertEqual(by["m1"]["est_min"], 45)
            self.assertEqual(by["m1"]["cal_factor"], 1.0)
            self.assertEqual(by["m1"]["raw_est_min"], 45)
        # Missing calibration, thin samples, and unknown classes: 1.0x.
        for calib in (None, {}, {"per_class": {}},
                      {"per_class":
                       {"M": {"samples": 2, "median_ratio": 0.1}}}):
            by = {i["id"]: i for i in
                  render.compute_gantt_schedule(
                      tracks, calibration=calib)["items"]}
            self.assertEqual(by["m1"]["est_min"], 45)
            self.assertEqual(by["m1"]["cal_factor"], 1.0)
        # Zero estimates keep legacy zero-duration ticks even when scaled.
        by = {i["id"]: i for i in
              render.compute_gantt_schedule(tracks,
                                            calibration=self._calib())["items"]}
        self.assertEqual(by["z1"]["est_min"], 0)
        gantt = render.compute_gantt_schedule(
            [self._track("z", slices=[self._slice("z1", est=0)])],
            calibration=self._calib())
        self.assertEqual(gantt["makespan_min"], 0)


class WaterfallAndMicroHeatmapTest(unittest.TestCase):
    """+ / - / regression triad for WO-DASHBOARD-WATERFALL-4PX (INV-QUAL-007)."""

    @staticmethod
    def _slice(sid, state="READY_PARALLEL", rc="H", est=30, dep="none"):
        return {"id": sid, "title": f"Slice {sid}", "state": state,
                "resource_class": rc, "est_min": est, "dep": dep}

    @staticmethod
    def _track(tid, deps=(), status="ACTIVE", priority="P1", slices=()):
        return {"id": tid, "title": f"Title {tid}",
                "short_title": tid[:12], "status": status,
                "engine_pct": 50, "prod_pct": 40,
                "evidence": "e", "blocker": "b",
                "depends_on": list(deps), "priority": priority,
                "missing_to_100": [dict(s) for s in slices]}

    @staticmethod
    def _track_labels(gantt_html):
        track = gantt_html.split('id="gantt-track"')[1].split("</svg>")[0]
        return re.findall(
            r'class="gantt-lane-label"[^>]*>([^<]+)</text>', track)

    def test_positive_by_track_default_waterfall_order_and_deps(self):
        parent = self._track("t-p0", priority="P0", slices=[
            self._slice("s1", rc="H", est=60),
            self._slice("s2", rc="H", est=30, dep="s1")])
        child = self._track("t-p1", deps=["t-p0"], priority="P1", slices=[
            self._slice("c1", rc="H", est=30)])
        ctx = _live_context()
        ctx["tracks"] = [parent, child]
        ctx["gantt"] = render.compute_gantt_schedule(ctx["tracks"])
        html_text = render.render_gantt_section(ctx)
        # By Track is the default view; By Lane stays one click away.
        self.assertIn('data-g="track" class="on" aria-pressed="true"',
                      html_text)
        self.assertIn('data-g="lane" aria-pressed="false"', html_text)
        self.assertIn('id="gantt-lane" class="hm-grid-wrap gantt-scroll" '
                      'style="display:none"', html_text)
        self.assertNotIn('id="gantt-track" class="hm-grid-wrap gantt-scroll" '
                         'style="display:none"', html_text)
        # Rows flow top-left -> bottom-right: P0 unblocker above P1 child.
        self.assertEqual(self._track_labels(html_text), ["t-p0", "t-p1"])
        # One intra-track dep elbow plus one inter-track handoff.
        self.assertEqual(html_text.count('class="gantt-dep"'), 2)
        self.assertIn("t-p0/s1 -&gt; t-p0/s2", html_text)
        self.assertIn("t-p0/s2 -&gt; t-p1/c1", html_text)
        # Live repo keeps the same default and stays a legible waterfall.
        live_html = render.render_html(_live_context())
        self.assertIn('data-g="track" class="on" aria-pressed="true"',
                      live_html)
        self.assertGreater(live_html.count('class="gantt-dep"'), 0)
        self.assertLessEqual(live_html.count('class="gantt-dep"'), 24)
        starts = {}
        for it in _live_context()["gantt"]["items"]:
            key = (it["start_min"], it["end_min"])
            if it["track_id"] not in starts or key < starts[it["track_id"]]:
                starts[it["track_id"]] = key
        keys = [label.split(" \u00b7 ")[0]
                for label in self._track_labels(live_html)]
        # Fully landed tracks carry past DONE bars only and head the list;
        # the top-left -> bottom-right waterfall covers future work.
        future_keys = [k for k in keys if k in starts]
        past_keys = [k for k in keys if k not in starts]
        self.assertEqual(keys, past_keys + future_keys)
        self.assertTrue(all(starts[future_keys[i]] <= starts[future_keys[i + 1]]
                            for i in range(len(future_keys) - 1)))

    def test_positive_transposed_4px_micro_heatmap(self):
        ctx = _live_context()
        span = int(ctx["commits"].get("days_since_start", 0))
        self.assertGreaterEqual(span, 90)
        html_text = render.render_html(ctx)
        cells = re.findall(
            r'<rect class="hm-cell hm-l\d" x="(\d+)" y="(\d+)" '
            r'width="4" height="4" rx="1"', html_text)
        self.assertEqual(len(cells), span * 24)
        self.assertEqual(len({x for x, _y in cells}), span)
        self.assertEqual(len({y for _x, y in cells}), 24)
        match = re.search(
            r'<svg viewBox="0 0 (\d+) (\d+)"[^>]*'
            r'aria-label="hourly commit activity heatmap"', html_text)
        self.assertIsNotNone(match)
        self.assertLessEqual(int(match.group(2)), 185)
        for token in ("pace", "00h", "06h", "12h", "18h", "23h", "Less", "More",
                      'class="hm-hour"', 'id="hm-tip"',
                      'class="hm-trend"'):
            self.assertIn(token, html_text)
        start = html_text.find("Commit Activity Over Time")
        end = html_text.find('id="hm-tip"', start)
        self.assertNotIn("Last 72 Hours", html_text[start:end])
        self.assertNotIn(
            'aria-label="last 72 hours commits sparkline"', html_text)

    def test_negative_empty_and_single_track_emit_no_dangling_deps(self):
        lone = self._track("solo", slices=[self._slice("only")])
        ctx = _live_context()
        ctx["tracks"] = [lone]
        ctx["gantt"] = render.compute_gantt_schedule(ctx["tracks"])
        solo_html = render.render_gantt_section(ctx)
        self.assertNotIn('class="gantt-dep"', solo_html)
        self.assertIn('id="gantt-track"', solo_html)
        done = self._track("old", status="DONE",
                           slices=[self._slice("d1")])
        ctx["tracks"] = [done]
        ctx["gantt"] = render.compute_gantt_schedule(ctx["tracks"])
        empty_html = render.render_gantt_section(ctx)
        self.assertNotIn('class="gantt-dep"', empty_html)
        self.assertIn("No remaining slices", empty_html)
        problems = render.check_outputs(
            empty_html, render.render_md(ctx), render.render_snapshot(ctx))
        self.assertEqual(problems, [])
        # A 30-slice serial chain stays capped and never crashes.
        chain = [self._slice(f"k{i}", rc="H", est=5,
                             dep=(f"k{i - 1}" if i else "none"))
                 for i in range(30)]
        ctx["tracks"] = [self._track("chain", slices=chain)]
        ctx["gantt"] = render.compute_gantt_schedule(ctx["tracks"])
        chain_html = render.render_gantt_section(ctx)
        self.assertLessEqual(chain_html.count('class="gantt-dep"'), 24)

    def test_regression_js_budget_fullhour_axis_and_live_now(self):
        self.assertLessEqual(len(render.JS.splitlines()), 80)
        html_text = render.render_html(_live_context())
        axes = re.findall(r'class="gantt-axis"[^>]*>([^<]+)</text>',
                          html_text)
        self.assertTrue(axes)
        for axis in axes:
            # Full-hour :00 ticks only (day-qualified past one day of
            # span): no :38/:52 offsets allowed.
            self.assertRegex(axis, r"^(\d{2}-\d{2} )?\d{2}:00$")
        # Soft-red live "Now" line + dot, sliding via tickNow every 15s.
        self.assertIn('class="gantt-now"', html_text)
        self.assertIn('class="gantt-now-dot"', html_text)
        self.assertIn("stroke=\"#ef4444\"", html_text)
        self.assertIn("function tickNow()", render.JS)
        self.assertIn("setInterval(tickNow,15000)", render.JS)
        self.assertIn("tickNow()", html_text)
        _assert_tips_fixed(self, html_text)
        # By Lane remains exactly one click away from the default view.
        self.assertIn('data-g="lane"', html_text)
        # CSS Grid children of .split must allow shrinking so .feed .subj
        # actually clips with ellipsis instead of expanding the right column.
        self.assertIn("minmax(0, 1.15fr) minmax(0, 0.85fr)", html_text)
        self.assertIn(".split > .card { min-width: 0; overflow: hidden; }",
                      html_text)


class TuftePaceAndPastGanttTest(unittest.TestCase):
    """+ / - / regression triad for WO-DASHBOARD-TUFTE-PAST-GANTT (INV-QUAL-007).

    Pure Tufte pace sparkline (unshaded gradient + end dot) and
    full-history completed DONE bars left of the soft-red Now line.
    """

    @staticmethod
    def _slice(sid, state="READY_PARALLEL", rc="M", est=30, dep="none"):
        return {"id": sid, "title": f"Slice {sid}", "state": state,
                "resource_class": rc, "est_min": est, "dep": dep}

    @staticmethod
    def _track(tid, deps=(), status="ACTIVE", priority="P1", slices=()):
        return {"id": tid, "title": f"Title {tid}",
                "short_title": tid[:12], "status": status,
                "engine_pct": 50, "prod_pct": 40,
                "evidence": "e", "blocker": "b",
                "depends_on": list(deps), "priority": priority,
                "missing_to_100": [dict(s) for s in slices]}

    @staticmethod
    def _past_record(anchor, minutes_ago, sid, tid, rc="M",
                     actual=12, est=15):
        done = anchor - datetime.timedelta(minutes=minutes_ago)
        return {"slice_id": sid, "track_id": tid,
                "resource_class": rc, "actual_min": actual,
                "est_min": est,
                "completed_at": done.isoformat()}

    def test_positive_tufte_pace_and_past_bars(self):
        ctx = _live_context()
        html = render.render_html(ctx)
        # 1. Pure Tufte pace: no shaded polygon, gradient stroke, end dot.
        # Scoped to the pace card: Lane 70+ intentionally renders gold
        # estimation-accuracy star polygons (and corner sparkles) on the
        # Gantt bars elsewhere on the page.
        pace_start = html.find("Commit Activity Over Time")
        pace_end = html.find('id="hm-tip"', pace_start)
        self.assertGreater(pace_start, -1)
        self.assertGreater(pace_end, pace_start)
        self.assertNotIn("<polygon", html[pace_start:pace_end])
        self.assertIn('class="est-star"', html)
        self.assertIn('<linearGradient id="hm-pace-fade"', html)
        self.assertIn('stop-opacity="0.32"', html)
        self.assertIn('stop-opacity="0.95"', html)
        self.assertIn('stroke="url(#hm-pace-fade)"', html)
        self.assertIn('stroke-width="1.35"', html)
        dot = re.search(
            r'<circle class="hm-trend-dot" cx="([\d.]+)" cy="([\d.]+)" r="2"',
            html)
        self.assertIsNotNone(dot)
        trend = re.search(
            r'<polyline class="hm-trend" points="([^"]+)"', html)
        self.assertIsNotNone(trend)
        pts = trend.group(1).split(" ")
        self.assertEqual(f"{dot.group(1)},{dot.group(2)}", pts[-1])
        # 2. Full-history past window: EVERY calibration record renders.
        gantt = ctx["gantt"]
        past = gantt.get("past_items", [])
        calib = json.loads(
            (REPO / "docs/reports/estimate-calibration.json")
            .read_text(encoding="utf-8"))["records"]
        self.assertTrue(past)
        # Calibration records plus the documented git-log fallback bars.
        self.assertGreaterEqual(len(past), len(calib))
        self.assertTrue({r["slice_id"] for r in calib}
                        <= {p["id"] for p in past})
        for p in past:
            if p["id"] not in {r["slice_id"] for r in calib}:
                # Either a git-log fallback bar or a finished
                # remote-queue job not yet ingested into calibration.
                self.assertTrue(
                    p.get("source") == "git-log-fallback"
                    or p.get("track_id") == "remote-queue-live",
                    f"undocumented extra past bar: {p.get('id')}")
        self.assertEqual(gantt.get("lookback_min"),
                         max(-p["start_min"] for p in past))
        for p in past:
            self.assertEqual(p["state"], "DONE")
            self.assertTrue(p["is_past"])
            self.assertIsInstance(p["actual_min"], int)
            self.assertIsInstance(p["est_min"], int)
            self.assertLess(p["start_min"], 0)
            self.assertLessEqual(p["end_min"], 0)
        # Past bars strictly left of Now, future bars at/right of Now.
        now_xs = [float(v) for v in re.findall(
            r'class="gantt-now"[^>]*data-x0="([\d.]+)"', html)]
        self.assertTrue(now_xs)
        done_xs = [float(v) for v in re.findall(
            r'class="gantt-bar gb-done" x="([\d.]+)"', html)]
        self.assertTrue(done_xs)
        for x in done_xs:
            self.assertLess(x, min(now_xs))
        future_xs = [float(v) for v in re.findall(
            r'class="gantt-bar (?:gb-p0|gb-p1|gb-p2)" '
            r'x="([\d.]+)"', html)]
        self.assertTrue(future_xs)
        for x in future_xs:
            self.assertGreaterEqual(x, min(now_xs))
        # Active IN_FLIGHT bars straddle Now (may start <= Now, end > Now).
        # ``_FLIGHT_SPAN_RE`` (not a bare ``width=``): rects carry
        # ``stroke-width`` and the bare alternative captures that instead.
        flight_spans = [(float(x), float(w))
                        for x, w in _FLIGHT_SPAN_RE.findall(html)]
        for x, w in flight_spans:
            self.assertGreater(x + w, min(now_xs))
        # Full-hour axis ticks only (day-qualified past one day of span),
        # past wash, DONE tooltips.
        axes = re.findall(r'class="gantt-axis"[^>]*>([^<]+)</text>', html)
        self.assertTrue(axes)
        for axis in axes:
            self.assertRegex(axis, r"^(\d{2}-\d{2} )?\d{2}:00$")
        self.assertIn('fill-opacity="0.45"', html)
        self.assertIn(".gb-done", html)
        self.assertRegex(html, r"DONE · actual \d+m \(est \d+m\)")
        # By Track waterfall still driven by future items (past-only first).
        future_tids = {i["track_id"] for i in gantt["items"]}
        past_only = sorted({p["track_id"] for p in past}
                           - future_tids)
        if past_only:
            labels = WaterfallAndMicroHeatmapTest._track_labels(html)
            keys = [label.split(" · ")[0] for label in labels]
            for tid in past_only:
                self.assertIn(tid, keys)
            self.assertLess(
                max(keys.index(tid) for tid in past_only),
                min(keys.index(tid) for tid in future_tids
                    if tid in keys))

    def test_positive_synthetic_past_bars_span_lane_and_lock(self):
        anchor = datetime.datetime(2026, 11, 27, 3, 0,
                                  tzinfo=datetime.timezone.utc)
        tracks = [self._track("t1", slices=[self._slice("f1", rc="M")])]
        records = [
            self._past_record(anchor, 30, "s-l1", "t1", rc="L",
                              actual=10, est=15),
            self._past_record(anchor, 200, "s-h1", "t1", rc="H",
                              actual=20, est=30),
            self._past_record(anchor, 400, "s-old", "t1", rc="M",
                              actual=10, est=15),
        ]
        gantt = render.compute_gantt_schedule(
            tracks, now=anchor, past_records=records)
        # Full history keeps even the 400m-ago entry; H pins to the lock.
        self.assertEqual(gantt["lookback_min"], 410)
        by = {p["id"]: p for p in gantt["past_items"]}
        self.assertEqual(set(by), {"s-l1", "s-h1", "s-old"})
        self.assertTrue(by["s-l1"]["lane"].startswith("Local-"))
        self.assertEqual(by["s-h1"]["lane"], "BuildLock-1")
        html = render.render_gantt_section(
            {"tracks": tracks, "gantt": gantt, "calibration": {}})
        self.assertIn('class="gantt-bar gb-done"', html)
        self.assertIn("DONE · actual 10m (est 15m)", html)
        # An explicit lookback keeps the legacy 6h window (s-old filtered).
        legacy = render.compute_gantt_schedule(
            tracks, now=anchor, past_records=records, lookback_min=360)
        self.assertEqual(legacy["lookback_min"], 360)
        self.assertEqual({p["id"] for p in legacy["past_items"]},
                         {"s-l1", "s-h1"})

    def test_negative_malformed_completed_at_fails_closed(self):
        anchor = datetime.datetime(2026, 11, 27, 3, 0,
                                  tzinfo=datetime.timezone.utc)
        tracks = [self._track("t1", slices=[self._slice("f1")])]
        bad_records = [
            {"slice_id": "b1", "track_id": "t1", "resource_class": "M",
             "actual_min": 10, "est_min": 15, "completed_at": None},
            {"slice_id": "b2", "track_id": "t1", "resource_class": "M",
             "actual_min": 10, "est_min": 15, "completed_at": ""},
            {"slice_id": "b3", "track_id": "t1", "resource_class": "M",
             "actual_min": 10, "est_min": 15,
             "completed_at": "not-a-date"},
            {"slice_id": "b4", "track_id": "t1", "resource_class": "M",
             "actual_min": 10, "est_min": 15,
             "completed_at": "2026-13-99T99:99"},
            {"slice_id": "b6", "track_id": "t1", "resource_class": "Q",
             "actual_min": 10, "est_min": 15,
             "completed_at": anchor.isoformat()},
            {"slice_id": "b7", "track_id": "t1", "resource_class": "M",
             "actual_min": 0, "est_min": 15,
             "completed_at": anchor.isoformat()},
            {"slice_id": "b8", "track_id": "t1", "resource_class": "M",
             "actual_min": 10, "est_min": 15,
             "completed_at": "2099-01-01T00:00:00+00:00"},
            {"slice_id": "b9", "track_id": "t1", "resource_class": "M",
             "actual_min": 10, "est_min": 15,
             "completed_at": "2099-01-01"},
            "not-a-dict",
            None,
        ]
        gantt = render.compute_gantt_schedule(
            tracks, now=anchor, past_records=bad_records)
        self.assertEqual(gantt["past_items"], [])
        self.assertEqual(gantt["lookback_min"], 0)
        empty = render.compute_gantt_schedule(
            tracks, now=anchor, past_records=None)
        self.assertEqual(empty["past_items"], [])
        self.assertEqual(empty["lookback_min"], 0)
        html = render.render_gantt_section(
            {"tracks": tracks, "gantt": empty, "calibration": {}})
        self.assertNotIn("gb-done", html)
        # An ancient numeric epoch is a valid timestamp, not malformed:
        # full history keeps it far left of Now.
        ancient = render.compute_gantt_schedule(
            tracks, now=anchor, past_records=[
                {"slice_id": "b5", "track_id": "t1",
                 "resource_class": "M", "actual_min": 10, "est_min": 15,
                 "completed_at": 123456}])
        self.assertEqual(len(ancient["past_items"]), 1)
        self.assertLess(ancient["past_items"][0]["start_min"], -360)
        self.assertLessEqual(ancient["past_items"][0]["end_min"], 0)

    def test_regression_js_budget_and_fixed_tooltips(self):
        self.assertLessEqual(len(render.JS.splitlines()), 80)
        ctx = _live_context()
        html = render.render_html(ctx)
        _assert_tips_fixed(self, html)
        self.assertEqual(render.render_html(ctx), html)


class FlightSpanRegexTriadTest(unittest.TestCase):
    """INV-QUAL-007 triad for the flight-bar straddle capture.

    Regression anchor: ``render_project_dashboard.py`` flight-bar rects
    carry ``stroke-width="1.4"`` (selection outline), so the old bare
    ``[^>]*width="..."`` capture greedily matched the stroke attribute
    (width 1.4 instead of 135.0) and failed the straddle assertion on a
    bar that truthfully straddles Now. ``_FLIGHT_SPAN_RE`` anchors on the
    standalone ``width`` attribute instead.
    """

    # Exact rect shape that failed ``test_positive_tufte_pace_and_past_bars``
    # (stackage-l0-core-71 flight bar, both Gantt views).
    FAILING_RECT = (
        '<rect class="gantt-bar gb-flight" x="5019.0" y="505.0" '
        'width="135.0" height="20" rx="4" '
        'stroke="var(--text-primary)" stroke-width="1.4" '
        'data-key="stackage-conformance/stackage-l0-core-71"/>')

    def test_regression_stroke_width_not_captured(self) -> None:
        spans = _FLIGHT_SPAN_RE.findall(self.FAILING_RECT)
        self.assertEqual([(5019.0, 135.0)],
                         [(float(x), float(w)) for x, w in spans])

    def test_positive_plain_rect_still_captured(self) -> None:
        plain = ('<rect class="gantt-bar gb-flight" x="10.0" y="5.0" '
                 'width="42.5" height="20"/>')
        self.assertEqual([('10.0', '42.5')], _FLIGHT_SPAN_RE.findall(plain))

    def test_negative_stroke_only_and_reordered_attrs(self) -> None:
        # No standalone ``width`` attribute: ``stroke-width`` alone must not
        # produce a phantom span.
        stroke_only = ('<rect class="gantt-bar gb-flight" x="1.0" y="2.0" '
                       'stroke-width="1.4"/>')
        self.assertEqual([], _FLIGHT_SPAN_RE.findall(stroke_only))
        # ``stroke-width`` ahead of ``width``: geometry still wins
        # regardless of attribute order.
        reordered = ('<rect class="gantt-bar gb-flight" x="5019.0" '
                     'stroke-width="1.4" width="135.0" y="505.0"/>')
        self.assertEqual([('5019.0', '135.0')],
                         _FLIGHT_SPAN_RE.findall(reordered))


class FullHistoryGanttLane45Test(unittest.TestCase):
    """+ / - / regression triad for Lane 45 Part 1 (INV-QUAL-007).

    Full-history Gantt: every calibration record renders left of Now,
    DONE/UNSTARTED tracks stay visible, ISOLATED stays out of the delivery
    schedule, the viewport auto-scrolls to Now, ticks never collide, and
    the SVG stays within ~8000px.
    """

    @staticmethod
    def _slice(sid, state="READY_PARALLEL", rc="M", est=30, dep="none"):
        return {"id": sid, "title": f"Slice {sid}", "state": state,
                "resource_class": rc, "est_min": est, "dep": dep}

    @staticmethod
    def _track(tid, deps=(), status="ACTIVE", priority="P1", slices=()):
        return {"id": tid, "title": f"Title {tid}",
                "short_title": tid[:12], "status": status,
                "engine_pct": 50, "prod_pct": 40,
                "evidence": "e", "blocker": "b",
                "depends_on": list(deps), "priority": priority,
                "missing_to_100": [dict(s) for s in slices]}

    def test_positive_every_record_renders_left_of_now(self):
        ctx = _live_context()
        gantt = ctx["gantt"]
        calib = json.loads(
            (REPO / "docs/reports/estimate-calibration.json")
            .read_text(encoding="utf-8"))["records"]
        by = {p["id"]: p for p in gantt.get("past_items", [])}
        # Every calibration record renders; the documented git-log
        # fallback bars (source git-log-fallback, capped at 40) close
        # the trailing gap after the latest calibrated completed_at.
        self.assertTrue({r["slice_id"] for r in calib} <= set(by))
        extras = [p for pid, p in by.items()
                  if pid not in {r["slice_id"] for r in calib}]
        self.assertTrue(extras)
        # Two documented extra kinds: git-log fallback bars (capped at
        # 40) and finished remote-queue jobs not yet ingested into the
        # calibration file. Anything else is an undocumented past bar.
        gitlog = [p for p in extras
                  if p.get("source") == "git-log-fallback"]
        live = [p for p in extras
                if p.get("track_id") == "remote-queue-live"]
        self.assertEqual(len(gitlog) + len(live), len(extras))
        self.assertLessEqual(len(gitlog), 40)
        for p in gitlog:
            self.assertTrue(p["id"].startswith("gitlog-"))
        for p in live:
            self.assertEqual(p["state"], "DONE")
            self.assertTrue(p["is_past"])
            self.assertLess(p["start_min"], 0)
            self.assertLessEqual(p["end_min"], 0)
        # Date-only stamps pack chronologically (file order) on their day.
        # All live records currently carry full timestamps, so this pins
        # that shape and keeps the packing check for any date-only rows.
        dated = [r for r in calib if "T" not in r["completed_at"]]
        if dated:
            ends = [by[r["slice_id"]]["end_min"] for r in dated]
            self.assertEqual(ends, sorted(ends))
            self.assertTrue(all(e <= 0 for e in ends))
        else:
            self.assertTrue(all("T" in r["completed_at"] for r in calib))
        # Both views carry every DONE bar left of the Now line.
        html = render.render_html(ctx)
        self.assertEqual(html.count('class="gantt-bar gb-done"'),
                         2 * len(by))
        now_xs = [float(v) for v in re.findall(
            r'class="gantt-now"[^>]*data-x0="([\d.]+)"', html)]
        self.assertTrue(now_xs)
        done_xs = [float(v) for v in re.findall(
            r'class="gantt-bar gb-done" x="([\d.]+)"', html)]
        self.assertEqual(len(done_xs), 2 * len(by))
        for x in done_xs:
            self.assertLess(x, min(now_xs))

    def test_positive_tracks_viewport_ticks_and_width(self):
        ctx = _live_context()
        html = render.render_html(ctx)
        gantt = ctx["gantt"]
        # DONE tracks with past bars head the By Track waterfall.
        labels = WaterfallAndMicroHeatmapTest._track_labels(html)
        self.assertIn("pure-th", labels)
        # release-distribution still schedules behind its upstreams: every
        # DEP_GATED slice inherits the track-level barrier (Note [Gantt
        # honest dependencies]), while its READY_PARALLEL dep=none head
        # honestly runs from t=0 in parallel with the upstreams -- so the
        # barrier is pinned on the gated tail, not on min(rel start).
        rel = [i for i in gantt["items"]
               if i["track_id"] == "release-distribution"]
        self.assertTrue(rel)
        up = [i for i in gantt["items"] if i["track_id"] in (
            "stackage-conformance", "flagship-apps", "qual-consolidation")]
        self.assertTrue(up)
        rel_gated = [i for i in rel if i["state"] == "DEP_GATED"]
        rel_par = [i for i in rel if i["state"] == "READY_PARALLEL"]
        self.assertTrue(rel_gated)
        self.assertTrue(rel_par)
        self.assertGreaterEqual(
            min(i["start_min"] for i in rel_gated),
            max(i["end_min"] for i in up))
        # ISOLATED tracks stay out of the delivery schedule.
        iso = [t for t in ctx["tracks"]
               if t["id"] == "dependent-haskell"]
        self.assertEqual(len(iso), 1)
        self.assertEqual(iso[0]["status"], "ISOLATED")
        self.assertNotIn('data-tr="dependent-haskell"', html)
        # Scrollable viewport auto-scrolls Now ~50% from the left edge
        # (recentered from 25% so the past window stays visible; the
        # StartedAt triad pins the same 0.5 factor on the JS side).
        self.assertIn('class="hm-grid-wrap gantt-scroll"', html)
        self.assertIn("DOMContentLoaded", render.JS)
        self.assertIn(".gantt-scroll", render.JS)
        self.assertIn("clientWidth*0.5", render.JS)
        self.assertNotIn("clientWidth*0.25", render.JS)
        self.assertLessEqual(len(render.JS.splitlines()), 80)
        # Every SVG stays within ~8000px with collision-free ticks.
        for view in ("gantt-lane", "gantt-track"):
            seg = html.split(f'id="{view}"')[1]
            seg = seg.split('class="gantt-timeline-svg"')[1].split(
                "</svg>")[0]
            width = int(re.search(r"min-width:(\d+)px", seg).group(1))
            self.assertLessEqual(width, 8000)
            xs = sorted(float(x) for x in re.findall(
                r'<text class="gantt-axis" x="([\d.]+)"', seg))
            self.assertTrue(xs)
            for left, right in zip(xs, xs[1:]):
                self.assertGreaterEqual(right - left, 20.0)

    def test_negative_isolated_future_and_bad_rows_stay_out(self):
        anchor = datetime.datetime(2026, 11, 27, 3, 0,
                                  tzinfo=datetime.timezone.utc)
        iso = self._track("iso-x", status="ISOLATED",
                          slices=[self._slice("q1")])
        act = self._track("t1", slices=[self._slice("f1")])
        # ISOLATED future slices never enter the delivery schedule ...
        sched = render.compute_gantt_schedule(
            [iso, act], now=anchor, past_records=None)
        self.assertEqual({i["track_id"] for i in sched["items"]}, {"t1"})
        # ... unless they own completed records, which render as past bars.
        rec = {"slice_id": "done-q", "track_id": "iso-x",
               "resource_class": "L", "actual_min": 8, "est_min": 10,
               "completed_at": (anchor - datetime.timedelta(minutes=20))
               .isoformat()}
        with_past = render.compute_gantt_schedule(
            [iso, act], now=anchor, past_records=[rec])
        self.assertEqual({p["track_id"] for p in with_past["past_items"]},
                         {"iso-x"})
        self.assertEqual({i["track_id"] for i in with_past["items"]},
                         {"t1"})
        # Zero/negative estimates, unknown classes, missing ids fail closed.
        bad = [
            {"slice_id": "z1", "track_id": "t1", "resource_class": "M",
             "actual_min": 0, "est_min": 10,
             "completed_at": anchor.isoformat()},
            {"slice_id": "z2", "track_id": "t1", "resource_class": "M",
             "actual_min": 5, "est_min": -5,
             "completed_at": anchor.isoformat()},
            {"slice_id": "z3", "track_id": "t1", "resource_class": "Q",
             "actual_min": 5, "est_min": 10,
             "completed_at": anchor.isoformat()},
            {"track_id": "t1", "resource_class": "M",
             "actual_min": 5, "est_min": 10,
             "completed_at": anchor.isoformat()},
        ]
        skipped = render.compute_gantt_schedule(
            [act], now=anchor, past_records=bad)
        self.assertEqual(skipped["past_items"], [])
        self.assertEqual(skipped["lookback_min"], 0)

    def test_regression_check_audit_determinism_and_links(self):
        self.assertEqual(
            render.main(["--repo-root", str(REPO), "--check",
                         "--audit-breakdown"]), 0)
        ctx = _live_context()
        html = render.render_html(ctx)
        self.assertEqual(render.render_html(ctx), html)
        self.assertIn('href="estimation-dashboard.html"', html)
        self.assertIn("Open estimation model", html)


class GanttZeroOverlapAndArrowsTest(unittest.TestCase):
    """+ / - / regression triad for WO-DASHBOARD-GANTT-SUBROWS (INV-QUAL-007).

    Greedy sub-row packing guarantees zero overlapping bars (past and
    future) in By Track and By Lane, and dependency connectors are clean
    forward-only arrows anchored to packed sub-row centers.
    """

    @staticmethod
    def _slice(sid, state="READY_PARALLEL", rc="M", est=30, dep="none"):
        return {"id": sid, "title": f"Slice {sid}", "state": state,
                "resource_class": rc, "est_min": est, "dep": dep}

    @staticmethod
    def _track(tid, deps=(), status="ACTIVE", priority="P1", slices=()):
        return {"id": tid, "title": f"Title {tid}",
                "short_title": tid[:12], "status": status,
                "engine_pct": 50, "prod_pct": 40,
                "evidence": "e", "blocker": "b",
                "depends_on": list(deps), "priority": priority,
                "missing_to_100": [dict(s) for s in slices]}

    @staticmethod
    def _past_record(anchor, minutes_ago, sid, tid, rc="M",
                     actual=12, est=15):
        done = anchor - datetime.timedelta(minutes=minutes_ago)
        return {"slice_id": sid, "track_id": tid,
                "resource_class": rc, "actual_min": actual,
                "est_min": est,
                "completed_at": done.isoformat()}

    @classmethod
    def _view_seg(cls, html_text, view):
        # Lane 70: each Gantt view holds two aligned SVGs (pinned
        # ``.gantt-labels-svg`` + zoomable ``.gantt-timeline-svg``), so the
        # segment must span both panes up to the next view boundary.
        seg = html_text.split(f'id="{view}"')[1]
        cut = len(seg)
        for marker in ('id="gantt-lane"', 'id="gantt-track"',
                       'id="gantt-tip"'):
            i = seg.find(marker)
            if 0 <= i < cut:
                cut = i
        return seg[:cut]

    @classmethod
    def _view_bars(cls, html_text, view):
        seg = cls._view_seg(html_text, view)
        return [(float(x), float(y), float(w)) for x, y, w in re.findall(
            r'<rect class="gantt-bar [^"]*" x="([\d.]+)" y="([\d.]+)" '
            r'width="([\d.]+)"', seg)]

    @classmethod
    def _view_deps(cls, html_text, view):
        seg = cls._view_seg(html_text, view)
        return re.findall(r'<path class="gantt-dep" d="([^"]+)"', seg)

    @classmethod
    def _assert_zero_overlap(cls, testcase, bars):
        by_y: dict[float, list[tuple[float, float]]] = {}
        for x, y, w in bars:
            by_y.setdefault(y, []).append((x, w))
        for y, spans in by_y.items():
            spans.sort()
            for (x0, w0), (x1, _w1) in zip(spans, spans[1:]):
                testcase.assertGreaterEqual(
                    x1, x0 + w0 - 1e-6,
                    f"overlapping bars share y={y}: "
                    f"[{x0}, {x0 + w0}] vs x={x1}")

    @classmethod
    def _assert_clean_arrows(cls, testcase, bars, deps):
        centers = {round(y + render._GANTT_BAR_H / 2.0, 1) for _x, y, _w in bars}
        lefts = {round(x, 1) for x, _y, _w in bars}
        rights = {round(x + w, 1) for x, _y, w in bars}
        testcase.assertLessEqual(len(deps), 16)
        for d in deps:
            nums = [float(v) for v in re.findall(r"-?[\d.]+", d)]
            x0, y0, x1, y1 = nums[0], nums[1], nums[-2], nums[-1]
            testcase.assertGreaterEqual(
                x1, x0 - 1.0, f"backward connector: {d}")
            testcase.assertIn(round(y0, 1), centers,
                              f"connector start y has no bar: {d}")
            testcase.assertIn(round(y1, 1), centers,
                              f"connector end y has no bar: {d}")
            # Bar edges round (x + w) while connector paths round x: a
            # 0.1px rounding flake is not a misalignment, so compare
            # within 0.15px (a real detachment is off by lane widths).
            testcase.assertTrue(
                any(abs(rx - x0) <= 0.15 for rx in rights),
                f"connector start x is no bar edge: {d}")
            testcase.assertTrue(
                any(abs(lx - x1) <= 0.15 for lx in lefts),
                f"connector end x is no bar edge: {d}")
            if abs(y1 - y0) < 2.0:
                testcase.assertEqual(
                    d.count("L"), 1,
                    f"same-row connector must be straight: {d}")
            elif x1 - x0 < 12.0:
                testcase.assertEqual(
                    d.count("L"), 5, f"tight S-bend must have 5 segments: {d}")
                testcase.assertIn(f"L{x0 + 8.0:.1f},{y0:.1f}", d,
                                  f"S-bend must exit right: {d}")
                testcase.assertIn(f"L{x1 - 8.0:.1f},{y1:.1f}", d,
                                  f"S-bend must enter left-to-right: {d}")
            else:
                testcase.assertEqual(
                    d.count("L"), 3, f"elbow must have 3 segments: {d}")
                mid = x0 + min(12.0, (x1 - x0) / 2.0)
                testcase.assertIn(f"L{mid:.1f},{y0:.1f}", d,
                                  f"elbow must hug the predecessor bar: {d}")

    def test_positive_live_dashboard_zero_overlap_and_clean_arrows(self):
        html_text = render.render_html(_live_context())
        for view in ("gantt-lane", "gantt-track"):
            bars = self._view_bars(html_text, view)
            self.assertTrue(bars, f"no bars in {view}")
            self._assert_zero_overlap(self, bars)
        track_deps = self._view_deps(html_text, "gantt-track")
        self.assertTrue(track_deps)
        self._assert_clean_arrows(
            self, self._view_bars(html_text, "gantt-track"), track_deps)
        # By Lane stays a clean connector-free overview.
        self.assertEqual(self._view_deps(html_text, "gantt-lane"), [])

    def test_positive_stress_fixture_past_and_future_share_no_row(self):
        anchor = datetime.datetime(2026, 11, 27, 3, 0,
                                  tzinfo=datetime.timezone.utc)
        future = [self._slice(f"f{i}", rc="M", est=60) for i in range(3)]
        tracks = [self._track("bulk", slices=future)]
        records = [self._past_record(anchor, 60 + 10 * i, f"p{i}", "bulk",
                                     rc="M", actual=60, est=60)
                   for i in range(4)]
        gantt = render.compute_gantt_schedule(
            tracks, now=anchor, past_records=records)
        self.assertEqual(len(gantt["past_items"]), 4)
        html_text = render.render_gantt_section(
            {"tracks": tracks, "gantt": gantt, "calibration": {}})
        for view in ("gantt-lane", "gantt-track"):
            bars = self._view_bars(html_text, view)
            # 3 concurrent future + 4 concurrent past bars in one group.
            self.assertEqual(len(bars), 7, view)
            self._assert_zero_overlap(self, bars)
            ys = {y for _x, y, _w in bars}
            self.assertGreaterEqual(len(ys), 4, view)
        self._assert_clean_arrows(
            self, self._view_bars(html_text, "gantt-track"),
            self._view_deps(html_text, "gantt-track"))

    def test_negative_empty_and_single_bar_tracks_render_cleanly(self):
        lone = self._track("solo", slices=[self._slice("only")])
        ctx = _live_context()
        ctx["tracks"] = [lone]
        ctx["gantt"] = render.compute_gantt_schedule(ctx["tracks"])
        solo_html = render.render_gantt_section(ctx)
        solo_bars = self._view_bars(solo_html, "gantt-track")
        self.assertEqual(len(solo_bars), 1)
        self._assert_zero_overlap(self, solo_bars)
        self.assertEqual(self._view_deps(solo_html, "gantt-track"), [])
        done = self._track("old", status="DONE",
                           slices=[self._slice("d1")])
        ctx["tracks"] = [done]
        ctx["gantt"] = render.compute_gantt_schedule(ctx["tracks"])
        empty_html = render.render_gantt_section(ctx)
        self.assertNotIn("gantt-track", empty_html)
        self.assertNotIn('class="gantt-dep"', empty_html)
        self.assertIn("No remaining slices", empty_html)
        problems = render.check_outputs(
            empty_html, render.render_md(ctx), render.render_snapshot(ctx))
        self.assertEqual(problems, [])

    def test_regression_js_budget_fullhour_ticks_and_live_now(self):
        self.assertLessEqual(len(render.JS.splitlines()), 80)
        html_text = render.render_html(_live_context())
        axes = re.findall(r'class="gantt-axis"[^>]*>([^<]+)</text>',
                          html_text)
        self.assertTrue(axes)
        for axis in axes:
            self.assertRegex(axis, r"^(\d{2}-\d{2} )?\d{2}:00$")
        self.assertIn('class="gantt-now"', html_text)
        self.assertIn('class="gantt-now-dot"', html_text)
        self.assertIn("stroke=\"#ef4444\"", html_text)
        self.assertIn("function tickNow()", render.JS)
        self.assertIn("setInterval(tickNow,15000)", render.JS)
        self.assertIn("tickNow()", html_text)
        _assert_tips_fixed(self, html_text)


class GanttInteractiveUxV2Test(unittest.TestCase):
    """+ / - / regression triad for WO-GANTT-INTERACTIVE-UX-V2 (INV-QUAL-007)."""

    ANCHOR = 1800000000

    @staticmethod
    def _bar(sid, tid="t1", title=None, state="READY_PARALLEL",
             st=0, en=60, deps=(), unblocks=()):
        return {"id": sid, "title": title or f"Slice {sid}",
                "track_id": tid, "priority": "P1", "state": state,
                "resource_class": "M", "est_min": en - st,
                "start_min": st, "end_min": en,
                "window": "+0h00 -> +1h00", "lane": "Local-1",
                "is_critical": False, "deps": list(deps),
                "unblocks": list(unblocks)}

    def _svg(self, items, prefix="tu"):
        for it in items:
            it["_row"] = "Local-1"
        return render._gantt_bars_svg(items, [("Local-1", "Local-1")],
                                      self.ANCHOR, prefix=prefix)

    def _labels(self, svg):
        return re.findall(
            r'<text class="gantt-bar-label"[^>]*'
            r'data-short-label="([^"]*)"[^>]*'
            r'data-full-title="([^"]*)"[^>]*>([^<]*)</text>', svg)

    def test_positive_labels_truncate_narrow_bars(self):
        long_title = "Implement the flux capacitor interface adapter"
        items = [self._bar("narrow", title=long_title, st=0, en=20),
                 self._bar("wide", title="Docs", st=0, en=200)]
        labels = dict((m[1], m) for m in self._labels(self._svg(items)))
        self.assertEqual(set(labels), {long_title, "Docs"})
        short, _full, inner = labels[long_title]
        self.assertTrue(inner.endswith("\u2026"), inner)
        self.assertLess(len(inner), len(long_title))
        self.assertEqual(short, inner)
        _s2, _f2, inner2 = labels["Docs"]
        self.assertEqual(inner2, "Docs")
        self.assertNotIn("\u2026", inner2)

    def test_positive_dep_highlight_attributes_and_tooltip(self):
        parent = self._bar("u1", tid="up", st=0, en=60)
        child = self._bar("w1", tid="ch", st=60, en=90,
                          state="DEP_GATED")
        items = [parent, child]
        deps, unblocks = render._gantt_dep_maps(
            items, {}, {"ch": ["up"]})
        self.assertEqual(deps, {"ch/w1": ["up/u1"]})
        self.assertEqual(unblocks, {"up/u1": ["ch/w1"]})
        parent["deps"] = deps.get("up/u1", [])
        parent["unblocks"] = unblocks.get("up/u1", [])
        child["deps"] = deps.get("ch/w1", [])
        child["unblocks"] = unblocks.get("ch/w1", [])
        svg = self._svg(items)
        self.assertIn('data-key="up/u1"', svg)
        self.assertIn('data-key="ch/w1"', svg)
        self.assertIn('data-deps="up/u1"', svg)
        self.assertIn('data-unblocks="ch/w1"', svg)
        for it in items:
            it["_row"] = it["track_id"]
        layout = render._gantt_pack_layout(
            items, [("up", "up"), ("ch", "ch")])
        paths = render._gantt_track_edge_paths(
            items, {}, {"ch": ["up"]}, layout["by_obj"])
        self.assertIn('data-from="up/u1"', paths)
        self.assertIn('data-to="ch/w1"', paths)
        self.assertIn("Depends on", render.JS)
        self.assertIn("Unblocks", render.JS)
        self.assertIn("accent-active", render.JS)

    def test_positive_in_flight_progress_bar_and_tick(self):
        items = [self._bar("hot", state="IN_FLIGHT", st=0, en=60)]
        svg = self._svg(items)
        match = re.search(
            r'<rect class="gantt-progress"[^>]*'
            r'data-start-epoch="(\d+)"[^>]*'
            r'data-end-epoch="(\d+)"[^>]*'
            r'data-full-w="([\d.]+)"', svg)
        self.assertIsNotNone(match)
        self.assertEqual(int(match.group(1)), self.ANCHOR)
        self.assertEqual(int(match.group(2)), self.ANCHOR + 3600)
        self.assertAlmostEqual(float(match.group(3)), 90.0)
        self.assertIn('height="2.5"', svg)
        self.assertIn('fill-opacity="0.88"', svg)
        self.assertIn("querySelectorAll('.gantt-progress')", render.JS)
        self.assertIn("startEpoch", render.JS)
        html = render.render_html(_live_context())
        self.assertIn('id="live-refresh"', html)
        self.assertIn("Auto-refresh", html)
        self.assertIn("gantt-live", render.JS)
        self.assertIn("location.reload()", render.JS)

    def test_negative_empty_deps_and_ultra_narrow_omit_cleanly(self):
        items = [self._bar("ok", title="Normal bar title", st=0, en=60),
                 self._bar("tiny", title="TinySliceZZZ", st=0, en=5),
                 self._bar("xss", title="XSS <img src=x onerror=alert(1)>",
                            st=0, en=200)]
        svg = self._svg(items)
        self.assertIn('data-deps=""', svg)
        self.assertIn('data-unblocks=""', svg)
        self.assertEqual(svg.count('class="gantt-bar-label"'), 2)
        self.assertNotIn("TinySliceZZZ</text>", svg)
        self.assertIn("&lt;img", svg)
        self.assertNotIn("<img", svg)
        problems = render.check_outputs(
            svg, render.render_md(_live_context()),
            render.render_snapshot(_live_context()))
        self.assertEqual(problems, [])

    def test_regression_check_audit_and_determinism(self):
        self.assertEqual(
            render.main(["--repo-root", str(REPO), "--check",
                         "--audit-breakdown"]), 0)
        self.assertLessEqual(len(render.JS.splitlines()), 80)
        ctx = _live_context()
        html = render.render_html(ctx)
        self.assertEqual(render.render_html(ctx), html)
        self.assertIn('id="gantt-tip"', html)
        self.assertIn('class="gantt-bar-label"', html)
        self.assertIn('data-full-title=', html)
        self.assertIn('class="gantt-progress"', html)


class OpenTodosSectionTest(unittest.TestCase):
    """+ / - / regression triad for WO-DASHBOARD-UNSTARTED-TODOS (INV-QUAL-007)."""

    def test_positive_open_todos_collected_and_rendered(self):
        ctx = _live_context()
        items = ctx["todo"]["open_items"]
        text = (REPO / "TODO.md").read_text(encoding="utf-8")
        expected_total = sum(
            1 for line in text.splitlines()
            if re.match(r"\s*[-*]\s+\[([ xX])\]", line))
        expected_open = sum(
            1 for line in text.splitlines()
            if re.match(r"[-*]\s+\[ \]", line))
        # done/total/pct accounting is 100% unchanged by open_items.
        self.assertEqual(ctx["todo"]["total"], expected_total)
        self.assertEqual(len(items), expected_open)
        self.assertGreater(len(items), 0)
        titles = [i["title"] for i in items]
        self.assertTrue(
            any("Additive-First GHC Customisations" in t for t in titles))
        self.assertTrue(
            any("Production-Grade Multi-Platform Distribution" in t
                for t in titles))
        for item in items:
            self.assertIn(item["status"],
                          ("IN PROGRESS", "ISOLATED", "BLOCKED", "UNSTARTED"))
            self.assertTrue(item["section"])
            self.assertTrue(item["title"])
            self.assertLessEqual(len(item["title"]), 143)
            self.assertNotIn("**", item["title"])
        html = render.render_html(ctx)
        md = render.render_md(ctx)
        snap = render.render_snapshot(ctx)
        self.assertIn("Open & Distant TODOs", html)
        self.assertIn(
            f"{len(items)} unchecked items in TODO.md", html)
        # Milestone combobox lane extended the caption with the milestone
        # source (HTML-escaped &amp;); the live-status claim stays pinned.
        self.assertIn("live status &amp; milestones from TODO.md", html)
        self.assertIn('<span class="pill slate">UNSTARTED</span>', html)
        self.assertIn("<code>MSTG 3.0</code>", html)
        self.assertIn("<em>Managed STG</em>", html)
        for sec in {i["section"] for i in items}:
            self.assertIn(render._md_inline_html(sec), html)
            self.assertIn(sec, md)
        self.assertIn("## Open & Distant TODOs (UNSTARTED)", md)
        self.assertIn("[UNSTARTED]", md)
        self.assertIn("open_items", snap["todo"])
        self.assertEqual(snap["todo"]["open_items"], items)
        self.assertTrue(
            all(i["status"] in ("IN PROGRESS", "ISOLATED", "BLOCKED", "UNSTARTED")
                for i in snap["todo"]["open_items"]))
        self.assertTrue(
            any(i["status"] == "UNSTARTED" for i in snap["todo"]["open_items"]))
        self.assertEqual(
            render.check_outputs(html, md, snap), [])

    def test_negative_missing_or_empty_todo_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            missing = render.collect_todo(repo)
            self.assertEqual(missing["open_items"], [])
            self.assertIsNone(missing["pct"])
            (repo / "TODO.md").write_text("", encoding="utf-8")
            empty = render.collect_todo(repo)
            self.assertEqual(empty["open_items"], [])
            self.assertIsNone(empty["pct"])
            ctx = _live_context()
            ctx["todo"] = missing
            html = render.render_html(ctx)
            md = render.render_md(ctx)
            snap = render.render_snapshot(ctx)
            self.assertIn("0 unchecked items in TODO.md", html)
            self.assertIn("Open & Distant TODOs", html)
            self.assertIn("## Open & Distant TODOs (UNSTARTED)", md)
            self.assertEqual(
                render.check_outputs(html, md, snap), [])

    def test_regression_js_budget_check_and_audit_pass(self):
        self.assertLessEqual(len(render.JS.splitlines()), 80)
        self.assertEqual(
            render.main(["--repo-root", str(REPO), "--check",
                         "--audit-breakdown"]), 0)


class StartedAtGanttTriadTest(unittest.TestCase):
    """+ / - / regression triad for Lane 48 exact `started_at` Gantt work
    (INV-QUAL-007).

    Past completed bars plot exact ``[started_at, completed_at]`` when
    the record carries ``started_at``; IN_FLIGHT bars with a known start
    (slice field or live ``muse`` ps elapsed) straddle the red Now line;
    the inline-JS lint gate fails --check on syntax errors.
    """

    @staticmethod
    def _slice(sid, state="READY_PARALLEL", rc="M", est=30, dep="none",
               started_at=None):
        s = {"id": sid, "title": f"Slice {sid}", "state": state,
             "resource_class": rc, "est_min": est, "dep": dep}
        if started_at is not None:
            s["started_at"] = started_at
        return s

    @staticmethod
    def _track(tid, deps=(), status="ACTIVE", priority="P1", slices=()):
        return {"id": tid, "title": f"Title {tid}",
                "short_title": tid[:12], "status": status,
                "engine_pct": 50, "prod_pct": 40,
                "evidence": "e", "blocker": "b",
                "depends_on": list(deps), "priority": priority,
                "missing_to_100": [dict(s) for s in slices]}

    def test_positive_record_started_at_explicit_and_auto(self):
        import subprocess
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp) / "calib.json"
            base = [sys.executable, str(SCRIPTS / "record_estimate_calibration.py"),
                    "--slice-id", "m1", "--track-id", "t1",
                    "--resource-class", "M", "--file", str(target)]
            run = lambda *extra: subprocess.run(
                base + list(extra), capture_output=True, text=True,
                timeout=30)
            # Explicit started_at persists verbatim.
            rc = run("--est-min", "45", "--actual-min", "24",
                     "--completed-at", "2026-11-27T12:00:00+09:00",
                     "--started-at", "2026-11-27T11:36:00+09:00")
            self.assertEqual(rc.returncode, 0, rc.stderr)
            row = json.loads(target.read_text(encoding="utf-8"))["records"][0]
            self.assertEqual(row["started_at"], "2026-11-27T11:36:00+09:00")
            # Omitted started_at auto-computes completed - actual.
            rc = run("--est-min", "45", "--actual-min", "30",
                     "--completed-at", "2026-11-27T13:00:00+09:00")
            self.assertEqual(rc.returncode, 0, rc.stderr)
            rows = {r["completed_at"]: r for r in
                    json.loads(target.read_text(encoding="utf-8"))["records"]}
            self.assertEqual(rows["2026-11-27T13:00:00+09:00"]["started_at"],
                             "2026-11-27T12:30:00+09:00")

    def test_positive_live_calibration_carries_started_at(self):
        data = json.loads((REPO / "docs/reports/estimate-calibration.json")
                          .read_text(encoding="utf-8"))
        # Floor, not an exact pin: auto-harvesters append records, so the
        # file only grows (217 at Batch 80, 272 now). Every record must
        # still carry a valid started_at <= completed_at.
        self.assertGreaterEqual(len(data["records"]), 217)
        self.assertTrue(data["records"])
        for rec in data["records"]:
            self.assertIn("started_at", rec)
            started = render._parse_started_epoch(rec["started_at"])
            completed = render._parse_completed_epoch(
                rec["completed_at"], 0)
            self.assertIsNotNone(started, rec["slice_id"])
            self.assertIsNotNone(completed, rec["slice_id"])
            self.assertLessEqual(started, completed)
            # No exact-equality with actual_min: the 45 backfilled records
            # synthesized started_at as completed - actual, but Batch 76+
            # harvesters record real wall-clock starts, which legitimately
            # differ by setup/teardown and minute-rounding. The auto-compute
            # contract (omitted started_at) is pinned on synthetic writes
            # above; past-bar rendering of both shapes is pinned below.

    def test_positive_past_bar_uses_exact_started_at(self):
        anchor = 1_800_000_000
        keep = anchor - 600
        recs = [
            {"slice_id": "exact", "track_id": "t", "resource_class": "M",
             "est_min": 30, "actual_min": 60,
             "completed_at": datetime.datetime.fromtimestamp(
                 keep, tz=datetime.timezone.utc).isoformat(),
             "started_at": datetime.datetime.fromtimestamp(
                 keep - 3600, tz=datetime.timezone.utc).isoformat()},
            {"slice_id": "fallback", "track_id": "t",
             "resource_class": "M", "est_min": 30, "actual_min": 60,
             "completed_at": datetime.datetime.fromtimestamp(
                 keep, tz=datetime.timezone.utc).isoformat(),
             "started_at": "not-a-timestamp"},
        ]
        bars = {b["id"]: b for b in
                render.collect_past_work_items(recs, anchor)}
        # Exact start wins: a full 60-minute bar, not the fallback width.
        self.assertEqual(bars["exact"]["end_min"], -10)
        self.assertEqual(bars["exact"]["start_min"], -70)
        # Malformed started_at falls back to [completed - actual, completed].
        self.assertEqual(bars["fallback"]["end_min"], -10)
        self.assertEqual(bars["fallback"]["start_min"], -70)

    def test_positive_in_flight_straddles_now(self):
        now = datetime.datetime.now(datetime.timezone.utc)
        anchor = now.replace(second=0, microsecond=0)
        started = (anchor - datetime.timedelta(minutes=90)).isoformat()
        tracks = [self._track("t1", slices=[
            self._slice("hot", state="IN_FLIGHT", est=30,
                        started_at=started),
            self._slice("ready", est=30)])]
        by = {i["id"]: i for i in
              render.compute_gantt_schedule(tracks, now=now)["items"]}
        self.assertLess(by["hot"]["start_min"], 0)
        self.assertGreaterEqual(by["hot"]["end_min"], 5)
        self.assertEqual((by["hot"]["start_min"], by["hot"]["end_min"]),
                         (-90, 5))
        # The ps-map path agrees when the slice field is absent.
        tracks2 = [self._track("t1", slices=[
            self._slice("hot", state="IN_FLIGHT", est=30)])]
        by2 = {i["id"]: i for i in
               render.compute_gantt_schedule(
                   tracks2, now=now,
                   live_started={"hot": int(anchor.timestamp()) - 3600})
               ["items"]}
        self.assertEqual((by2["hot"]["start_min"], by2["hot"]["end_min"]),
                         (-60, 5))
        # Rendered SVG keeps the bar: Now line at t=0 sits inside it.
        ctx = _live_context()
        ctx["tracks"] = tracks
        ctx["gantt"] = render.compute_gantt_schedule(tracks, now=now)
        section = render.render_gantt_section(ctx)
        self.assertIn('class="gantt-now"', section)

    def test_positive_js_lint_gate_clean_and_now_centered(self):
        ctx = _live_context()
        html_text = render.render_html(ctx)
        self.assertEqual(render.check_inline_js(html_text), [])
        # The red Now line stays centered at 50% of .gantt-scroll.
        self.assertIn("s.scrollLeft=Math.max(0,parseFloat(n.getAttribute('x1'))"
                      "-s.clientWidth*0.5)", render.JS.replace(" ", ""))
        self.assertIn("stroke=\"#ef4444\"", html_text)

    def test_negative_started_after_completed_fails_closed(self):
        import subprocess
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp) / "calib.json"
            rc = subprocess.run(
                [sys.executable, str(SCRIPTS / "record_estimate_calibration.py"),
                 "--slice-id", "m1", "--track-id", "t1",
                 "--resource-class", "M", "--est-min", "45",
                 "--actual-min", "24",
                 "--completed-at", "2026-11-27T12:00:00+09:00",
                 "--started-at", "2026-11-27T13:00:00+09:00",
                 "--file", str(target)],
                capture_output=True, text=True, timeout=30)
            self.assertNotEqual(rc.returncode, 0)
            # Malformed started_at is refused the same way.
            rc = subprocess.run(
                [sys.executable, str(SCRIPTS / "record_estimate_calibration.py"),
                 "--slice-id", "m1", "--track-id", "t1",
                 "--resource-class", "M", "--est-min", "45",
                 "--actual-min", "24",
                 "--completed-at", "2026-11-27T12:00:00+09:00",
                 "--started-at", "yesterday-ish",
                 "--file", str(target)],
                capture_output=True, text=True, timeout=30)
            self.assertNotEqual(rc.returncode, 0)

    def test_negative_broken_inline_js_fails_lint_gate(self):
        ctx = _live_context()
        html_text = render.render_html(ctx)
        broken = html_text.replace(
            "tickNow();setInterval(tickNow,15000);",
            "tickNow();setInterval(tickNow,15000);}", 1)
        self.assertNotEqual(broken, html_text)
        errs = render.check_inline_js(broken)
        self.assertTrue(any("JS syntax error" in e for e in errs), errs)

    def test_regression_date_only_fallback_and_determinism(self):
        # Date-only completed_at without started_at keeps the legacy
        # [completed - actual, completed] fallback and never invents time.
        now = datetime.datetime.now(datetime.timezone.utc)
        anchor = int(now.replace(second=0,
                                 microsecond=0).timestamp())
        day = datetime.datetime.fromtimestamp(
            anchor, tz=datetime.timezone.utc).strftime("%Y-%m-%d")
        recs = [{"slice_id": "d1", "track_id": "t", "resource_class": "M",
                 "est_min": 20, "actual_min": 15, "completed_at": day}]
        bars = render.collect_past_work_items(recs, anchor)
        self.assertEqual(len(bars), 1)
        self.assertEqual(bars[0]["end_min"] - bars[0]["start_min"], 15)
        # Bad live_started entries (future, junk) keep the schedule.
        tracks = [self._track("t1", slices=[
            self._slice("hot", state="IN_FLIGHT", est=30)])]
        plain = render.compute_gantt_schedule(tracks, now=now)
        for live in ({"hot": anchor + 3600}, {"hot": "junk"},
                     {"hot": True}, {"ghost": anchor - 60}, None, []):
            other = render.compute_gantt_schedule(
                tracks, now=now, live_started=live)
            self.assertEqual(
                [(i["id"], i["start_min"], i["end_min"])
                 for i in other["items"]],
                [(i["id"], i["start_min"], i["end_min"])
                 for i in plain["items"]])
        # Full-history past bars are deterministic.
        data = json.loads((REPO / "docs/reports/estimate-calibration.json")
                          .read_text(encoding="utf-8"))
        once = render.collect_past_work_items(data["records"], anchor)
        twice = render.collect_past_work_items(data["records"], anchor)
        self.assertEqual(once, twice)
        # Floor, not an exact pin: the file grows as harvesters append.
        self.assertGreaterEqual(len(once), 217)
        self.assertTrue(once)


class GanttPinchZoomTriadTest(unittest.TestCase):
    """+ / - / regression triad for LANE64-GANTT-PINCH-ZOOM (INV-QUAL-007).

    Pinch-to-zoom (macOS trackpad pinch / Ctrl+wheel) plus compact
    ``-`` / ``1.0x`` / ``+`` / ``Fit`` controls compress the Gantt
    timeline around the cursor without touching normal scrolling.
    """

    def test_positive_zoom_controls_and_pinch_handlers_render(self):
        html = render.render_html(_live_context())
        for token in ('id="ganttZoomOut"', 'id="ganttZoomIn"',
                      'id="ganttZoomFit"', 'id="ganttZoomLabel"',
                      'class="controls gantt-zoom"'):
            self.assertIn(token, html)
        for token in ("ganttZoomOut", "ganttZoomIn", "ganttZoomFit",
                      "ganttZoomLabel", "ganttZoom", "ctrlKey",
                      "gesturechange", "gesturestart", "passive:false",
                      "Math.exp(-e.deltaY*0.008)"):
            self.assertIn(token, render.JS, token)
        # Pinch path anchors around the pointer and leaves plain
        # two-finger scrolling alone.
        self.assertIn("if(!e.ctrlKey)return", render.JS)
        # The full rendered page (zoom handlers included) passes the
        # external node parser with zero syntax errors.
        self.assertEqual(render.check_inline_js(html), [])
        with tempfile.NamedTemporaryFile(
                "w", suffix=".js", encoding="utf-8",
                delete=False) as tf:
            tf.write(render.JS)
            tmp = tf.name
        try:
            proc = subprocess.run(
                ["node", "--check", tmp], capture_output=True, text=True,
                timeout=45)
        finally:
            try:
                Path(tmp).unlink()
            except OSError:
                pass
        self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_negative_clamp_bounds_and_zero_banned_tokens(self):
        # Clamp bounds are explicit literals: zoom can never collapse to
        # zero/negative width or blow up toward infinity.
        self.assertIn("0.25", render.JS)
        self.assertIn("8.0", render.JS)
        self.assertIn("Math.min", render.JS)
        self.assertIn("Math.max", render.JS)
        html = render.render_html(_live_context())
        zoom_css = re.search(
            r"\.gantt-zoom\s*\{[^}]*\}", html)
        self.assertIsNotNone(zoom_css)
        for token in ("linear-gradient", "radial-gradient",
                      "conic-gradient", "backdrop-filter"):
            self.assertNotIn(token, html)
        self.assertIsNone(render._EMOJI_RE.search(html))
        self.assertIsNone(render._EXTERNAL_TAG_RE.search(html))
        ctx = _live_context()
        self.assertEqual(
            render.check_outputs(html, render.render_md(ctx),
                                 render.render_snapshot(ctx)), [])

    def test_regression_gates_and_chrome_stay_green(self):
        self.assertEqual(
            render.main(["--repo-root", str(REPO), "--check",
                         "--audit-breakdown"]), 0)
        self.assertLessEqual(len(render.JS.splitlines()), 80)
        audit_spec = importlib.util.spec_from_file_location(
            "check_all_dashboards",
            SCRIPTS / "check_all_dashboards.py")
        audit_mod = importlib.util.module_from_spec(audit_spec)
        sys.modules["check_all_dashboards"] = audit_mod
        audit_spec.loader.exec_module(audit_mod)
        errors, _warnings = audit_mod.audit_repo(REPO)
        self.assertEqual(errors, [])
        suite = unittest.TestLoader().loadTestsFromName(
            "tests.foundation.test_dashboard_chrome_triad."
            "CockpitChromePositiveTest")
        self.assertGreater(suite.countTestCases(), 0)
        result = unittest.TextTestRunner(verbosity=0).run(suite)
        self.assertTrue(result.wasSuccessful())


if __name__ == "__main__":
    unittest.main()
