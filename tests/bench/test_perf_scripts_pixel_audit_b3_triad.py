# SPDX-License-Identifier: Apache-2.0
"""BATCH 137 performance slice triad (`perf/scripts-pixel-audit-b3`).

O(N) single-pass optimization of the pixel/audit/gate/queue Python
tooling under ``scripts/`` — dict/set lookups, precompiled regexes,
single-pass aggregation, deterministic sorting — with byte-identical
CLI/JSON outputs, zero behavior/threshold weakening, zero new flags.

Owned files: ``analyze_nofib_scaling.py``, ``analyze_pixel_clusters.py``,
``audit_hadrian_and_patch_surface.py``, ``audit_jar_fastpaths.py``,
``audit_perf_dashboard.py``, ``audit_token_burn.py``, ``bench_gate.py``,
``bench_run.py``, ``buildqueue.py``.

regression: exact previously-quadratic behaviors pinned — the parity
7-pass tallies (incl. ``expected_broken``/``unexpected_pass``/``not_run``
buckets), the cross-facet union count with ``NOT_RUN`` transitions, the
per-element ``set(closed)`` closed/open partition, the facet latest-run
tie order, the canonical ``bq-NNN``/``bq-auto-NNN`` id allocation
(incl. non-canonical ``bq-1``/``bq-000`` forms), the newest-25 completed
trim, ``format_job_line`` byte layout, marker/``--require``/tmux parsers,
and the frozen ``add_argument`` flag inventory (zero new flags).

positive (+): valid end-to-end runs — NoFib scaling JSON, pixel cluster
report + summary determinism, jar floor audit on an empty jar, token-burn
transcript rates, buildqueue enqueue/cancel/complete roundtrip, Hadrian
CLEAN audit, perf-dashboard audit counts — plus O(N) scaling guards (4x
input must stay well under a 2x-quadratic blowup).

negative (-): corrupt inputs fail closed deterministically — invalid
NoFib JSON, duplicate run ids, unknown compare facets, malformed
``--require`` specs, missing queue sections, duplicate job ids, Hadrian
invocation blockers, unparsable patches, missing perf history — with the
historical messages and exit codes.
"""
from __future__ import annotations

import fnmatch
import io
import json
import py_compile
import re
import subprocess
import sys
import tempfile
import time
import unittest
import zipfile
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import analyze_nofib_scaling as nofib_scaling
import analyze_pixel_clusters as pixel
import audit_hadrian_and_patch_surface as hadrian
import audit_jar_fastpaths as jarfp
import audit_perf_dashboard as dashboard
import audit_token_burn as tokenburn
import buildqueue as bq

OWNED_SOURCES = [
    SCRIPTS / "analyze_nofib_scaling.py",
    SCRIPTS / "analyze_pixel_clusters.py",
    SCRIPTS / "audit_hadrian_and_patch_surface.py",
    SCRIPTS / "audit_jar_fastpaths.py",
    SCRIPTS / "audit_perf_dashboard.py",
    SCRIPTS / "audit_token_burn.py",
    SCRIPTS / "bench_gate.py",
    SCRIPTS / "bench_run.py",
    SCRIPTS / "buildqueue.py",
]


def _add_argument_flags(source: str) -> set[str]:
    """Long flags declared via ``add_argument`` in a slice source."""
    return set(re.findall(r'add_argument\(\s*"([^"]+)"', source))


# Frozen flag inventory: zero new flags (INV-QUAL-006).
FROZEN_FLAGS = {
    "analyze_nofib_scaling.py": {
        "--fast", "--norm", "--slow", "--min-native-delta-ms",
        "--out-md", "--out-json",
    },
    "analyze_pixel_clusters.py": {
        "--store", "--catalog", "--no-catalog", "--closed-globs",
        "--compare-facets", "--by-error-sig", "--delta",
        "--json", "--markdown", "--summary", "--check",
    },
    "audit_hadrian_and_patch_surface.py": {"--root", "--check", "--report"},
    "audit_jar_fastpaths.py": {"--jar", "--json", "--require"},
    "audit_perf_dashboard.py": {
        "--history", "--audit-json", "--report-md", "--cadence-commits",
        "--check", "--write-report", "--dashboard-md",
        "--fail-on-critical", "--enforce-cadence",
    },
    "audit_token_burn.py": {"--json", "--tier2-pane"},
    "bench_gate.py": set(),
    "bench_run.py": {"--out", "--reps", "kind"},
    "buildqueue.py": {
        "--cmd", "--dry-run", "--dur", "--finished", "--host", "--id",
        "--json", "--preset", "--priority", "--queue-file", "--rc",
        "--remote-log", "--remotes-json", "--rule", "--runtime-file",
        "--timeout", "--title",
    },
}


def _synthetic_store(tmp: Path, n_tests: int = 60) -> Path:
    """Minimal valid pixel store: stock baseline + two facet runs."""
    outcomes_ok = {f"suite{i % 4}/t{i:04d}": "PASS" for i in range(n_tests)}
    latest = dict(outcomes_ok)
    for i in range(0, n_tests, 5):
        latest[f"suite{i % 4}/t{i:04d}"] = "FAIL"
    for i in range(1, n_tests, 7):
        latest[f"suite{i % 4}/t{i:04d}"] = "FAIL:COMPILE"
    store = {
        "schema": 1,
        "runs": [
            {"run_id": "stock-1", "commit": "c0" * 20,
             "timestamp": "2026-01-01T00:00:00Z",
             "target": "stock", "way": "normal", "outcomes": outcomes_ok},
            {"run_id": "jvm-1", "commit": "c1" * 20,
             "timestamp": "2026-01-02T00:00:00Z",
             "target": "temurin-jar", "way": "normal",
             "outcomes": outcomes_ok},
            {"run_id": "jvm-2", "commit": "c2" * 20,
             "timestamp": "2026-01-03T00:00:00Z",
             "target": "temurin-jar", "way": "normal", "outcomes": latest},
        ],
    }
    path = tmp / "testsuite-pixel-normal.json"
    path.write_text(json.dumps(store), encoding="utf-8")
    return path


def _synthetic_history(tmp: Path, n_cells: int = 8) -> Path:
    cells = {
        f"bench{i}": {
            "warm_ratio": 1.0 + 0.1 * i,
            "jvm_warm_ms": 100.0, "native_warm_ms": 100.0,
            "cold_ratio": 1.0, "jvm_cold_ms": 200.0,
            "native_cold_ms": 200.0,
        }
        for i in range(n_cells)
    }
    history = {
        "snapshots": [
            {"id": "wave-1", "commit": "d0" * 20,
             "timestamp": "2026-01-01T00:00:00Z", "cells": cells},
        ],
    }
    path = tmp / "perf-history.json"
    path.write_text(json.dumps(history), encoding="utf-8")
    return path


class ZeroNewFlagsTest(unittest.TestCase):
    def test_flag_inventory_frozen(self):
        for src in OWNED_SOURCES:
            with self.subTest(src=src.name):
                flags = _add_argument_flags(
                    src.read_text(encoding="utf-8"))
                self.assertEqual(flags, FROZEN_FLAGS[src.name],
                                 f"flag drift in {src.name}")

    def test_owned_sources_compile(self):
        for src in OWNED_SOURCES:
            with self.subTest(src=src.name):
                self.assertTrue(
                    py_compile.compile(str(src), doraise=True))


class NofibScalingRegressionTest(unittest.TestCase):
    def _maps(self):
        fast = {"a/x": {"native_ms": 100.0, "jvm_ms": 200.0,
                        "ratio": 2.0, "args": []}}
        norm = {"a/x": {"native_ms": 200.0, "jvm_ms": 300.0,
                        "ratio": 1.5, "args": []},
                "a/y": {"native_ms": 50.0, "jvm_ms": 100.0,
                        "ratio": 2.0, "args": []}}
        slow = {"a/x": {"native_ms": 400.0, "jvm_ms": 500.0,
                        "ratio": 1.25, "args": []}}
        return fast, norm, slow

    def test_union_sorted_and_marginal_exact(self):
        fast, norm, slow = self._maps()
        rows = nofib_scaling.compute_scaling_rows(
            fast, norm, slow, min_native_delta_ms=25.0)
        self.assertEqual([r["benchmark"] for r in rows], ["a/x", "a/y"])
        by_name = {r["benchmark"]: r for r in rows}
        # a/x: lo=fast, hi=slow -> d_nat=300, d_jvm=300 -> marginal 1.0
        self.assertAlmostEqual(by_name["a/x"]["marginal_ratio"], 1.0)
        self.assertAlmostEqual(
            by_name["a/x"]["amplification"],
            (500.0 / 200.0) / (400.0 / 100.0))
        # a/y: single map only -> no pair -> None metrics
        self.assertIsNone(by_name["a/y"]["marginal_ratio"])
        self.assertIsNone(by_name["a/y"]["amplification"])

    def test_clean_ms_refuses_bool_and_nonfinite(self):
        self.assertIsNone(nofib_scaling._clean_ms(True))
        self.assertIsNone(nofib_scaling._clean_ms(float("inf")))
        self.assertIsNone(nofib_scaling._clean_ms(float("nan")))
        self.assertIsNone(nofib_scaling._clean_ms("100"))
        self.assertEqual(nofib_scaling._clean_ms(100), 100.0)

    def test_cli_json_roundtrip_byte_identical(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            fast_p = tmp / "fast.json"
            norm_p = tmp / "norm.json"
            fast_p.write_text(json.dumps({"results": [
                {"benchmark": "x", "category": "a", "status": "ok",
                 "native_median_ms": 100, "jvm_median_ms": 200}]}),
                encoding="utf-8")
            norm_p.write_text(json.dumps({"results": [
                {"benchmark": "x", "category": "a", "status": "ok",
                 "native_median_ms": 200, "jvm_median_ms": 300}]}),
                encoding="utf-8")
            out1, out2 = tmp / "o1.json", tmp / "o2.json"
            from unittest import mock as _mock
            for out in (out1, out2):
                argv = ["analyze_nofib_scaling",
                        "--fast", str(fast_p), "--norm", str(norm_p),
                        "--out-json", str(out)]
                with _mock.patch.object(sys, "argv", argv):
                    with redirect_stdout(io.StringIO()):
                        rc = nofib_scaling.main()
                self.assertEqual(rc, 0)
            self.assertEqual(out1.read_bytes(), out2.read_bytes())

    def test_cli_refuses_empty_and_bad_json(self):
        from unittest import mock as _mock
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            with _mock.patch.object(
                    sys, "argv", ["analyze_nofib_scaling"]):
                with redirect_stderr(io.StringIO()):
                    self.assertEqual(nofib_scaling.main(), 2)
            bad = tmp / "bad.json"
            bad.write_text("{nope", encoding="utf-8")
            with _mock.patch.object(
                    sys, "argv", ["analyze_nofib_scaling",
                                  "--fast", str(bad)]):
                with redirect_stderr(io.StringIO()):
                    self.assertEqual(nofib_scaling.main(), 2)


class PixelParityRegressionTest(unittest.TestCase):
    def test_parity_single_pass_matches_naive_seven_pass(self):
        stock = {f"t{i:03d}": ("PASS" if i % 3 else "FAIL")
                 for i in range(90)}
        outcomes = {}
        for i, tid in enumerate(sorted(stock)):
            if stock[tid] != "PASS":
                outcomes[tid] = "FAIL"
            elif i % 7 == 0:
                outcomes[tid] = "EXPECTED_BROKEN"
            elif i % 7 == 1:
                outcomes[tid] = "UNEXPECTED_PASS"
            elif i % 7 == 2:
                outcomes[tid] = "BLOCKED"
            elif i % 7 == 3:
                outcomes[tid] = "SKIPPED"
            elif i % 7 == 4:
                outcomes[tid] = "FAIL:COMPILE"
            elif i % 7 == 5:
                continue  # not_run
            else:
                outcomes[tid] = "PASS"
        run = {"run_id": "r", "commit": "c", "timestamp": "t",
               "outcomes": outcomes}
        got = pixel.compute_parity(stock, [run])["runs"][0]["vs_stock"]
        stock_pass = {t for t, s in stock.items() if s == "PASS"}
        expect = {
            "matched_pass": sum(
                1 for t in stock_pass if outcomes.get(t) == "PASS"),
            "regressed_fail": sum(
                1 for t in stock_pass
                if outcomes.get(t) in pixel.REGRESSED),
            "blocked": sum(
                1 for t in stock_pass if outcomes.get(t) == "BLOCKED"),
            "skipped": sum(
                1 for t in stock_pass if outcomes.get(t) == "SKIPPED"),
            "expected_broken": sum(
                1 for t in stock_pass
                if outcomes.get(t) == "EXPECTED_BROKEN"),
            "unexpected_pass": sum(
                1 for t in stock_pass
                if outcomes.get(t) == "UNEXPECTED_PASS"),
            "not_run": sum(1 for t in stock_pass if t not in outcomes),
        }
        for key, value in expect.items():
            self.assertEqual(got[key], value, key)
        self.assertEqual(got["stock_pass"], len(stock_pass))
        self.assertEqual(sum(got[k] for k in expect), len(stock_pass))

    def test_closed_partition_matches_fnmatchcase(self):
        globs = ("suite0/*", "*/t0007", "suite9/t*")
        members = [f"suite{i % 3}/t{i:04d}" for i in range(40)]
        compiled = pixel._compile_closed_globs(globs)
        closed, open_members = pixel._split_closed_open(
            sorted(members), compiled)
        expect_closed = [t for t in sorted(members)
                         if any(fnmatch.fnmatchcase(t, p) for p in globs)]
        self.assertEqual(closed, expect_closed)
        closed_set = set(expect_closed)
        self.assertEqual(open_members,
                         [t for t in sorted(members) if t not in closed_set])
        closed2, open2 = pixel._split_closed_open(
            sorted(members), pixel._compile_closed_globs(()))
        self.assertEqual(closed2, [])
        self.assertEqual(open2, sorted(members))

    def test_cross_facet_union_once_with_missing_outcome(self):
        base = {"run_id": "b", "commit": "c", "timestamp": "t",
                "target": "x", "way": "w",
                "outcomes": {"t1": "PASS", "t2": "FAIL", "t3": "PASS"}}
        other = {"run_id": "o", "commit": "c", "timestamp": "t",
                 "target": "y", "way": "w",
                 "outcomes": {"t1": "FAIL", "t2": "PASS", "t4": "FAIL"}}
        got = pixel.compute_cross_facet(base, other)
        self.assertEqual(got["counts"]["compared"], 4)
        self.assertEqual(got["counts"]["diverged"], 4)
        self.assertEqual(got["pass_to_fail"], ["t1"])
        self.assertEqual(got["fail_to_pass"], ["t2"])
        trans = {(r["from"], r["to"]): r["count"]
                 for r in got["transitions"]}
        self.assertEqual(trans[("PASS", "FAIL")], 1)
        self.assertEqual(trans[("PASS", "NOT_RUN")], 1)
        self.assertEqual(trans[("NOT_RUN", "FAIL")], 1)

    def test_latest_facet_tie_order_and_unknown(self):
        runs = [
            {"run_id": "a", "commit": "c", "timestamp": "t",
             "target": "T", "way": "W", "outcomes": {"x": "PASS"}},
            {"run_id": "b", "commit": "c", "timestamp": "t",
             "target": "T", "way": "W", "outcomes": {"x": "FAIL"}},
        ]
        self.assertEqual(
            pixel.latest_run_for_facet(runs, "T", "W", "spec")["run_id"], "b")
        with self.assertRaises(pixel.StoreError):
            pixel.latest_run_for_facet(runs, "NOPE", "W", "spec")

    def test_next_seq_id_matches_legacy_scan(self):
        def legacy(existing, prefix):
            base = 1
            while f"{prefix}{base:03d}" in existing:
                base += 1
            return f"{prefix}{base:03d}"
        cases = [
            set(),
            {"bq-001", "bq-002", "bq-004"},
            {"bq-1", "bq-01", "bq-000", "bq-xyz"},
            {"bq-001", "bq-1", "bq-0001"},
            {f"bq-{i:03d}" for i in range(1, 60)},
            {"bq-1000", "bq-001"},
        ]
        for existing in cases:
            with self.subTest(existing=sorted(existing)[:4]):
                self.assertEqual(bq._next_seq_id(existing, "bq-"),
                                 legacy(existing, "bq-"))
                auto = {e.replace("bq-", "bq-auto-", 1)
                        if e.startswith("bq-") else e for e in existing}
                self.assertEqual(bq._next_seq_id(auto, "bq-auto-"),
                                 legacy(auto, "bq-auto-"))

    def test_format_job_line_byte_layout(self):
        line = bq.format_job_line(
            {"title": "demo", "id": "bq-001", "priority": "P1",
             "host": "any", "timeout_s": 3600, "cmd": "echo hi"})
        self.assertEqual(
            line, "- [ ] **demo** `[id:bq-001] [P1] [host:any] "
                  "[timeout:3600s] [cmd:echo hi]`\n")
        done = bq.format_job_line(
            {"title": "demo", "id": "bq-001", "priority": "P0",
             "host": "any", "timeout_s": 60, "preset": "p",
             "rule": "flagship-next-app", "rc": 0, "dur": "60s",
             "finished": "2026-01-01T00:00:00Z"},
            done=True)
        self.assertEqual(
            done, "- [x] **demo** `[id:bq-001] [P0] [host:any] "
                  "[timeout:60s] [preset:p] [rule:flagship-next-app] "
                  "[rc:0] [dur:60s] [finished:2026-01-01T00:00:00Z]`\n")

    def test_cli_report_deterministic_and_gated(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            store = _synthetic_store(tmp)
            out_a, out_b = tmp / "a.json", tmp / "b.json"
            args = ["--store", str(store), "--json", "",
                    "--by-error-sig", "--delta"]
            for out in (out_a, out_b):
                argv = list(args)
                argv[argv.index("--json") + 1] = str(out)
                with redirect_stdout(io.StringIO()):
                    self.assertEqual(pixel.main(argv), 0)
            self.assertEqual(out_a.read_bytes(), out_b.read_bytes())
            with redirect_stdout(io.StringIO()) as buf:
                self.assertEqual(
                    pixel.main(["--store", str(store), "--check"]), 0)
            self.assertIn("temurin-jar/normal", buf.getvalue())
            with redirect_stderr(io.StringIO()):
                self.assertEqual(pixel.main(
                    ["--store", str(store),
                     "--compare-facets", "nope/normal=x/normal"]), 2)

    def test_store_rejects_duplicate_run_id(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            store = _synthetic_store(tmp)
            raw = json.loads(store.read_text(encoding="utf-8"))
            raw["runs"].append(dict(raw["runs"][0]))
            store.write_text(json.dumps(raw), encoding="utf-8")
            with self.assertRaises(pixel.StoreError):
                pixel.load_store(store)
            with redirect_stderr(io.StringIO()):
                self.assertEqual(
                    pixel.main(["--store", str(store), "--check"]), 2)


class HadrianAuditTriadTest(unittest.TestCase):
    def _scope_root(self, tmp: Path) -> Path:
        root = tmp / "repo"
        (root / "scripts").mkdir(parents=True)
        (root / "docs" / "architecture").mkdir(parents=True)
        (root / "Makefile").write_text("# nothing\n", encoding="utf-8")
        return root

    def test_clean_tree_reports_clean(self):
        with tempfile.TemporaryDirectory() as td:
            root = self._scope_root(Path(td))
            (root / "scripts" / "ok.py").write_text(
                "print('hello')\n", encoding="utf-8")
            report = hadrian.build_report(root)
            self.assertEqual(report["summary"]["status"], "CLEAN")
            self.assertEqual(report["summary"]["blocking_findings"], 0)

    def test_invocation_blocks_but_narrative_does_not(self):
        with tempfile.TemporaryDirectory() as td:
            root = self._scope_root(Path(td))
            (root / "scripts" / "bad.py").write_text(
                "run('hadrian/build --help')\n", encoding="utf-8")
            (root / "docs" / "architecture" / "note.md").write_text(
                "# legacy Hadrian notes, never invoke\n", encoding="utf-8")
            report = hadrian.build_report(root)
            codes = [f["code"] for f in report["findings"]]
            self.assertIn("HADRIAN_INVOCATION", codes)
            self.assertIn("NARRATIVE_MENTION", codes)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            with redirect_stdout(io.StringIO()):
                with redirect_stderr(io.StringIO()):
                    self.assertEqual(
                        hadrian.main(["--root", str(root), "--check"]), 1)

    def test_unparsable_patch_blocks(self):
        with tempfile.TemporaryDirectory() as td:
            root = self._scope_root(Path(td))
            patches = root / "patches"
            patches.mkdir()
            (patches / "broken.patch").write_text(
                "this is not a diff\n", encoding="utf-8")
            report = hadrian.build_report(root)
            codes = [f["code"] for f in report["findings"]]
            self.assertIn("UNPARSED_PATCH", codes)
            self.assertEqual(report["summary"]["status"], "BLOCKED")


class JarFastpathTriadTest(unittest.TestCase):
    def _empty_jar(self, tmp: Path) -> Path:
        path = tmp / "empty.jar"
        with zipfile.ZipFile(path, "w") as zf:
            zf.writestr("META-INF/MANIFEST.MF",
                        "Manifest-Version: 1.0\n")
            zf.writestr("README.txt", "no classes\n")
        return path

    def test_empty_jar_report_shape_and_sorted(self):
        with tempfile.TemporaryDirectory() as td:
            report = jarfp.audit_jar(self._empty_jar(Path(td)))
            self.assertEqual(report["module_classes"], [])
            self.assertEqual(report["methods_direct"], [])
            for key, value in report.items():
                self.assertEqual(value, sorted(value), key)

    def test_require_floors_violation_and_malformed(self):
        report = {k: [] for k in (
            "module_classes", "methods_direct", "classes_with_direct")}
        violations = jarfp.check_floors(
            report, ["methods_direct>=1", "module_classes>=0"])
        self.assertEqual(len(violations), 1)
        self.assertIn("methods_direct", violations[0])
        with self.assertRaises(ValueError):
            jarfp.check_floors(report, ["methods_direct>>1"])
        with self.assertRaises(ValueError):
            jarfp.check_floors(report, ["nope>=1"])

    def test_cli_empty_jar_deterministic(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            jar = self._empty_jar(tmp)
            out1, out2 = io.StringIO(), io.StringIO()
            with redirect_stdout(out1):
                self.assertEqual(
                    jarfp.main(["--jar", str(jar), "--json"]), 0)
            with redirect_stdout(out2):
                self.assertEqual(
                    jarfp.main(["--jar", str(jar), "--json"]), 0)
            self.assertEqual(out1.getvalue(), out2.getvalue())
            with redirect_stdout(io.StringIO()):
                with redirect_stderr(io.StringIO()):
                    self.assertEqual(jarfp.main(
                        ["--jar", str(jar), "--require",
                         "methods_direct>=1"]), 2)


class DashboardAuditTriadTest(unittest.TestCase):
    def test_marker_scan_matches_naive_substring(self):
        snap = {"cells": {}, "note": "uses WasmGcLiveWasiEmitter plus "
                "ClrLiveKernels and plain text"}
        expect = sorted(m for m in dashboard.HAND_EMITTER_MARKERS
                        if m in json.dumps(snap, sort_keys=True,
                                           default=str))
        self.assertEqual(dashboard.snapshot_markers(snap), expect)
        self.assertEqual(dashboard.snapshot_markers({"cells": {}}), [])

    def test_live_detail_single_pass_counts(self):
        snap = {
            "cells": {
                "c1": {"clr_net10_warm_ratio": 1.5},
                "c2": {"llvm_phaseb_cold_ratio": 2.0},
                "c3": {"warm_ratio": 1.1},
            },
            "clr_net10_warm": {"geomean_ratio": 1.5},
        }
        detail = dashboard.live_nonjvm_detail(snap)
        self.assertEqual(detail["clr_net10"]["cells"], 1)
        self.assertEqual(detail["clr_net10"]["summaries"],
                         ["clr_net10_warm"])
        self.assertEqual(detail["llvm_phaseb"]["cells"], 1)
        self.assertNotIn("wasmgc_wasmtime47", detail)

    def test_audit_counts_and_determinism(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            history_p = _synthetic_history(tmp)
            history, errors = dashboard.load_history(history_p)
            self.assertEqual(errors, [])
            audit1 = dashboard.run_audit(
                history, None, "deadbeef" * 5, now="2026-01-02T00:00:00Z")
            audit2 = dashboard.run_audit(
                history, None, "deadbeef" * 5, now="2026-01-02T00:00:00Z")
            self.assertEqual(
                json.dumps(audit1, sort_keys=True),
                json.dumps(audit2, sort_keys=True))
            by_detector = audit1["anomaly_counts"]["by_detector"]
            # Only the 9 never-populated NoFib slots fire (INFO).
            self.assertEqual(audit1["anomaly_counts"]["total"], 9)
            self.assertEqual(by_detector.get("A6"), 9)

    def test_missing_history_fails_closed(self):
        history, errors = dashboard.load_history(
            Path("/nonexistent/perf-history.json"))
        self.assertEqual(history, {})
        self.assertTrue(errors)
        with redirect_stderr(io.StringIO()):
            self.assertEqual(
                dashboard.main(["--history", "/nonexistent/x.json"]), 1)


class TokenBurnTriadTest(unittest.TestCase):
    def _transcript(self, tmp: Path, now: float) -> Path:
        import datetime as _dt
        path = tmp / "transcript.jsonl"
        lines = ["not json\n"]
        for age_h, n in ((1.0, 4), (5.0, 6), (30.0, 10)):
            ts = _dt.datetime.fromtimestamp(
                now - age_h * 3600.0, tz=_dt.timezone.utc).isoformat()
            for _ in range(n):
                lines.append(json.dumps({
                    "type": "PLANNER_RESPONSE", "created_at": ts,
                    "tool_calls": [{"name": "invoke_subagent"}]})
                    + "\n")
        for age_h in (1.0, 3.0):
            ts = _dt.datetime.fromtimestamp(
                now - age_h * 3600.0, tz=_dt.timezone.utc).isoformat()
            lines.append(json.dumps(
                {"type": "OTHER", "created_at": ts}) + "\n")
        path.write_text("".join(lines), encoding="utf-8")
        return path

    def test_rates_and_subagent_count(self):
        import time as _time
        with tempfile.TemporaryDirectory() as td:
            now = _time.time()
            stats = tokenburn.audit_transcript(
                self._transcript(Path(td), now), now=now)
            self.assertTrue(stats["present"])
            self.assertEqual(stats["turns_2h"], 4)
            self.assertEqual(stats["turns_6h"], 10)
            self.assertEqual(stats["invoke_subagent_6h"], 10)
            self.assertEqual(stats["rate_2h"], 2.0)
            self.assertAlmostEqual(stats["rate_6h"], round(10 / 6.0, 1))

    def test_missing_transcript_is_absent(self):
        stats = tokenburn.audit_transcript(Path("/nonexistent/t.jsonl"))
        self.assertFalse(stats["present"])
        self.assertEqual(stats["turns_2h"], 0)

    def test_muse_ps_and_tmux_parsers(self):
        lines = [
            "  111 muse exec --model muse-spark-1.3 run\n",
            "  112 muse exec --model other-model run\n",
            "  113 muse exec --model muse-spark-1.3 --no-session-log run\n",
            "  114 timeout 30 muse exec --model muse-spark-1.3 run\n",
            "  115 unrelated process\n",
        ]
        got = tokenburn.audit_muse_ps_lines(lines)
        self.assertEqual(got["live_muse_count"], 3)
        self.assertEqual(len(got["wrong_model"]), 1)
        self.assertEqual(len(got["no_session_log"]), 1)
        tmux = tokenburn.audit_tmux_task_bar("jobs 2 task(s) run_slot1.sh")
        self.assertEqual(tmux["task_count"], 2)
        self.assertEqual(tmux["per_slot_scripts"], 1)
        self.assertEqual(tokenburn.audit_tmux_task_bar("idle")[
            "task_count"], 0)

    def test_evaluate_findings_thresholds(self):
        report = {
            "coordinators": {
                "tier2_hydrogen": {"invoke_subagent_6h": 1,
                                   "rate_2h": 99.0}},
            "muse": {"live_muse_count": 8, "wrong_model": ["x"],
                     "no_session_log": []},
            "tier2_tmux": {"task_count": 0, "per_slot_scripts": 0},
            "perf_freshness": {"latest_id": "w1", "age_hours": 99.0},
        }
        warns = tokenburn.evaluate_findings(report)
        self.assertTrue(any(w.startswith("DRIFT tier2_hydrogen") for w in warns))
        self.assertTrue(any("wrong_model" in w or "DRIFT muse" in w
                            for w in warns))
        self.assertTrue(any(w.startswith("STALE_PERF") for w in warns))


class BuildqueueRoundtripTest(unittest.TestCase):
    QUEUE_TEXT = (
        "# Queue\n\n## Queued\n\n"
        "- [ ] **alpha** `[id:bq-001] [P0] [host:any] [timeout:3600s] "
        "[cmd:echo alpha]`\n"
        "- [ ] **beta** `[id:bq-002] [P2] [host:any] [timeout:60s] "
        "[preset:stackage-next-shard]`\n"
        "\n## Standing Auto-Refill\n\n"
        "- [ ] **standing** `[id:sr-001] [P2] [host:any] [timeout:14400s] "
        "[cmd:echo s] [rule:flagship-next-app] [cooldown:1h]`\n"
        "\n## Completed (Recent)\n\n"
        "- [x] **old** `[id:bq-000] [P1] [host:any] [timeout:10s] "
        "[cmd:echo old] [rc:0] [dur:10s] "
        "[finished:2026-01-01T00:00:00Z]`\n")

    def _queue(self, tmp: Path) -> str:
        path = tmp / "BUILDQUEUE.md"
        path.write_text(self.QUEUE_TEXT, encoding="utf-8")
        return str(path)

    def test_validate_enqueue_cancel_complete(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            qp = self._queue(tmp)
            rt = str(tmp / "runtime.json")
            self.assertEqual(bq.validate_queue(qp), [])
            job = bq.enqueue("gamma", cmd="echo gamma",
                             queue_path=qp, runtime_path=rt)
            self.assertEqual(job["id"], "bq-003")
            with self.assertRaises(bq.QueueError):
                bq.enqueue("dupe", cmd="echo x", job_id="bq-001",
                           queue_path=qp, runtime_path=rt)
            removed = bq.cancel("bq-002", queue_path=qp, runtime_path=rt)
            self.assertEqual(removed["id"], "bq-002")
            done = bq.complete("bq-001", host="any", rc=0, dur="5s",
                               finished="2026-06-01T00:00:00Z",
                               queue_path=qp, runtime_path=rt)
            self.assertEqual(done["id"], "bq-001")
            self.assertEqual(bq.validate_queue(qp), [])
            state = bq.list_state(queue_path=qp, runtime_path=rt)
            self.assertEqual(
                {j["id"] for j in state["queued"]}, {"bq-003"})
            self.assertEqual(
                {j["id"] for j in state["completed"]}, {"bq-000", "bq-001"})

    def test_complete_trims_to_newest_25(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            completed = "".join(
                "- [x] **c%02d** `[id:bq-%03d] [P1] [host:any] "
                "[timeout:10s] [cmd:echo c] [rc:0] [dur:10s] "
                "[finished:2026-01-01T00:00:00Z]`\n" % (i, 100 + i)
                for i in range(25))
            qp = tmp / "BUILDQUEUE.md"
            qp.write_text(
                "# Q\n\n## Queued\n\n"
                "- [ ] **q** `[id:bq-001] [P0] [host:any] "
                "[timeout:60s] [cmd:echo q]`\n"
                "\n## Standing Auto-Refill\n\n"
                "## Completed (Recent)\n\n" + completed,
                encoding="utf-8")
            rt = str(tmp / "runtime.json")
            bq.complete("bq-001", host="any", rc=0, dur="1s",
                        finished="2026-06-01T00:00:00Z",
                        queue_path=str(qp), runtime_path=rt)
            parsed = bq.parse_queue_file(str(qp))
            self.assertEqual(len(parsed["completed"]), 25)
            ids = [cb["tags"]["id"] for cb in parsed["completed"]]
            self.assertNotIn("bq-100", ids)  # oldest evicted
            self.assertIn("bq-001", ids)  # newest kept

    def test_missing_section_fails_closed(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            qp = tmp / "BUILDQUEUE.md"
            qp.write_text("# Q\n\nno sections\n", encoding="utf-8")
            errors = bq.validate_queue(str(qp))
            self.assertTrue(any("## Queued" in e for e in errors))


class ScalingGuardTest(unittest.TestCase):
    def _time(self, fn, *args, **kwargs):
        start = time.perf_counter()
        fn(*args, **kwargs)
        return time.perf_counter() - start

    def test_parity_scales_linearly(self):
        def workload(n):
            stock = {f"t{i:06d}": "PASS" for i in range(n)}
            run = {"run_id": "r", "commit": "c", "timestamp": "t",
                   "outcomes": dict(stock)}
            return stock, [run]
        stock1, runs1 = workload(1000)
        self._time(pixel.compute_parity, stock1, runs1)  # warmup
        t1 = self._time(pixel.compute_parity, stock1, runs1)
        stock4, runs4 = workload(4000)
        t4 = self._time(pixel.compute_parity, stock4, runs4)
        self.assertLess(t4, max(0.5, t1 * 8.0))

    def test_dashboard_a3_scales_linearly(self):
        def snapshot(n):
            return {"cells": {
                f"bench{i}": {"warm_ratio": 1.0 + (i % 50),
                              "cold_ratio": 1.0,
                              "graalvm_warm_ratio": 1.0}
                for i in range(n)}}
        snap1 = snapshot(500)
        self._time(dashboard.detect_a3_laggards, snap1)
        t1 = self._time(dashboard.detect_a3_laggards, snap1)
        snap4 = snapshot(2000)
        t4 = self._time(dashboard.detect_a3_laggards, snap4)
        self.assertLess(t4, max(0.5, t1 * 8.0))

    def test_transcript_audit_scales_linearly(self):
        import datetime as _dt
        import time as _time
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            now = _time.time()
            ts = _dt.datetime.fromtimestamp(
                now - 3600.0, tz=_dt.timezone.utc).isoformat()
            line = json.dumps({"type": "PLANNER_RESPONSE",
                               "created_at": ts, "tool_calls": []}) + "\n"
            small, large = tmp / "s.jsonl", tmp / "l.jsonl"
            small.write_text(line * 500, encoding="utf-8")
            large.write_text(line * 2000, encoding="utf-8")
            self._time(tokenburn.audit_transcript, small, now=now)
            t1 = self._time(tokenburn.audit_transcript, small, now=now)
            t4 = self._time(tokenburn.audit_transcript, large, now=now)
            self.assertLess(t4, max(0.5, t1 * 8.0))

    def test_buildqueue_cooldown_index_scales_linearly(self):
        def parsed_with(n):
            queued = [{"title": f"j{i}", "done": False,
                       "tags": {"id": f"bq-{i:03d}", "rule": "perf-freshness",
                                "priority": "P1", "host": "any",
                                "timeout": "3600s", "cmd": "echo x"},
                       "lineno": i, "tag_errors": [], "indent": ""}
                      for i in range(n)]
            return {"queued": queued, "completed": [], "rules": []}
        p1 = parsed_with(500)
        self._time(bq._cooldown_index, p1, {})
        t1 = self._time(bq._cooldown_index, p1, {})
        p4 = parsed_with(2000)
        t4 = self._time(bq._cooldown_index, p4, {})
        self.assertLess(t4, max(0.5, t1 * 8.0))


if __name__ == "__main__":
    unittest.main()


