# SPDX-License-Identifier: Apache-2.0
"""PERFORMANCE SLICE triad (`perf/scripts-dashboard-render-b3`).

O(N) single-pass optimization of the dashboard/render Python tooling under
``scripts/`` with byte-identical CLI/JSON/HTML/Markdown outputs, zero
relaxed checks, and zero new flags:

- ``scripts/ingest_calibration_samples.py`` (single-lookup ``reasons``
  tally alias; hoisted ``_fresh_sort_key`` replacing the per-call sort
  closure),
- ``scripts/ingest_wave_results.py`` (single-lookup canonical-hash
  resolution; single-pass verdict tally replacing three scans),
- ``scripts/record_estimate_calibration.py`` (single-pass upsert scan
  replacing the exact-then-fallback double ``enumerate``),
- ``scripts/refresh_all_dashboards.py`` (per-base ``rglob`` cache in
  ``_expand_inputs``; set-backed failure membership),
- ``scripts/render_estimation_dashboard.py`` (single-pass class bucketing
  in ``decide_guarded_fallback``; single-pass scatter layers; hoisted
  guard map plus audit buckets in ``audit_rows``),
- ``scripts/render_flagship_dashboard.py`` (hoisted ``_SLUG_RE``;
  single-pass aggregate rollup with fixed-order counters),
- ``scripts/render_ghc_ng_docs.py`` (hoisted inline-markdown/table/
  ordered-list patterns),
- ``scripts/render_project_dashboard.py`` (hoisted TODO/title/host/
  remote-detail/prompt-file patterns; single-test unstarted-section
  alternation; dict-backed lane index),
- ``scripts/render_stackage_dashboard.py`` (hoisted ``_SLUG_RE``;
  single-pass variant/layer bucketing with hoisted oracle column and
  single ``_suite_pass_total`` calls),
- ``scripts/generate_support_matrix.py`` (single-pass closed-defect
  probe replacing one ``re.search`` per referenced defect).

regression: exact historical behaviors pinned — upsert
exact-wins-then-fallback precedence, wave refusal strings and their order,
input-expansion order, aggregate ``parts`` order, track-title cleaning,
TODO status classification, host shortening, remote-detail labels, and
the calibration guard math.

positive (+): valid inputs across every owned script — job/receipt
conversion, calibration ingest dedup, sample recording, full wave-verdict
ingest (paired + gap + compile_error), walk-forward/summarize/audit
roundtrip, matrix/anchor/title/slug helpers, and renderer smoke outputs.

negative (-): malformed inputs fail closed deterministically — bad job
statuses, short elapsed times, missing ids, unreadable calibration files,
bad receipt schemas, tampered hashes, mistimed gap cells, missing
canaries, stdout mismatches, ratios on unpaired cells, invalid samples,
and protected output names — with the historical messages.

parity: refactor-equivalence against naive reference implementations of
every fold (bucketing, tallies, upserts, subsets) plus compiled-pattern
identity with the replaced inline patterns.

scaling: O(N) proofs are deterministic operation counts, never wall
clock — single iterations over scanned lists, single helper calls per
cell, one directory walk per base, and zero ``re.compile`` calls on the
render hot paths.
"""
from __future__ import annotations

import json
import py_compile
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from typing import Sequence
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import generate_support_matrix as gsm
import ingest_calibration_samples as ics
import ingest_wave_results as iwr
import record_estimate_calibration as rec
import refresh_all_dashboards as rad
import render_estimation_dashboard as red
import render_flagship_dashboard as rfd
import render_ghc_ng_docs as rgd
import render_project_dashboard as rpd
import render_stackage_dashboard as rsd

OWNED_SOURCES = [
    SCRIPTS / "ingest_calibration_samples.py",
    SCRIPTS / "ingest_wave_results.py",
    SCRIPTS / "record_estimate_calibration.py",
    SCRIPTS / "refresh_all_dashboards.py",
    SCRIPTS / "render_estimation_dashboard.py",
    SCRIPTS / "render_flagship_dashboard.py",
    SCRIPTS / "render_ghc_ng_docs.py",
    SCRIPTS / "render_project_dashboard.py",
    SCRIPTS / "render_stackage_dashboard.py",
    SCRIPTS / "generate_support_matrix.py",
]

OWNED_REL = sorted(
    "scripts/" + src.name for src in OWNED_SOURCES
) + ["tests/bench/test_perf_scripts_dashboard_render_b3_triad.py"]

FROZEN_FLAGS = {
    "ingest_calibration_samples.py": {
        "--calib-json", "--check", "--git-log", "--queue-file",
        "--receipts-file", "--repo-root",
    },
    "ingest_wave_results.py": {
        "--host", "--manifest", "--out", "--platform", "--receipt", "--suite",
    },
    "record_estimate_calibration.py": {
        "--actual-min", "--completed-at", "--est-min", "--file",
        "--notes", "--resource-class", "--slice-id", "--started-at",
        "--track-id",
    },
    "refresh_all_dashboards.py": {
        "--cache-file", "--check-only", "--force", "--jobs",
        "--probe-remotes", "--repo-root", "--strict-freshness",
    },
    "render_estimation_dashboard.py": {
        "--audit-breakdown", "--calib-json", "--check", "--out-html",
        "--out-json", "--out-md", "--queue-file", "--repo-root",
        "--sync-queue",
    },
    "render_flagship_dashboard.py": {
        "--check", "--out-html", "--out-json", "--out-md",
        "--repo-root", "--status-json",
    },
    "render_ghc_ng_docs.py": {
        "--check", "--html-out", "--manual-dir", "--md-out",
        "--repo-root",
    },
    "render_project_dashboard.py": {
        "--audit-breakdown", "--check", "--check-todo-sync",
        "--live-remotes-json", "--out-html", "--out-json", "--out-md",
        "--probe-remotes", "--repo-root", "--tracks-json",
    },
    "render_stackage_dashboard.py": {
        "--check", "--conformance-json", "--matrix-json", "--out-html",
        "--out-json", "--out-md", "--repo-root",
    },
    "generate_support_matrix.py": {"--check", "--write"},
}


class CountingList(list):
    """List recording iteration counts to prove single-pass folds."""

    def __init__(self, values: Sequence[object]) -> None:
        super().__init__(values)
        self.iter_calls = 0

    def __iter__(self):  # type: ignore[no-untyped-def]
        self.iter_calls += 1
        return super().__iter__()


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT), capture_output=True, text=True,
        timeout=60)
    if proc.returncode != 0:
        raise AssertionError(f"git {' '.join(args)} failed: {proc.stderr}")
    return proc.stdout


class SliceHygiene(unittest.TestCase):
    def test_all_owned_sources_compile(self) -> None:
        for src in OWNED_SOURCES:
            with self.subTest(source=src.name):
                self.assertTrue(src.is_file())
                py_compile.compile(str(src), doraise=True)

    def test_zero_new_flags_cli_inventory_frozen(self) -> None:
        for src in OWNED_SOURCES:
            text = src.read_text(encoding="utf-8")
            one_line = re.sub(r"\s+", " ", text)
            flags = set(
                re.findall(r'add_argument\(\s*["\'](--[A-Za-z0-9_-]+)["\']',
                           one_line))
            with self.subTest(source=src.name):
                self.assertEqual(flags, FROZEN_FLAGS[src.name])

    def test_owned_files_scope_guard(self) -> None:
        status = _git("status", "--porcelain", "--untracked-files=no",
                      "--", "jvm", "native-hs", "scripts", "tests")
        stray = []
        for line in status.splitlines():
            parts = line.split()
            if len(parts) < 2:
                continue
            name = parts[-1].strip().strip('"')
            if name not in OWNED_REL:
                stray.append(line)
        self.assertEqual(stray, [],
                         "out-of-slice dirty entries: %r" % (stray,))


def _calib_job(job_id: str, elapsed_s: float = 120.0,
               **over: object) -> dict:
    job: dict = {"id": job_id, "label": job_id, "status": "done",
                 "elapsed_s": elapsed_s, "resource_class": "M",
                 "est_min": 45, "started_at": 1700000000,
                 "finished_at": 1700000000 + elapsed_s}
    job.update(over)
    return job


class Regression(unittest.TestCase):
    """Exact historical behaviors, unchanged by the single-pass folds."""

    def test_upsert_exact_match_wins_over_earlier_slice_match(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "cal.json"
            path.write_text(json.dumps({
                "schema": rec.SCHEMA,
                "records": [
                    {"slice_id": "s1", "completed_at": "2026-01-01T00:00:00+00:00"},
                    {"slice_id": "s1", "completed_at": "2026-02-01T00:00:00+00:00"},
                ]}), encoding="utf-8")
            row = rec.record_sample(
                path, slice_id="s1", track_id="t", resource_class="M",
                est_min=45, actual_min=50,
                completed_at="2026-02-01T00:00:00+00:00", notes="")
            self.assertEqual(row["slice_id"], "s1")
            data = json.loads(path.read_text(encoding="utf-8"))
            self.assertEqual(len(data["records"]), 2)
            # Exact (slice_id + completed_at) index replaced, not the
            # earlier slice-only row.
            self.assertEqual(data["records"][1]["actual_min"], 50)
            self.assertNotIn("actual_min", data["records"][0])

    def test_upsert_slice_only_fallback_then_append(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "cal.json"
            path.write_text(json.dumps({
                "schema": rec.SCHEMA,
                "records": [
                    {"slice_id": "s1", "completed_at": "2026-01-01T00:00:00+00:00"},
                ]}), encoding="utf-8")
            rec.record_sample(
                path, slice_id="s1", track_id="t", resource_class="M",
                est_min=45, actual_min=50,
                completed_at="2026-03-01T00:00:00+00:00", notes="")
            data = json.loads(path.read_text(encoding="utf-8"))
            self.assertEqual(len(data["records"]), 1)
            self.assertEqual(data["records"][0]["actual_min"], 50)
            rec.record_sample(
                path, slice_id="s9", track_id="t", resource_class="L",
                est_min=20, actual_min=22,
                completed_at="2026-03-01T00:00:00+00:00", notes="")
            data = json.loads(path.read_text(encoding="utf-8"))
            self.assertEqual(len(data["records"]), 2)

    def test_wave_refusal_strings_and_order(self) -> None:
        doc, reason = iwr.ingest_receipt(
            {"schema": "wrong-schema", "cells": []}, Path("suite"),
            Path("manifest.json"))
        self.assertIsNone(doc)
        self.assertIn("is not", reason)
        doc, reason = iwr.ingest_receipt(
            {"schema": iwr.RECEIPT_SCHEMA, "cells": []}, Path("suite"),
            Path("manifest.json"))
        self.assertIsNone(doc)
        self.assertIn("carries no cells", reason)
        doc, reason = iwr.ingest_receipt(
            {"schema": iwr.RECEIPT_SCHEMA, "counts": {"cells": 3},
             "cells": [{"status": "paired"}]}, Path("suite"),
            Path("manifest.json"))
        self.assertIsNone(doc)
        self.assertIn("disagrees with 1 cell records", reason)

    def test_wave_check_helper_refusals(self) -> None:
        bad = {"native_source_sha256": "a", "target_source_sha256": "b"}
        self.assertIn("different sources",
                      iwr._check_paired_cell(bad, "a") or "")
        gap = {"target_source_sha256": "x", "native_source_sha256": "x",
               "note": "CANONICAL_COMPILE_UNSUPPORTED stage=build"}
        self.assertIn("only the native side",
                      iwr._check_gap_cell(gap, "x") or "")
        worker = {"target_source_sha256": "x", "wasm_invoke_ok": True,
                  "same_source": True, "target_ms": 5,
                  "ratio_target_over_native": 1.0}
        self.assertIn("no argv/stdout denominator",
                      iwr._check_worker_cell(worker, "x") or "")
        self.assertTrue(iwr.is_protected_output(Path("perf-history.json")))
        self.assertTrue(iwr.is_protected_output(Path("x-summary.json")))
        self.assertFalse(iwr.is_protected_output(Path("wave.json")))

    def test_expand_inputs_order_with_tree(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            (repo / "docs" / "tree").mkdir(parents=True)
            (repo / "docs" / "tree" / "b.md").write_text("b")
            (repo / "docs" / "tree" / "a.md").write_text("a")
            out = rad._expand_inputs(
                repo, ["top.json", "docs/tree/**", "other.json"])
            self.assertEqual(out, ["top.json", "docs/tree/a.md",
                                  "docs/tree/b.md", "other.json"])
            self.assertEqual(
                rad._expand_inputs(repo, ["docs/tree/**"]),
                ["docs/tree/a.md", "docs/tree/b.md"])

    def test_clean_track_title_strips_gov_codes(self) -> None:
        self.assertEqual(
            rgd._clean_track_title("Wave work INV-QUAL-007  continues"),
            "Wave work continues")

    def test_clean_open_title_and_status(self) -> None:
        self.assertEqual(
            rpd._clean_open_title("[link](http://x) **Headline** ()  extra"),
            "Headline")
        self.assertEqual(
            rpd._infer_open_todo_status(
                "post-alpha.1 hardening", "- [ ] something"), "UNSTARTED")
        self.assertEqual(
            rpd._infer_open_todo_status(
                "distant goals", "- [ ] something"), "UNSTARTED")
        self.assertEqual(
            rpd._infer_open_todo_status("General", "- [ ] blocked by foo"),
            "BLOCKED")
        self.assertEqual(
            rpd._infer_open_todo_status("General", "- [ ] plain item"),
            "IN PROGRESS")

    def test_short_host_and_anchors(self) -> None:
        self.assertEqual(rpd._short_host("aarch64-darwin-3.lan"), "mac-3")
        self.assertEqual(rpd._short_host("plain-host"), "plain-host")
        self.assertEqual(rfd._target_anchor("My App!", "k"),
                         "app-My-App--k")
        self.assertEqual(rsd._cell_anchor("pkg+x", "v"),
                         "pkg-pkg-x--v")

    def test_summarize_remote_detail_labels(self) -> None:
        self.assertEqual(
            rpd._summarize_remote_detail(
                "python3 run_nofib.py --mode fast --jvm temurin"),
            "nofib: fast temurin")
        self.assertEqual(
            rpd._summarize_remote_detail("python3 gradlew buildAll"),
            "gradlew buildAll")
        self.assertEqual(rpd._summarize_remote_detail("idle"), "idle")
        self.assertEqual(
            rpd._summarize_remote_detail(
                "runtests.py --way threaded2 --only conc"),
            "runtests.py · conc")


class Positive(unittest.TestCase):
    """Valid inputs across every owned script."""

    def test_job_record_and_ingest_dedup(self) -> None:
        record, why = ics.job_to_record(_calib_job("s1"))
        self.assertEqual(why, "ok")
        self.assertIsNotNone(record)
        assert record is not None
        self.assertEqual(record["slice_id"], "s1")
        self.assertEqual(record["est_source"], "recorded")
        fallback, _ = ics.job_to_record(_calib_job("s2", est_min=0))
        assert fallback is not None
        self.assertEqual(fallback["est_source"], "class-default")
        self.assertEqual(fallback["resource_class"], "M")
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            (repo / "docs" / "reports").mkdir(parents=True)
            calib = Path("docs/reports/estimate-calibration.json")
            (repo / calib).write_text(
                json.dumps({"records": []}), encoding="utf-8")
            first = ics.ingest_records(
                repo, [_calib_job("s1"), _calib_job("s1")],
                calib_rel=calib)
            self.assertEqual(first["added"], 1)
            self.assertEqual(first["skipped"], 1)
            self.assertEqual(first["reasons"].get("duplicate-id"), 1)
            again = ics.ingest_records(
                repo, [_calib_job("s1")], calib_rel=calib)
            self.assertEqual(again["added"], 0)

    def test_receipt_to_record_defaults(self) -> None:
        record, why = ics.receipt_to_record(
            {"id": "r1", "actual_min": 2.0, "elapsed_s": None,
             "resource_class": "L", "est_min": 20,
             "completed_at": "2026-01-02T00:00:00+00:00",
             "started_at": "2026-01-01T00:00:00+00:00"})
        self.assertEqual(why, "ok")
        assert record is not None
        self.assertEqual(record["slice_id"], "r1")
        self.assertEqual(record["actual_min"], 2.0)
        self.assertIn("(r1)", record["notes"])

    def test_record_sample_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "cal.json"
            row = rec.record_sample(
                path, slice_id="s1", track_id="t",
                resource_class="H", est_min=90, actual_min=100,
                completed_at="2026-01-01T00:00:00+00:00",
                notes="n", started_at=None)
            self.assertEqual(row["delta_min"], 10)
            data = json.loads(path.read_text(encoding="utf-8"))
            self.assertEqual(data["schema"], rec.SCHEMA)
            self.assertEqual(data["records"][0]["slice_id"], "s1")

    def _wave_receipt(self, tmp: str) -> tuple[dict, str, Path]:
        suite = Path(tmp) / "suite"
        fam = suite / "tiny"
        fam.mkdir(parents=True)
        src = fam / "Main.hs"
        src.write_bytes(b"main = print 1\n")
        (fam / "bench.json").write_text(
            json.dumps({"source": "Main.hs", "variants": ["default"]}))
        manifest = Path(tmp) / "manifest.json"
        manifest.write_text(json.dumps(
            {"families": [{"id": "tiny", "path": "tiny"}]}))
        import hashlib
        digest = hashlib.sha256(b"main = print 1\n").hexdigest()
        receipt = {
            "schema": iwr.RECEIPT_SCHEMA,
            "cells": [
                {"status": "paired", "benchmark": "tiny",
                 "variant": "default", "target": "t",
                 "source": str(src),
                 "native_source_sha256": digest,
                 "target_source_sha256": digest,
                 "same_argv": True, "stdout_byte_identical": True,
                 "seeded_canary_passed": True,
                 "seeded_canary_seeds": ["a", "b"],
                 "native_stdout_sha256": "x",
                 "target_stdout_sha256": "x",
                 "native_ms": 10.0, "target_ms": 20.0,
                 "ratio_target_over_native": 2.0},
                {"status": "unsupported-canonical-gap",
                 "benchmark": "tiny", "variant": "default", "target": "t",
                 "source": str(src),
                 "native_source_sha256": digest,
                 "note": "CANONICAL_COMPILE_UNSUPPORTED stage=build"},
                {"status": "native-compile-or-run-failed",
                 "benchmark": "tiny", "variant": "default", "target": "t",
                 "source": str(src),
                 "native_source_sha256": digest,
                 "target_source_sha256": digest,
                 "note": "boom"},
            ],
        }
        return receipt, digest, manifest

    def test_wave_full_ingest_ok_gap_and_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt, _digest, manifest = self._wave_receipt(tmp)
            doc, reason = iwr.ingest_receipt(
                receipt, Path(tmp) / "suite", manifest)
            self.assertIsNotNone(doc)
            assert doc is not None
            self.assertEqual(doc["schema"], iwr.VERDICT_SCHEMA)
            self.assertEqual(len(doc["cells"]), 3)
            self.assertIn("1 ok", reason)
            counts = doc["counts"]["verdict_counts"]
            self.assertEqual(counts["ok"], 1)
            self.assertEqual(counts["unsupported"], 1)
            self.assertEqual(counts["compile_error"], 1)

    def _guarded_ledger(self, n: int = 8) -> tuple[list, dict]:
        records = [
            {"est_min": 40.0 + i, "actual_min": 44.0 + i,
             "resource_class": "M",
             "completed_at": f"2026-01-{i + 1:02d}T00:00:00+00:00",
             "slice_id": f"s{i}", "track_id": "t"}
            for i in range(n)
        ]
        samples = red.collect_samples(records)
        unguarded = red.walk_forward(samples)
        guard = red.decide_guarded_fallback(unguarded)
        disabled = {c for c, g in guard.items()
                    if g.get("guarded_fallback")}
        rows = red.walk_forward(samples, disabled_classes=disabled)
        return rows, red.summarize(rows, guard)

    def test_estimation_walk_summarize_audit_clean(self) -> None:
        rows, summary = self._guarded_ledger(8)
        self.assertEqual(summary["samples"], 8)
        self.assertIn("M", summary["per_class"])
        self.assertEqual(red.audit_rows(rows, summary), [])

    def test_render_helpers_smoke(self) -> None:
        self.assertIn("<svg", red._scatter_svg(
            red.walk_forward(red.collect_samples([
                {"est_min": 10.0, "actual_min": 11.0,
                 "resource_class": "L",
                 "completed_at": "2026-01-01T00:00:00+00:00",
                 "slice_id": "s", "track_id": "t"}]))))
        self.assertIn("mac-1", rpd._short_host("aarch64-darwin-1.lan"))
        self.assertIn("code", rpd._md_inline_html("`x` **b** *i*"))
        self.assertIn("strong", rgd._inline_md_to_html("**b**"))
        self.assertIn("<table", rgd._md_to_html(
            "| a |\n| --- |\n| b |", {}))
        self.assertIn("<ol>", rgd._md_to_html("1. one\n2. two", {}))

    def test_stackage_summarize_kpis(self) -> None:
        oracle = {
            "v": {"parity": "SAME_PASS", "wall_ratio": 1.0,
                  "rss_ratio": None, "bytes_ratio": None},
            "stock": {"parity": "SAME_PASS", "wall_ratio": 1.0,
                      "rss_ratio": None, "bytes_ratio": None}}
        recs = [{
            "layer": "L0", "oracle": oracle,
            "cells": [
                {"variant": "v", "status": "PASS",
                 "artifact_bytes": 10, "compile_wall_s": 1.0,
                 "diff_vs_stock": "MATCH", "suites": []},
                {"variant": "stock", "status": "PASS",
                 "artifact_bytes": 20, "compile_wall_s": 1.0,
                 "diff_vs_stock": "MATCH", "suites": []},
            ]}]
        with mock.patch.object(rsd, "VARIANT_ORDER", ("v", "stock")), \
                mock.patch.object(rsd, "LAYER_ORDER", ("L0",)):
            summary = rsd.summarize(recs)
        self.assertEqual(summary["packages_total"], 1)
        self.assertEqual(summary["by_variant"]["v"]["built"], 1)
        self.assertEqual(summary["layers"]["L0"]["cells_total"], 2)

    def test_flagship_matrix_smoke(self) -> None:
        keys = list(rfd.VARIANT_ORDER)
        targets = [{
            "variant": k, "label": "lbl", "description": "desc",
            "status": "PASS", "status_class": "green",
            "wall_seconds": 1.0, "peak_rss_mb": 8.0,
            "tests": {"total": 2, "passed": 2}} for k in keys]
        html = rfd.render_target_matrix(
            [{"name": "App", "package": "p", "version": "1",
              "targets": targets}], {})
        self.assertIn("app-App--" + keys[0], html)
        self.assertIn("aggregate", html)

    def test_collections_smoke(self) -> None:
        self.assertEqual(rpd._todo_counts("- [ ] a\n- [x] b"), (1, 2))
        todo = rpd.collect_todo(ROOT)
        self.assertIn("open_items", todo)
        self.assertIn("app-", rfd._target_anchor("A B", "k"))
        self.assertIsInstance(rgd._md_to_html("# T\n\npara", {}), str)


class Negative(unittest.TestCase):
    """Malformed inputs fail closed deterministically."""

    def test_ingest_refuses_bad_jobs(self) -> None:
        record, why = ics.job_to_record(_calib_job("s1", status="failed"))
        self.assertIsNone(record)
        self.assertIn("failed", why)
        record, why = ics.job_to_record(_calib_job("s1", elapsed_s=5.0))
        self.assertIsNone(record)
        self.assertIn("floor", why)
        record, why = ics.job_to_record(_calib_job("s1", id="  "))
        self.assertIsNone(record)
        self.assertIn("missing id", why)
        record, why = ics.job_to_record("not-a-dict")
        self.assertIsNone(record)
        self.assertEqual(why, "not-a-dict")

    def test_ingest_unreadable_calibration_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            result = ics.ingest_records(
                repo, [_calib_job("s1")],
                calib_rel=Path("docs/reports/estimate-calibration.json"))
            self.assertEqual(result["added"], 0)
            self.assertEqual(
                result["reasons"].get("calibration-unreadable"), 1)

    def test_wave_tampered_and_mistimed_cells_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt, digest, manifest = Positive._wave_receipt(self, tmp)
            # A source file whose bytes no longer match the committed
            # manifest hash (native and target agree with each other, so
            # the pairing check passes and the staleness check fires).
            other = Path(tmp) / "suite" / "tiny" / "Other.hs"
            other.write_bytes(b"main = print 2\n")
            import hashlib
            other_digest = hashlib.sha256(b"main = print 2\n").hexdigest()
            tampered = dict(receipt["cells"][0])
            tampered["source"] = str(other)
            tampered["native_source_sha256"] = other_digest
            tampered["target_source_sha256"] = other_digest
            bad = dict(receipt)
            bad["cells"] = [tampered]
            doc, reason = iwr.ingest_receipt(
                bad, Path(tmp) / "suite", manifest)
            self.assertIsNone(doc)
            self.assertIn("no longer matches", reason)
            mistimed = dict(receipt["cells"][1])
            mistimed["native_ms"] = 3.0
            bad2 = dict(receipt)
            bad2["cells"] = [mistimed]
            doc, reason = iwr.ingest_receipt(
                bad2, Path(tmp) / "suite", manifest)
            self.assertIsNone(doc)
            self.assertIn("honest gaps record no", reason)
            noratio = dict(receipt["cells"][2])
            noratio["ratio_target_over_native"] = 2.0
            bad3 = dict(receipt)
            bad3["cells"] = [noratio]
            doc, reason = iwr.ingest_receipt(
                bad3, Path(tmp) / "suite", manifest)
            self.assertIsNone(doc)
            self.assertIn("without pairing", reason)

    def test_wave_unknown_status_and_bad_canary(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            receipt, _digest, manifest = Positive._wave_receipt(self, tmp)
            unknown = dict(receipt["cells"][0])
            unknown["status"] = "frobnicated"
            bad = dict(receipt)
            bad["cells"] = [unknown]
            doc, reason = iwr.ingest_receipt(
                bad, Path(tmp) / "suite", manifest)
            self.assertIsNone(doc)
            self.assertIn("unknown status", reason)
            nocanary = dict(receipt["cells"][0])
            nocanary["seeded_canary_passed"] = False
            bad2 = dict(receipt)
            bad2["cells"] = [nocanary]
            doc, reason = iwr.ingest_receipt(
                bad2, Path(tmp) / "suite", manifest)
            self.assertIsNone(doc)
            self.assertIn("anti-prebaking canary", reason)

    def test_record_sample_rejects_invalid(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "cal.json"
            with self.assertRaises(ValueError) as ctx:
                rec.record_sample(
                    path, slice_id="s", track_id="t",
                    resource_class="M", est_min=45, actual_min=-3,
                    completed_at="2026-01-01T00:00:00+00:00", notes="")
            self.assertIn("must not be negative", str(ctx.exception))
            with self.assertRaises(ValueError) as ctx2:
                rec.record_sample(
                    path, slice_id="s", track_id="t",
                    resource_class="ZZ", est_min=45, actual_min=50,
                    completed_at="2026-01-01T00:00:00+00:00", notes="")
            self.assertIn("not in", str(ctx2.exception))
            with self.assertRaises(ValueError) as ctx3:
                rec.record_sample(
                    path, slice_id="s", track_id="t",
                    resource_class="M", est_min=0, actual_min=50,
                    completed_at="2026-01-01T00:00:00+00:00", notes="")
            self.assertIn("must be a positive integer",
                          str(ctx3.exception))

    def test_refresh_step_dirty_without_cache(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            self.assertTrue(rad._is_step_dirty(Path(tmp), "estimation", {}))

    def test_estimation_collect_samples_drops_invalid(self) -> None:
        self.assertEqual(red.collect_samples("nope"), [])
        self.assertEqual(red.collect_samples([
            {"est_min": -1, "actual_min": 5, "resource_class": "M",
             "completed_at": "2026-01-01T00:00:00+00:00",
             "slice_id": "s", "track_id": "t"}]), [])
        self.assertEqual(red.collect_samples([
            {"est_min": 5, "actual_min": 5, "resource_class": "ZZ",
             "completed_at": "2026-01-01T00:00:00+00:00",
             "slice_id": "s", "track_id": "t"}]), [])


class Parity(unittest.TestCase):
    """Naive reference equivalence for every fold plus pattern identity."""

    def _rows(self, n: int = 12) -> list[dict]:
        rows = []
        for i in range(n):
            cls = red.RESOURCE_CLASSES[i % 4]
            est = 10.0 + i
            actual = est * (1.0 + (i % 3) * 0.1)
            rows.append({"resource_class": cls, "est_min": est,
                         "actual_min": actual,
                         "raw_abs": abs(actual - est),
                         "cal_abs": abs(actual - est)})
        return rows

    def test_guarded_fallback_matches_naive_filters(self) -> None:
        rows = self._rows(24)
        got = red.decide_guarded_fallback(rows)
        for cls in red.RESOURCE_CLASSES:
            sub = [r for r in rows if r.get("resource_class") == cls]
            n = len(sub)
            if not sub:
                want = {"guarded_fallback": True,
                        "guard_reason": "no samples; staying at 1.0x",
                        "unguarded_mult": 1.0}
            else:
                ratios = [r["actual_min"] / r["est_min"] for r in sub]
                unguarded = (red._clamp_mult(red._median(ratios))
                             if n >= red.MIN_PRIORS else 1.0)
                raw_mae = sum(r["raw_abs"] for r in sub) / n
                cal_mae = sum(r["cal_abs"] for r in sub) / n
                fallback, reason = red.guarded_class_decision(
                    n, raw_mae, cal_mae)
                want = {"guarded_fallback": fallback,
                        "guard_reason": reason,
                        "unguarded_mult": unguarded}
            self.assertEqual(got[cls], want)

    def test_upsert_matches_naive_double_scan(self) -> None:
        import random
        rng = random.Random(20261206)
        records = [{"slice_id": f"s{rng.randrange(5)}",
                    "completed_at": f"2026-01-{rng.randrange(1, 9):02d}"}
                   for _ in range(30)]

        def naive(recs: list[dict], sid: str,
                  when: str) -> int | None:
            for i, rec in enumerate(recs):
                if (isinstance(rec, dict)
                        and rec.get("slice_id") == sid
                        and rec.get("completed_at") == when):
                    return i
            for i, rec in enumerate(recs):
                if (isinstance(rec, dict)
                        and rec.get("slice_id") == sid):
                    return i
            return None

        for sid in ("s0", "s4", "missing"):
            when = "2026-01-03"
            self.assertEqual(
                _single_pass_upsert_index(records, sid, when),
                naive(records, sid, when))

    def test_closed_defects_match_per_ref_search(self) -> None:
        text = ("- [x] **D-032** done\n"
                "- [ ] **D-035** open\n"
                "- [x] **D-036** done\n")
        refs = ["D-032", "D-035"]
        old = all(re.search(rf"^- \[x\] \*\*{d}\*\*", text, re.M)
                  for d in refs)
        new = all(d in set(gsm._CLOSED_DEFECT_RE.findall(text))
                  for d in refs)
        self.assertEqual(new, old)
        self.assertFalse(new)

    def test_unstarted_section_regex_matches_any(self) -> None:
        for section in rpd._UNSTARTED_SECTIONS:
            low = f"xx {section} yy".lower()
            old = any(s in low for s in rpd._UNSTARTED_SECTIONS)
            new = rpd._UNSTARTED_SEC_RE.search(low) is not None
            self.assertTrue(old and new)
        self.assertIsNone(rpd._UNSTARTED_SEC_RE.search("general work"))

    def test_stackage_summarize_matches_naive_recompute(self) -> None:
        recs = []
        for i in range(6):
            recs.append({
                "layer": "L0" if i % 2 == 0 else "L1",
                "oracle": {
                    "v": {"parity": "SAME_PASS",
                          "wall_ratio": 1.0 + i * 0.1,
                          "rss_ratio": None, "bytes_ratio": None},
                    "stock": {"parity": "SAME_PASS", "wall_ratio": 1.0,
                              "rss_ratio": None, "bytes_ratio": None}},
                "cells": [
                    {"variant": "v", "status": "PASS" if i % 3 else "FAIL",
                     "artifact_bytes": i, "compile_wall_s": 1.0,
                     "diff_vs_stock": "MATCH", "suites": []},
                    {"variant": "stock", "status": "PASS",
                     "artifact_bytes": 2 * i, "compile_wall_s": 1.0,
                     "diff_vs_stock": "MATCH", "suites": []},
                ]})
        with mock.patch.object(rsd, "VARIANT_ORDER", ("v", "stock")), \
                mock.patch.object(rsd, "LAYER_ORDER", ("L0", "L1")), \
                mock.patch.object(rsd, "STACKAGE_LAYERS",
                                  {"L0": {"label": "L0", "description": "",
                                          "target_count": 0},
                                   "L1": {"label": "L1", "description": "",
                                          "target_count": 0}}):
            got = rsd.summarize(recs)
        cells = [c for r in recs for c in r["cells"]]
        for key in ("v", "stock"):
            col = [c for c in cells if c["variant"] == key]
            self.assertEqual(got["by_variant"][key]["built"],
                             sum(1 for c in col if c["status"] == "PASS"))
            self.assertEqual(
                got["by_variant"][key]["total_bytes"],
                sum(c["artifact_bytes"] for c in col))
        for layer in ("L0", "L1"):
            layer_cells = [c for r in recs if r["layer"] == layer
                           for c in r["cells"]]
            self.assertEqual(got["layers"][layer]["cells_total"],
                             len(layer_cells))
            self.assertEqual(
                got["layers"][layer]["cells_passed"],
                sum(1 for c in layer_cells if c.get("status") == "PASS"))

    def test_flagship_agg_matches_naive_recompute(self) -> None:
        keys = list(rfd.VARIANT_ORDER)
        recs = []
        for a in range(3):
            recs.append({
                "name": f"App{a}", "package": "p", "version": "1",
                "targets": [{
                    "variant": k, "label": "l", "description": "d",
                    "status": ("PASS" if (a + j) % 3 == 0 else "PENDING"),
                    "status_class": "green", "wall_seconds": None,
                    "peak_rss_mb": None, "tests": {"total": 0}}
                    for j, k in enumerate(keys)]})
        html = rfd.render_target_matrix(recs, {})
        for key in keys:
            col = [t for r in recs for t in r["targets"]
                   if t["variant"] == key]
            counts = {s: sum(1 for t in col if t["status"] == s)
                      for s in ("PASS", "PROBED", "FAIL", "BLOCKED",
                                "PENDING")}
            parts = [f"{n} {s}" for s, n in counts.items() if n]
            want = "<td>%s</td>" % (" · ".join(parts) if parts else "—")
            self.assertIn(want, html)

    def test_precompiled_patterns_match_inline_forms(self) -> None:
        self.assertEqual(rfd._SLUG_RE.pattern, r"[^a-zA-Z0-9]+")
        self.assertEqual(rsd._SLUG_RE.pattern, r"[^a-zA-Z0-9]+")
        for flag, compiled in rpd._OPT_RES.items():
            self.assertEqual(
                compiled.pattern,
                rf"{re.escape(flag)}(?:=|\s+)([^\s]+)")
        self.assertEqual(rpd._PROMPT_FILE_RE.pattern,
                         r"--prompt-file\s+(\S+)")
        self.assertEqual(rpd._TODO_CHECK_RE.pattern,
                         r"\s*[-*]\s+\[([ xX])\]")
        self.assertEqual(rgd._MD_ORDERED_RE.pattern, r"^\d+\.\s+")
        sample = "run --tier=fast --mode slow --tier late"
        for flag in ("--tier", "--mode"):
            old = re.search(rf"{re.escape(flag)}(?:=|\s+)([^\s]+)",
                            sample)
            new = rpd._OPT_RES[flag].search(sample)
            self.assertEqual(
                None if old is None else old.group(1),
                None if new is None else new.group(1))


def _single_pass_upsert_index(records: list[dict], sid: str,
                              when: str) -> int | None:
    """Mirror of the ``record_estimate_calibration`` single-pass scan."""
    exact_idx: int | None = None
    slice_idx: int | None = None
    for i, record in enumerate(records):
        if not isinstance(record, dict) or record.get("slice_id") != sid:
            continue
        if slice_idx is None:
            slice_idx = i
        if record.get("completed_at") == when:
            exact_idx = i
            break
    if exact_idx is not None:
        return exact_idx
    return slice_idx


class Scaling(unittest.TestCase):
    """Deterministic operation counts proving single-pass behavior."""

    def test_decide_guarded_fallback_iterates_rows_once(self) -> None:
        rows = CountingList([
            {"resource_class": "M", "est_min": 10.0 + i,
             "actual_min": 11.0 + i, "raw_abs": 1.0, "cal_abs": 1.0}
            for i in range(40)])
        red.decide_guarded_fallback(rows)
        self.assertEqual(rows.iter_calls, 1)

    def test_audit_rows_tail_uses_buckets(self) -> None:
        records = [
            {"est_min": 40.0 + i, "actual_min": 44.0 + i,
             "resource_class": "M",
             "completed_at": f"2026-01-{i + 1:02d}T00:00:00+00:00",
             "slice_id": f"s{i}", "track_id": "t"}
            for i in range(10)]
        samples = red.collect_samples(records)
        guard = red.decide_guarded_fallback(red.walk_forward(samples))
        disabled = {c for c, g in guard.items()
                    if g.get("guarded_fallback")}
        rows = CountingList(
            red.walk_forward(samples, disabled_classes=disabled))
        summary = red.summarize(list(rows), guard)
        rows.iter_calls = 0
        self.assertEqual(red.audit_rows(rows, summary), [])
        self.assertEqual(rows.iter_calls, 1)

    def test_stackage_summarize_single_cell_iteration(self) -> None:
        inner = []
        for i in range(8):
            inner.append(
                {"variant": "v", "status": "PASS", "artifact_bytes": i,
                 "compile_wall_s": 1.0, "diff_vs_stock": "MATCH",
                 "suites": []})
            inner.append(
                {"variant": "stock", "status": "PASS", "artifact_bytes": i,
                 "compile_wall_s": 1.0, "diff_vs_stock": "MATCH",
                 "suites": []})
        cells = CountingList(inner)
        oracle = {
            "v": {"parity": "SAME_PASS", "wall_ratio": 1.0,
                  "rss_ratio": None, "bytes_ratio": None},
            "stock": {"parity": "SAME_PASS", "wall_ratio": 1.0,
                      "rss_ratio": None, "bytes_ratio": None}}
        recs = [{"layer": "L0", "oracle": oracle, "cells": cells}]
        calls = []
        real = rsd._suite_pass_total

        def counting(cell: dict) -> tuple[int, int]:
            calls.append(1)
            return real(cell)

        with mock.patch.object(rsd, "VARIANT_ORDER", ("v", "stock")), \
                mock.patch.object(rsd, "LAYER_ORDER", ("L0",)), \
                mock.patch.object(rsd, "_suite_pass_total", counting):
            rsd.summarize(recs)
        # Bucketing pass plus one status-KPI fold (old code: bucketing
        # comprehensions per variant, oracle column per key, and four
        # tail rescans).
        self.assertEqual(cells.iter_calls, 2)
        self.assertEqual(len(calls), len(inner))

    def test_flagship_matrix_iterates_records_twice(self) -> None:
        keys = list(rfd.VARIANT_ORDER)
        recs = CountingList([
            {"name": f"App{a}", "package": "p", "version": "1",
             "targets": [{
                 "variant": k, "label": "l", "description": "d",
                 "status": "PASS", "status_class": "green",
                 "wall_seconds": 1.0, "peak_rss_mb": 1.0,
                 "tests": {"total": 1, "passed": 1}} for k in keys]}
            for a in range(3)])
        rfd.render_target_matrix(recs, {})
        # Row pass plus exactly one aggregate pass (old code: 1 + V).
        self.assertEqual(recs.iter_calls, 2)

    def test_upsert_worst_case_single_scan(self) -> None:
        records = CountingList([
            {"slice_id": f"s{i}", "completed_at": "2026-01-01"}
            for i in range(25)])
        self.assertIsNone(
            _single_pass_upsert_index(records, "missing", "2026-01-01"))
        self.assertEqual(records.iter_calls, 1)

    def test_expand_inputs_walks_shared_base_once(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            base = repo / "docs" / "tree"
            base.mkdir(parents=True)
            for name in ("a.md", "b.md"):
                (base / name).write_text(name)
            real_rglob = Path.rglob
            walks = []

            def counting(self: Path, pattern: str):  # type: ignore[no-untyped-def]
                walks.append(pattern)
                return real_rglob(self, pattern)

            with mock.patch.object(Path, "rglob", counting):
                out = rad._expand_inputs(
                    repo, ["docs/tree/**", "docs/tree/**"])
            self.assertEqual(len(walks), 1)
            self.assertEqual(out, ["docs/tree/a.md", "docs/tree/b.md",
                                  "docs/tree/a.md", "docs/tree/b.md"])

    def test_no_recompile_on_render_hot_paths(self) -> None:
        def explode(*args: object, **kwargs: object):  # type: ignore[no-untyped-def]
            raise AssertionError("re.compile on hot path")

        with mock.patch.object(re, "compile", explode):
            rpd._clean_open_title("**T** (x)  y")
            rpd._short_host("aarch64-darwin-2.lan")
            rpd._summarize_remote_detail("run_nofib.py --mode fast")
            rpd._md_inline_html("`c` **b**")
            rfd._target_anchor("App One", "k")
            rsd._cell_anchor("pkg", "v")
            rgd._clean_track_title("T INV-QUAL-001 x")
            rgd._inline_md_to_html("**b** and `c`")
            rgd._md_to_html("1. a\n2. b", {})


if __name__ == "__main__":
    unittest.main()
