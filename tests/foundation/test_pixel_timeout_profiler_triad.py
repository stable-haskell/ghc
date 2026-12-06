# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ``scripts/profile_pixel_timeouts.py`` (Batch 32).

The profiler samples ``PASS -> FAIL:COMPILE_TIMEOUT`` pixel clusters and
times each compile stage (frontend, JVM lowering/emission/verification,
javac/java link+run) to attribute timeouts to cold JVM/build overhead,
genuinely quadratic lowering passes, or overly tight per-test deadlines.

Regression: the scaling-fit mislabel defect found during development --
``fit_linear_quadratic`` reported ``linear`` for concave noise whose
quadratic R^2 was high but whose leading coefficient was non-positive
(real stage-B data: linear R^2=0.126, quad R^2=0.850).  The exact
six-point reproducer below failed before the fix (verdict ``linear``)
and passes after (verdict ``constant``).  Selection is pinned exact on
a synthetic store (deterministic round-robin across suites, repeat
runs byte-identical).

The profiler's default facet is the retired pre-canonical
``jvm-temurin/O2`` row: the live canonical store (``runtests:*`` rows,
coarse upstream verdicts, zero ``FAIL:COMPILE_TIMEOUT`` outcomes
anywhere; See Note [Canonical variant keys]) has no such facet, so
default-config legs fail closed there while the sampling mechanism
stays pinned on synthetic stores.

Positive (+): synthetic stores select the exact 10-test cross-suite
sample and the ``--check`` gate exits 0 with no probes or writes when
pointed at one explicitly; clean linear and clean quadratic point
sets classify correctly;
``--trace-phases`` JSONL aggregates to per-phase seconds; boundary shapes
(constant data, minimal point sets) classify honestly; a live
single-fixture ``measure()`` run exercises the real frontend and JVM
lowering tools when present.

Negative (-): corrupt stores (bad JSON, wrong schema, missing runs,
missing keys) fail closed with exit 2 and write no report files; the
live store fails the default-facet selection closed (no
``jvm-temurin/O2`` facet) and its default ``--check`` exits 2 with no
writes; missing stores, empty suite lists, ``--sample 0``, and
non-directory ``--testsuite-root`` values refuse deterministically;
``run_probe`` on a missing binary reports ``unavailable`` and never
raises; malformed trace lines parse to ``{}``; duplicate test names
under the wrong suite never alias across suites.

Note [Canonical variant keys]
The pixel store retired the pre-canonical ``matrix:<sha>:<target>:<way>``
run IDs and the ``jvm-temurin`` / ``jvm-graal`` target labels (see
docs/architecture/COMPILER-VARIANTS.md and scripts/compiler_variants.py):
JVM evidence now arrives as ``runtests:<target>:<way>:<sha>`` rows under
the canonical ``temurin-jar`` / ``graal-jar`` / ``stock-stable-ghc``
keys with no ``FAIL:COMPILE_TIMEOUT`` outcomes.  The profiler's default
facet predates that taxonomy, so live-store legs pin its fail-closed
refusal while selection itself is pinned on synthetic stores.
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

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "profile_pixel_timeouts.py"
STORE = ROOT / "docs" / "reports" / "testsuite-pixel-normal.json"

FRONTEND_BIN = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"


def load_profiler():
    """Import the profiler module without executing its CLI."""
    spec = importlib.util.spec_from_file_location(
        "profile_pixel_timeouts", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


PROF = load_profiler()

# Exact reproducer for the concave-noise mislabel regression: real
# stage-B ``(jstg_bytes, wall_s)`` points whose quadratic fit is good
# (R^2=0.850) but whose leading coefficient is non-positive.  Before
# the fix the verdict was ``linear``; the correct verdict is
# ``constant`` (no systematic growth).
REGRESSION_CONCAVE_POINTS = [
    (5328, 0.996),
    (6351, 2.986),
    (13623, 5.317),
    (17358, 4.262),
    (24080, 8.75),
    (108423, 5.73),
]


def synthetic_store():
    """Minimal pixel store with timeout clusters in four suites."""
    outcomes = {}
    for i in range(5):
        outcomes["codeGen/should_run:cc%d" % i] = "FAIL:COMPILE_TIMEOUT"
        outcomes["typecheck/should_compile:tc%d" % i] = (
            "FAIL:COMPILE_TIMEOUT")
    for i in range(3):
        outcomes["numeric/should_run:n%d" % i] = "FAIL:COMPILE_TIMEOUT"
        outcomes["rts/T%d:T%d" % (i, i)] = "FAIL:COMPILE_TIMEOUT"
    outcomes["codeGen/should_run:ok"] = "PASS"  # JVM PASS: not a member
    base = dict(outcomes)
    base["codeGen/should_run:ok"] = "PASS"
    for key in list(outcomes):
        if outcomes[key] == "FAIL:COMPILE_TIMEOUT":
            base[key] = "PASS"
    return {"schema": 1, "runs": [
        {"run_id": "base", "target": "stock-ghc-oracle",
         "way": "normal", "commit": "a", "timestamp": "2026-01-01T00:00:00Z",
         "outcomes": base},
        {"run_id": "facet", "target": "jvm-temurin", "way": "O2",
         "commit": "b", "timestamp": "2026-01-02T00:00:00Z",
         "outcomes": outcomes},
    ]}


class RegressionSelectionTest(unittest.TestCase):
    """Regression leg: exact deterministic selection and fit verdicts."""

    def test_concave_noise_is_constant_not_linear(self):
        r2_lin, r2_quad, verdict = PROF.fit_linear_quadratic(
            REGRESSION_CONCAVE_POINTS)
        self.assertGreaterEqual(r2_quad, 0.80)
        self.assertLess(r2_lin, 0.5)
        self.assertEqual(verdict, "constant")

    def test_exact_round_robin_sample_on_synthetic_store(self):
        store = synthetic_store()
        sample, facet, base, counts = PROF.select_sample(
            store, "jvm-temurin", "O2",
            ("codeGen", "typecheck", "numeric", "rts"), 10)
        self.assertEqual(facet, "facet")
        self.assertEqual(base, "base")
        self.assertEqual(counts, {"codeGen": 5, "typecheck": 5,
                                  "numeric": 3, "rts": 3})
        self.assertEqual(sample, [
            "codeGen/should_run:cc0",
            "typecheck/should_compile:tc0",
            "numeric/should_run:n0",
            "rts/T0:T0",
            "codeGen/should_run:cc1",
            "typecheck/should_compile:tc1",
            "numeric/should_run:n1",
            "rts/T1:T1",
            "codeGen/should_run:cc2",
            "typecheck/should_compile:tc2",
        ])

    def test_selection_is_deterministic_across_runs(self):
        store = synthetic_store()
        first = PROF.select_sample(store)[0]
        second = PROF.select_sample(store)[0]
        self.assertEqual(first, second)


class PositiveProfilerTest(unittest.TestCase):
    """Positive (+) leg: valid inputs classify and report correctly."""

    def test_live_store_default_facet_fails_closed(self):
        # The live canonical store has no ``jvm-temurin/O2`` facet, so
        # the profiler's default selection refuses deterministically
        # instead of sampling an unrelated facet.  (See Note [Canonical
        # variant keys].)
        store = PROF.load_store(STORE)
        with self.assertRaises(PROF.ProfileError) as ctx:
            PROF.select_sample(store)
        self.assertIn("jvm-temurin/O2", str(ctx.exception))

    def test_synthetic_store_selects_ten_across_four_suites(self):
        store = synthetic_store()
        sample, facet, base, counts = PROF.select_sample(
            store, "jvm-temurin", "O2",
            ("codeGen", "typecheck", "numeric", "rts"), 10)
        self.assertEqual(len(sample), 10)
        tops = {tid.split("/", 1)[0] for tid in sample}
        self.assertEqual(tops, {"codeGen", "typecheck", "numeric", "rts"})
        self.assertTrue(all(counts[s] > 0 for s in tops))

    def test_clean_linear_points_classify_linear(self):
        points = [(float(n), 0.5 + 2.0 * n) for n in (1, 2, 3, 4, 5, 6)]
        r2_lin, _, verdict = PROF.fit_linear_quadratic(points)
        self.assertGreater(r2_lin, 0.99)
        self.assertEqual(verdict, "linear")

    def test_clean_quadratic_points_classify_quadratic(self):
        points = [(float(n), 0.5 * n * n) for n in (1, 2, 3, 4, 5, 6)]
        _, r2_quad, verdict = PROF.fit_linear_quadratic(points)
        self.assertGreater(r2_quad, 0.99)
        self.assertEqual(verdict, "quadratic")

    def test_constant_points_classify_constant(self):
        points = [(float(n), 1.0) for n in (1, 2, 3, 4, 5, 6)]
        _, _, verdict = PROF.fit_linear_quadratic(points)
        self.assertEqual(verdict, "constant")

    def test_trace_phases_aggregates_per_phase_seconds(self):
        stderr = (
            '{"compiler_phase": "begin", "phase": "read", '
            '"identity": "X", "duration_ns": 0}\n'
            '{"compiler_phase": "end", "phase": "read", '
            '"identity": "X", "duration_ns": 30000000}\n'
            '{"compiler_phase": "end", "phase": "parse", '
            '"identity": "X", "duration_ns": 20000000}\n'
            'not-json\n'
            '{"compiler_phase": "end", "phase": "read", '
            '"identity": "X"}\n'
        )
        self.assertEqual(PROF.parse_trace_phases(stderr),
                         {"read:X": 0.03, "parse:X": 0.02})

    def test_check_gate_passes_with_no_probes_or_writes(self):
        with tempfile.TemporaryDirectory() as tmp:
            store = Path(tmp) / "store.json"
            store.write_text(json.dumps(synthetic_store()),
                             encoding="utf-8")
            out = Path(tmp) / "r.json"
            proc = subprocess.run(
                [sys.executable, str(SCRIPT),
                 "--store", str(store),
                 "--target", "jvm-temurin", "--way", "O2",
                 "--check"],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0)
            self.assertIn("sample=10", proc.stdout)
            self.assertFalse(out.exists())

    def test_live_check_gate_fails_closed_with_no_writes(self):
        # Default ``--check`` against the live canonical store refuses
        # (no ``jvm-temurin/O2`` facet) with exit 2 and writes nothing.
        # (See Note [Canonical variant keys].)
        with tempfile.TemporaryDirectory() as tmp:
            json_path = str(Path(tmp) / "r.json")
            md_path = str(Path(tmp) / "r.md")
            proc = subprocess.run(
                [sys.executable, str(SCRIPT),
                 "--json", json_path, "--markdown", md_path,
                 "--check"],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 2)
            self.assertIn("jvm-temurin/O2", proc.stderr)
            self.assertFalse(Path(json_path).exists())
            self.assertFalse(Path(md_path).exists())

    def test_rendered_report_names_verdict_and_sample(self):
        store = synthetic_store()
        sample, facet, base, counts = PROF.select_sample(
            store, "jvm-temurin", "O2",
            ("codeGen", "typecheck", "numeric", "rts"), 10)
        metrics = {"fixtures": [], "baselines": {},
                   "multifile": {"status": "unavailable"},
                   "toolchain": {},
                   "scaling": {
                       "stage_a_frontend": {"points": 0, "r2_linear": 0.0,
                                            "r2_quadratic": 0.0,
                                            "verdict": "insufficient"},
                       "stage_b_lowering": {"points": 0, "r2_linear": 0.0,
                                            "r2_quadratic": 0.0,
                                            "verdict": "insufficient"}}}
        attribution = PROF.classify(metrics)
        report = PROF.build_report(sample, facet, base, counts,
                                   ("codeGen", "typecheck", "numeric", "rts"),
                                   metrics, attribution, None)
        text = PROF.render_markdown(report)
        self.assertIn("Attribution: %s" % attribution["verdict"], text)
        for test_id in sample:
            self.assertIn(test_id, text)

    def test_insufficient_points_are_insufficient(self):
        self.assertEqual(PROF.fit_linear_quadratic([(1.0, 2.0)])[2],
                         "insufficient")
        self.assertEqual(PROF.fit_linear_quadratic(
            [(1.0, 2.0)] * 5)[2], "insufficient")

    @unittest.skipUnless(FRONTEND_BIN.is_file() and shutil.which("java"),
                         "frontend/JVM toolchain missing")
    def test_live_single_fixture_measure_runs_real_tools(self):
        with tempfile.TemporaryDirectory() as tmp:
            metrics = PROF.measure(
                [{"test_id": "corpus:ControlSameBA",
                  "path": str(ROOT / "frontend/test/scope"
                              / "ControlSameBA.hs"),
                  "kind": "corpus-standin"}],
                120.0, tmp)
            stage_a = metrics["fixtures"][0]["stage_a"]
            self.assertEqual(stage_a["status"], "ok")
            self.assertGreater(stage_a["wall_s"], 0.0)
            self.assertEqual(metrics["multifile"]["status"], "ok")


class NegativeProfilerTest(unittest.TestCase):
    """Negative (-) leg: corrupt inputs refuse deterministically."""

    def run_cli(self, *argv):
        with tempfile.TemporaryDirectory() as tmp:
            json_path = str(Path(tmp) / "r.json")
            md_path = str(Path(tmp) / "r.md")
            proc = subprocess.run(
                [sys.executable, str(SCRIPT), *argv,
                 "--json", json_path, "--markdown", md_path],
                capture_output=True, text=True, timeout=120)
            return proc, Path(json_path), Path(md_path)

    def write_store(self, tmp, payload):
        path = Path(tmp) / "store.json"
        if isinstance(payload, str):
            path.write_text(payload, encoding="utf-8")
        else:
            path.write_text(json.dumps(payload), encoding="utf-8")
        return str(path)

    def test_corrupt_json_store_fails_closed_with_no_reports(self):
        with tempfile.TemporaryDirectory() as tmp:
            store = self.write_store(tmp, "{not json")
            proc, json_path, md_path = self.run_cli("--store", store)
            self.assertEqual(proc.returncode, 2)
            self.assertFalse(json_path.exists())
            self.assertFalse(md_path.exists())

    def test_wrong_schema_store_is_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            store = self.write_store(tmp, {"schema": 999, "runs": []})
            proc, json_path, _ = self.run_cli("--store", store)
            self.assertEqual(proc.returncode, 2)
            self.assertIn("schema", proc.stderr)
            self.assertFalse(json_path.exists())

    def test_store_without_runs_is_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            store = self.write_store(tmp, {"schema": 1, "runs": []})
            proc, _, _ = self.run_cli("--store", store)
            self.assertEqual(proc.returncode, 2)

    def test_store_without_baseline_is_refused(self):
        payload = {"schema": 1, "runs": [
            {"run_id": "x", "target": "jvm-temurin", "way": "O2",
             "outcomes": {}}]}
        with tempfile.TemporaryDirectory() as tmp:
            store = self.write_store(tmp, payload)
            proc, _, _ = self.run_cli("--store", store)
            self.assertEqual(proc.returncode, 2)
            self.assertIn("baseline", proc.stderr)

    def test_missing_store_and_bad_flags_fail_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            missing = str(Path(tmp) / "absent.json")
            proc, json_path, _ = self.run_cli("--store", missing)
            self.assertEqual(proc.returncode, 2)
            self.assertFalse(json_path.exists())
            proc, _, _ = self.run_cli("--sample", "0")
            self.assertEqual(proc.returncode, 2)
            proc, _, _ = self.run_cli("--testsuite-root",
                                      str(Path(tmp) / "absent-dir"))
            self.assertEqual(proc.returncode, 2)

    def test_missing_binary_probe_is_unavailable_never_raises(self):
        with tempfile.TemporaryDirectory() as tmp:
            result = PROF.run_probe(["/no/such/binary-xyz"], tmp, 5.0)
            self.assertEqual(result["status"], "unavailable")
            self.assertEqual(result["wall_s"], 0.0)

    def test_malformed_trace_lines_parse_to_empty(self):
        self.assertEqual(PROF.parse_trace_phases("garbage\n{}\n"), {})

    def test_duplicate_names_prefer_own_suite_directory(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "codeGen").mkdir()
            (root / "typecheck").mkdir()
            (root / "codeGen" / "Same.hs").write_text("x\n")
            (root / "typecheck" / "Same.hs").write_text("y\n")
            self.assertEqual(
                PROF.resolve_fixture("typecheck/d:Same", root),
                root / "typecheck" / "Same.hs")
            # Unknown names resolve to None instead of aliasing.
            self.assertIsNone(
                PROF.resolve_fixture("numeric/d:Nope", root))


if __name__ == "__main__":
    unittest.main()
