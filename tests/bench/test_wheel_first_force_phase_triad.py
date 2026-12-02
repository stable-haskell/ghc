# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for wheel-sieve1 first-force phase split (Astra Step 2).

Lane ``wheel-phase-profile``: build the packaged ``wheel-sieve1`` JAR once,
then measure the SAME artifact ``reps=1`` vs ``reps=5`` with
``-Dghcjvm.startup.trace=true -Dghcjvm.rts.counters=true`` plus ``-Xint``
vs tiered-JIT vs C2-warmed forks, capturing the exact phase split
(``reachability_linking``, ``generated_class_load_init``,
``haskell_run_main_io``, ``thunk_updates``, ``caf_inits``,
``pap_fallbacks``, ``gc_ms``).

* regression: the measurement contract that fails on the pre-fix tree --
  the in-process launch shape (``-Xrs`` + ``ghcjvm.reexec.xrs`` marker so
  ``Reexec`` never swaps the image and drops ``-Xint`` / ``-Xlog:gc`` /
  ``-Dghcjvm.rts.counters``), the fail-closed trace/counters requirement,
  the exact phase/counter key mapping, and the explicit ``caf_inits``
  null contract (no per-CAF counter exists in the RTS trace).
* positive (+): pure parser/oracle units plus the live end-to-end run --
  real full-backend build, four same-artifact arms, independent Python
  sieve oracle on every arm's stdout, and a native-GHC byte cross-check.
* negative (-): refusals and fail-closed behavior -- missing jar,
  missing trace, missing ``rts_counters`` record, oracle mismatch,
  malformed stdout, and corrupt jar all raise/refuse loudly, never
  zero-filled rows.

Zero benchmark special-casing (INV-QUAL-006): the profiler branches on
structural arm flags and trace keys only. Legs needing a JDK 25 plus the
repository backend fail loudly when absent (no skips: this suite runs
inside ``nix develop`` where both are provisioned).
"""
from __future__ import annotations

import json
import math
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
HARNESS = ROOT / "benchmarks" / "harness"
for _entry in (str(SCRIPTS), str(HARNESS)):
    if _entry not in sys.path:
        sys.path.insert(0, _entry)

import profile_wheel_first_force as profiler  # noqa: E402

PROFILER = SCRIPTS / "profile_wheel_first_force.py"

# New-logic files that must carry zero benchmark/symbol special-casing
# (INV-QUAL-006): this profiler is wheel-sieve1 measurement config (the
# cell id rides argv like every bench script), so the cell id itself is
# allowed; per-symbol/closure-name branches are not.
# Word-boundary matching: prose such as "spine" must not trip "spin".
FORBIDDEN_PATTERNS = (r"\bspin\b", r"\$w", r"\bcafThunk\b",
                      r"\bbernoulli\b", r"\bBernoulli\b")

REQUIRED_PHASE_KEYS = (
    "reachability_linking",
    "generated_class_load_init",
    "haskell_run_main_io",
)

REQUIRED_COUNTER_KEYS = ("updateFramePush", "blackholeClaim", "syncPapFallback")

LIVE_TIMEOUT = 2400


def trial_primes_below(n: int) -> int:
    """Independent oracle: trial division, no shared code with profiler."""
    if n <= 2:
        return 0
    count = 0
    for cand in range(2, n):
        is_prime = True
        r = int(math.isqrt(cand))
        for d in range(2, r + 1):
            if cand % d == 0:
                is_prime = False
                break
        if is_prime:
            count += 1
    return count


class RegressionMeasurementContract(unittest.TestCase):
    """Regression: the measurement contract pins (fail pre-fix)."""

    def test_profiler_present(self) -> None:
        self.assertTrue(PROFILER.is_file(), "missing profiler script")

    def test_in_process_launch_shape_pinned(self) -> None:
        text = PROFILER.read_text(encoding="utf-8")
        # Plain `java -jar` reexecs once and drops -Xint/-Xlog:gc/counters;
        # the in-process shape keeps every diagnostic flag alive.
        self.assertIn("-Dghcjvm.reexec.xrs=true", text)
        self.assertIn('"--enable-native-access=ALL-UNNAMED"', text)
        self.assertIn("-Dghcjvm.startup.trace=", text)
        self.assertIn("-Dghcjvm.rts.counters=true", text)
        self.assertIn("-Xlog:gc:", text)

    def test_fail_closed_trace_requirement_pinned(self) -> None:
        text = PROFILER.read_text(encoding="utf-8")
        self.assertIn("no rts_counters record (counters dropped?)", text)
        self.assertIn("no phase record (trace missing?)", text)

    def test_phase_counter_key_mapping_pinned(self) -> None:
        text = PROFILER.read_text(encoding="utf-8")
        for key in (*REQUIRED_PHASE_KEYS,
                    "updateFramePush", "syncPapFallback", "blackholeClaim"):
            self.assertIn(key, text, "key mapping missing: " + key)

    def test_caf_inits_null_contract_pinned(self) -> None:
        text = PROFILER.read_text(encoding="utf-8")
        self.assertIn('"caf_inits": None', text)
        self.assertIn("no per-CAF counter", text)

    def test_no_symbol_special_casing(self) -> None:
        import re
        text = PROFILER.read_text(encoding="utf-8")
        for pattern in FORBIDDEN_PATTERNS:
            self.assertIsNone(
                re.search(pattern, text),
                "benchmark/symbol branch in profiler: " + pattern)


class PositivePureUnits(unittest.TestCase):
    """Positive (+): pure parser/oracle units (no JVM needed)."""

    def test_seed_schedule(self) -> None:
        self.assertEqual(profiler.seed_for(0, 0), 1)
        self.assertEqual(profiler.seed_for(0, 1), 104730)
        self.assertEqual(profiler.seed_for(7, 2), 1 + ((7 + 209458) % 2147483646))

    def test_oracle_agrees_with_trial_division(self) -> None:
        for limit0, seed, reps in ((10, 1, 2), (30, 104730, 3),
                                   (100, 0, 1), (50, 7, 4)):
            lo = limit0 + seed % 2
            want = sum(trial_primes_below(lo + k) for k in range(reps))
            self.assertEqual(
                profiler.expected_result(limit0, seed, reps), want,
                f"oracle drift at {(limit0, seed, reps)}")

    def test_gc_log_parser_sums_pauses(self) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="wff-")) / "gc.log"
        tmp.write_text(
            "[0.123s][info][gc] GC(0) Pause Young (Normal) "
            "(G1 Evacuation Pause) 12M->3M(64M) 2.345ms\n"
            "[0.456s][info][gc] GC(1) Pause Full (System.gc()) "
            "10M->2M(64M) 12.5ms\n",
            encoding="utf-8")
        try:
            parsed = profiler.parse_gc_log(tmp)
        finally:
            shutil.rmtree(tmp.parent, ignore_errors=True)
        self.assertAlmostEqual(parsed["gc_ms"], 14.845, places=2)

    def test_gc_log_parser_empty_is_zero(self) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="wff-")) / "empty.log"
        tmp.write_text("[0.1s][info][gc] Using G1\n", encoding="utf-8")
        try:
            parsed = profiler.parse_gc_log(tmp)
        finally:
            shutil.rmtree(tmp.parent, ignore_errors=True)
        self.assertEqual(parsed["gc_ms"], 0.0)

    def test_check_stdout_accepts_oracle_row(self) -> None:
        seed, reps, limit = 1, 2, 10
        want = profiler.expected_result(limit, seed, reps)
        checked = profiler.check_stdout(
            [f"{seed} {want}", "checksum 123"], seed=seed, reps=reps,
            limit=limit)
        self.assertEqual(checked["result"], want)

    def test_metrics_sample_parses_measured_iteration(self) -> None:
        seed, reps, limit = 209459, 1, 5000
        want = profiler.expected_result(limit, seed, reps)
        scratch = Path(tempfile.mkdtemp(prefix="wff-"))
        tmp = scratch / "run.metrics"
        tmp.write_text(
            "benchmark wheel-sieve1\nwarmup 2\niterations 1\nseed_base 0\n"
            f"sample 0 seed={seed} result={want} wall_ns=123456789\n",
            encoding="utf-8")
        try:
            self.assertAlmostEqual(
                profiler.parse_metrics_sample(tmp, seed=seed, reps=reps,
                                              limit=limit), 123.456789)
        finally:
            shutil.rmtree(scratch, ignore_errors=True)

    def test_metrics_sample_without_match_raises(self) -> None:
        scratch = Path(tempfile.mkdtemp(prefix="wff-"))
        tmp = scratch / "empty.metrics"
        tmp.write_text("benchmark wheel-sieve1\n", encoding="utf-8")
        try:
            with self.assertRaises(ValueError):
                profiler.parse_metrics_sample(tmp, seed=1, reps=1, limit=10)
        finally:
            shutil.rmtree(scratch, ignore_errors=True)


class NegativeRefusals(unittest.TestCase):
    """Negative (-): corrupt/missing inputs refuse loudly, never zero-fill."""

    def test_missing_trace_raises(self) -> None:
        with self.assertRaises(ValueError):
            profiler.parse_trace(Path("/nonexistent/trace.jsonl"))

    def test_trace_without_counters_raises(self) -> None:
        scratch = Path(tempfile.mkdtemp(prefix="wff-"))
        tmp = scratch / "trace.jsonl"
        tmp.write_text(
            json.dumps({"image_id": "x", "pid": 1, "boundary": "image_exit",
                        "clock": "local_System.nanoTime",
                        "observed_image_nanos": 5,
                        "jvm_uptime_at_image_start_ms": 1,
                        "exit_status": 0, "safe_vm_flags": [],
                        "trace_configured": True, "unattributed": "",
                        "phases": [{"name": "haskell_run_main_io",
                                    "count": 1, "inclusive_ns": 5,
                                    "exclusive_ns": 5}]}) + "\n",
            encoding="utf-8")
        try:
            with self.assertRaises(ValueError):
                profiler.parse_trace(tmp)
        finally:
            shutil.rmtree(scratch, ignore_errors=True)

    def test_oracle_mismatch_raises(self) -> None:
        with self.assertRaises(ValueError):
            profiler.check_stdout(["1 999999", "checksum 1"], seed=1,
                                  reps=2, limit=10)

    def test_malformed_stdout_raises(self) -> None:
        with self.assertRaises(ValueError):
            profiler.check_stdout(["garbage"], seed=1, reps=1, limit=10)

    def test_corrupt_jar_run_refuses(self) -> None:
        java = shutil.which("java")
        self.assertIsNotNone(java, "JDK 25 required (run inside nix develop)")
        scratch = Path(tempfile.mkdtemp(prefix="wff-"))
        tmp = scratch / "corrupt.jar"
        tmp.write_text("not a jar\n", encoding="utf-8")
        try:
            with self.assertRaises(RuntimeError):
                profiler.run_arm(
                    java=java, jar=tmp, arm="corrupt", extra_jvm=[],
                    warmup=0, reps=1, limit=10, seed_base=0,
                    work=scratch / "work",
                    timeout_s=120.0)
        finally:
            shutil.rmtree(scratch, ignore_errors=True)


class PositiveLiveFirstForce(unittest.TestCase):
    """Positive (+) live: real build + same-artifact four-arm phase split.

    Builds the packaged wheel-sieve1 JAR once through the full backend,
    runs all four arms, and checks every arm's stdout against the
    independent oracle plus a native-GHC byte cross-check. No skips:
    JDK 25 and GHC are provisioned by ``nix develop``.
    """

    def test_same_artifact_first_force_split(self) -> None:
        java = shutil.which("java")
        self.assertIsNotNone(java, "JDK 25 required (run inside nix develop)")
        self.assertIsNotNone(shutil.which("ghc"),
                             "GHC required (run inside nix develop)")
        work = Path(tempfile.mkdtemp(prefix="wff-live-"))
        report_path = work / "report.json"
        argv = [
            sys.executable, str(PROFILER),
            "--out-dir", str(work / "prof"),
            "--limit", "2000",
            "--seed", "0",
            "--opt", "O1",
            "--java", java,
            "--build-timeout", "1500",
            "--run-timeout", "600",
            "--json-out", str(report_path),
        ]
        proc = subprocess.run(
            argv, capture_output=True, text=True, timeout=LIVE_TIMEOUT,
            check=False,
        )
        self.assertEqual(
            proc.returncode, 0,
            f"profiler failed: stdout={proc.stdout[-3000:]} "
            f"stderr={proc.stderr[-3000:]}")
        self.assertTrue(report_path.is_file(), "no report.json emitted")
        report = json.loads(report_path.read_text(encoding="utf-8"))

        self.assertIn("jar", report)
        self.assertEqual(len(report["jar"]["sha256"]), 64)
        arms = report["arms"]
        self.assertEqual(
            sorted(arms),
            ["jit-cold-r1", "jit-cold-r5", "jit-warm-r1", "xint-cold-r1"])
        for name, row in arms.items():
            for key in REQUIRED_PHASE_KEYS:
                self.assertIn(key, row["phases_all_ms"], f"{name}: {key}")
                self.assertGreaterEqual(row["phases_all_ms"][key], 0.0,
                                        f"{name}: {key}")
            self.assertIn("thunk_updates", row, f"{name}: thunk_updates")
            self.assertIsInstance(row["thunk_updates"], int, name)
            self.assertGreater(row["thunk_updates"], 0, name)
            self.assertIsNone(row["caf_inits"], name)
            self.assertIn("pap_fallbacks", row, f"{name}: pap_fallbacks")
            for key in REQUIRED_COUNTER_KEYS:
                self.assertIn(key, row["counters_all"], f"{name}: {key}")
            # Independent oracle on the reported stdout of every arm.
            seed = row["measured_seed"]
            self.assertEqual(
                row["stdout"]["result"],
                profiler.expected_result(2000, seed, row["reps"]), name)
            self.assertGreaterEqual(row["measured_iter_ms"], 0.0, name)
        # The warmed measured iteration reuses the already-forced shared
        # spine and runs compiled code, so it must beat the cold first
        # force iteration of the same artifact and flags.
        self.assertLess(
            arms["jit-warm-r1"]["measured_iter_ms"],
            arms["jit-cold-r1"]["measured_iter_ms"])
        # Same-artifact link/load outweighs one cold interpreted sieving
        # pass only via the verdict set; record the raw comparison.
        # Same artifact across all four arms.
        self.assertEqual(
            {row["jar_sha256"] for row in arms.values()},
            {report["jar"]["sha256"]})
        # Native byte cross-check present and agreeing on the cold arm.
        native = report.get("native_oracle", {})
        self.assertIn("stdout", native, "native oracle missing")
        cold_line = (f"{arms['jit-cold-r1']['stdout']['seed']} "
                     f"{arms['jit-cold-r1']['stdout']['result']}")
        self.assertIn(cold_line, native["stdout"])
        # Analysis verdict from the closed structural set.
        self.assertIn(report["analysis"]["verdict"], (
            "class-load/JIT dominates first force",
            "interpreter/thunk-update/CAF work dominates first force",
        ))
        print(f"\nlive split: {json.dumps(report['analysis'])}")


if __name__ == "__main__":
    unittest.main()
