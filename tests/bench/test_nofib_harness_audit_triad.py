# SPDX-License-Identifier: Apache-2.0
"""NoFib harness audit triad: ``secretary`` root cause + analyzer fail-closed.

INV-QUAL-007 triad for the ``wt-nofib-harness`` audit lane:

* ``spectral/secretary`` ``blocked: compile-failed`` in ``job-0663``
  (``run_nofib --speed fast``): both compilers reported GHC-87110
  ``Could not find module 'System.Random'`` because the bare oracle
  toolchain ships no ``random`` unit and the campaign revision predated
  the vendored ``random-1.1`` SRC_DEPS staging (the record carries no
  ``staged_dep_sources``). The fix is the pinned vendored-sources
  staging (identical ``.hs`` on ``-i`` for both compilers, pre-1.2
  ``StdGen`` stream matching ``secretary.stdout``) — locked here by
  wiring positives, with no valid test excluded and no threshold
  weakened (INV-TEST-003).
* ``scripts/analyze_nofib_scaling.py`` fail-closed gaps found in the
  same audit: ``_load_ok`` admitted ``bool`` timings (``True`` forged a
  ``1.0`` ms median and ratio) and ``inf`` timings (``inf`` ratios
  leaked into the scaling report); zero-input invocation exited 0 with
  an empty success-looking report; an unreadable/corrupt JSON input
  died with a raw traceback; and ``--min-native-delta-ms 0`` armed a
  ``ZeroDivisionError`` on identical fast/slow timings instead of
  refusing fail-fast.

Each defect carries regression (exact failing-first shape), positive
(valid boundary/real-corpus behavior preserved), and negative
(refusal/adversarial, fail-closed) coverage. Everything is hermetic:
synthetic JSON trees and pure-function calls, no nofib tree, no JVM.
"""
from __future__ import annotations

import contextlib
import io
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
HARNESS = ROOT / "benchmarks" / "harness"
for _entry in (str(SCRIPTS), str(HARNESS)):
    if _entry not in sys.path:
        sys.path.insert(0, _entry)

import analyze_nofib_scaling as A  # noqa: E402
import run_nofib as nofib  # noqa: E402


def _write_campaign(payload: object) -> Path:
    handle = tempfile.NamedTemporaryFile(
        "w", suffix=".json", delete=False, encoding="utf-8")
    with handle:
        json.dump(payload, handle)
    return Path(handle.name)


def _ok_row(benchmark: str, native_ms: object, jvm_ms: object,
            category: str = "imaginary") -> dict:
    return {
        "benchmark": benchmark,
        "category": category,
        "status": "ok (byte-identical)",
        "native_ms_median": native_ms,
        "jvm_ms_median": jvm_ms,
    }


def _run_main(argv: list[str]) -> tuple[int, str, str]:
    out, err = io.StringIO(), io.StringIO()
    with mock.patch.object(sys, "argv", ["analyze_nofib_scaling", *argv]):
        with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
            code = A.main()
    return code, out.getvalue(), err.getvalue()


# ---------------------------------------------------------------------------
# Regression: exact failing-first shapes (fail before the fix, pass after)
# ---------------------------------------------------------------------------

class BoolTimingRegressionTests(unittest.TestCase):
    """``True`` timings forged ``1.0`` ms medians and ratios."""

    def test_bool_native_timing_refused(self) -> None:
        path = _write_campaign(
            {"results": [_ok_row("tak", True, 2.0)]})
        try:
            self.assertEqual(A._load_ok(path), {})
        finally:
            path.unlink()

    def test_bool_jvm_timing_refused(self) -> None:
        path = _write_campaign(
            {"results": [_ok_row("tak", 100.0, False)]})
        try:
            self.assertEqual(A._load_ok(path), {})
        finally:
            path.unlink()


class InfiniteTimingRegressionTests(unittest.TestCase):
    """``inf`` medians leaked ``inf`` ratios into the scaling report."""

    def test_infinite_jvm_timing_refused(self) -> None:
        path = _write_campaign(
            {"results": [_ok_row("tak", 100.0, float("inf"))]})
        try:
            self.assertEqual(A._load_ok(path), {})
        finally:
            path.unlink()

    def test_negative_infinite_native_timing_refused(self) -> None:
        path = _write_campaign(
            {"results": [_ok_row("tak", float("-inf"), 200.0)]})
        try:
            self.assertEqual(A._load_ok(path), {})
        finally:
            path.unlink()

    def test_nan_timing_refused(self) -> None:
        path = _write_campaign(
            {"results": [_ok_row("tak", float("nan"), 200.0)]})
        try:
            self.assertEqual(A._load_ok(path), {})
        finally:
            path.unlink()


class InvocationRegressionTests(unittest.TestCase):
    """Empty/corrupt invocations must refuse (exit 2), never pass silent."""

    def test_no_inputs_refused(self) -> None:
        code, _out, err = _run_main([])
        self.assertEqual(code, 2)
        self.assertIn("at least one", err)

    def test_zero_min_delta_refused(self) -> None:
        fast = _write_campaign({"results": [_ok_row("tak", 100.0, 200.0)]})
        try:
            code, _out, err = _run_main(
                ["--fast", str(fast), "--min-native-delta-ms", "0"])
        finally:
            fast.unlink()
        self.assertEqual(code, 2)
        self.assertIn("min-native-delta-ms", err)

    def test_negative_min_delta_refused(self) -> None:
        fast = _write_campaign({"results": [_ok_row("tak", 100.0, 200.0)]})
        try:
            code, _out, _err = _run_main(
                ["--fast", str(fast), "--min-native-delta-ms", "-5"])
        finally:
            fast.unlink()
        self.assertEqual(code, 2)

    def test_missing_file_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            missing = str(Path(tmp) / "absent.json")
            code, _out, err = _run_main(["--fast", missing])
        self.assertEqual(code, 2)
        self.assertIn("cannot read", err)

    def test_malformed_json_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.json"
            bad.write_text("{not json", encoding="utf-8")
            code, _out, err = _run_main(["--fast", str(bad)])
        self.assertEqual(code, 2)
        self.assertIn("invalid NoFib JSON", err)


# ---------------------------------------------------------------------------
# Positive: valid boundary/real-corpus behavior preserved
# ---------------------------------------------------------------------------

class ValidScalingPositiveTests(unittest.TestCase):
    """Genuine ``ok`` rows still flow through with exact ratios."""

    def test_int_and_float_medians_admitted(self) -> None:
        path = _write_campaign({"results": [
            _ok_row("tak", 100, 200.0),
            _ok_row("queens", 50.0, 75, category="spectral"),
        ]})
        try:
            loaded = A._load_ok(path)
        finally:
            path.unlink()
        self.assertAlmostEqual(loaded["imaginary/tak"]["ratio"], 2.0)
        self.assertAlmostEqual(loaded["spectral/queens"]["ratio"], 1.5)

    def test_legacy_schema_keys_admitted(self) -> None:
        path = _write_campaign({"benchmarks": [{
            "name": "tak",
            "category": "imaginary",
            "status": "ok (byte-identical)",
            "native_median_ms": 100.0,
            "jvm_median_ms": 150.0,
            "args": ["27", "16", "8"],
        }]})
        try:
            loaded = A._load_ok(path)
        finally:
            path.unlink()
        self.assertAlmostEqual(loaded["imaginary/tak"]["ratio"], 1.5)
        self.assertEqual(loaded["imaginary/tak"]["args"], ["27", "16", "8"])

    def test_scaling_math_exact(self) -> None:
        fast = {"imaginary/tak": {"native_ms": 100.0, "jvm_ms": 400.0,
                                 "ratio": 4.0, "args": []}}
        slow = {"imaginary/tak": {"native_ms": 200.0, "jvm_ms": 1000.0,
                                 "ratio": 5.0, "args": []}}
        rows = A.compute_scaling_rows(fast, {}, slow,
                                      min_native_delta_ms=25.0)
        self.assertEqual(len(rows), 1)
        row = rows[0]
        self.assertAlmostEqual(row["native_scale"], 2.0)
        self.assertAlmostEqual(row["jvm_scale"], 2.5)
        self.assertAlmostEqual(row["amplification"], 1.25)
        self.assertAlmostEqual(row["marginal_ratio"], 6.0)

    def test_single_speed_row_shape(self) -> None:
        fast = {"imaginary/tak": {"native_ms": 100.0, "jvm_ms": 200.0,
                                 "ratio": 2.0, "args": []}}
        rows = A.compute_scaling_rows(fast, {}, {},
                                      min_native_delta_ms=25.0)
        self.assertEqual(rows[0]["native_scale"], None)
        self.assertEqual(rows[0]["marginal_ratio"], None)
        md = A.render_markdown(rows)
        self.assertIn("imaginary/tak", md)

    def test_full_main_run_ok(self) -> None:
        fast = _write_campaign({"results": [_ok_row("tak", 100.0, 200.0)]})
        slow = _write_campaign({"results": [_ok_row("tak", 200.0, 500.0)]})
        try:
            code, out, _err = _run_main(
                ["--fast", str(fast), "--slow", str(slow)])
        finally:
            fast.unlink()
            slow.unlink()
        self.assertEqual(code, 0)
        self.assertIn("imaginary/tak", out)


class SecretaryWiringPositiveTests(unittest.TestCase):
    """The job-0663 root cause stays fixed: vendored, never excluded."""

    def test_secretary_still_vendors_random_1_1(self) -> None:
        self.assertEqual(
            nofib.nofib_deps_for("spectral/secretary"), ["random-1.1"])

    def test_secretary_strips_only_random_package(self) -> None:
        self.assertEqual(
            nofib.strip_dep_packages(["-package", "random"], ["random"]),
            [])
        self.assertEqual(
            nofib.strip_dep_packages(["-package", "base"], ["random"]),
            ["-package", "base"])

    def test_secretary_fast_speed_takes_no_args(self) -> None:
        mode, args = nofib.resolve_speed_args({}, "fast")
        self.assertEqual((mode, args), ("none", []))

    def test_secretary_needs_no_stdin(self) -> None:
        self.assertIsNone(
            nofib.required_stdin_name("secretary", {"text": ""}, "fast"))

    def test_seed_canary_agreement_passes(self) -> None:
        native = {("27", "16", "8"): b"stream-8\n",
                  ("27", "16", "7"): b"stream-7\n"}
        jvm = dict(native)
        self.assertTrue(nofib.verify_two_seed_canary(
            lambda argv: native.get(tuple(argv)),
            lambda argv: jvm.get(tuple(argv)),
            [["27", "16", "8"], ["27", "16", "7"]]))


# ---------------------------------------------------------------------------
# Negative: corrupt/adversarial inputs fail closed, never averaged in
# ---------------------------------------------------------------------------

class CorruptInputNegativeTests(unittest.TestCase):
    """Bad rows and files are refused, never silently averaged in."""

    def test_wrong_shape_top_level_refused(self) -> None:
        path = _write_campaign([_ok_row("tak", 100.0, 200.0)])
        try:
            with self.assertRaises(ValueError):
                A._load_ok(path)
        finally:
            path.unlink()

    def test_non_list_results_refused(self) -> None:
        path = _write_campaign({"results": {"tak": 1}})
        try:
            with self.assertRaises(ValueError):
                A._load_ok(path)
        finally:
            path.unlink()

    def test_non_dict_rows_skipped_around_valid_row(self) -> None:
        path = _write_campaign({"results": [
            "garbage", 42, None, _ok_row("tak", 100.0, 200.0)]})
        try:
            loaded = A._load_ok(path)
        finally:
            path.unlink()
        self.assertEqual(set(loaded), {"imaginary/tak"})

    def test_zero_negative_and_string_timings_refused(self) -> None:
        path = _write_campaign({"results": [
            _ok_row("a", 0, 200.0),
            _ok_row("b", -5.0, 200.0),
            _ok_row("c", "100", "200"),
            _ok_row("d", None, 200.0),
            _ok_row("e", 100.0, 200.0),
        ]})
        try:
            loaded = A._load_ok(path)
        finally:
            path.unlink()
        self.assertEqual(set(loaded), {"imaginary/e"})

    def test_blocked_rows_never_enter_ratios(self) -> None:
        path = _write_campaign({"results": [
            {"benchmark": "mate", "category": "spectral",
             "status": "blocked: stdout-mismatch",
             "native_ms_median": 100.0, "jvm_ms_median": 200.0},
            {"benchmark": "tak", "category": "imaginary",
             "status": "blocked: jvm-run-failed",
             "native_ms_median": 100.0, "jvm_ms_median": 200.0},
        ]})
        try:
            loaded = A._load_ok(path)
        finally:
            path.unlink()
        self.assertEqual(loaded, {})


class OracleEnforcementNegativeTests(unittest.TestCase):
    """Byte-identity is never true on failure, timeout, or divergence."""

    def test_timeout_with_equal_bytes_is_not_identical(self) -> None:
        verdict = nofib.decide(0, "timeout", b"same\n",
                               0, None, b"same\n", None)
        self.assertFalse(verdict["ok"])
        self.assertFalse(verdict["byte_identical"])
        self.assertEqual(verdict["status"], "blocked: native-run-failed")

    def test_divergent_stdout_reports_first_offset(self) -> None:
        verdict = nofib.decide(0, None, b"abc\n", 0, None, b"abd\n", None)
        self.assertFalse(verdict["ok"])
        self.assertFalse(verdict["byte_identical"])
        self.assertEqual(verdict["status"], "blocked: stdout-mismatch")
        self.assertIn("first-diff=2", verdict["blocker"])

    def test_incomplete_forks_refused(self) -> None:
        good = {"fork": 0, "status": 0, "ended": None, "wall_ms": 10.0,
                "stdout_bytes": 2, "stdout_sha256": "uncompared"}
        verdict = nofib.evaluate_verdict(
            native_runs=[dict(good)], jvm_runs=[], forks=1,
            native_stdout=b"a\n", jvm_stdout=b"a\n", golden=None)
        self.assertFalse(verdict["ok"])
        self.assertEqual(verdict["status"], "blocked: incomplete-forks")

    def test_seed_canary_rejects_constant_stdout(self) -> None:
        # A prebaked-output cheat: identical bytes across seeds on both
        # sides must fail even though the sides agree with each other.
        self.assertFalse(nofib.verify_two_seed_canary(
            lambda argv: b"constant\n",
            lambda argv: b"constant\n",
            [["10"], ["11"]]))

    def test_seed_canary_rejects_side_disagreement(self) -> None:
        self.assertFalse(nofib.verify_two_seed_canary(
            lambda argv: b"native\n",
            lambda argv: b"jvm\n",
            [["10"], ["11"]]))

    def test_run_tracked_timeout_reaps_group(self) -> None:
        before = set(nofib._ACTIVE_CHILD_PGIDS)
        with self.assertRaises(subprocess.TimeoutExpired):
            nofib.run_tracked(["/bin/sleep", "30"], cwd=Path("/tmp"),
                              env=nofib.child_env(), timeout=0.2)
        self.assertEqual(set(nofib._ACTIVE_CHILD_PGIDS), before)


if __name__ == "__main__":
    unittest.main()
