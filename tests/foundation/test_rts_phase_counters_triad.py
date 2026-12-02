# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for lane rts-phase-counters: default-off RTS counters.

The Java check class under test is ``ghcjvm.rts.RtsPhaseCountersCheck``:
it pins the ``ghcjvm.rts.counters`` (``RtsCounters``) contract end to end —
throwTo direct / Slice-G masked-slot / queued slow-path / dead outcomes,
fiber park/wake pairing, carrier-pool hit vs fresh alloc, synchronous
catch# handler transfer vs flat-handler Pap fallback, STM root starts and
flat/general vs conflict/retry/abort/direct outcomes, and thunk
black-hole claims vs update-frame pushes.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the Java check pins the exact pre-existing functional
  outcomes leg by leg (throwTo acks across masked/escalated/direct/dead,
  park-then-wake state transitions, sync inline transfer depth, STM
  commit/abort/conflict/retry outcomes, carrier reuse, thunk claim
  pairing); the static legs below pin the exact counter names, the
  single-property gate, the zero-overhead guard shape, and the untouched
  files, so any behavioural reproducer regression fails here first.
* positive (+): valid general, boundary, and mode-crossing inputs pass end
  to end — masked then escalated throwTo, unmasked direct delivery, dead
  target ack, park/wake round-trip, inline sync transfer, cold Pap
  materialization, flat/general STM commits, conflict/retry/abort
  outcomes, dispatcher-bypass atomically commits, carrier hit vs miss,
  and claim/push pairing — green live in default and fastRuntime modes
  with deterministic per-mode counter totals parsed from the closing
  ``rts.counters`` report line, plus the additive ``rts_counters`` trace
  record beside the byte-identical phase schema.
* negative (-): invalid and adverse inputs fail closed deterministically —
  null throwTo endpoints refuse with zero counter movement, an illegal
  fork mask refuses before any checkout or allocation, an empty-read-set
  retry aborts instead of parking, and garbage/``false`` property values
  leave counting disabled (silent, all-zero, exit 0).

The Java check runs live whenever a JDK plus built RTS classes are present
(otherwise those legs skip loudly instead of faking green).
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_TEST = REPO_ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
COUNTERS_SRC = RTS_SRC / "RtsCounters.java"
CHECK_SRC = RTS_TEST / "RtsPhaseCountersCheck.java"
CHECK_MAIN = "ghcjvm.rts.RtsPhaseCountersCheck"

# Files this lane may touch under jvm/rts/src (plus the two new files).
# BigNatOps.java and every other RTS source must not reference counters.
ALLOWED_COUNTER_FILES = {
    "RtsCounters.java",
    "Capability.java",
    "Fiber.java",
    "Scheduler.java",
    "CatchFrame.java",
    "StmTxn.java",
    "AtomicallyFrame.java",
    "StartupTimings.java",
    "Thunk.java",
}

# Canonical counter order (reportJson declaration order, ALL_ZEROS order).
COUNTER_KEYS = [
    "throwToDirect",
    "throwToMaskedSlot",
    "throwToSlowBlocked",
    "throwToSlowDelivered",
    "throwToDead",
    "fiberPark",
    "fiberWake",
    "carrierPoolHit",
    "carrierPoolMiss",
    "syncHandlerTransfer",
    "syncPapFallback",
    "stmRootStarted",
    "stmFlatCommit",
    "stmGeneralCommit",
    "stmConflictRetry",
    "stmRetryPark",
    "stmAbort",
    "stmDirectCommit",
    "blackholeClaim",
    "updateFramePush",
]

# Exact cumulative totals the Java check prints (closing report line).
EXPECTED_DEFAULT_ON = {
    "throwToDirect": 0,
    "throwToMaskedSlot": 0,
    "throwToSlowBlocked": 2,
    "throwToSlowDelivered": 1,
    "throwToDead": 1,
    "fiberPark": 1,
    "fiberWake": 1,
    "carrierPoolHit": 0,
    "carrierPoolMiss": 2,
    "syncHandlerTransfer": 0,
    "syncPapFallback": 0,
    "stmRootStarted": 10,
    "stmFlatCommit": 5,
    "stmGeneralCommit": 1,
    "stmConflictRetry": 1,
    "stmRetryPark": 1,
    "stmAbort": 2,
    "stmDirectCommit": 2,
    "blackholeClaim": 2,
    "updateFramePush": 1,
}

EXPECTED_FAST_ON = {
    "throwToDirect": 1,
    "throwToMaskedSlot": 1,
    "throwToSlowBlocked": 1,
    "throwToSlowDelivered": 0,
    "throwToDead": 1,
    "fiberPark": 1,
    "fiberWake": 1,
    "carrierPoolHit": 1,
    "carrierPoolMiss": 1,
    "syncHandlerTransfer": 1,
    "syncPapFallback": 1,
    "stmRootStarted": 10,
    "stmFlatCommit": 5,
    "stmGeneralCommit": 1,
    "stmConflictRetry": 1,
    "stmRetryPark": 1,
    "stmAbort": 2,
    "stmDirectCommit": 2,
    "blackholeClaim": 2,
    "updateFramePush": 1,
}

EXPECTED_OK_COUNTS = {
    # (counters, fast): exact "N checks" totals pinned as parity.
    (False, False): 46,
    (False, True): 44,
    (True, False): 61,
    (True, True): 62,
}

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    next(iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))), Path("")),
)

BUILD_ROOT = Path(os.environ.get(
    "BUILD_ROOT", str(REPO_ROOT / ".build")))


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _rts_dir() -> Path | None:
    for base in (BUILD_ROOT / "jvm",):
        rts = base / "rts"
        if (rts / "ghcjvm" / "rts" / "MVar.class").exists():
            return rts
    return None


def _java() -> Path | None:
    if JAVA_HOME:
        cand = Path(str(JAVA_HOME)) / "bin" / "java"
        if cand.exists():
            return cand
    found = shutil.which("java")
    return Path(found) if found else None


def _run_java(rts: Path, tst: Path, main: str,
              props: dict[str, str] | None = None) -> subprocess.CompletedProcess[str]:
    java = _java()
    assert java is not None
    cmd = [str(java), "-Xmx1g"]
    for key, value in (props or {}).items():
        cmd.append(f"-D{key}={value}")
    cmd += ["-cp", str(rts) + os.pathsep + str(tst), main]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


def _report_line(stdout: str) -> str | None:
    for line in stdout.splitlines():
        if line.startswith("rts.counters "):
            return line[len("rts.counters "):]
    return None


def _ok_count(stdout: str) -> int:
    for line in stdout.splitlines():
        if line.startswith("rts-phase-counters ") and " checks failures " in line:
            return int(line.split()[1])
    raise AssertionError("no summary line in:\n" + stdout)


def _functional_oks(stdout: str) -> set[str]:
    # Functional legs only: count/parity probes differ by design across modes
    # (pc-count-*, pc-off-*, and the COUNTERS-only pc-neg-no-* delta guards).
    out = set()
    for line in stdout.splitlines():
        if line.startswith("ok pc-") and not line.startswith("ok pc-count-") \
                and not line.startswith("ok pc-off-") \
                and not line.startswith("ok pc-neg-no-"):
            out.add(line)
    return out


class StaticContract(unittest.TestCase):
    """Regression: the contract shape itself (no live JVM needed)."""

    def test_sources_exist(self) -> None:
        self.assertTrue(COUNTERS_SRC.is_file())
        self.assertTrue(CHECK_SRC.is_file())

    def test_scope_disjoint(self) -> None:
        # Only the lane-owned files may reference the counters helper.
        offenders = []
        for src in RTS_SRC.glob("*.java"):
            if src.name in ALLOWED_COUNTER_FILES:
                continue
            if "RtsCounters" in _read(src):
                offenders.append(src.name)
        self.assertEqual(offenders, [], f"scope breach: {offenders}")
        self.assertNotIn("RtsCounters", _read(RTS_SRC / "BigNatOps.java"))

    def test_single_property_gate(self) -> None:
        src = _read(COUNTERS_SRC)
        self.assertIn('"ghcjvm.rts.counters"', src)
        self.assertIn("public static final boolean ENABLED", src)
        # Exactly one System.getProperty read; everything else fails closed.
        self.assertEqual(src.count("System.getProperty"), 1)
        self.assertIn('"true".equalsIgnoreCase', src)

    def test_key_order_pinned(self) -> None:
        src = _read(COUNTERS_SRC)
        # Order inside reportJson (source escapes quotes, so match bare keys
        # after the renderer entry).
        body = src.split("public static String reportJson()", 1)[1]
        positions = [body.index(key) for key in COUNTER_KEYS]
        self.assertEqual(positions, sorted(positions), "report key order drifted")
        check = _read(CHECK_SRC)
        for key in COUNTER_KEYS:
            self.assertIn('"' + key + '"', check, key)
        self.assertEqual(list(EXPECTED_DEFAULT_ON), COUNTER_KEYS)
        self.assertEqual(list(EXPECTED_FAST_ON), COUNTER_KEYS)

    def test_zero_overhead_guards(self) -> None:
        # Every bump folds to nothing when disabled: the ENABLED guard is
        # the first statement of each bump, and the hot pushInfo fast path
        # is untouched (the update hook lives in the cold funnel only).
        src = _read(COUNTERS_SRC)
        self.assertGreater(src.count("if (!ENABLED) {\n      return;\n    }"), 15)
        fiber = _read(RTS_SRC / "Fiber.java")
        self.assertEqual(fiber.count("RtsCounters."), 2)  # parkImpl + pushInfoCold
        self.assertNotIn("RtsCounters", fiber.split("private void pushInfoCold")[0]
                         .split("public void pushInfo")[1])

    def test_no_benchmark_special_casing(self) -> None:
        for path in (COUNTERS_SRC, CHECK_SRC):
            src = _read(path).lower()
            self.assertNotIn("nofib", src, path.name)
        # The single "benchmark" mention allowed is the INV-QUAL-006 note in
        # the helper; the check cites the INV-QUAL-007 triad instead.
        self.assertIn("INV-QUAL-006", _read(COUNTERS_SRC))
        self.assertIn("INV-QUAL-007", _read(CHECK_SRC))
        for path in (COUNTERS_SRC, CHECK_SRC):
            self.assertLessEqual(_read(path).lower().count("benchmark"), 1, path.name)

    def test_regression_legs_pinned(self) -> None:
        check = _read(CHECK_SRC)
        for token in (
            "pc-throwto-masked-blocked",
            "pc-throwto-escalated-blocked",
            "pc-throwto-direct-delivered",
            "pc-throwto-dead",
            "pc-park-blocked",
            "pc-wake-ready",
            "pc-sync-transfer",
            "pc-pap-no-fault",
            "pc-papfree-continue",
            "pc-stm-flat",
            "pc-stm-abort",
            "pc-stm-conflict",
            "pc-stm-retry",
            "pc-stm-empty-abort",
            "pc-stm-general",
            "pc-direct-inline",
            "pc-direct-lazy",
            "pc-fork-fresh",
            "pc-thunk-claim",
            "pc-neg-null-target",
            "pc-neg-bad-mask",
            "pc-off-zeros",
        ):
            self.assertIn(token, check, token)

    def test_positive_legs_pinned(self) -> None:
        check = _read(CHECK_SRC)
        for token in (
            "pc-count-masked-slot",
            "pc-count-direct",
            "pc-count-dead",
            "pc-count-park",
            "pc-count-wake",
            "pc-count-transfer",
            "pc-count-pap",
            "pc-count-stm-flat",
            "pc-count-stm-general",
            "pc-count-stm-conflict",
            "pc-count-stm-retry",
            "pc-count-stm-abort",
            "pc-count-direct-commit",
            "pc-count-carrier-hit",
            "pc-count-fork-miss",
            "pc-count-claim",
            "pc-count-update",
            "pc-neg-no-count",
            "pc-neg-no-alloc",
        ):
            self.assertIn(token, check, token)


class LiveOffParity(unittest.TestCase):
    """Regression: counters OFF changes nothing (same verdicts, no output)."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts = _rts_dir()
        cls.java = _java()

    def _require_live(self) -> Path:
        if self.rts is None or self.java is None:
            self.skipTest(
                "live legs need a JDK plus built RTS classes "
                "(.build/jvm/rts); static legs above still ran"
            )
        assert self.rts is not None
        return self.rts

    def _run(self, props: dict[str, str] | None = None,
             fast: str | None = None) -> subprocess.CompletedProcess[str]:
        rts = self._require_live()
        tst = rts.parent / "rts-test"
        if not (tst / "ghcjvm" / "rts" / "RtsPhaseCountersCheck.class").exists():
            self.skipTest("RtsPhaseCountersCheck not built in this tree")
        merged = dict(props or {})
        if fast is not None:
            merged[fast] = "true"
        return _run_java(rts, tst, CHECK_MAIN, merged or None)

    def _assert_off(self, proc: subprocess.CompletedProcess[str],
                    expected_oks: int, label: str) -> None:
        self.assertEqual(
            proc.returncode, 0, f"{label}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}")
        self.assertIn(" failures 0", proc.stdout, label)
        self.assertEqual(_ok_count(proc.stdout), expected_oks, label)
        self.assertIsNone(_report_line(proc.stdout),
                          f"{label} printed a report line while disabled")

    def test_off_default_is_silent_parity(self) -> None:
        """Regression: OFF in default mode — green, silent, all-zero."""
        self._assert_off(self._run(), EXPECTED_OK_COUNTS[(False, False)], "off-default")

    def test_off_fast_is_silent_parity(self) -> None:
        """Regression: OFF in fastRuntime mode — green, silent, all-zero."""
        self._assert_off(self._run(fast="ghcjvm.fastRuntime"),
                         EXPECTED_OK_COUNTS[(False, True)], "off-fast")

    def test_functional_parity_off_vs_on(self) -> None:
        """Regression: enabling counters changes no functional verdict."""
        off = self._run()
        on = self._run(props={"ghcjvm.rts.counters": "true"})
        self.assertEqual(off.returncode, 0)
        self.assertEqual(on.returncode, 0)
        self.assertEqual(_functional_oks(off.stdout), _functional_oks(on.stdout),
                         "functional verdicts drifted when enabling counters")


class LiveOnDeterministic(unittest.TestCase):
    """Positive (+): deterministic exact counts when ON, per mode."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts = _rts_dir()
        cls.java = _java()

    def _require_live(self) -> Path:
        if self.rts is None or self.java is None:
            self.skipTest(
                "live legs need a JDK plus built RTS classes "
                "(.build/jvm/rts); static legs above still ran"
            )
        assert self.rts is not None
        return self.rts

    def _run_on(self, fast: str | None = None) -> subprocess.CompletedProcess[str]:
        rts = self._require_live()
        tst = rts.parent / "rts-test"
        if not (tst / "ghcjvm" / "rts" / "RtsPhaseCountersCheck.class").exists():
            self.skipTest("RtsPhaseCountersCheck not built in this tree")
        props = {"ghcjvm.rts.counters": "true"}
        if fast is not None:
            props[fast] = "true"
        return _run_java(rts, tst, CHECK_MAIN, props)

    def _assert_on(self, proc: subprocess.CompletedProcess[str],
                   expected: dict[str, int], expected_oks: int, label: str) -> None:
        self.assertEqual(
            proc.returncode, 0, f"{label}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}")
        self.assertIn(" failures 0", proc.stdout, label)
        self.assertEqual(_ok_count(proc.stdout), expected_oks, label)
        line = _report_line(proc.stdout)
        self.assertIsNotNone(line, f"{label} printed no report line while enabled")
        assert line is not None
        self.assertEqual(json.loads(line), expected, label)

    def test_on_default_exact_totals(self) -> None:
        """Positive (+): exact cumulative totals in default mode."""
        self._assert_on(self._run_on(), EXPECTED_DEFAULT_ON,
                        EXPECTED_OK_COUNTS[(True, False)], "on-default")

    def test_on_fast_exact_totals(self) -> None:
        """Positive (+): exact cumulative totals in fastRuntime mode."""
        self._assert_on(self._run_on(fast="ghcjvm.fastRuntime"), EXPECTED_FAST_ON,
                        EXPECTED_OK_COUNTS[(True, True)], "on-fast")

    def test_on_allow_ffi_matches_fast(self) -> None:
        """Positive (+): the allowUserFfi grant takes the same fast shapes."""
        proc = self._run_on(fast="ghcjvm.allowUserFfi")
        self._assert_on(proc, EXPECTED_FAST_ON,
                        EXPECTED_OK_COUNTS[(True, True)], "on-allowUserFfi")

    def test_on_is_byte_deterministic(self) -> None:
        """Positive (+): two identical runs print byte-identical lines."""
        first = _report_line(self._run_on().stdout)
        second = _report_line(self._run_on().stdout)
        self.assertIsNotNone(first)
        self.assertEqual(first, second)

    def test_trace_record_is_additive(self) -> None:
        """Positive (+): rts_counters rides the trace file; phases untouched."""
        rts = self._require_live()
        tst = rts.parent / "rts-test"
        with tempfile.TemporaryDirectory(prefix="pc-trace-") as tmp:
            trace = Path(tmp) / "trace.jsonl"
            java = _java()
            assert java is not None
            proc = subprocess.run(
                [str(java), "-Xmx1g", "-Dghcjvm.rts.counters=true",
                 f"-Dghcjvm.startup.trace={trace}",
                 "-cp", str(rts) + os.pathsep + str(tst), CHECK_MAIN],
                capture_output=True, text=True, timeout=300,
            )
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            lines = trace.read_text(encoding="utf-8").splitlines()
            self.assertEqual(len(lines), 2, lines)
            image_exit = json.loads(lines[0])
            counters_rec = json.loads(lines[1])
            # Phase schema untouched: no counters key, empty phases array.
            self.assertEqual(image_exit["boundary"], "image_exit")
            self.assertEqual(image_exit["phases"], [])
            self.assertNotIn("counters", image_exit)
            # Additive record: counters object, no phases key.
            self.assertEqual(counters_rec["boundary"], "rts_counters")
            self.assertEqual(counters_rec["counters"], EXPECTED_DEFAULT_ON)
            self.assertNotIn("phases", counters_rec)

    def test_trace_off_has_no_counters_record(self) -> None:
        """Regression: trace without counters keeps the single phase record."""
        rts = self._require_live()
        tst = rts.parent / "rts-test"
        with tempfile.TemporaryDirectory(prefix="pc-trace-off-") as tmp:
            trace = Path(tmp) / "trace.jsonl"
            java = _java()
            assert java is not None
            proc = subprocess.run(
                [str(java), "-Xmx1g", f"-Dghcjvm.startup.trace={trace}",
                 "-cp", str(rts) + os.pathsep + str(tst), CHECK_MAIN],
                capture_output=True, text=True, timeout=300,
            )
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            lines = trace.read_text(encoding="utf-8").splitlines()
            self.assertEqual(len(lines), 1, lines)
            self.assertNotIn("rts_counters", lines[0])


class LiveFailClosed(unittest.TestCase):
    """Negative (-): invalid property values and refused inputs stay silent."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts = _rts_dir()
        cls.java = _java()

    def _require_live(self) -> Path:
        if self.rts is None or self.java is None:
            self.skipTest(
                "live legs need a JDK plus built RTS classes "
                "(.build/jvm/rts); static legs above still ran"
            )
        assert self.rts is not None
        return self.rts

    def _run_prop(self, value: str) -> subprocess.CompletedProcess[str]:
        rts = self._require_live()
        tst = rts.parent / "rts-test"
        if not (tst / "ghcjvm" / "rts" / "RtsPhaseCountersCheck.class").exists():
            self.skipTest("RtsPhaseCountersCheck not built in this tree")
        return _run_java(rts, tst, CHECK_MAIN, {"ghcjvm.rts.counters": value})

    def test_garbage_value_fails_closed(self) -> None:
        """Negative (-): an invalid spelling behaves exactly as OFF."""
        proc = self._run_prop("maybe")
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIn(" failures 0", proc.stdout)
        self.assertIsNone(_report_line(proc.stdout))

    def test_false_value_stays_off(self) -> None:
        """Negative (-): explicit false stays silent."""
        proc = self._run_prop("false")
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIsNone(_report_line(proc.stdout))

    def test_case_insensitive_true_stays_on(self) -> None:
        """Positive (+): TRUE (any case) still opts in deterministically."""
        proc = self._run_prop("TRUE")
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        line = _report_line(proc.stdout)
        self.assertIsNotNone(line)
        assert line is not None
        self.assertEqual(json.loads(line), EXPECTED_DEFAULT_ON)


if __name__ == "__main__":
    unittest.main()
