# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for slot 12: the resume-then-repause lost-ack race.

``GhcdConcurrencyLitmusCheck`` leg B2 pins the exact interleaving where a
worker parked in generation N's ``PauseControl.onSafePoint`` wait misses the
whole ``RUNNING`` window of a back-to-back ``resume(); requestPause();`` pair
and — with the old single-shot acknowledge-before-the-loop shape — parks
forever without acknowledging generation N+1 (``resume-restores-running``
times out). The fix re-evaluates the ``slot.seen``/``generation`` cursor on
every loop wakeup (see Note [Resume-then-repause acknowledgement] in the
harness). This module is the ``+``/``-``/regression triad for that fix,
built and run with ``javac``/``java`` on PATH using JDK 25 (direct compiler
invocations, no build-tool lock contention).

INV-QUAL-007 triad mapping (all legs live in
``ghcjvm.rts.GhcdConcurrencyLitmusCheck``):

* regression: the exact reproducer — the rapid
  ``pause -> resume -> requestPause`` tight loop with zero delay between
  resume and repause (``pause-resume-repause-tight-loop``), which fails on
  round 0 before the fix and passes every round after it, plus the
  pre-existing ``resume-restores-running`` episode-reuse leg it unflakes.
* positive (+): valid pause/step/resume/repause cycles under concurrency —
  multi-party rapid cycles with all acknowledgements and forward progress
  (``pause-resume-repause-multiparty-rounds``,
  ``pause-resume-repause-multiparty-progress``) and step-then-resume-repause
  with an exact trap firing per round (``step-resume-repause-rounds``),
  alongside the ``DapRuntimeGateCheck`` episode staying green.
* negative (-): illegal state transitions refuse deterministically
  (``resume-while-stepping-refuses``, ``repause-while-stepping-refuses``,
  ``second-step-while-stepping-refuses``), unprompted waits refuse or time
  out instead of hanging (``await-paused-while-running-refuses``,
  ``step-done-without-step-times-out``), and an expired safe-point deadline
  fails closed promptly (``expired-safe-point-fails-closed``,
  ``expired-safe-point-prompt``); malformed CLI arguments exit 2.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/GhcdConcurrencyLitmusCheck.java"
JAVA_GATE = ROOT / "jvm/rts/src/ghcjvm/rts/DapRuntimeGate.java"
JAVA_SHADOW = ROOT / "jvm/rts/src/ghcjvm/rts/ShadowEvalContext.java"
GATE_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/DapRuntimeGateCheck.java"
CHECK_CLASS = "ghcjvm.rts.GhcdConcurrencyLitmusCheck"
GATE_CLASS = "ghcjvm.rts.DapRuntimeGateCheck"

# Regression legs: the exact lost-ack interleaving pinned end to end.
REGRESSION_MARKERS = (
    "pause-resume-repause-tight-loop",
    "pause-resume-repause-tight-loop-no-livelock",
    "pause-resume-repause-tight-loop-no-worker-error",
    "pause-resume-repause-tight-loop-all-acked",
    "resume-restores-running",
)

# Positive legs: valid pause/step/resume/repause cycles that must stay green.
POSITIVE_MARKERS = (
    "pause-resume-repause-multiparty-rounds",
    "pause-resume-repause-multiparty-no-livelock",
    "pause-resume-repause-multiparty-no-worker-error",
    "pause-resume-repause-multiparty-all-acked",
    "step-resume-repause-rounds",
    "step-resume-repause-all-acked",
    "step-resume-repause-no-livelock",
    "refusal-episode-pauses",
    "refusal-step-accepted",
)

# Negative legs: refusals and fail-closed behaviour.
NEGATIVE_MARKERS = (
    "resume-while-stepping-refuses",
    "repause-while-stepping-refuses",
    "second-step-while-stepping-refuses",
    "step-done-without-step-times-out",
    "await-paused-while-running-refuses",
    "expired-safe-point-fails-closed",
    "expired-safe-point-prompt",
    "refusal-parker-reaped",
)

# Tokens the harness source must carry (the slot 12 regression vocabulary).
HARNESS_TOKENS = (
    "Resume-then-repause acknowledgement",
    "pauseResumeRepauseTightLoop",
    "pauseResumeRepauseMultiparty",
    "stepThenResumeRepause",
    "resumeRepauseRefusals",
    "slot.seen",
    "pause-resume-repause-tight-loop",
    "pause-resume-repause-multiparty-rounds",
    "step-resume-repause-rounds",
    "resume-while-stepping-refuses",
    "repause-while-stepping-refuses",
    "expired-safe-point-fails-closed",
)

# Consecutive back-to-back harness executions: the rapid
# resume/requestPause interleaving must be exercised cleanly with zero
# flakes on every run.
REPEAT_RUNS = 3


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_check(tmp: Path) -> Path:
    """Strict-javac the harness and the gate check; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(JAVA_CHECK), str(GATE_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_harness(classes: Path) -> subprocess.CompletedProcess:
    return subprocess.run(
        [shutil.which("java"), "-ea", "-Xmx2g", "-cp", str(classes), CHECK_CLASS],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300)


class ResumeFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The harness and its inspected subjects are in place."""
        for path in (JAVA_CHECK, JAVA_GATE, JAVA_SHADOW, GATE_CHECK):
            self.assertTrue(path.is_file(), "missing companion file: " + str(path))

    def test_harness_carries_resume_vocabulary(self) -> None:
        """Regression vocabulary: every slot 12 triad leg is in the harness."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        for token in HARNESS_TOKENS:
            self.assertIn(token, check, "harness leg missing: " + token)
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn('"%s"' % marker, check, "harness leg missing: " + marker)

    def test_harness_runs_without_gradle(self) -> None:
        """The harness and this triad build with javac on PATH, no build tool."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        for token in ("gradlew", "build.gradle", "settings.gradle"):
            self.assertNotIn(token, check, "build-tool coupling: " + token)
        # Every external tool this triad invokes must be the JDK on PATH.
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac"},
                             "triad invokes non-JDK tools: %s" % sorted(tools))

    def test_companion_file_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on the harness: %r" % (findings,))


class JavaGhcdResumeRestoresRunning(unittest.TestCase):
    def test_regression_runs_green_repeatedly(self) -> None:
        """Back-to-back harness runs: the race reproducer passes every time."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: resume run deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="ghcd-resume-classes-") as tmp:
            classes = _build_check(Path(tmp))
            for run in range(REPEAT_RUNS):
                proc = _run_harness(classes)
                self.assertEqual(
                    proc.returncode, 0,
                    "run %d/%d failed:\n%s\n%s"
                    % (run + 1, REPEAT_RUNS,
                       proc.stderr[-4000:], proc.stdout[-4000:]))
                for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
                    self.assertIn("ok " + marker, proc.stdout,
                                  "run %d missing leg marker: %s" % (run + 1, marker))
                self.assertNotIn("FAIL ", proc.stdout,
                                 "run %d leg failed:\n%s" % (run + 1, proc.stdout[-4000:]))
                tally = re.search(r"GhcdConcurrencyLitmusCheck: (\d+)/(\d+) legs green",
                                  proc.stdout)
                self.assertIsNotNone(tally, "run %d missing tally" % (run + 1,))
                self.assertEqual(tally.group(1), tally.group(2),
                                 "run %d tally mismatch" % (run + 1,))

    def test_gate_check_stays_green(self) -> None:
        """DapRuntimeGateCheck is intact beside the harness change."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: gate run deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="ghcd-resume-gate-") as tmp:
            classes = _build_check(Path(tmp))
            proc = subprocess.run(
                [shutil.which("java"), "-ea", "-Xmx2g", "-cp", str(classes), GATE_CLASS],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "gate check failed:\n" + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertNotIn("FAIL ", proc.stdout, "a gate leg failed:\n" + proc.stdout[-4000:])
        self.assertIn("DapRuntimeGateCheck: all green", proc.stdout,
                      "gate check missing final line:\n" + proc.stdout[-2000:])

    def test_bad_cli_args_refuse_with_exit_2(self) -> None:
        """Malformed scale arguments exit 2 instead of running degenerate stress."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: CLI refusal deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="ghcd-resume-cli-") as tmp:
            classes = _build_check(Path(tmp))
            for argv in (["bogus"], ["0"], ["5"], ["1", "2"]):
                proc = subprocess.run(
                    [shutil.which("java"), "-cp", str(classes), CHECK_CLASS] + argv,
                    cwd=str(ROOT), capture_output=True, text=True, timeout=120)
                self.assertEqual(proc.returncode, 2,
                                 "argv %r exited %d, stderr:\n%s" % (
                                     argv, proc.returncode, proc.stderr[-2000:]))
                self.assertIn("usage:", proc.stderr, "argv %r printed no usage" % (argv,))


if __name__ == "__main__":
    unittest.main()
