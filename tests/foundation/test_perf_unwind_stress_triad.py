# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Lane 39 perf-unwind slice.

Deterministic JDK 25 catch-frame / stack-unwind stress and correctness,
built and run with ``javac``/``java`` on PATH using JDK 25 (direct
compiler invocations, no build-tool lock contention): the harness is
``ghcjvm.rts.PerfCatchUnwindStressCheck`` and this module is its
``+``/``-``/regression triad.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the newly pinned O(1) coverage this lane adds — the
  5000-deep single-jump proofs (``unwind-pure-depth-5000-fast``,
  ``unwind-nested-singleseg-depth-5000-fast``), the kill-switch
  differential (``diff-fast-agrees`` / ``diff-slow-agrees``: fast ==
  slow bit for bit), 5000-fold black-hole publication exactness
  (``unwind-bracket-depth-5000-blackholes``), and the 5000-link
  onException re-raise chain (``unwind-onexception-depth-5000-chain``).
  Without the harness these legs do not run anywhere; the suite
  additionally asserts the harness source carries the full leg
  vocabulary.
* positive (+): valid unwinding that must stay green — pure,
  nested-catch, bracket (mask + update interleaving), and onException
  (re-raise chain) shapes at depths 10/100/1000/5000, the single-segment
  O(1) verdict (``-fast`` legs) versus the documented multi-segment
  spill bail to the exact slow path (``-slow-bail`` legs), plus async
  ``throwTo`` during deep catch unwinding (masked defers while a sync
  raise wins; unmasked delivers through a 1000-frame deep catch).
* negative (-): refusals and fail-closed behaviour — ``uncaught-fault-
  closed`` (handler-less raise faults closed, never escapes),
  ``corrupt-lazy-null-handler-refuses``, ``corrupt-wide-refcount-
  refuses``, ``corrupt-wide-wordcount-refuses``,
  ``overflow-push-refuses``, the ``uncaught`` CLI mode (exit 1 with an
  ``uncaught`` stderr diagnostic), and malformed CLI arguments exiting 2
  with a usage message instead of running a degenerate configuration.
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
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfCatchUnwindStressCheck.java"
CHECK_CLASS = "ghcjvm.rts.PerfCatchUnwindStressCheck"

# Regression legs: the newly pinned coverage this lane adds.
REGRESSION_MARKERS = (
    "unwind-pure-depth-5000-fast",
    "unwind-nested-singleseg-depth-5000-fast",
    "unwind-bracket-depth-5000-blackholes",
    "unwind-onexception-depth-5000-chain",
    "diff-fast-agrees",
    "diff-slow-agrees",
)

# Positive legs: a stable sample across shapes, depths, and verdicts.
POSITIVE_SAMPLE_MARKERS = (
    "unwind-pure-depth-10-fast",
    "unwind-pure-depth-1000-fast",
    "unwind-nested-depth-10-fast",
    "unwind-nested-depth-100-fast",
    "unwind-nested-depth-1000-slow-bail",
    "unwind-nested-depth-5000-slow-bail",
    "unwind-nested-singleseg-depth-1000-fast",
    "unwind-bracket-depth-10-declined",
    "unwind-bracket-depth-100-blackholes",
    "unwind-bracket-depth-5000-reraise",
    "unwind-onexception-depth-10-fast",
    "unwind-onexception-depth-100-chain",
    "unwind-onexception-depth-1000-slow-bail",
    "unwind-onexception-depth-5000-masks",
    "async-masked-sync-first",
    "async-masked-still-queued",
    "async-deep-delivers",
    "async-deep-drained",
)

# Negative legs: refusals and fail-closed behaviour.
NEGATIVE_MARKERS = (
    "uncaught-fault-closed",
    "corrupt-lazy-null-handler-refuses",
    "corrupt-wide-refcount-refuses",
    "corrupt-wide-wordcount-refuses",
    "overflow-push-refuses",
)

# Exact per-family leg populations (the harness is deterministic: one
# bulk reserve per pure leg, incremental production-geometry pushes
# elsewhere, no randomness, no timing in any verdict).
FAMILY_COUNTS = {
    "unwind-pure-depth-": 28,
    "unwind-nested-depth-": 26,
    "unwind-nested-singleseg-depth-": 16,
    "unwind-bracket-depth-": 36,
    "unwind-onexception-depth-": 28,
}
EXPECTED_OK_LINES = 151

# Depths each shape family must cover.
DEPTHS = ("10", "100", "1000", "5000")

# Tokens the harness source must carry (the regression vocabulary).
HARNESS_TOKENS = (
    "PerfCatchUnwindStressCheck",
    "CatchFrame.push",
    "MaskFrame.push",
    "installUpdateFrameForTest",
    "tryClaimForTest",
    "raiseUser",
    "throwTo",
    "hasPendingAsync",
    "setZeroUpdateFastDisabled",
    "unwindZeroUpdateFast",
    "isTopSegmentOnly",
    "pushCompiledLazy2WithPop",
    "pushCompiledLazyWideWithPop",
    "10, 100, 1000, 5000",
    "checkNestedSingleSegment(1000)",
    "checkNestedSingleSegment(5000)",
    "usage:",
)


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
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(JAVA_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


class UnwindFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The Lane 39 harness is in place."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing harness: " + str(JAVA_CHECK))

    def test_harness_carries_leg_vocabulary(self) -> None:
        """Regression vocabulary: every triad leg is named in the harness."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        for token in HARNESS_TOKENS:
            self.assertIn(token, check, "harness missing: " + token)
        # Per-depth legs are composed at runtime ("unwind-pure-depth-" +
        # depth, verdict suffix in check()), so the suite asserts the family
        # fragments plus the fixed single-segment tag literals.
        for family in FAMILY_COUNTS:
            self.assertIn('"%s"' % family, check, "harness leg family missing: " + family)
        for suffix in ("-fast", "-slow-bail", "-blackholes", "-chain",
                       "-declined", "-reraise", "-outer-quiet"):
            self.assertIn('"%s"' % suffix, check, "harness leg suffix missing: " + suffix)
        # Fixed-spelling legs appear literally; depth-composed legs are
        # covered by the family-fragment plus suffix asserts above.
        for marker in (NEGATIVE_MARKERS
                       + tuple(m for m in POSITIVE_SAMPLE_MARKERS
                               if m.startswith("async-"))
                       + ("diff-fast-agrees", "diff-slow-agrees")):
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


class JavaPerfUnwindStress(unittest.TestCase):
    def test_java_check_runs_green_when_toolchain_present(self) -> None:
        """Live run of PerfCatchUnwindStressCheck; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: lane 39 run deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="lane39-unwind-classes-") as tmp:
            classes = _build_check(Path(tmp))
            proc = subprocess.run(
                [shutil.which("java"), "-ea", "-Xmx2g", "-cp", str(classes), CHECK_CLASS],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "Java check failed:\n" + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in (REGRESSION_MARKERS + POSITIVE_SAMPLE_MARKERS
                       + NEGATIVE_MARKERS):
            self.assertIn("ok " + marker, proc.stdout, "missing leg marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, "a leg failed:\n" + proc.stdout[-4000:])
        ok_lines = [line for line in proc.stdout.splitlines() if line.startswith("ok ")]
        self.assertEqual(len(ok_lines), EXPECTED_OK_LINES,
                         "leg inventory drift: %d ok lines" % len(ok_lines))
        for family, count in FAMILY_COUNTS.items():
            family_lines = [line for line in ok_lines if line.startswith("ok " + family)]
            self.assertEqual(len(family_lines), count,
                             "family %s has %d lines, want %d" % (
                                 family, len(family_lines), count))
        for depth in DEPTHS:
            for family in ("unwind-pure-depth-", "unwind-nested-depth-",
                           "unwind-bracket-depth-", "unwind-onexception-depth-"):
                self.assertTrue(any(("depth-" + depth + "-") in line
                                    for line in ok_lines
                                    if line.startswith("ok " + family)),
                                "depth %s missing in family %s" % (depth, family))
        tally = re.search(r"PerfCatchUnwindStressCheck: (\d+)/(\d+) legs green",
                          proc.stdout)
        self.assertIsNotNone(tally, "missing final tally:\n" + proc.stdout[-2000:])
        self.assertEqual(tally.group(1), tally.group(2), "tally numerator/denominator differ")
        self.assertEqual(int(tally.group(1)), len(ok_lines),
                         "tally does not match the ok lines")
        self.assertIn("PerfCatchUnwindStressCheck: %d/%d legs green" % (len(ok_lines),
                                                                       len(ok_lines)),
                      proc.stdout.splitlines(),
                      "final tally must be its own line")

    def test_bad_cli_args_refuse_with_exit_2(self) -> None:
        """Malformed scale arguments exit 2 instead of running a degenerate stress."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: CLI refusal deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="lane39-unwind-cli-") as tmp:
            classes = _build_check(Path(tmp))
            for argv in (["bogus"], ["0"], ["1", "2"], ["uncaught", "extra"]):
                proc = subprocess.run(
                    [shutil.which("java"), "-cp", str(classes), CHECK_CLASS] + argv,
                    cwd=str(ROOT), capture_output=True, text=True, timeout=120)
                self.assertEqual(proc.returncode, 2,
                                 "argv %r exited %d, stderr:\n%s" % (
                                     argv, proc.returncode, proc.stderr[-2000:]))
                self.assertIn("usage:", proc.stderr, "argv %r printed no usage" % (argv,))

    def test_uncaught_mode_exits_nonzero_with_stderr(self) -> None:
        """The uncaught CLI mode reports the fault on stderr and exits 1."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: uncaught mode deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="lane39-unwind-uncaught-") as tmp:
            classes = _build_check(Path(tmp))
            proc = subprocess.run(
                [shutil.which("java"), "-cp", str(classes), CHECK_CLASS, "uncaught"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 1,
                         "uncaught mode exited %d, stderr:\n%s" % (
                             proc.returncode, proc.stderr[-2000:]))
        self.assertIn("uncaught", proc.stderr, "uncaught stderr missing the fault")
        self.assertNotIn("ok ", proc.stdout, "uncaught mode must not report ok legs")

    def test_corrupt_mode_refuses_fail_closed(self) -> None:
        """The corrupt CLI mode pins every fail-closed refusal and exits 0."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: corrupt mode deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="lane39-unwind-corrupt-") as tmp:
            classes = _build_check(Path(tmp))
            proc = subprocess.run(
                [shutil.which("java"), "-cp", str(classes), CHECK_CLASS, "corrupt"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0,
                         "corrupt mode failed:\n" + proc.stderr[-2000:] + "\n"
                         + proc.stdout[-2000:])
        for marker in ("corrupt-lazy-null-handler-refuses",
                       "corrupt-wide-refcount-refuses",
                       "corrupt-wide-wordcount-refuses",
                       "overflow-push-refuses"):
            self.assertIn("ok " + marker, proc.stdout, "missing refusal leg: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, "a refusal leg failed")


if __name__ == "__main__":
    unittest.main()
