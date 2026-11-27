# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Lane 17 ghcd-jcstress slice (P0 unblocker).

Weak-memory concurrency and safe-point litmus coverage for the ``ghcd
--dap`` debug path, built and run with ``javac``/``java`` on PATH using
JDK 25 (direct compiler invocations, no build-tool lock contention): the harness is
``ghcjvm.rts.GhcdConcurrencyLitmusCheck`` and this module is its
``+``/``-``/regression triad.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact previously-uncovered interleavings now pinned end
  to end — multi-round pause/resume/step with exact trap isolation
  (``pause-resume-step-rounds``), throwTo delivery at a paused safe point
  (``throwto-paused-delivers-at-safe-point``), and shadow snapshot
  isolation under mutating host capabilities
  (``shadow-host-heap-untouched``). Pre-lane builds have no
  ``GhcdConcurrencyLitmusCheck`` class at all, so every leg fails without
  the fix; the suite additionally asserts the harness source carries the
  full leg vocabulary.
* positive (+): the stress completes with zero lost wakeups, zero stale
  stepping marks, and zero livelocks (``pause-resume-step-progress``,
  ``gate-hammer-final-clean``); shadow readers observe private memos and
  undisturbed blackholes (``shadow-blackhole-undisturbed``,
  ``shadow-discard-drains``); the paused throw raises and its handler runs
  (``throwto-paused-handler-runs``); the masked target delivers after
  unmasking (``throwto-unmasked-delivers``).
* negative (-): illegal episode transitions refuse deterministically
  (``illegal-double-pause-refuses``, ``double-resume-second-refuses``),
  null fibers/closures and discarded contexts fail closed without throwing
  (``null-inputs-fail-closed``, ``null-inputs-armed-fail-closed``,
  ``closed-context-refuses-cleanly``), revocation cancels before delivery
  (``throwto-cancel-delivers-nothing``), masking defers
  (``throwto-masked-defers``), and malformed CLI arguments exit 2 with a
  usage message instead of running a degenerate configuration.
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
CHECK_CLASS = "ghcjvm.rts.GhcdConcurrencyLitmusCheck"

# Regression legs: previously-uncovered interleavings this lane pins.
REGRESSION_MARKERS = (
    "pause-resume-step-rounds",
    "throwto-paused-delivers-at-safe-point",
    "shadow-host-heap-untouched",
)

# Positive legs: valid concurrent episodes that must stay green.
POSITIVE_MARKERS = (
    "pause-resume-step-no-livelock",
    "pause-resume-step-progress",
    "shadow-blackhole-undisturbed",
    "shadow-discard-drains",
    "gate-hammer-final-clean",
    "throwto-paused-handler-runs",
    "throwto-unmasked-delivers",
    "shadow-fence-writeMutVar#",
)

# Negative legs: refusals and fail-closed behaviour.
NEGATIVE_MARKERS = (
    "illegal-resume-while-running-refuses",
    "illegal-step-while-running-refuses",
    "illegal-double-pause-refuses",
    "double-resume-second-refuses",
    "null-inputs-fail-closed",
    "null-inputs-armed-fail-closed",
    "closed-context-refuses-cleanly",
    "throwto-cancel-delivers-nothing",
    "throwto-masked-defers",
)

# Parameterized legs: the harness builds these names as "shadow-fence-" + prim
# (and "shadow-fence-render-" + prim), so the source carries the prefix plus
# each primop literal rather than the fully-composed name.
PARAMETERIZED_PREFIXES = ('"shadow-fence-"', '"shadow-fence-render-"')
PARAMETERIZED_PRIMOPS = ('"writeMutVar#"', '"takeMVar#"', '"putMVar#"', '"retry#"', '"ffiCall"')

# Tokens the harness source must carry (the regression vocabulary).
HARNESS_TOKENS = (
    "GhcdConcurrencyLitmusCheck",
    "PauseControl",
    "requestPause",
    "stepOne",
    "onSafePointPoll",
    "ShadowEvalContext",
    "resolveShadow",
    "fenceMutating",
    "throwTo",
    "claimRevoked",
    "markStepping",
    "clearStepping",
    "POLL_DEBUG_BIT",
    "ghcd-concurrency-litmus-cases",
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


class LitmusFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The harness and its two inspected subjects are in place."""
        for path in (JAVA_CHECK, JAVA_GATE, JAVA_SHADOW):
            self.assertTrue(path.is_file(), "missing companion file: " + str(path))

    def test_harness_carries_leg_vocabulary(self) -> None:
        """Regression vocabulary: every triad leg is named in the harness."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        for token in HARNESS_TOKENS:
            self.assertIn(token, check, "harness missing: " + token)
        for fragment in PARAMETERIZED_PREFIXES + PARAMETERIZED_PRIMOPS:
            self.assertIn(fragment, check, "harness leg fragment missing: " + fragment)
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            if "#" in marker:
                continue  # covered by the parameterized prefix/primop fragments above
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


class JavaGhcdJcstress(unittest.TestCase):
    def test_java_check_runs_green_when_toolchain_present(self) -> None:
        """Live run of GhcdConcurrencyLitmusCheck; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: jcstress run deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="ghcd-jcstress-classes-") as tmp:
            classes = _build_check(Path(tmp))
            proc = subprocess.run(
                [shutil.which("java"), "-ea", "-Xmx2g", "-cp", str(classes), CHECK_CLASS],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "Java check failed:\n" + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, proc.stdout, "missing leg marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, "a leg failed:\n" + proc.stdout[-4000:])
        ok_lines = [line for line in proc.stdout.splitlines() if line.startswith("ok ")]
        self.assertGreaterEqual(len(ok_lines), 40,
                                "leg coverage collapsed: %d ok lines" % len(ok_lines))
        tally = re.search(r"GhcdConcurrencyLitmusCheck: (\d+)/(\d+) legs green",
                          proc.stdout)
        self.assertIsNotNone(tally, "missing final tally:\n" + proc.stdout[-2000:])
        self.assertEqual(tally.group(1), tally.group(2), "tally numerator/denominator differ")
        self.assertEqual(int(tally.group(1)), len(ok_lines),
                         "tally does not match the ok lines")
        self.assertIn("GhcdConcurrencyLitmusCheck: %d/%d legs green" % (len(ok_lines), len(ok_lines)),
                      proc.stdout.splitlines(),
                      "final tally must be its own line")

    def test_bad_cli_args_refuse_with_exit_2(self) -> None:
        """Malformed scale arguments exit 2 instead of running degenerate stress."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: CLI refusal deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="ghcd-jcstress-cli-") as tmp:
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
