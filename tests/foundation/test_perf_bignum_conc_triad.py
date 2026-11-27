# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Lane 32 perf-bignum/perf-conc slice.

Fast-path verification and contention stress for ``BigNat`` arithmetic and
``MVar``/``STM`` concurrency, built and run with ``javac``/``java`` on PATH
using JDK 25 (direct compiler invocations, no build-tool lock contention):
the harness is ``ghcjvm.rts.PerfBignumConcStressCheck`` and this module is
its ``+``/``-``/regression triad.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the newly pinned end-to-end coverage this lane adds —
  Karatsuba-threshold (31/32/33-limb) ``bigNatMul`` differential
  (``bignum-karatsuba-threshold-differential``), ordered high-contention
  ``MVar`` ping-pong (``conc-mvar-pingpong-ordered``), and ``STM``
  ``retry``/``orElse`` wake discrimination
  (``conc-stm-retry-orelse-wakes``). Without the harness these legs do not
  run anywhere; the suite additionally asserts the harness source carries
  the full leg vocabulary.
* positive (+): valid differential and contention behaviour that must stay
  green — per-shape ``add``/``sub``/``mul``/``quotrem``/``gcd``/
  ``powmod``/``show`` families across 1-limb, 2-limb, medium-limb
  (4..16) and Karatsuba-threshold inputs, plus ``MVar`` multi
  producer/consumer conservation, ``throwTo`` cancellation with a reusable
  cell, and ``STM`` bank-transfer conservation with real aborts.
* negative (-): refusals and fail-closed behaviour — division by zero
  (``div-by-zero-refuses-*``), zero-modulus ``powMod``
  (``powmod-zero-modulus-refuses``), negative shifts
  (``negative-shift-refuses``), null divisors
  (``null-divisor-refuses``), corrupt/negative magnitudes and null inputs
  (``corrupt-limbs-fail-closed-*``, ``null-inputs-fail-closed``),
  ``sub`` underflow (``sub-underflow-refuses``), and malformed CLI
  arguments exiting 2 with a usage message instead of running a
  degenerate configuration.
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
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfBignumConcStressCheck.java"
CHECK_CLASS = "ghcjvm.rts.PerfBignumConcStressCheck"

# Regression legs: the newly pinned coverage this lane adds.
REGRESSION_MARKERS = (
    "bignum-karatsuba-threshold-differential",
    "conc-mvar-pingpong-ordered",
    "conc-stm-retry-orelse-wakes",
)

# Positive legs: differential families plus contention progress markers.
# Per-shape legs are parameterized ("bignum-<shape>-<i>-<op>"), so the suite
# asserts a stable sample plus family population counts.
POSITIVE_SAMPLE_MARKERS = (
    "bignum-1limb-0-add",
    "bignum-1limb-0-show",
    "bignum-2limb-0-mul",
    "bignum-16limb-0-quotrem",
    "bignum-32limb-0-mul",
    "bignum-edge-1limb-add",
    "conc-mvar-pingpong-progress",
    "conc-mvar-multi-conserves",
    "conc-throwto-cancels-cleanly",
    "conc-throwto-cell-reusable",
    "conc-stm-retry-woken",
    "conc-stm-bank-conserves",
    "conc-stm-bank-progress",
)

# Negative legs: refusals and fail-closed behaviour.
NEGATIVE_MARKERS = (
    "div-by-zero-refuses-quot",
    "div-by-zero-refuses-rem",
    "div-by-zero-refuses-quotrem",
    "null-divisor-refuses",
    "powmod-zero-modulus-refuses",
    "negative-shift-refuses",
    "corrupt-limbs-fail-closed-negative",
    "corrupt-limbs-fail-closed-null-show",
    "null-inputs-fail-closed",
    "sub-underflow-refuses",
)

# Tokens the harness source must carry (the regression vocabulary).
HARNESS_TOKENS = (
    "PerfBignumConcStressCheck",
    "bigNatAdd",
    "bigNatSub",
    "bigNatMul",
    "bigNatQuotRem",
    "bigNatGcd",
    "bigNatPowMod",
    "integerToStringBytes",
    "tryPutDirect",
    "tryTake",
    "throwTo",
    "Stm.orElse",
    "Stm.retry",
    "drainInbox",
    "31, 32, 33",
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


class BignumConcFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The Lane 32 harness is in place."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing harness: " + str(JAVA_CHECK))

    def test_harness_carries_leg_vocabulary(self) -> None:
        """Regression vocabulary: every triad leg is named in the harness."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        for token in HARNESS_TOKENS:
            self.assertIn(token, check, "harness missing: " + token)
        # Per-shape bignum legs are composed at runtime ("bignum-" + n +
        # "limb-" + i, op suffix in verifyPair), so the suite asserts the
        # family fragments plus the fixed edge/threshold tag literals.
        self.assertIn('"bignum-"', check, "harness leg family missing: bignum-")
        self.assertIn('"limb-"', check, "harness leg family missing: limb-")
        for op in ("-add", "-sub", "-mul", "-quotrem", "-gcd", "-powmod", "-show"):
            self.assertIn('"%s"' % op, check, "harness leg op missing: " + op)
        for tag in ("bignum-edge-1limb", "bignum-karatsuba-threshold"):
            self.assertIn('"%s"' % tag, check, "harness leg tag missing: " + tag)
        for marker in (REGRESSION_MARKERS + NEGATIVE_MARKERS
                       + tuple(m for m in POSITIVE_SAMPLE_MARKERS
                               if not m.startswith("bignum-"))):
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


class JavaPerfBignumConc(unittest.TestCase):
    def test_java_check_runs_green_when_toolchain_present(self) -> None:
        """Live run of PerfBignumConcStressCheck; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: lane 32 run deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="lane32-bignum-conc-classes-") as tmp:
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
        # Seven differential ops over 9 limb shapes plus cross pairs plus the
        # contention legs: the run must stay populous, not collapse to a stub.
        self.assertGreaterEqual(len(ok_lines), 200,
                                "leg coverage collapsed: %d ok lines" % len(ok_lines))
        bignum_lines = [line for line in ok_lines if line.startswith("ok bignum-")]
        self.assertGreaterEqual(len(bignum_lines), 150,
                                "bignum family collapsed: %d lines" % len(bignum_lines))
        for shape in ("1limb", "2limb", "16limb", "32limb"):
            self.assertTrue(any(shape in line for line in bignum_lines),
                            "shape family missing: " + shape)
        tally = re.search(r"PerfBignumConcStressCheck: (\d+)/(\d+) legs green",
                          proc.stdout)
        self.assertIsNotNone(tally, "missing final tally:\n" + proc.stdout[-2000:])
        self.assertEqual(tally.group(1), tally.group(2), "tally numerator/denominator differ")
        self.assertEqual(int(tally.group(1)), len(ok_lines),
                         "tally does not match the ok lines")
        self.assertIn("PerfBignumConcStressCheck: %d/%d legs green" % (len(ok_lines),
                                                                       len(ok_lines)),
                      proc.stdout.splitlines(),
                      "final tally must be its own line")

    def test_bad_cli_args_refuse_with_exit_2(self) -> None:
        """Malformed scale arguments exit 2 instead of running a degenerate stress."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: CLI refusal deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="lane32-bignum-conc-cli-") as tmp:
            classes = _build_check(Path(tmp))
            for argv in (["bogus"], ["0"], ["1", "2"]):
                proc = subprocess.run(
                    [shutil.which("java"), "-cp", str(classes), CHECK_CLASS] + argv,
                    cwd=str(ROOT), capture_output=True, text=True, timeout=120)
                self.assertEqual(proc.returncode, 2,
                                 "argv %r exited %d, stderr:\n%s" % (
                                     argv, proc.returncode, proc.stderr[-2000:]))
                self.assertIn("usage:", proc.stderr, "argv %r printed no usage" % (argv,))


if __name__ == "__main__":
    unittest.main()
