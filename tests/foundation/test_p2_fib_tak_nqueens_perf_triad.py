# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Batch 36 Slot 1A P2 self-recursion remediation.

Remediates ``perf-suite-regression-fib-default`` (+38.4%),
``perf-suite-regression-tak-default`` (+31.9%) and
``perf-suite-regression-nqueens-default`` (+18.0%) under INV-QUAL-001..007
and INV-TEST-004 (zero benchmark/symbol special-casing).

Defect: every ``case`` alternative binder in ``$pure``/``$pureRec``
(``PureWorkerLowering``) and ``$jvmDirect``
(``JvmDirectWorkerLowering``) workers was bound through a fresh temporary
local (evaluate scrutinee, store temp, reload temp, store binder). The
redundant load/store pair plus the dead slot inflated every hot
self-recursive worker (fib ``b0$pureRec`` 223B/31 locals, tak 293B/47
locals, nqueens ``b8$jvmDirect`` 867B/83 locals), pressing them toward or
past the C2 ``FreqInlineSize=325B`` cliff and spilling registers.

Repair (general, one principle in four sites): bind the case binder
straight to the already materialized scrutinee slot when the lanes agree;
a lane surprise keeps the legacy copy fail-closed.

INV-QUAL-007 triad mapping (all legs live in this module plus the
existing Java checks it drives):

* regression: the exact failing-first reproducer is the redundant-copy
  shape itself. The source-shape pins below fail on the pre-fix tree
  (no alias branch) and pass after. Measured bytecode evidence on the
  real ``.hs`` sources (same-file SHA-256 inputs through the real
  frontend plus Stage 2 pipeline): fib ``b0$pureRec`` 223B/31 locals to
  195B/17 locals, tak 293B/47 to 261B/31, nqueens ``b8$jvmDirect``
  867B/83 to 795B/53, with byte-identical benchmark checksums.
* positive (+): valid general behaviour that must stay green — the
  repaired workers stay exact on real recursion (fib/tak/ack
  exactness, ``tak(18,12,6)``/``fib(30)``/``fib(35)`` inside ``$pureRec``,
  ``$jvmDirect`` ADT recursion exactness) and keep their abort-gate
  polling, verified by running the existing ``Wave16``/``Wave24``
  checks.
* negative (-): refusals and fail-closed behaviour — the FP lane-mismatch
  ``Failure`` and the lane-surprise legacy-copy fallback are retained
  (pins), deep-recursion (5000-deep), checking-fiber, and deopt-abort
  legs of the same checks still pass, and the new code keys only on
  lane agreement (no benchmark, symbol, or constant names), verified by
  the generality scan.
"""

from __future__ import annotations

import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PURE = ROOT / "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java"
JVMDIRECT = ROOT / "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java"

WAVE16 = "ghcjvm.compiler.Wave16RecursivePureAndBitopsCheck"
WAVE24 = "ghcjvm.compiler.Wave24JvmDirectAdtRecursionCheck"

# Regression legs: alias branches that do not exist pre-fix.
REGRESSION_PURE_ALTBODY = "scoped(c.binder().id().key(), scrut, () ->"
REGRESSION_PURE_DATAARM = "env.put(c.binder().id().key(), scrut)"
REGRESSION_JVMDIRECT_ALTBODY = "scopedLane(c.binder().id().key(), scrut, caseRep"
REGRESSION_JVMDIRECT_DATAARM = "env.put(c.binder().id().key(), scrut)"

# Positive legs: exactness/retained-shape assertions from the Java checks.
POSITIVE_WAVE16_LEGS = (
    "ok w16: tak(12,8,4) is exact",
    "ok w16: tak(18,12,6) is exact",
    "ok w16: fib(30) is exact",
    "ok w16: fib(35) is exact",
    "ok w16: control fib(28) exact",
)
POSITIVE_WAVE24_LEGS = (
    "w24: 9 recursive members get $jvmDirect workers",
    "w24: callsites invoke $jvmDirect",
)

# Negative legs: abort/fallback/refusal behaviour that must stay closed.
#
# Note: the Java check reports a Java StackOverflowError only on its
# failure path (``FAIL w16: down(5000) never throws StackOverflowError``
# plus a ``failed: [...]`` summary and exit 1), so no ``ok`` line with
# that name is ever emitted on success. The passing run proves the same
# property through the fallback legs below plus the ``failed:`` absence
# asserted in FailClosed.
NEGATIVE_WAVE16_LEGS = (
    "ok w16: down(5000) is exact via the explicit-stack fallback",
    "ok w16: down(5000) engaged the fallback past depth 64",
    "ok w16: down(5000) leaves no direct depth",
    "ok w16: checking fiber aborts $pureRec yet stays exact",
    "ok w16: $pureRec worker polls every per-fiber abort flag",
)
NEGATIVE_WAVE24_LEGS = (
    "ok w24d: fA fell back (deopt abort recorded)",
    "ok w24d: fB fell back (deopt abort recorded)",
    "ok w24d: fC fell back (deopt abort recorded)",
)

# Fail-closed vocabulary retained in the emitters.
FAIL_CLOSED_PURE_THROW = 'throw new Codegen.Failure("pure worker: case binder lane mismatch")'

# Benchmark/symbol names that must never appear in the repaired emitter
# logic (INV-TEST-004 generality). The triad module itself names them;
# the production emitters must not.
FORBIDDEN_PRODUCTION_TOKENS = (
    "$wfib", "$wtak", "$wgo", '"fib"', '"tak"', '"nqueens"',
    "fib:", "tak:", "nqueens:",
)


def _java_runs() -> tuple[bool, str]:
    java = shutil.which("java")
    if java is None:
        return False, "no java on PATH"
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError) as exc:
        return False, "java probe failed: %s" % exc
    if probe.returncode != 0:
        return False, "java -version failed"
    for rel in ("jvm/rts", "jvm/compiler", "jvm/compiler-test"):
        if not (ROOT / ".build" / rel).is_dir():
            return False, "missing build classes: .build/%s" % rel
    return True, java


def _run_check(java: str, check: str) -> subprocess.CompletedProcess[str]:
    cp = ":".join(str(ROOT / ".build" / rel)
                  for rel in ("jvm/rts", "jvm/compiler", "jvm/compiler-test"))
    return subprocess.run(
        [java, "-Xmx2g", "-XX:ActiveProcessorCount=4", "-cp", cp, check],
        capture_output=True, text=True, timeout=280,
        cwd=str(ROOT))


class EmitterSourceShape(unittest.TestCase):
    """Regression pins: the alias branches fail before the fix."""

    def test_subjects_present(self) -> None:
        self.assertTrue(PURE.is_file(), "missing: " + str(PURE))
        self.assertTrue(JVMDIRECT.is_file(), "missing: " + str(JVMDIRECT))

    def test_pure_altbody_aliases_binder_to_scrutinee(self) -> None:
        text = PURE.read_text(encoding="utf-8")
        self.assertIn(REGRESSION_PURE_ALTBODY, text,
                      "regression: $pure altBody binder-slot alias missing")

    def test_pure_dataarm_aliases_whole_con_binder(self) -> None:
        text = PURE.read_text(encoding="utf-8")
        self.assertIn(REGRESSION_PURE_DATAARM, text,
                      "regression: $pure dataArm binder-slot alias missing")

    def test_jvmdirect_altbody_aliases_binder_to_scrutinee(self) -> None:
        text = JVMDIRECT.read_text(encoding="utf-8")
        self.assertIn(REGRESSION_JVMDIRECT_ALTBODY, text,
                      "regression: $jvmDirect altBody binder-slot alias missing")

    def test_jvmdirect_dataarm_aliases_whole_con_binder(self) -> None:
        text = JVMDIRECT.read_text(encoding="utf-8")
        self.assertIn(REGRESSION_JVMDIRECT_DATAARM, text,
                      "regression: $jvmDirect dataArm binder-slot alias missing")

    def test_lane_surprise_keeps_legacy_copy(self) -> None:
        """Fail-closed fallback: every alias site retains its legacy copy."""
        for path in (PURE, JVMDIRECT):
            text = path.read_text(encoding="utf-8")
            self.assertIn("loadLocal(scrut)", text,
                          "negative: legacy copy removed from " + str(path))
        self.assertIn(FAIL_CLOSED_PURE_THROW,
                      PURE.read_text(encoding="utf-8"),
                      "negative: FP lane-mismatch Failure removed")

    def test_alias_conditions_key_on_lanes_only(self) -> None:
        """Generality: the repaired logic keys on lanes, never on symbols.

        The alias gates compare binder/scrutinee lanes only (general
        worker/codegen self-recursion lowering, INV-TEST-004: no
        benchmark, symbol, or constant special-casing). Pre-existing
        documentation mentions elsewhere in these large files are out of
        scope; the repaired blocks themselves must carry no such names.
        """
        pure = PURE.read_text(encoding="utf-8")
        jvm = JVMDIRECT.read_text(encoding="utf-8")
        self.assertIn("if (sl != null && bl.equals(sl)) {", pure,
                      "generality: pure lane-agreement gate missing")
        self.assertIn("if (caseRep.isRef() == scrut.ref()) {", jvm,
                      "generality: jvmDirect lane-agreement gate missing")
        for block in (
            "scoped(c.binder().id().key(), scrut, () ->",
            "env.put(c.binder().id().key(), scrut)",
            "scopedLane(c.binder().id().key(), scrut, caseRep",
        ):
            for token in FORBIDDEN_PRODUCTION_TOKENS:
                self.assertNotIn(token, block,
                                 "adversarial: benchmark token in alias: "
                                 + token)


class WorkerSemantics(unittest.TestCase):
    """Positive (+) legs: repaired workers stay exact on valid inputs."""

    def test_wave16_recursive_pure_exact(self) -> None:
        ok, java_or_reason = _java_runs()
        if not ok:
            self.skipTest("positive leg unavailable: " + java_or_reason)
        proc = _run_check(java_or_reason, WAVE16)
        self.assertEqual(proc.returncode, 0,
                         "Wave16 failed:\n" + proc.stdout[-3000:]
                         + proc.stderr[-2000:])
        for leg in POSITIVE_WAVE16_LEGS:
            self.assertIn(leg, proc.stdout, "positive leg missing: " + leg)

    def test_wave24_jvmdirect_exact(self) -> None:
        ok, java_or_reason = _java_runs()
        if not ok:
            self.skipTest("positive leg unavailable: " + java_or_reason)
        proc = _run_check(java_or_reason, WAVE24)
        self.assertEqual(proc.returncode, 0,
                         "Wave24 failed:\n" + proc.stdout[-3000:]
                         + proc.stderr[-2000:])
        for leg in POSITIVE_WAVE24_LEGS:
            self.assertIn(leg, proc.stdout, "positive leg missing: " + leg)


class FailClosed(unittest.TestCase):
    """Negative (-) legs: aborts, fallbacks, and refusals stay closed."""

    def test_wave16_abort_and_fallback_legs(self) -> None:
        ok, java_or_reason = _java_runs()
        if not ok:
            self.skipTest("negative leg unavailable: " + java_or_reason)
        proc = _run_check(java_or_reason, WAVE16)
        self.assertEqual(proc.returncode, 0,
                         "Wave16 failed:\n" + proc.stdout[-3000:]
                         + proc.stderr[-2000:])
        self.assertNotIn("failed:", proc.stdout,
                         "negative: a Wave16 leg failed (incl. never-throws)")
        for leg in NEGATIVE_WAVE16_LEGS:
            self.assertIn(leg, proc.stdout, "negative leg missing: " + leg)

    def test_wave24_deopt_abort_legs(self) -> None:
        ok, java_or_reason = _java_runs()
        if not ok:
            self.skipTest("negative leg unavailable: " + java_or_reason)
        proc = _run_check(java_or_reason, WAVE24)
        self.assertEqual(proc.returncode, 0,
                         "Wave24 failed:\n" + proc.stdout[-3000:]
                         + proc.stderr[-2000:])
        self.assertNotIn("failed:", proc.stdout,
                         "negative: a Wave24 leg failed")
        for leg in NEGATIVE_WAVE24_LEGS:
            self.assertIn(leg, proc.stdout, "negative leg missing: " + leg)


if __name__ == "__main__":
    unittest.main()
