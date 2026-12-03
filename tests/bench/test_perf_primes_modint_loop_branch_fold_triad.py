# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for fused loop-branch folds in $jvmDirect workers.

A two-arm word case over a comparison primop branches directly with no
boolean materialization (``Note [Fused compare-then-branch]`` in
``JvmDirectWorkerLowering.java``), and a divisor guard whose zero arm is a
recognized bottom deopt (``divZeroError``/``overflowError``) with a default
arm dividing the same value needs no dispatch (``Note [Guard-absorbed
division]``): the guarded division aborts to the eager path on a zero
divisor exactly as taking the zero arm would. Admission keys on primop
names from the scalar table, alternative counts, bottom-call shapes, and
lane agreement: no workload, module, or symbol recognition beyond the
pre-existing bottom-call tables.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the two Note contracts plus their ``See Note`` anchors, the
  ``isBottomArm``/``isGuardedDivOp``/``divOnSpine`` matcher, and the fused
  drops-materialization / absorbed-shrinks-worker shape. A revert to the
  legacy dispatch fails here.
* positive (``+``): every fixture links through the verifying loader and
  evaluates exactly -- ``remInt#``/``quotInt#`` divisor loops (including
  ``Long.MIN_VALUE`` edges and a zero divisor aborting to the eager zero
  arm), eight comparison lanes (``==#`` ``/=#`` ``<#`` ``>#`` ``ltWord#``
  ``gtWord#`` ``gtInt64#`` ``ltChar#``), live-binder tail/value fusion, and
  an int-lane guard loop.
* negative (``-``): a three-arm comparison keeps the legacy dispatch, a
  value zero arm is not absorbed, and a division on an unguarded key keeps
  its own zero check -- all still evaluating exactly.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LOWERING = ROOT / "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/JvmDirectLoopBranchFoldCheck.java"

# Workload ids that must never shape the added optimization code
# (INV-QUAL-006: zero workload special-casing). Scoped to the added
# lines (tagged ``p0-direct-loop-fold``).
# Matching is whole-word: ordinary vocabulary (stack, Fiber) must not
# trip the gate.
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "thunk-rbtree",
    "higher-order-pap",
    "nqueens",
    "rbtree",
    "rb-tree",
    "bytestring",
    "json-parse",
    "bignum",
    "tak",
    "collatz",
    "primes",
    "word-bitops",
    "thunk-sieve",
)

CHANGE_TAG = "p0-direct-loop-fold"

# Pre-existing bottom-call tables the slice may reuse (INV-QUAL-006
# allows the committed ``divZeroError``/``overflowError`` tables).
TABLE_REFS = (
    "isDivZeroCall",
    "isOverflowCall",
    "BIGNUM_REAL_MOD",
    "DIV_UNSIGNED",
)

# Regression markers: the two Note contracts plus the guard matcher.
# A revert of either fold loses these.
REGRESSION_TOKENS = (
    "Note [Fused compare-then-branch]",
    "Note [Guard-absorbed division]",
    "isBottomArm",
    "isGuardedDivOp",
    "divOnSpine",
    "isZeroIntLit",
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "positiveDivLoop",
    "positiveZeroDivisor",
    "positiveQuotLoop",
    "positiveLanes",
    "positiveLiveBinder",
    "positiveValuePos",
    "positiveIntGuard",
    "negativeThreeArm",
    "negativeValueGuard",
    "negativeWrongKey",
    "negativePureRecStays",
    "pureRecMethods",
    "regressionLegs",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok said: POSITIVE divLoop entry n=",
    "ok said: POSITIVE divLoop go n=",
    "ok said: POSITIVE zeroDivisor aborts to eager zero arm",
    "ok said: POSITIVE quotLoop entry n=",
    "ok said: POSITIVE quotLoop go n=",
    "ok said: POSITIVE lane ==#",
    "ok said: POSITIVE lane ltWord#",
    "ok said: POSITIVE lane gtInt64#",
    "ok said: POSITIVE lane ltChar#",
    "ok said: POSITIVE liveBinder tail cmp",
    "ok said: POSITIVE valuePos cmp",
    "ok said: POSITIVE liveBinder value cmp",
    "ok said: POSITIVE intGuard entry n=",
    "REGRESSION-OK loop-branch folds exact across lanes and edges",
)

# Negative (-) markers the Java check must print.
NEGATIVE_MARKERS = (
    "ok said: NEGATIVE threeArm keeps legacy dispatch",
    "ok said: NEGATIVE threeArm exact n=",
    "ok said: NEGATIVE threeArm direct n=",
    "ok said: NEGATIVE valueGuard entry n=",
    "ok said: NEGATIVE valueGuard d0 returns arm",
    "ok said: NEGATIVE wrongKey entry n=",
    "ok said: NEGATIVE pureRecStays exact ",
    "ok said: NEGATIVE pureRecStays keeps no jvmDirect worker",
    "ok said: NEGATIVE pureRecStays keeps pureRec worker",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


def _added_lines() -> str:
    """Code lines around the change tag (the only lines this slice adds)."""
    lines = LOWERING.read_text(encoding="utf-8").splitlines()
    tagged = [i for i, l in enumerate(lines) if CHANGE_TAG in l]
    assert tagged, "change tag %r absent from %s" % (CHANGE_TAG, LOWERING)
    out = []
    for i in tagged:
        out.extend(lines[max(0, i - 10): i + 11])
    return "\n".join(out)


class LoopBranchFoldFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The lowering change and its Java check are in place."""
        for path in (LOWERING, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing_in_added_lines(self) -> None:
        """INV-QUAL-006: no workload id shapes the added optimization."""
        code = _code_without_comments(_added_lines())
        for token in FORBIDDEN_TOKENS:
            self.assertIsNone(
                re.search(r"\b%s\b" % re.escape(token), code, re.I),
                "added optimization special-cases workload %r" % token)

    def test_no_benchmark_special_casing_in_check(self) -> None:
        """INV-QUAL-006: the committed check is workload-agnostic too."""
        code = _code_without_comments(
            CHECK.read_text(encoding="utf-8"))
        for token in FORBIDDEN_TOKENS:
            self.assertIsNone(
                re.search(r"\b%s\b" % re.escape(token), code, re.I),
                "check special-cases workload %r" % token)

    def test_no_module_or_symbol_recognition_in_added_lines(self) -> None:
        """The gates key on shapes and lanes, never on names.

        The pre-existing bottom-call tables (``isDivZeroCall`` /
        ``isOverflowCall``) may keep their module matching; nothing the
        slice adds may introduce new module/symbol recognition.
        """
        code = _code_without_comments(_added_lines())
        for line in code.splitlines():
            if re.search(r"getModule|getName|\bmodule\(\)", line):
                self.assertTrue(
                    any(t in line for t in TABLE_REFS),
                    "new module/symbol recognition: " + line.strip())

    def test_regression_markers_present(self) -> None:
        """The fold Notes and the guard matcher a revert loses."""
        text = LOWERING.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, text,
                          "regression marker missing: " + token)

    def test_check_covers_triad_legs(self) -> None:
        """The committed Java check covers the full triad."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            self.assertIn(leg, text, "check leg missing: " + leg)


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "JvmDirectLoopBranchFoldCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check() -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test", "compiler", "compiler-test",
                            "validator"))
    cmd = [shutil.which("java"), "-Xverify:all", "-Xmx1g",
           "-XX:ActiveProcessorCount=4",
           "-cp", cp, "ghcjvm.compiler.JvmDirectLoopBranchFoldCheck"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaLoopBranchFoldTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("java") is None:
            raise unittest.SkipTest("no working java on PATH")
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.proc = _run_check()

    def test_positive_legs_pass(self) -> None:
        """Fused loops, lanes, and guard edges evaluate exactly."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "JvmDirectLoopBranchFoldCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL said:", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Retained dispatches and refused guards behave."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


if __name__ == "__main__":
    unittest.main()
