# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the general rec-group loop-worker harvest.

``PeepholeLicmPass`` phase 2 (``inline-loop-worker``) inlines small
non-recursive top-level workers into recursive loop bodies, removing one
indirect ``Fiber.enter`` bounce per saturated call site in per-element and
per-trial loops. Grouping is a frontend presentation detail, so the harvest
now also covers members of top-level ``rec`` groups whose bodies mention no
key bound in their own group (See Note [Rec-group worker harvest]): they are
semantically non-recursive bindings and inline exactly like singleton
non-``rec`` workers. This keeps known-worker calls in boxed bit-operation
wrapper loops and trial-division loops one beta-reduction closer to the
loop, letting the redrive fold the exposed shapes. The rule is keyed
strictly on binder keys, formal counts, representations, and expression
shapes: no benchmark, module, symbol, or literal recognition.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the Note contract plus its ``See Note`` anchor, the
  group-key veto, the saturation/freshening discipline, and the
  ``-O0`` identity. A revert loses these markers and fails here.
* positive (``+``): the general harvest fires end to end through the
  committed ``RecGroupWorkerHarvestCheck`` -- a worker sharing a top-level
  ``rec`` group with its looping consumer inlines at the saturated
  scrutinee site (zero ``App(w)`` remains, self-call intact, bindings kept,
  output verifies), and the wired ``default`` pipeline inlines it too.
  No allocation or timing delta is claimed: the check asserts call
  retargeting plus verification agreement.
* negative (``-``): every refusal shape fails closed -- mutually-recursive
  members, self-recursive members, mate-calling members (their sites keep
  the local entry), rec-group thunks, and ``-O0`` (``none``) returns the
  document identically -- with zero ``rewrote/inline-loop-worker``
  rewrites where claimed.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/PeepholeLicmPass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/RecGroupWorkerHarvestCheck.java"

# Benchmark/workload ids that must never shape the touched compiler code
# (INV-TEST-004 / INV-QUAL-006: zero benchmark-name/symbol special-casing).
# Comments are stripped before scanning; only code literals count.
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "thunk-rbtree",
    "higher-order-pap",
    "word-bitops",
    "primes",
    "integer-divmod",
    "wrapPop",
    "wrapClz",
    "wrapCtz",
    "wrapSwap",
    "popCount",
    "countLeadingZeros",
    "countTrailingZeros",
    "byteSwap",
    "isPrime",
)

# Regression markers: the rec-group generalization the old
# singleton-only harvest lacks, plus the group-key guards.
REGRESSION_TOKENS = (
    "Note [Rec-group worker harvest]",
    "See Note [Rec-group worker harvest]",
    "mentionsNoGroupKey",
    "inline-loop-worker",
    "groupKeys",
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "regressionSingletonHarvestStillFires",
    "positiveRecGroupHarvestInlines",
    "positiveDefaultWiredInlines",
    "negativeMutualRecursionNeverHarvests",
    "negativeSelfRecursiveNeverHarvests",
    "negativeMateCallerNeverHarvests",
    "negativeThunkNeverHarvests",
    "negativeNoneIsIdentity",
    "testForNameWired",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok rgwh: singleton harvest inlines",
    "ok rgwh: every saturated site substituted",
    "ok rgwh: worker binding kept",
    "ok rgwh: rec-group harvest inlines",
    "ok rgwh: rec-group site substituted",
    "ok rgwh: loop self-call intact",
    "ok rgwh: rec-group worker binding kept",
    "ok rgwh: default pipeline runs",
    "ok rgwh: default pipeline inlines the worker",
    "rec-group-worker-harvest-cases ok",
)

# Negative (-) legs: every refusal shape fails closed.
NEGATIVE_MARKERS = (
    "ok rgwh: mutual recursion never harvests",
    "ok rgwh: mutual call sites keep the local entry",
    "ok rgwh: self-recursive member never harvests",
    "ok rgwh: self-call keeps the local entry",
    "ok rgwh: mate-caller never harvests into the loop",
    "ok rgwh: rec-group thunk never harvests",
    "ok rgwh: thunk use keeps sharing",
    "ok rgwh: none spec is the identical document",
    "ok rgwh: forname resolves",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class HarvestFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The pass and its Java check are in place."""
        for path in (PASS, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006: no benchmark id shapes the touched compiler code."""
        code = _code_without_comments(
            PASS.read_text(encoding="utf-8")).lower()
        for token in FORBIDDEN_TOKENS:
            self.assertNotIn(token.lower(), code,
                             "%s special-cases benchmark %r"
                             % (PASS.name, token))

    def test_regression_harvest_shape(self) -> None:
        """The rec-group generalization shape is present in the pass."""
        text = PASS.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, text, "regression marker missing: " + token)

    def test_check_covers_triad_legs(self) -> None:
        """The committed Java check covers the full triad."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            self.assertIn(leg, text, "check leg missing: " + leg)


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "RecGroupWorkerHarvestCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check() -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    cmd = [shutil.which("java"), "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-cp", cp, "ghcjvm.compiler.RecGroupWorkerHarvestCheck"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaHarvestTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("java") is None:
            raise unittest.SkipTest("no working java on PATH")
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        proc = _run_check()
        cls.proc = proc

    def test_positive_harvest_fires_and_verifies(self) -> None:
        """General harvest fires, drops the bounce, keeps verification."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "RecGroupWorkerHarvestCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL rgwh:", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Every refusal shape fails closed with zero worker rewrites."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


if __name__ == "__main__":
    unittest.main()
