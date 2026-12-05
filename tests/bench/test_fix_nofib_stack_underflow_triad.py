# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 ``strict-actual-prefetch`` wrapper-binder fix.

``DemandThunkElisionPass`` (``demand-thunk-elision``) wraps a demanded call
site ``case (F y) of b[int] { ... }}`` (lifted variable actual ``y``,
unboxed site binder) as ``case y of w { default -> case (F y) of b ...
}}``. The wrapper scrutinizes the actual, so its binder must carry the
actual's representations. The old code reused the site binder's reps,
binding a lifted scrutinee as unboxed and emitting an ill-typed local
store (a lifted reference stored into a long slot), which bytecode
verification refuses as ``Operand stack underflow``.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the pass keeps the site key but takes the wrapper binder
  reps from the actual (``vreps``), gated on a single lifted rep
  (``vreps.size() != 1`` fails closed); the committed
  ``StrictActualPrefetchCheck`` proves the exact old emission is refused
  by the pipeline (fail-closed ``Operand stack underflow`` at emission,
  with ``Loader.check`` and HotSpot verification as backstops) while the
  fixed wrapper verifies and evaluates identically.
* positive (``+``): the wrapper fires exactly once on the
  lifted-actual-in-unboxed-site-binder shape, the wrapper key reuses the
  site key, the binder carries the actual's lifted reps, the fixed class
  passes ``Loader.check`` and real JVM verification, and linked
  evaluation is byte-identical pre vs post.
* negative (``-``): multi-rep and unlifted actuals never rewrite, and an
  already-forced actual wraps exactly once instead of stacking wrappers.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/DemandThunkElisionPass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/StrictActualPrefetchCheck.java"

# Benchmark/workload ids that must never shape the touched compiler code
# (INV-TEST-004: zero benchmark/symbol special-casing). Comments are
# stripped before scanning; only code literals count.
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "mandel",
    "exact-reals",
    "hartel",
    "multiplier",
    "thunk-rbtree",
    "higher-order-pap",
)

# Regression markers: the actual-reps wrapper binder plus the single
# lifted-rep fail-closed gate the old code lacks.
REGRESSION_TOKENS = (
    "wrapperBinder",
    "vreps.size() != 1",
    "List.copyOf(vreps)",
    "STRICT_ACTUAL_PREFETCH",
    "Note [Strict-actual prefetch]",
    "See Note [Strict-actual prefetch]",
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "regressionWrapperCarriesActualReps",
    "regressionPrefetchShapeRefused",
    "positiveFixedVerifiesAndParity",
    "negativeMultiRepActual",
    "negativeUnliftedActual",
    "negativeForcedActualWrapsOnce",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok sapf: prefetch wrapper fires once",
    "ok sapf: wrapper scrutinizes the actual",
    "ok sapf: wrapper key reuses the site key",
    "ok sapf: wrapper binder carries the actual lifted reps",
    "ok sapf: pre-fix wrapper shape refused",
    "ok sapf: callee control passes verification",
    "ok sapf: fixed rewrite fires once",
    "ok sapf: fixed wrapper passes Loader.check",
    "ok sapf: fixed wrapper passes JVM verification",
    "ok sapf: pre evaluates",
    "ok sapf: parity",
    "strict-actual-prefetch-cases ok",
)

# Negative (-) markers the Java check must print.
NEGATIVE_MARKERS = (
    "ok sapf: negative multi-rep actual never rewrites",
    "ok sapf: negative unlifted actual never rewrites",
    "ok sapf: negative forced actual wraps once",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class StackUnderflowFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The pass and its Java check are in place."""
        for path in (PASS, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no benchmark id shapes the touched compiler code."""
        code = _code_without_comments(
            PASS.read_text(encoding="utf-8")).lower()
        for token in FORBIDDEN_TOKENS:
            self.assertNotIn(token, code,
                             "%s special-cases benchmark %r"
                             % (PASS.name, token))

    def test_regression_wrapper_binder_shape(self) -> None:
        """The actual-reps wrapper binder and its gate are in the pass."""
        text = PASS.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, text, "regression marker missing: " + token)

    def test_check_covers_triad_legs(self) -> None:
        """The committed Java check covers the full triad."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            self.assertIn(leg, text, "check leg missing: " + leg)

    def test_check_has_no_benchmark_ids(self) -> None:
        """INV-TEST-004: the check fixtures stay workload-generic too."""
        code = _code_without_comments(
            CHECK.read_text(encoding="utf-8")).lower()
        for token in FORBIDDEN_TOKENS:
            self.assertNotIn(token, code,
                             "%s names benchmark %r"
                             % (CHECK.name, token))


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "StrictActualPrefetchCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check() -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    cmd = [shutil.which("java"), "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-cp", cp, "ghcjvm.compiler.StrictActualPrefetchCheck"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaPrefetchTriad(unittest.TestCase):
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

    def test_positive_wrapper_verifies_and_parity(self) -> None:
        """Fixed wrapper fires once, verifies, and evaluates identically."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "StrictActualPrefetchCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL sapf:", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Every refusal shape fails closed with zero stacking."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


if __name__ == "__main__":
    unittest.main()
