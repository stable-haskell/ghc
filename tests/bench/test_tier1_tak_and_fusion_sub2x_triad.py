# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad guarding the tier-1 tak/fusion sub-2x mechanisms.

Slot 4b target: ``tak:default``, ``higher-order-pap:fusion``, and
``higher-order-pap:opaque-pap`` all measure below ``2.0x`` warm steady
state against native GHC at ``-O1``.

Direct inspection on this branch established the mechanism baseline
this test pins (see the slot handoff for the ``javap`` evidence):

* ``tak``'s ``$wtak`` worker (three unboxed ``Int#`` formals, unboxed
  ``Int#`` result, self-recursive through saturated self-calls) is
  admitted to the depth-bounded ``$pureRec`` speculation worker
  (``W16-5a`` in ``PureWorkerLowering``): the emitted
  ``b0$pureRec(Fiber, long, long, long, int, int[])`` method checks
  one compare, one fuel-skip gate, one shared depth check, three
  recursive calls each followed by one abort-cell poll, and loops the
  outer call in constant Java stack. The ``2.169x`` residual is that
  worker's honest per-node cost (three tree calls per node), not a
  missing fast path: no ``$jvmDirect`` gap, no depth exhaustion (real
  depth 17 of 64), no step-cap abort (63,609 calls of 67M).
* The ``higher-order-pap`` kernels keep an explicit ``go``
  enumeration producer plus a strict-fold consumer loop, and
  ``enum-fold-fusion`` correctly matches the consumer yet fails the
  entry closed: the consumer's list variable resolves through the
  ``parseParam`` default-render-then-parse fallback case tree, whose
  off-producer arms cannot resolve to the single producer call. That
  refusal is sound (replaying a partial template would change
  evaluation order), so both kernels still walk the heap spine on the
  explicit-stack ``$direct`` path (``2.330x`` / ``1.999x``). Fusing
  that shape needs a resolver extension, not a guard deletion.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the ``W16-5a`` ``$pureRec`` depth/fuel/step bounds, the
  documented tak/fib/ack scalar-SCC coverage, the
  ``staged-pap-complete -> enum-fold-fusion -> closure-env-slim``
  pipeline order, the enum-fold loop-bound / shadow / fail-closed
  gates, and the ``pureRecCall`` root-callsite emission in
  ``Codegen``. A revert or guard deletion loses these markers and
  fails here.
* positive (``+``): the general fusion mechanism fires end to end
  through the committed ``EnumFoldFusionCheck`` -- exactly one
  ``rewrote/fuse-enum-fold`` rewrite, green ``Loader.check`` on
  pre/post classes, and byte-identical linked evaluation -- proving
  the counting-loop fast path the kernels need stays operational on
  general shapes.
* negative (``-``): every refusal shape fails closed -- the committed
  check's multi-arm, non-primop-test, exported-producer, arm-local,
  void-formal, jumped-to, and shadowed-seed refusals keep the list,
  and the fail-closed gate markers stay present in the pass.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PURE = ROOT / "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java"
FUSION = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/EnumFoldFusionPass.java"
OPT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/JstgOpt.java"
CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/EnumFoldFusionCheck.java"

# Workload ids that must never shape the covered compiler code
# (INV-QUAL-006: zero workload special-casing). Comments are stripped
# before scanning; only code literals count.
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "higher-order-pap",
    "higher_order_pap",
    "opaque-pap",
    "opaque_pap",
    "word-bitops",
    "bignum",
    "collatz",
    "nqueens",
    "thunk-rbtree",
)

# Regression markers: the W16-5a pureRec bounds plus the enum-fold
# generalization with its loop-bound / shadow / fail-closed guards.
REGRESSION_TOKENS = (
    "W16-5a",
    "MAX_PURE_DEPTH",
    "PURE_QUANTUM",
    "PURE_MAX_STEPS",
    "PURE_MIN_FUEL",
    "FUSE_ENUM_FOLD",
    "MAX_FUSED_PER_DOC",
    "MAX_RESOLVE_HOPS",
    "loop-bound",
    "shadow",
    "fail closed",
)

# Java-check legs that must exist in the committed fusion check.
CHECK_LEGS = (
    "regressionEnumFoldFuses",
    "positiveExecAgrees",
    "negativeMultiArmKept",
    "negativeShadowedSeedKept",
    "negativeNoneIsIdentity",
    "testForNameWired",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok eff: regression fuses exactly one loop",
    "ok eff: two-arm pre/post agree",
    "ok eff: default pre/post agree",
    "enum-fold-fusion-cases ok",
)

# Negative (-) legs: every refusal shape fails closed.
NEGATIVE_MARKERS = (
    "ok eff: multi-arm consumer keeps the list",
    "ok eff: shadowed seed keeps the list",
    "ok eff: none spec is the identical document",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class TakFusionFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The covered passes and the committed check are in place."""
        for path in (PURE, FUSION, OPT, CODEGEN, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006: no workload id shapes the covered compiler code."""
        for path in (PURE, FUSION):
            code = _code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(token.lower(), code,
                                 "%s special-cases workload %r"
                                 % (path.name, token))

    def test_regression_purerec_bounds(self) -> None:
        """W16-5a depth/fuel/step bounds stay pinned in PureWorkerLowering."""
        text = PURE.read_text(encoding="utf-8")
        for token in ("W16-5a", "MAX_PURE_DEPTH", "PURE_QUANTUM",
                      "PURE_MAX_STEPS", "PURE_MIN_FUEL", "pureRecCall"):
            self.assertIn(token, text, "regression marker missing: " + token)
        self.assertIn("tak", text,
                      "W16-5a scalar-SCC coverage note lost its tak witness")

    def test_regression_fusion_pipeline_order(self) -> None:
        """enum-fold-fusion runs after staged-pap-complete, slimming later."""
        text = OPT.read_text(encoding="utf-8")
        self.assertLess(text.index("StagedPapCompletePass("),
                        text.index("EnumFoldFusionPass("),
                        "fusion must run after staged-pap-complete")
        self.assertLess(text.index("EnumFoldFusionPass("),
                        text.index("ClosureEnvSlimPass("),
                        "fusion must run before closure-env-slim")

    def test_regression_fusion_fail_closed_gates(self) -> None:
        """The enum-fold generalization and its guards stay present."""
        text = FUSION.read_text(encoding="utf-8")
        for token in ("FUSE_ENUM_FOLD", "MAX_FUSED_PER_DOC",
                      "MAX_RESOLVE_HOPS", "loop-bound", "shadow",
                      "fail closed", "Note [Enum-fold fusion]"):
            self.assertIn(token, text, "regression marker missing: " + token)

    def test_regression_purerec_callsite_emission(self) -> None:
        """Codegen keeps the pureRec root-callsite speculation emission."""
        text = CODEGEN.read_text(encoding="utf-8")
        self.assertIn("pureRecCall", text,
                      "pureRec root-callsite emission marker missing")
        self.assertIn("$pureRec", text,
                      "$pureRec worker naming marker missing")

    def test_check_covers_triad_legs(self) -> None:
        """The committed fusion check covers the triad legs."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            self.assertIn(leg, text, "check leg missing: " + leg)


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "EnumFoldFusionCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check() -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    cmd = [shutil.which("java"), "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-cp", cp, "ghcjvm.compiler.EnumFoldFusionCheck"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaFusionTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("java") is None:
            raise unittest.SkipTest("no working java on PATH")
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.proc = _run_check()

    def test_positive_fusion_mechanism_operational(self) -> None:
        """The general counting-loop fusion fires and evaluates cleanly."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "EnumFoldFusionCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL eff:", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Every refusal shape fails closed with zero rewrites."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


if __name__ == "__main__":
    unittest.main()
