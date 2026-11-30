# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the general enumeration-fold fusion.

``EnumFoldFusionPass`` (``enum-fold-fusion``, wired in the ``JstgOpt``
default pipeline between ``staged-pap-complete`` and
``closure-env-slim``) fuses a same-document enumeration-producer loop
with its consuming strict-fold loop into a single counting loop, removing
the intermediate heap-allocated ``(:)`` spine (one cell plus one element
box per element) and the generic list dispatch of the consumer. The rule
is keyed strictly on binder keys, formal counts, representations, and
expression shapes: no workload, module, symbol, or literal recognition.
Thread arguments that name arm-local combining values fail closed (only
loop-bound thread arguments -- a threaded formal, the head element, or a
literal -- travel into the fused loop).

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the Note contract plus its ``See Note`` anchors, the
  loop-bound rule name, and the shadow / fail-closed guards. A revert
  loses these markers and fails here.
* positive (``+``): the general fusion fires end to end through the
  committed ``EnumFoldFusionCheck`` -- exactly one
  ``rewrote/fuse-enum-fold`` rewrite synthesizing the ``efl_loop``
  counting loop, a two-arm ``[]``-or-producer template fusion, green
  ``Loader.check`` on pre/post classes, and byte-identical linked
  evaluation (``run 5 100 = 0``, ``run 0 100 = 100``; ``run2 1 5 100 =
  100``, ``run2 0 5 100 = 0``), including through the wired ``default``
  pipeline.
* negative (``-``): every refusal shape fails closed -- multi-arm
  consumers, non-primop producer tests, exported producers, arm-local
  combining thread values, void-representation formals, jumped-to
  producers, and shadowed entry keys never rewrite, and ``-O0``
  (``none``) returns the document identically -- with zero rewrites.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/EnumFoldFusionPass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/EnumFoldFusionCheck.java"

# Workload ids that must never shape the touched compiler code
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

# Regression markers: the enum-fold generalization plus the
# loop-bound / shadow / fail-closed guards.
REGRESSION_TOKENS = (
    "Note [Enum-fold fusion]",
    "See Note [Enum-fold fusion]",
    "FUSE_ENUM_FOLD",
    "loop-bound",
    "fail closed",
    "shadow",
    "MAX_FUSED_PER_DOC",
    "MAX_RESOLVE_HOPS",
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "regressionEnumFoldFuses",
    "positiveExecAgrees",
    "positiveTwoArmTemplate",
    "positiveDefaultWiredEndToEnd",
    "negativeMultiArmKept",
    "negativeNonPrimopTestKept",
    "negativeExportedProducerKept",
    "negativeArmLocalCombiningKept",
    "negativeLiteralThreadingKept",
    "negativeVoidFormalKept",
    "negativeJumpedToProducerKept",
    "negativeShadowedSeedKept",
    "negativeNoneIsIdentity",
    "testForNameWired",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok eff: regression matches the enumeration producer",
    "ok eff: regression matches the fold consumer",
    "ok eff: regression fuses exactly one loop",
    "ok eff: regression synthesizes the counting loop",
    "ok loader-eff-pre",
    "ok loader-eff-post",
    "ok eff: pre-pipeline executes",
    "ok eff: post-pipeline executes",
    "ok eff: pre/post agree",
    "ok eff: two-arm template fuses",
    "ok loader-eff2-pre",
    "ok loader-eff2-post",
    "ok eff: two-arm pre/post agree",
    "ok eff: default pipeline runs",
    "ok eff: default pipeline fuses the pair",
    "ok loader-effd-pre",
    "ok loader-effd-post",
    "ok eff: default pre/post agree",
    "enum-fold-fusion-cases ok",
)

# Negative (-) legs: every refusal shape fails closed.
NEGATIVE_MARKERS = (
    "ok eff: multi-arm consumer keeps the list",
    "ok eff: non-primop test keeps the list",
    "ok eff: exported producer keeps the list",
    "ok eff: arm-local combining keeps the list",
    "ok eff: literal threading keeps the list",
    "ok eff: void formal keeps the list",
    "ok eff: jumped-to producer keeps the list",
    "ok eff: shadowed seed keeps the list",
    "ok eff: none spec is the identical document",
    "ok eff: forname resolves",
    "ok eff: pass name stable",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class EnumFoldFusionFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The pass and its Java check are in place."""
        for path in (PASS, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006: no workload id shapes the touched compiler code."""
        code = _code_without_comments(
            PASS.read_text(encoding="utf-8")).lower()
        for token in FORBIDDEN_TOKENS:
            self.assertNotIn(token.lower(), code,
                             "%s special-cases workload %r"
                             % (PASS.name, token))

    def test_regression_enum_fold_shape(self) -> None:
        """The enum-fold generalization shape is present."""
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


class JavaEnumFoldFusionTriad(unittest.TestCase):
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

    def test_positive_fusion_fires_and_commutes(self) -> None:
        """General fusion fires, synthesizes the loop, keeps evaluation."""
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
