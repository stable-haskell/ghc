# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the general staged-PAP completion.

``StagedPapCompletePass`` (``staged-pap-complete``, wired in the ``JstgOpt``
default pipeline between ``demand-thunk-elision`` and
``closure-env-slim``) completes let-staged partial applications into
saturated direct calls of the known same-document callee
(``let p = F a1..ak in E[p b1..bm ..]`` with ``k + m == arity(F)`` becomes
``E[F a1..ak b1..bm ..]``). Every completed site drops one ``Pap``
allocation plus its thunk update traffic and replaces the generic
``Fun``/``Pap`` apply dispatch with the direct saturated call. The rule is
keyed strictly on binder keys, formal counts, and expression shapes: no
workload, module, symbol, or literal recognition.

This complements ``PapCoalesce`` in ``Codegen``, which fuses only
single-use spine nests through *unknown* callees (known functions are
refused there because only exact-arity calls are sound for them): the new
pass proves the exact saturation from the same-document callee binding, so
it covers known callees, multi-use fans, and off-spine sites that emission
never fuses.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the Note contract plus its ``See Note`` anchors, the
  top-level-only / exact-saturation / scope / tick / update-marker vetoes.
  A revert loses these markers and fails here.
* positive (``+``): the general completion fires end to end through the
  committed ``StagedPapCompleteCheck`` -- exactly three
  ``rewrote/pap-complete`` rewrites on the staging fan (case scrutinee,
  nested scrutinee, nested arm), a two-partial ternary completion, green
  ``Loader.check`` on pre/post classes, and byte-identical linked
  evaluation (47 and 35).
* negative (``-``): every refusal shape fails closed -- under/oversaturated
  completions, external / dead-end / constructor callees, jumped-to
  stagings, value uses, shadowed callee or partial keys, tick crossings,
  recursive groups, and no-escape groups never rewrite, and ``-O0``
  (``none``) returns the document identically -- with zero rewrites.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/StagedPapCompletePass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/StagedPapCompleteCheck.java"

# Workload ids that must never shape the touched compiler code
# (INV-QUAL-006: zero workload special-casing). Comments are stripped
# before scanning; only code literals count.
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "thunk-rbtree",
    "higher-order-pap",
    "word-bitops",
    "rb-tree",
    "bignum",
    "tak",
    "collatz",
    "nqueens",
)

# Regression markers: the staged-completion generalization plus the
# scope/arity/identity guards.
REGRESSION_TOKENS = (
    "Note [Staged PAP completion]",
    "See Note [Staged PAP completion]",
    "PAP_COMPLETE",
    "top-level",
    "saturated",
    "shadow",
    "fail closed",
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "regressionStagedPapCompletes",
    "positiveDefaultWiredEndToEnd",
    "positiveArityThree",
    "negativeUndersaturatedSiteKept",
    "negativeOversaturatedSiteKept",
    "negativeExternalCalleeKept",
    "negativeDeadEndCalleeKept",
    "negativeJumpedToKept",
    "negativeValueUseKept",
    "negativeShadowedPartialKept",
    "negativeShadowedCalleeKept",
    "negativeEnclosingFormalCalleeKept",
    "negativeTickCrossingKept",
    "negativeRecGroupKept",
    "negativeNoEscapeKept",
    "negativeConstructorCalleeKept",
    "negativeNoneIsIdentity",
    "testForNameWired",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok spc: regression registers exactly one staging",
    "ok spc: regression completes every saturated site",
    "ok spc: regression drops the staging binding",
    "ok spc: regression retargets every site",
    "ok spc: default pipeline runs",
    "ok spc: default pipeline completes the staging",
    "ok spc: pre-pipeline executes",
    "ok spc: post-pipeline executes",
    "ok spc: pre/post agree",
    "ok spc: arity-three completes",
    "ok spc: ternary pre/post agree",
    "staged-pap-complete-cases ok",
)

# Negative (-) legs: every refusal shape fails closed.
NEGATIVE_MARKERS = (
    "ok spc: under-saturated site keeps the staging",
    "ok spc: over-saturated site keeps the staging",
    "ok spc: external callee never completes",
    "ok spc: dead-end callee never completes",
    "ok spc: jumped-to staging never completes",
    "ok spc: value use keeps the staging",
    "ok spc: shadowed partial keeps the staging",
    "ok spc: shadowed callee keeps the staging",
    "ok spc: enclosing formal callee keeps the staging",
    "ok spc: tick crossing keeps the staging",
    "ok spc: rec group never completes",
    "ok spc: no-escape group never completes",
    "ok spc: constructor callee never completes",
    "ok spc: none spec is the identical document",
    "ok spc: forname resolves",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class StagedPapFiles(unittest.TestCase):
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

    def test_regression_staged_shape(self) -> None:
        """The staged-completion generalization shape is present."""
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
             / "StagedPapCompleteCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check() -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    cmd = [shutil.which("java"), "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-cp", cp, "ghcjvm.compiler.StagedPapCompleteCheck"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaStagedPapTriad(unittest.TestCase):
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

    def test_positive_completion_fires_and_commutes(self) -> None:
        """General completion fires, drops the staging, keeps evaluation."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "StagedPapCompleteCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL spc:", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Every refusal shape fails closed with zero rewrites."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


if __name__ == "__main__":
    unittest.main()
