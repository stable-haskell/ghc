# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for general unboxed Int#/Word# constant folding.

``IntWordConstFoldPass`` (``int-word-const-fold``, wired in the
``JstgOpt`` default pipeline between the second ``peephole-licm`` and
``result-wrapped-tmc``) folds manifest-literal single-result pure
``Int#``/``Word#`` primops to their values (``const-op-fold``) and
selects the matching arm of a ``prim`` case over a manifest literal
scrutinee (``prim-lit-case``). Division by zero, the ``MIN_VALUE`` by
``-1`` overflow edge, and out-of-range shifts fail closed and keep the
original site. The rule is keyed strictly on primop names, literal
kinds, and expression shapes: no benchmark, module, symbol, or literal
recognition.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the ``Note [Unboxed Int/Word constant folding]`` contract
  plus its ``See Note`` anchors, the default-pipeline wiring, the
  error-adjacent vetoes, and the pinned pass-order update. A revert
  loses these markers and fails here.
* positive (``+``): the folds fire end to end through the committed
  ``IntWordConstFoldCheck`` -- chained ``+#``/case selection, word and
  comparison lanes with exact values, default-pipeline execution
  agreement (23, 42, literal-body 5), ``Loader.check`` on every
  pre/post class, idempotent second application, and a sub-10ms
  single-walk budget.
* negative (``-``): every refusal shape fails closed -- zero divisors,
  the overflow edge, out-of-range shifts, unmatched literal cases with
  no default, excluded multi-result/narrowing primops, null/empty/
  malformed documents, and ``-O0`` (``none``) returning the document
  identically -- with zero rewrites and the document returned
  identically.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/IntWordConstFoldPass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/IntWordConstFoldCheck.java"
JSTGOPT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/JstgOpt.java"
TMC_ORDER = ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave34TTmcSlabJsonSub2xCheck.java"

# Files this lane must never touch (sibling lanes plus the benchmark
# corpus). The git-consistency leg enforces this against the working
# tree; it is not a code-content scan.
PROTECTED_PATHS = (
    "jvm/compiler/src/ghcjvm/compiler/FoldShowLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/opt/StreamFoldFusionPass.java",
    "jvm/compiler/src/ghcjvm/compiler/DocMemo.java",
    "jvm/compiler/src/ghcjvm/compiler/Main.java",
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/AssembleExecutable.java",
    "jvm/compiler/src/ghcjvm/compiler/driver",
    "benchmarks/suite",
)

# Benchmark/workload ids that must never shape the touched compiler code
# (INV-TEST-004: zero benchmark/symbol special-casing). Comments are
# stripped before scanning; only code literals count.
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "thunk-rbtree",
    "higher-order-pap",
    "word-bitops",
    "wrapPop",
    "wrapClz",
    "wrapCtz",
    "wrapSwap",
    "popCount",
    "countLeadingZeros",
    "countTrailingZeros",
    "byteSwap",
    "json-parse",
    "bytestring-builder",
)

# Regression markers: the folding generalization the old
# shape-only pipeline lacks, plus the error-adjacent vetoes.
REGRESSION_TOKENS = (
    "Note [Unboxed Int/Word constant folding]",
    "See Note [Unboxed Int/Word constant folding]",
    "int-word-const-fold",
    "const-op-fold",
    "prim-lit-case",
    "CONST_OP_FOLD",
    "PRIM_LIT_CASE",
    "Long.MIN_VALUE",
    "divideUnsigned",
    "inShiftRange",
)

# Wiring markers: the pass is registered, default-on, and the pinned
# order test evolved with it.
WIRING_TOKENS = (
    "new IntWordConstFoldPass()",
    '"int-word-const-fold"',
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "regressionConstOpAndPrimLitCase",
    "regressionWordAndComparisonValues",
    "positiveDefaultWiredEndToEnd",
    "positiveIdempotentAndCheap",
    "negativeDivZeroOverflowShiftKept",
    "negativeNoMatchNoDefaultAndExcludedOps",
    "negativeNullEmptyMalformed",
    "negativeNoneIsIdentity",
    "testForNameWired",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok iwc: regression folds the literal add",
    "ok iwc: regression selects the literal arm",
    "ok iwc: regression substitutes the binder for 13",
    "ok iwc: word add folds",
    "ok iwc: unsigned quot folds",
    "ok iwc: default pipeline records the fold",
    "ok iwc: pre-pipeline executes",
    "ok iwc: post-pipeline executes",
    "ok iwc: pre/post agree",
    "ok iwc: default-arm pre/post agree",
    "ok iwc: literal body folds",
    "ok iwc: literal pre/post agree",
    "ok iwc: second run is identical",
    "ok iwc: pass is cheap",
    "int-word-const-fold-cases ok",
)

# Negative (-) legs: every refusal shape fails closed.
NEGATIVE_MARKERS = (
    "ok iwc: div-by-zero and overflow sites kept",
    "ok iwc: no rewrites on error-adjacent sites",
    "ok iwc: no-match no-default case kept",
    "ok iwc: excluded primops kept",
    "ok iwc: excluded primops record zero rewrites",
    "ok iwc: negative null doc refused",
    "ok iwc: negative empty identity",
    "ok iwc: negative malformed no crash",
    "ok iwc: negative malformed refused",
    "ok iwc: none spec is the identical document",
    "ok iwc: forname resolves",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class IntWordConstFoldFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The pass, its Java check, and the wiring are in place."""
        for path in (PASS, CHECK, JSTGOPT, TMC_ORDER):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no benchmark id shapes the touched compiler code."""
        for path in (PASS, CHECK):
            code = _code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(token.lower(), code,
                                 "%s special-cases benchmark %r"
                                 % (path.name, token))

    def test_regression_fold_shape(self) -> None:
        """The folding generalization shape is present in the pass."""
        text = PASS.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, text, "regression marker missing: " + token)

    def test_wiring_present(self) -> None:
        """The pass is registered, default-on, and the order pin evolved."""
        jstgopt = JSTGOPT.read_text(encoding="utf-8")
        for token in WIRING_TOKENS:
            self.assertIn(token, jstgopt, "wiring marker missing: " + token)
        order = TMC_ORDER.read_text(encoding="utf-8")
        self.assertIn('"int-word-const-fold"', order,
                      "pinned pass-order test must list the new pass")

    def test_check_covers_triad_legs(self) -> None:
        """The committed Java check covers the full triad."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            self.assertIn(leg, text, "check leg missing: " + leg)


def _git_dir() -> Path | None:
    """The repository git dir, or None when git metadata is absent.

    In a worktree ``.git`` is a pointer file; at an export boundary it
    may be absent entirely. Callers skip cleanly on None.
    """
    dotgit = ROOT / ".git"
    if dotgit.is_dir():
        return dotgit
    if dotgit.is_file():
        return dotgit
    return None


class GitConsistency(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _git_dir() is None:
            raise unittest.SkipTest("no .git metadata; skipping git legs")
        if shutil.which("git") is None:
            raise unittest.SkipTest("no git on PATH; skipping git legs")

    def test_protected_paths_untouched(self) -> None:
        """Sibling-owned files and the benchmark corpus stay unmodified."""
        proc = subprocess.run(
            ["git", "status", "--short", "--", *PROTECTED_PATHS],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        if proc.returncode != 0:
            raise unittest.SkipTest(
                "git status refused: " + proc.stderr[-500:])
        self.assertEqual(proc.stdout.strip(), "",
                         "protected paths modified:\n" + proc.stdout)


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "IntWordConstFoldCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check() -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    cmd = [shutil.which("java"), "-Xmx1g", "-Xverify:all",
           "-XX:ActiveProcessorCount=4",
           "-cp", cp, "ghcjvm.compiler.IntWordConstFoldCheck"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaIntWordConstFoldTriad(unittest.TestCase):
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

    def test_positive_folds_fire_and_agree(self) -> None:
        """Constant and case folds fire, verify, load, and agree."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "IntWordConstFoldCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL iwc:", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Every refusal shape fails closed with zero rewrites."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


if __name__ == "__main__":
    unittest.main()
