# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the general multi-bind enclosing-case collapse.

``DemandThunkElisionPass`` (``demand-thunk-elision``) used to collapse
``let t = RHS in case t of alts`` only for single-bind groups. The
general leg also collapses one demanded thunk out of a multi-bind
non-recursive group, keeping the siblings outside the forced scrutinee
(``let t = RHS, s.. in case t of alts`` becomes ``let s.. in case RHS
of b { alts[t := b] }}``; see Note [Multi-bind enclosing-case
collapse] in the pass). The scrutinee is already demanded, so strictness
is unchanged, and the dropped thunk's allocation, update frame, and
indirection disappear. The rule is keyed strictly on binder keys and
expression shape: no benchmark, module, symbol, or literal recognition.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the Note contract plus its ``See Note`` anchors, the
  ``multiBindSafe`` scope/unambiguity vetoes, the ``siblingMentions``
  query, the ``dropBind`` sibling-preserving rebuild, and the ``Note
  [Alternative-binder capture]`` guard (``altRebindsCollapsed``) that
  refuses alternatives rebinding either collapsed key. A revert loses
  these markers and fails here.
* positive (``+``): the general collapse fires end to end through the
  committed ``DemandMultiCollapseCheck`` -- exactly one
  ``rewrote/enclosing-case-collapse`` rewrite on the multi-bind shape,
  the target bind dropped while live siblings survive as updatable
  thunks, green ``Loader.check`` on both variants, and byte-identical
  linked evaluation (7). No allocation delta is claimed: the backend
  already compiles these shapes to cell-free direct code.
* negative (``-``): every refusal shape fails closed -- a sibling
  mentioning the target key, a right-hand side mentioning a sibling key,
  a ``noEscape`` join-point group, a recursive group, and a genuine
  capture (the alternative uses the target under a binder shadowing the
  case-binder key) -- with zero rewrites and the document returned
  identically (or the target bind retained where weaker rules may still
  mark it).
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/DemandThunkElisionPass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/DemandMultiCollapseCheck.java"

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
)

# Regression markers: the multi-bind generalization the old
# single-bind-only code lacks, plus the alternative-binder capture guard.
REGRESSION_TOKENS = (
    "Note [Multi-bind enclosing-case collapse]",
    "See Note [Multi-bind",
    "Note [Alternative-binder capture]",
    "See Note [Alternative-binder capture]",
    "multiBindSafe",
    "siblingMentions",
    "altRebindsCollapsed",
    "dropBind",
    "ENCLOSING_CASE_COLLAPSE",
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "regressionMultiBindCollapse",
    "positiveTwoSiblingsKept",
    "negativeSiblingMentionsTarget",
    "negativeRhsMentionsSibling",
    "negativeNoEscapeMulti",
    "negativeRecursiveGroup",
    "negativeSubstitutionCapture",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok dmc: regression multi-bind collapse rewrites once",
    "ok dmc: regression drops the t bind",
    "ok dmc: regression keeps the sibling u thunk",
    "ok dmc: regression parity",
    "ok dmc: positive two siblings rewrites once",
    "ok dmc: positive two siblings shape (drop t, keep u+w)",
    "ok dmc: positive two siblings parity",
    "demand-multi-collapse-cases ok",
)

# Negative (-) legs: every refusal shape fails closed with zero rewrites.
# The sibling-mentions/recursive legs are true no-ops (the pass returns
# the document identically); the rhs-mentions/no-escape/substitution
# legs pin target-bind retention instead, since weaker rules may still
# mark the bind.
NEGATIVE_IDENTICAL = ("sibling-mentions-target", "recursive-group")
NEGATIVE_RETAINS = ("rhs-mentions-sibling", "no-escape-multi",
                    "substitution-capture")


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class MultiCollapseFiles(unittest.TestCase):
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

    def test_regression_multi_bind_shape(self) -> None:
        """The multi-bind generalization shape is present in the pass."""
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
             / "DemandMultiCollapseCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check() -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    cmd = [shutil.which("java"), "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-cp", cp, "ghcjvm.compiler.DemandMultiCollapseCheck"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaMultiCollapseTriad(unittest.TestCase):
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

    def test_positive_collapse_fires_and_commutes(self) -> None:
        """General collapse fires, drops the thunk, keeps evaluation."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "DemandMultiCollapseCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL dmc:", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Every refusal shape fails closed with zero rewrites."""
        out = self.proc.stdout
        for name in NEGATIVE_IDENTICAL + NEGATIVE_RETAINS:
            self.assertIn("ok dmc: negative " + name + " never rewrites", out,
                          "missing no-rewrite guard for negative: " + name)
        for name in NEGATIVE_IDENTICAL:
            self.assertIn("ok dmc: negative " + name
                          + " returns the document identically", out,
                          "no-op negative rebuilt the document: " + name)
        for name in NEGATIVE_RETAINS:
            self.assertIn("ok dmc: negative " + name
                          + " retains the target bind", out,
                          "negative dropped the target bind: " + name)


if __name__ == "__main__":
    unittest.main()
