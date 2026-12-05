# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the tail-loop-b3 transparent-frame slice.

``FoldCasePass`` folds cases over manifest constructors (field
substitution), narrows single-constructor dispatches, and folds ticked
manifest values with re-wrapped ticks; ``LoopBodyNormalizePass`` merges
and floats through transparent ticks; ``TailLoopPass`` settles floated
manifest-constructor arms; ``SaturatedTailCallPass`` admits tick-peeled
and single-arm forcing-case framed wrappers (default forcing and
constructor unboxing) retargeted to an external terminus. No workload,
module, symbol, literal, or constant is recognized anywhere.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the Note contracts, the ``FOLD_CON`` / ``SINGLE_CON`` /
  ``CASE_CON_SETTLE`` / framed-wrapper rules, and the capture-safe
  substitution/frame-rebuild machinery a revert loses;
* positive (``+``): nested tail loops collapse twice, three-argument
  framed wrappers retarget, strict constructor fields and lazy boxed
  arms fold, the wired ``default`` pipeline carries the rewrites end
  to end, and the committed b2 triad still passes;
* negative (``-``): stuck/arity-mismatched/multi-constructor/prim-typed
  constructor shapes, local-terminus/multi-arm/formal-callee frames,
  capture-hazard and off-arity framed sites, shadowed framed sites, and
  malformed JSTG never rewrite unsafely -- all still verifying cleanly.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PASSES = (
    ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/FoldCasePass.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/LoopBodyNormalizePass.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/TailLoopPass.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/SaturatedTailCallPass.java",
)
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfTailLoopFoldB3Check.java"

# Workload ids that must never shape the optimization code
# (INV-QUAL-006: zero workload special-casing).
# Matching is whole-word: ordinary vocabulary must not trip the gate.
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

# Regression markers per pass file: the Note contract plus the exact
# new rule machinery a revert loses.
REGRESSION_TOKENS = {
    "FoldCasePass.java": (
        "Note [Fold case]",
        "FOLD_CON",
        "fold-case-con",
        "SINGLE_CON",
        "fold-case-single-con",
        "foldConCase",
        "substConArgs",
        "foldTickedValue",
        "collapseSingleCon",
    ),
    "LoopBodyNormalizePass.java": (
        "Note [Loop body normalize]",
        "innerBody",
        "scrutBody",
        "movedScrut",
    ),
    "TailLoopPass.java": (
        "Note [Tail loop]",
        "CASE_CON_SETTLE",
        "case-of-case-con",
        "settleConArm",
        "substConArgs",
    ),
    "SaturatedTailCallPass.java": (
        "Note [Saturated tail call]",
        "ArmAt",
        "registerFramed",
        "rebuildSite",
        "rewrapTicks",
        "resolvedTicks",
        "scrutFormal",
    ),
}

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "regressionConFold",
    "conFoldDoc",
    "regressionSingleCon",
    "regressionConSettle",
    "regressionTickWrapper",
    "regressionUnboxWrapper",
    "regressionTickNormalize",
    "regressionTickedFold",
    "positiveNestedTailLoops",
    "positiveMultiArgSaturated",
    "buildK3Callee",
    "positiveStrictLazyArms",
    "positiveDefaultWiredB3",
    "buildK2CalleeB3",
    "positiveExistingChecks",
    "negativeConStays",
    "multiConDoc",
    "primConDoc",
    "negativeFrameStays",
    "negativeTickedStays",
    "negativeNoneIsIdentityB3",
    "withProfGate",
    "siteIsTicked",
    "siteIsCased",
    "tickedCaseAlts",
    "tickedLetGroupSize",
    "nestedSingleLets",
    "floatedScrutIsTicked",
    "hasDataOnly",
    "topIsOp",
    "runEntry3",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok bt3: regression constructor fold eliminates the dispatch",
    "ok bt3: regression folded constructor is byte-compact",
    "ok bt3: regression constructor fold pre/post agree",
    "ok bt3: regression single-constructor narrows the dispatch",
    "ok bt3: regression single-constructor pre/post agree",
    "ok bt3: regression constructor arms settle",
    "ok bt3: regression settled tower pre/post agree",
    "ok bt3: regression ticked wrapper retargets",
    "ok bt3: regression unboxing wrapper retargets",
    "ok bt3: regression ticked groups merge and float",
    "ok bt3: regression ticked bodies pre/post agree",
    "ok bt3: regression ticked fold pre/post agree",
    "ok bt3: positive nested tower floats twice",
    "ok bt3: positive nested tower pre/post agree",
    "ok bt3: positive three-argument framed wrapper retargets",
    "ok bt3: positive framed wrapper pre/post agree",
    "ok bt3: positive strict and lazy arms fold",
    "ok bt3: positive strict fields pre/post agree",
    "ok bt3: default pipeline carries the b3 rewrites",
    "ok bt3: default pre/post agree",
    "ok bt3: existing b2 triad still passes",
    "perf-tail-loop-fold-b3-cases ok",
)

# Negative (-) markers the Java check must print.
NEGATIVE_MARKERS = (
    "ok bt3: negative constructor shape keeps its shape: stuck",
    "ok bt3: negative constructor shape keeps its shape: arity",
    "ok bt3: negative constructor shape keeps its shape: multi",
    "ok bt3: negative constructor shape keeps its shape: primcon",
    "ok bt3: negative framed local-terminus wrapper keeps its shape",
    "ok bt3: negative multi-arm frame never admits",
    "ok bt3: negative formal-callee frame never admits",
    "ok bt3: negative capture-hazard site keeps its call",
    "ok bt3: negative off-arity framed site keeps its call",
    "ok bt3: negative malformed document refuses fail-closed",
    "ok bt3: negative ticked non-value never folds",
    "ok bt3: negative ticked constructor under prim never folds",
    "ok bt3: negative shadowed framed site keeps its call",
    "ok bt3: non-tail framed site retargets under the same guards",
    "ok bt3: none spec is the identical document",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class TailLoopFoldB3Files(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The pass changes and their Java check are in place."""
        for path in (*PASSES, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing_in_pass(self) -> None:
        """INV-QUAL-006: no workload id shapes the optimization."""
        for path in PASSES:
            code = _code_without_comments(path.read_text(encoding="utf-8"))
            for token in FORBIDDEN_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code, re.I),
                    "%s special-cases workload %r" % (path.name, token))

    def test_no_benchmark_special_casing_in_check(self) -> None:
        """INV-QUAL-006: the committed check is workload-agnostic too."""
        code = _code_without_comments(
            CHECK.read_text(encoding="utf-8"))
        for token in FORBIDDEN_TOKENS:
            self.assertIsNone(
                re.search(r"\b%s\b" % re.escape(token), code, re.I),
                "check special-cases workload %r" % token)

    def test_no_module_or_symbol_recognition_in_pass(self) -> None:
        """The gates key on shapes and budgets, never on names.

        The only ``module()`` uses are the structural document rebuilds
        (every opt pass copies its input coordinates); no gate inspects a
        module, symbol, or binder name.
        """
        for path in PASSES:
            code = _code_without_comments(path.read_text(encoding="utf-8"))
            self._assert_no_recognition(path.name, code)

    @staticmethod
    def _assert_no_recognition(name: str, code: str) -> None:
        for line in code.splitlines():
            if re.search(r"getModule|getName", line):
                raise AssertionError(
                    name + " module/symbol recognition: " + line.strip())
            for found in re.finditer(r"\bmodule\(\)", line):
                before = line[:found.start()]
                if not before.rstrip().endswith("doc."):
                    raise AssertionError(
                        name + " module recognition outside document "
                        "rebuild: " + line.strip())

    def test_no_new_flags_in_pass(self) -> None:
        """INV-QUAL-006: the slice adds zero new flags or toggles."""
        for path in PASSES:
            code = _code_without_comments(path.read_text(encoding="utf-8"))
            for line in code.splitlines():
                self.assertIsNone(
                    re.search(r"getProperty|getenv|-Dghcjvm", line),
                    "%s new flag or toggle: %s" % (path.name, line.strip()))

    def test_regression_markers_present(self) -> None:
        """The Note contracts and the new machinery a revert loses."""
        for path in PASSES:
            text = path.read_text(encoding="utf-8")
            for token in REGRESSION_TOKENS[path.name]:
                self.assertIn(token, text,
                              path.name + " marker missing: " + token)

    def test_check_covers_triad_legs(self) -> None:
        """The committed Java check covers the full triad."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            self.assertIn(leg, text, "check leg missing: " + leg)


def _java_home_bin(tool: str) -> str | None:
    """Pinned JDK tool when JAVA_HOME names one, else PATH lookup."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / tool
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    found = shutil.which(tool)
    return found


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "PerfTailLoopFoldB3Check.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check(extra: list[str] | None = None) -> subprocess.CompletedProcess:
    java = _java_home_bin("java")
    if java is None:
        raise unittest.SkipTest("no working java (JAVA_HOME or PATH)")
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test", "compiler", "compiler-test",
                            "validator"))
    cmd = [java, "-Xverify:all", "-Xmx1g",
           "-XX:ActiveProcessorCount=4"]
    if extra:
        cmd.extend(extra)
    cmd.extend(["-cp", cp, "ghcjvm.compiler.PerfTailLoopFoldB3Check"])
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=600)


class JavaTailLoopFoldB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.proc = _run_check()
        cls.proc_int = _run_check(["-Xint"])

    def test_positive_legs_pass(self) -> None:
        """Known-value folds and framed retargets evaluate exactly."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "PerfTailLoopFoldB3Check failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Stuck/escaping/unknown-arity shapes keep their shape."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)

    def test_interpreted_mode_agrees(self) -> None:
        """The triad is green under -Xint as well."""
        proc = self.proc_int
        self.assertEqual(proc.returncode, 0,
                         "PerfTailLoopFoldB3Check (-Xint) failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertNotIn("FAIL ", proc.stdout,
                         "check refusal failure (-Xint):\n"
                         + proc.stdout[-4000:])


if __name__ == "__main__":
    unittest.main()
