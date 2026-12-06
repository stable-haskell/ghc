# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the pixel-w160 compiler-opt slice.

Audit of the remaining non-sparse ``CompilerAbiCheck`` failures
(``H1`` expression-string legs, ``shard`` derived-bound legs, plus
the ``FoldCasePass`` / ``IntWordConstFoldPass`` / ``StaticPtr`` /
``-O1`` surface) surfaced one concrete genuine bug in ``jvm/compiler``:

* ``FoldCasePass`` deleted a must-refuse string case alternative. The
  H1Alt shape -- ``case n of wild { "hello" -> n; default -> n }``
  with identical right-hand sides -- collapsed to a single default
  arm under the same-rhs rule, so the pipeline accepted a program
  its own contract refuses: no refusal in the manifest and the link
  succeeded. Admission refuses any case carrying a string ``lit``
  arm (``literal string is not supported``); the optimizer must not
  destroy that evidence. The fix fails closed up front in
  ``foldCase``: a case carrying a string ``lit`` arm stays verbatim.
  See Note [Fold case preserves refused arms] in ``FoldCasePass``.
  Well-typed programs never carry string arms (only the malformed
  H1Alt fixture does), so accepted programs are unaffected.

Ruled out during the audit (no change; documented so the next lane
does not re-litigate):

* H1Pass / H1Case manifest pins (dead pure string actuals dropped
  by sound ``small-wrapper-inline`` beta-reduction and
  ``prim-lit-case`` substitution) -- legitimate optimization, also
  matching upstream GHC behavior; pessimizing the inliner to keep
  dead literals is not a fix.
* ``shard`` derived-bound legs (33 B / 30 B) -- the shared emitter
  is byte-correct (same 9-constant/8-constant sequences); the
  ``ldcInt`` iconst compaction legitimately shrank small-constant
  fills below the old all-``ldc_w`` arithmetic. Stale derived
  arithmetic, not a codegen bug.
* ``compiler-wave27-check`` ``--gc`` legs -- the failing surface is
  ``scripts/run_nofib.py`` / ``scripts/run_native_vs_jvm_bench.py``,
  outside this lane's owned files.

Scope: static pins over the repaired pass plus fast runtime legs
over the new ``FoldCaseStringArmCheck`` and the neighboring
fold-case / const-fold / string-prune / wrapper-inline checks
(each runs in seconds; no new product flags). The full
``CompilerAbiCheck`` run stays the final gate and is not re-run
here.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the H1Alt laundering is gone -- the gate, its Note
  with ``See Note`` anchors, and the end-to-end refusal legs.
* positive (``+``): valid folds still fire -- the number-literal
  same-rhs collapse, the lit-match narrowing, the wrapper inline,
  and the neighboring checks all stay green.
* negative (``-``): malformed inputs still fail closed -- the
  preserved string arms refuse downstream, the orphan-capture
  vetoes stay intact, and the edited pass recognizes no workload.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COMPILER_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
OPT_SRC = COMPILER_SRC / "opt"
CHECKS = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"


def read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _java() -> str | None:
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        cand = Path(java_home) / "bin" / "java"
        if cand.is_file():
            return str(cand)
    return shutil.which("java")


def _built_classes() -> Path | None:
    build = ROOT / ".build" / "jvm"
    probe = (build / "compiler-test" / "ghcjvm" / "compiler"
             / "CompilerAbiCheck.class")
    if probe.is_file():
        return build
    return None


def _run_check(class_name: str, extra_args: list[str] | None = None,
               timeout_s: int = 180) -> subprocess.CompletedProcess:
    java = _java()
    build = _built_classes()
    assert java is not None and build is not None
    cp = ":".join(str(build / m) for m in ("rts", "compiler", "compiler-test"))
    cmd = [java, "-Xmx1g", "-cp", cp]
    cmd += extra_args or []
    cmd += ["ghcjvm.compiler." + class_name]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=timeout_s)


class W160RegressionTests(unittest.TestCase):
    """Regression leg: the H1Alt laundering is gone."""

    def test_gate_present(self) -> None:
        text = read(OPT_SRC / "FoldCasePass.java")
        self.assertIn("hasStringAlt", text)
        self.assertIn("Note [Fold case preserves refused arms]", text)
        self.assertIn("See Note [Fold case preserves refused arms]", text)

    def test_gate_covers_all_rules(self) -> None:
        text = read(OPT_SRC / "FoldCasePass.java")
        foldcase = text[text.index("private static Expr foldCase"):]
        foldcase = foldcase[:foldcase.index("private static boolean hasStringAlt")]
        self.assertIn("if (hasStringAlt(c))", foldcase)
        self.assertIn("return c;", foldcase)

    def test_refusal_contract_intact(self) -> None:
        admission = read(COMPILER_SRC / "Admission.java")
        self.assertIn("literal string is not supported", admission)

    def test_string_arm_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("FoldCaseStringArmCheck")
        self.assertEqual(proc.returncode, 0,
                         "regression: FoldCaseStringArmCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("foldcase-string-arm-cases ok", proc.stdout)


class W160PositiveTests(unittest.TestCase):
    """Positive leg: valid folds still fire; neighbors stay green."""

    def test_general_rules_intact(self) -> None:
        text = read(OPT_SRC / "FoldCasePass.java")
        # Data-arm field substitution still replaces the case outright.
        self.assertIn("substConArgs(scrut, taken)", text)
        self.assertIn("return sub;", text)
        # Lit-arm match still narrows to the single taken arm.
        self.assertIn("List.of(taken)", text)

    def test_prim_lit_case_consuming_fold_intact(self) -> None:
        iwc = read(OPT_SRC / "IntWordConstFoldPass.java")
        self.assertIn("return new PrimFold(out, out != rhs);", iwc)

    def test_string_arm_check_positive_legs_pass(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("FoldCaseStringArmCheck")
        self.assertEqual(proc.returncode, 0,
                         "positive: FoldCaseStringArmCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])
        for leg in ("number same-rhs still collapses",
                    "lit-match still narrows",
                    "wrapper inline intact",
                    "H1 pass returns i +# 100#"):
            self.assertIn(leg, proc.stdout,
                          f"positive: leg missing: {leg}")

    def test_foldcase_jstgverify_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("FixFoldCaseJstgVerifyCheck", timeout_s=300)
        self.assertEqual(proc.returncode, 0,
                         "positive: FixFoldCaseJstgVerifyCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])

    def test_int_word_const_fold_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("IntWordConstFoldCheck")
        self.assertEqual(proc.returncode, 0,
                         "positive: IntWordConstFoldCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])

    def test_string_literal_prune_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("StringLiteralPruneCheck")
        self.assertEqual(proc.returncode, 0,
                         "positive: StringLiteralPruneCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])

    def test_small_wrapper_inline_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("SmallWrapperInlineCheck")
        self.assertEqual(proc.returncode, 0,
                         "positive: SmallWrapperInlineCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])


class W160NegativeTests(unittest.TestCase):
    """Negative leg: malformed inputs fail closed; no new recognition."""

    def test_orphan_capture_guards_intact(self) -> None:
        text = read(OPT_SRC / "FoldCasePass.java")
        self.assertIn("orphansStoredFree", text)

    def test_no_benchmark_recognition_in_gate(self) -> None:
        text = read(OPT_SRC / "FoldCasePass.java")
        gate = text[text.index("private static boolean hasStringAlt"):]
        gate = gate[:gate.index("private static Expr foldLitCase")]
        lits = " ".join(re.findall(r'"(?:[^"\\]|\\.)*"', gate))
        for token in ("nofib", "benchmark", "sieve", "wrapPop",
                      "popCount", "thunk-rbtree", "H1Alt", "H1Pass",
                      "hello", "48656c6c6f"):
            self.assertNotIn(token, lits,
                             f"negative: workload token in gate: {token}")

    def test_gate_keyed_on_kinds_only(self) -> None:
        text = read(OPT_SRC / "FoldCasePass.java")
        gate = text[text.index("private static boolean hasStringAlt"):]
        gate = gate[:gate.index("private static Expr foldLitCase")]
        self.assertIn('"lit"', gate)
        self.assertIn('"string"', gate)


if __name__ == "__main__":
    unittest.main()
