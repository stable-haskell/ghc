# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the compiler-ABI w156 clusters slice.

Census (``job-1455`` on ``darwin-5``) surfaced three concrete
``CompilerAbiCheck`` failures on this branch:

* ``GHC.Internal.Bignum.{Integer,Natural,BigNat}``: ``value
  GHC.Internal.Prim.Exception.raise{Underflow,DivZero,Overflow} from
  unit ghc-internal is not in the program`` -- the three
  zero-argument wrappers over the ``raise*#`` primops were refused
  whenever the defining module was absent from the program (a
  standalone module compile, a cluster closure without it), turning
  the Bignum arithmetic-failure paths into stubs.
* ``FAIL big.direct-allocs: [W1R2]`` -- the ``Box2``/``Box3``
  direct constructor allocations vanished from the flat-thunk
  ``flatLarge`` shape.
* ``FAIL regression.wave6: failures=1`` -- the same shape compiled
  with ``-Dghcjvm.optimisticEval=false``.

Root causes, both in ``jvm/compiler/src`` (no test or oracle touched):

* The Bignum wrappers are stable ABI surface over primops the backend
  already implements. ``Admission`` now admits references to the
  triple when the defining module is absent (no manifest edge: the
  emission is inline and names no binding) and ``Codegen`` emits the
  fixed-placeholder ``raiseUser`` sequence byte-identical to entering
  the wrapper. Programs that do contain the module keep the normal
  module-call path byte-identically. See Note [Prim.Exception raise
  aliases] in ``ExceptionFamily``.
* The December ``fold-case`` / ``prim-lit-case`` rules eliminated a
  whole case through a default-taken arm whose right-hand side never
  mentions the case binder, deleting the scrutinee's forcing
  evaluation. The backend lowers that evaluation to real work (a
  manifest string literal materializes its static address; a manifest
  constructor allocates), so the pinned allocation and static shapes
  disappeared. A taken arm that consumes nothing now only narrows to
  the single arm; deconstruction (a data arm substituting fields, a
  lit arm matching) still eliminates the dispatch. See Note [Forcing
  cases over manifest values] in ``FoldCasePass``.

Scope: static pins over the repaired sources plus fast runtime legs
over the affected Java checks (each runs in about a second; no new
product flags). The full ``CompilerAbiCheck`` run stays the final
gate and is not re-run here.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the exact job-1455 symptoms are gone -- the old
  whole-case elimination branches, the stub-producing refusals, and
  the narrowing Notes with their ``See Note`` anchors.
* positive (``+``): valid boundary and real-corpus behavior is
  pinned -- the ``big.direct-allocs`` expectation, the consuming-arm
  folds, the raise-alias emission, and the runtime legs over the
  affected checks (``Wave6FlatThunkCodegenCheck``,
  ``Wave7ConShapesAndCodegenCheck``, ``IntWordConstFoldCheck``,
  ``StringLiteralPruneCheck``, plus ``Wave6IntegerShowIntrinsicCheck``
  against pinned boot docs when present).
* negative (``-``): malformed or out-of-contract inputs still fail
  closed -- the orphaned-capture guards, the module-present and
  arity gates on the raise alias, and the primop refusal paths.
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
MAIN_REPO_DOCS = Path(
    "/Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive/docs")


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


class W156RegressionTests(unittest.TestCase):
    """Regression leg: the exact job-1455 symptoms are gone."""

    def test_foldcase_lit_default_taken_narrows(self) -> None:
        text = read(OPT_SRC / "FoldCasePass.java")
        self.assertIn("Note [Forcing cases over manifest values]", text)
        self.assertIn("See Note [Forcing cases over manifest values]", text)
        # The old elimination returned the default arm body outright.
        body = text[text.index("private static Expr foldLitCase"):]
        body = body[:body.index("private static Expr foldConCase")]
        self.assertNotIn("return taken.rhs();", body,
                         "regression: foldLitCase still eliminates via default")

    def test_foldcase_con_default_taken_narrows(self) -> None:
        text = read(OPT_SRC / "FoldCasePass.java")
        body = text[text.index("private static Expr foldConCase"):]
        body = body[:body.index("private static List<Alt> dedupArms")]
        self.assertNotIn("return taken.rhs();", body,
                         "regression: foldConCase still eliminates via default")

    def test_prim_lit_case_noop_narrows(self) -> None:
        text = read(OPT_SRC / "IntWordConstFoldPass.java")
        self.assertIn("See Note [Forcing cases over manifest values]", text)
        self.assertIn("narrows to the single arm", text)

    def test_raise_alias_intrinsic_wired(self) -> None:
        exc = read(COMPILER_SRC / "ExceptionFamily.java")
        self.assertIn("Note [Prim.Exception raise aliases]", exc)
        self.assertIn("GHC.Internal.Prim.Exception", exc)
        for name in ("raiseUnderflow", "raiseOverflow", "raiseDivZero"):
            self.assertIn('"' + name + '"', exc)
        admission = read(COMPILER_SRC / "Admission.java")
        self.assertIn("isRaiseAlias", admission)
        self.assertIn("See Note [Prim.Exception raise aliases]", admission)
        codegen = read(COMPILER_SRC / "Codegen.java")
        self.assertIn("isRaiseAlias", codegen)
        self.assertIn("emitRaiseAlias", codegen)
        self.assertIn("See Note [Prim.Exception raise aliases]", codegen)

    def test_flatlarge_direct_allocs_pin_intact(self) -> None:
        text = read(CHECKS / "Wave6FlatThunkCodegenCheck.java")
        self.assertIn('"big.direct-allocs"', text)
        self.assertIn('List.of("R3", "W1R2", "W2")', text)

    def test_wave7_regression_leg_intact(self) -> None:
        text = read(CHECKS / "Wave7ConShapesAndCodegenCheck.java")
        self.assertIn('"regression.wave6"', text)


class W156PositiveTests(unittest.TestCase):
    """Positive leg: valid boundary and real-corpus behavior is pinned."""

    def test_consuming_arm_folds_still_eliminate(self) -> None:
        text = read(OPT_SRC / "FoldCasePass.java")
        # Data-arm field substitution still replaces the case outright.
        self.assertIn("substConArgs(scrut, taken)", text)
        self.assertIn("return sub;", text)
        # Lit-arm match still narrows to the single taken arm.
        self.assertIn("List.of(taken)", text)

    def test_prim_lit_case_consuming_fold_intact(self) -> None:
        text = read(OPT_SRC / "IntWordConstFoldPass.java")
        self.assertIn("return new PrimFold(out, out != rhs);", text)
        check = read(CHECKS / "IntWordConstFoldCheck.java")
        self.assertIn("iwc: regression selects the literal arm", check)
        self.assertIn("iwc: regression leaves no case behind", check)

    def test_raise_placeholders_intact(self) -> None:
        rts = read(ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
                   / "RtsExceptions.java")
        for method in ("underflow", "overflow", "divZero"):
            self.assertIn(method, rts,
                          f"positive: RtsExceptions placeholder lost: {method}")

    def test_wave6_flat_thunk_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("Wave6FlatThunkCodegenCheck")
        self.assertEqual(proc.returncode, 0,
                         "positive: Wave6FlatThunkCodegenCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("PASS", proc.stdout)

    def test_wave7_con_shapes_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("Wave7ConShapesAndCodegenCheck")
        self.assertEqual(proc.returncode, 0,
                         "positive: Wave7ConShapesAndCodegenCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("PASS", proc.stdout)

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

    def test_bignum_real_docs_admit_raise_triple(self) -> None:
        docs = [MAIN_REPO_DOCS / f for f in (
            "GHC.Internal.Bignum.Integer.jstg.json",
            "GHC.Internal.Bignum.Natural.jstg.json",
            "GHC.Internal.Bignum.BigNat.jstg.json",
            "GHC.Internal.Show.jstg.json")]
        if not all(p.is_file() for p in docs):
            raise unittest.SkipTest("no pinned boot-archive docs")
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        prop = f"-Dghcjvm.pinnedJstgDir={MAIN_REPO_DOCS}"
        proc = _run_check("Wave6IntegerShowIntrinsicCheck", [prop],
                          timeout_s=300)
        self.assertEqual(proc.returncode, 0,
                         "positive: w61 real-doc legs failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertNotIn("Prim.Exception", proc.stdout + proc.stderr,
                         "positive: Prim.Exception refusals persist")


class W156NegativeTests(unittest.TestCase):
    """Negative leg: malformed or out-of-contract inputs fail closed."""

    def test_orphan_capture_guards_intact(self) -> None:
        text = read(OPT_SRC / "FoldCasePass.java")
        self.assertIn("orphansStoredFree", text)
        iwc = read(OPT_SRC / "IntWordConstFoldPass.java")
        # Only binder-free arms fold: arms carrying binders fail closed.
        self.assertIn("a.binders() == null || !a.binders().isEmpty()", iwc)

    def test_raise_alias_gates_fail_closed(self) -> None:
        admission = read(COMPILER_SRC / "Admission.java")
        # Only when the defining module is absent from the program.
        self.assertIn("ExceptionFamily.isRaiseAlias(id.unit(), "
                      "id.module(), id.name())", admission)
        self.assertIn("if (owner == null", admission)
        codegen = read(COMPILER_SRC / "Codegen.java")
        # Only zero-argument calls, only when the module is absent.
        self.assertIn("args.isEmpty()", codegen)
        self.assertIn("!admission.hasModule(f.module())", codegen)
        exc = read(COMPILER_SRC / "ExceptionFamily.java")
        # Unknown names never alias.
        self.assertIn("default -> null", exc)

    def test_primop_refusal_paths_intact(self) -> None:
        admission = read(COMPILER_SRC / "Admission.java")
        self.assertIn("is not in the program", admission)
        codegen = read(COMPILER_SRC / "Codegen.java")
        self.assertIn("reached code generation", codegen)

    @staticmethod
    def _code_literals(text: str) -> str:
        # Strip block and line comments like the sibling triads do;
        # only string literals in code count (prose such as "No
        # benchmark ..." in a doc comment is not recognition).
        no_block = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
        lines = [ln.split("//", 1)[0] for ln in no_block.splitlines()]
        code = "\n".join(lines)
        return " ".join(re.findall(r'"(?:[^"\\]|\\.)*"', code))

    def test_no_benchmark_recognition_in_edits(self) -> None:
        for name in ("FoldCasePass.java", "IntWordConstFoldPass.java",
                     "ExceptionFamily.java"):
            path = (OPT_SRC / name) if "Pass" in name else COMPILER_SRC / name
            lits = self._code_literals(read(path))
            for token in ("nofib", "benchmark", "sieve", "wrapPop",
                          "popCount", "thunk-rbtree"):
                self.assertNotIn(token, lits,
                                 f"negative: benchmark token in {name}")


if __name__ == "__main__":
    unittest.main()
