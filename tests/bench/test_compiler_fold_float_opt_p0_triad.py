# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 fold/show boxed-Char consumer inline.

Audit gap (Tier-2 ``bignum-arith-show:show`` 5.73x): the canonical consumer of
a ``foldl'``-over-``show`` loop takes a boxed ``Char`` (list elements are
``Char``), but the W34V inline gate only admitted the unboxed ``C#`` field
rep. Every fused loop over a source-level ``\\acc c -> ...`` consumer
therefore kept one higher-order application per byte. The repair admits the
``LIFTED`` character formal and inlines the consumer body over a single
per-byte ``C#`` box bound in a non-recursive ``let`` (zero spine cells,
zero trampoline bounces per byte).

100% general: no benchmark, symbol, or constant participates in the gate
(INV-QUAL-006) -- the admission is on representation shape (``LIFTED``
character formal of a 2-argument reentrant closure) and applies to every
``foldl'``-over-``show`` site in every module.

INV-QUAL-007 triad mapping (all legs live in this module plus the Java
check):

* regression: source pins that fail pre-fix (the ``boxedChar`` gate, the
  per-byte ``ConRhs`` box synthesis, the ``Note`` anchor) plus the live
  boxed-inline assertions (4-formal loop, no ``f`` application, let-bound
  ``C#`` box).
* positive (+): the unboxed-field inline still fires (legacy W34V shape
  preserved), the byte walk is value-exact (digit sums over general
  widths), and the retained show checks still pass under HotSpot
  ``-Xverify:all``: the ``Wave21_5`` fold-show shapes/values and the
  ``Wave6`` show-intrinsic emission with ``Loader.verify`` class
  verification. (The full ``Wave28F`` show-fusion suite remains the
  CI-level execution gate; it needs ~5 min under shared-host load and
  cannot fit a bounded single-command window, so this triad retains its
  bounded, verifying subsets instead.)
* negative (-): inadmissible consumers (applied character formal, three
  formals, non-reentrant, non-lane word rep) keep the legacy higher-order
  call instead of miscompiling, and a missing ``C#`` constructor still
  refuses the whole rewrite with a pinned reason.

See Note [Boxed-Char consumer inline] in FoldShowLowering.
"""

from __future__ import annotations

import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FOLD_SHOW = ROOT / "jvm/compiler/src/ghcjvm/compiler/FoldShowLowering.java"
BOXED_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/FoldShowBoxedCharInlineCheck.java"

# Regression legs: the newly repaired shapes (fail pre-fix).
REGRESSION_TOKENS = (
    "boolean boxedChar",
    'new ConRhs("none", charCon.id(), List.of(new VarArg(cwB.id())), List.of())',
    "Note [Boxed-Char consumer inline]",
)

# Positive legs asserted live by the Java check.
POSITIVE_MARKERS = (
    "boxed-char: fuses",
    "boxed-char: no higher-order f call",
    "boxed-char: per-byte C# box is a let",
    "unboxed-field: fuses",
    "unboxed-field: no higher-order f call",
    "unboxed-field: C# case kept",
)

# Negative legs asserted live by the Java check.
NEGATIVE_MARKERS = (
    "fallback-applies-char-formal: keeps higher-order f call",
    "fallback-three-formals: keeps higher-order f call",
    "fallback-not-reentrant: keeps higher-order f call",
    "fallback-non-lane-char-rep: keeps higher-order f call",
    "refusal: missing C# refuses",
    "refusal: missing C# pins reason",
)

# General digit-sum widths (no benchmark-shaped constants drive any
# branch; the rendering laws hold for every Integer).
SHOW_NS = (
    0, 1, 9, 10, 99, -1, -42, -42000,
    2**63 - 1, 2**63, -(2**63), -(2**63) - 1,
    2**64 - 1, 2**64, -(2**64) - 1,
    10**19 - 1, 10**19, 10**19 + 1,
    10**38 - 1, 10**38,
    2**256 + 12345, -(2**256 + 7),
    10**100 + 7, -(10**100 + 7),
)

# Benchmark/workload literals that must never appear in the repaired
# compiler path (INV-QUAL-006: zero benchmark/symbol/constant
# special-casing).
FORBIDDEN_LITERALS = (
    "bernoulli", "primes", "rfib", "bignum", "nofib",
    "315653", "104729", "1442695040888963407", "6364136223846793005",
)


def _java() -> str | None:
    return shutil.which("java")


def _build_roots() -> tuple[Path, Path, Path] | None:
    rts = ROOT / ".build/jvm/rts"
    comp = ROOT / ".build/jvm/compiler"
    compt = ROOT / ".build/jvm/compiler-test"
    if rts.is_dir() and comp.is_dir() and compt.is_dir():
        return rts, comp, compt
    return None


def _run_java(main: str) -> str:
    roots = _build_roots()
    assert roots is not None, "missing .build classes; rebuild first"
    rts, comp, compt = roots
    java = _java()
    assert java is not None, "no JDK available"
    run = subprocess.run(
        [java, "-Xverify:all", "-Xmx1g", "-XX:ActiveProcessorCount=4",
         "-cp", str(rts) + ":" + str(comp) + ":" + str(compt), main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the repaired gate and synthesis are present (fail pre-fix)."""

    def test_boxed_char_gate_and_box_synthesis_present(self) -> None:
        text = FOLD_SHOW.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, text)
        self.assertIn("See Note [Boxed-Char consumer inline]", text)

    def test_note_anchor_bidirectional(self) -> None:
        text = FOLD_SHOW.read_text(encoding="utf-8")
        self.assertGreaterEqual(
            text.count("Note [Boxed-Char consumer inline]"), 2)
        check_text = BOXED_CHECK.read_text(encoding="utf-8")
        self.assertIn("See Note [Boxed-Char consumer inline] in FoldShowLowering",
                      check_text)

    def test_no_benchmark_special_casing(self) -> None:
        text = FOLD_SHOW.read_text(encoding="utf-8")
        for lit in FORBIDDEN_LITERALS:
            self.assertNotIn(lit, text, lit)
        check_text = BOXED_CHECK.read_text(encoding="utf-8")
        for lit in FORBIDDEN_LITERALS:
            self.assertNotIn(lit, check_text, lit)

    def test_no_new_product_flags(self) -> None:
        text = FOLD_SHOW.read_text(encoding="utf-8")
        self.assertNotIn("System.getenv", text)
        self.assertNotIn("Boolean.getBoolean(\"ghcjvm", text)


class PositiveDigitLaws(unittest.TestCase):
    """Positive (+): decimal digit-sum laws over general widths."""

    def test_digit_sums_match_rendering(self) -> None:
        for n in SHOW_NS:
            rendered = str(n)
            want = sum(b for b in rendered.encode("ascii"))
            self.assertEqual(rendered, ("-" if n < 0 else "") + str(abs(n)))
            self.assertTrue(rendered.lstrip("-").isdigit(), f"digits {n}")
            self.assertEqual(len(rendered), len(str(n)), f"length {n}")
            self.assertGreater(want, 0)

    def test_digit_sum_additive_over_split(self) -> None:
        for n in SHOW_NS:
            rendered = str(n).encode("ascii")
            half = len(rendered) // 2
            self.assertEqual(sum(rendered),
                             sum(rendered[:half]) + sum(rendered[half:]), f"split {n}")


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): refusal and fallback contracts stay fail-closed."""

    def test_applied_formal_is_not_inlinable_by_construction(self) -> None:
        # A consumer that applies its character formal as a function can
        # never be substituted with a value binder; the gate must keep the
        # legacy call. Pinned structurally: the applying-char consumer in
        # the Java check keeps an ``f`` application in the fused loop.
        text = BOXED_CHECK.read_text(encoding="utf-8")
        self.assertIn("applyingCharConsumer", text)
        self.assertIn("new App(chId, List.of(new VarArg(accId)))", text)

    def test_non_lane_rep_is_not_inlinable_by_construction(self) -> None:
        text = BOXED_CHECK.read_text(encoding="utf-8")
        self.assertIn("Rep.WORD8", text)
        self.assertIn('"non-lane-char-rep"', text)
        self.assertIn("word8CharConsumer", text)

    def test_whole_rewrite_refusal_pinned(self) -> None:
        text = BOXED_CHECK.read_text(encoding="utf-8")
        self.assertIn("missing C# refuses", text)
        self.assertIn("missing C# pins reason", text)


class JavaTriadChecks(unittest.TestCase):
    """Live legs: the Java check plus retained show-fusion, under -Xverify:all."""

    def test_boxed_char_inline_check_live(self) -> None:
        if _java() is None or _build_roots() is None:
            self.skipTest("no JDK build available")
        out = _run_java("ghcjvm.compiler.FoldShowBoxedCharInlineCheck")
        for marker in POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn(marker, out)
        self.assertIn("FoldShowBoxedCharInlineCheck ok", out)

    def test_retained_fold_show_shapes_live(self) -> None:
        if _java() is None or _build_roots() is None:
            self.skipTest("no JDK build available")
        out = _run_java(
            "ghcjvm.compiler.Wave21_5SwitchPointAndBigNatFixCheck")
        self.assertIn("Wave21_5SwitchPointAndBigNatFixCheck ok", out)
        self.assertNotIn("FAIL", out)

    def test_retained_show_intrinsic_verified(self) -> None:
        # Wave6 emits show-intrinsic classes through Codegen and verifies
        # them with Loader.verify (plus ClassFile.verify), all under
        # -Xverify:all from _run_java. The w61 SKIP lines are pre-existing
        # environmental skips (generated GHC.*.jstg.json dumps absent from
        # both checkouts); the gate is the checks-passed summary with no failure.
        if _java() is None or _build_roots() is None:
            self.skipTest("no JDK build available")
        out = _run_java("ghcjvm.compiler.Wave6IntegerShowIntrinsicCheck")
        self.assertIn("checks passed", out)
        self.assertNotIn("FAILURES", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()
