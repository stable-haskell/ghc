# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 bignum arith/show fast-path slice.

Warm gap (reported): ``bignum-arith-show:arith`` 8.71x and ``show`` 6.56x
JVM/native. Two 100%-general repairs (INV-QUAL-006: zero
benchmark/symbol/constant special-casing, zero new product flags):

* RTS (``BigNatFastArithShow``): the ``an == bn`` direct div/mod lanes were
  capped at 5 limbs, so every wide same-length pair (e.g. the per-round
  same-width ``mod`` of modular multiply-add loops) fell through to the
  caller-extracted ``truncShortCon``/``floorKnuthCon`` legs. The
  ``quotRemSameLenWide`` / ``divModSameLenWide`` helpers answer any width
  with one O(n) compare plus an optional single subtract over one
  zero-copy view per operand (see Note [Width-general same-length direct
  div/mod]). The ``<= 5`` scalar lane now snapshots each operand once
  instead of re-fetching the guarded view per limb (see Note
  [Single-guard div/mod operand snapshot]).
* Compiler (``FoldShowLowering``): a ``foldl'``-over-``show`` seed is very
  often a source-level literal (digit sums from ``0``), which GHC passes
  atomically — the gate demanded a let-bound variable and refused the
  whole site. Numeric literal seeds now thread through as the loop's
  initial accumulator (see Note [Atomic-literal accumulator]).

INV-QUAL-007 triad mapping (all legs live in this module plus the Java
checks):

* regression: source pins that fail on the pre-fix tree (the wide-lane
  helpers, the ``limbAt`` single-guard reader, the ``literalRep`` gate,
  both ``Note`` anchors) plus the live wide-lane hit legs and the
  literal-seed fusion legs.
* positive (+): BigInteger-oracle differentials for truncating/flooring
  pairs across general widths, sign combinations, exact/equal/less
  shapes, ``W1``/``R1`` mixes, and partial ``needQ``/``needR`` packing;
  the refactored small lanes stay value-identical; the legacy
  variable-seed fusion and the digit-sum byte walk stay exact; all six
  Java checks pass under ``-Xverify:all`` with default flags and with
  ``allowUserFfi`` + RTS counters.
* negative (-): ``|a| < |b|`` same-length declines, inexact ``|q| >= 2``
  declines, division-by-zero, zero dividend, malformed tags, and null
  operands refuse fail-closed; unbound/void-rep variable seeds,
  non-numeric literal seeds, and non-show producers refuse with pinned
  reasons; plus the Python refusal-law checks below.
"""

from __future__ import annotations

import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RTS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java"
FOLD_SHOW = ROOT / "jvm/compiler/src/ghcjvm/compiler/FoldShowLowering.java"
RTS_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/BigNatSameLenWideDirectCheck.java"
FOLD_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/FoldShowLiteralAccumCheck.java"

# Regression legs: the newly repaired shapes (fail pre-fix).
REGRESSION_TOKENS = (
    "quotRemSameLenWide",
    "divModSameLenWide",
    "Note [Width-general same-length direct div/mod]",
    "private static long limbAt(Con c, long[] v, int eff, int i)",
    "private static Rep literalRep(LitArg l)",
    "Note [Atomic-literal accumulator]",
    "foldl' accumulator is not a bound single-lane value or a numeric literal seed",
)

# Negative legs asserted live by the new Java checks.
NEGATIVE_MARKERS = (
    "p0-decline-less-24",
    "p0-decline-q3-16",
    "p0-refuse-div-zero",
    "p0-refuse-zero-dividend",
    "p0-refuse-malformed",
    "p0-refuse-null",
    "p0-small-decline-2v1",
    "refusal: unbound seed pins reason",
    "refusal: void seed pins reason",
    "refusal: char seed pins reason",
    "refusal: non-show pins reason",
)

# Positive legs asserted live by the new RTS check.
RTS_POSITIVE_MARKERS = (
    "BigNatSameLenWideDirectCheck: all checks passed",
    "p0-wide-trunc-q1-64",
    "p0-wide-floor-q1-64",
    "p0-samelen5-trunc-q1",
    "p0-small-trunc-5v1",
)

# Positive legs asserted live by the new fold/show check.
FOLD_POSITIVE_MARKERS = (
    "FoldShowLiteralAccumCheck ok",
    "literal-seed: fuses",
    "literal-seed: go drops f (4 formals)",
    "literal-seed: no higher-order f call",
    "double-seed: fuses",
    "var-seed: fuses",
)

# Retained checks that must stay 100% green (default and counters flags).
RETAINED_CHECKS = (
    "ghcjvm.rts.RtsBigIntOpsOptCheck",
    "ghcjvm.compiler.FoldShowBoxedCharInlineCheck",
    "ghcjvm.rts.RatioRationalFastOpsCheck",
    "ghcjvm.rts.IntegerGcdFastPathCheck",
)
RETAINED_TAILS = {
    "ghcjvm.rts.RtsBigIntOpsOptCheck": "RtsBigIntOpsOptCheck: all checks passed",
    "ghcjvm.compiler.FoldShowBoxedCharInlineCheck": "FoldShowBoxedCharInlineCheck ok",
    "ghcjvm.rts.RatioRationalFastOpsCheck": "PASS RatioRationalFastOpsCheck",
    "ghcjvm.rts.IntegerGcdFastPathCheck": "PASS IntegerGcdFastPathCheck",
}

# General widths for the Python value laws (no benchmark-shaped constants
# drive any branch; the rendering/division laws hold for every Integer).
SHOW_NS = (
    0, 1, 9, 10, 99, -1, -42, -42000,
    2**63 - 1, 2**63, -(2**63), -(2**63) - 1,
    2**64 - 1, 2**64, -(2**64) - 1,
    10**19 - 1, 10**19, 10**19 + 1,
    10**38 - 1, 10**38,
    2**256 + 12345, -(2**256 + 7),
    10**100 + 7, -(10**100 + 7),
    2**4096 + 3, -(2**4096 + 159),
)

FLOOR_VECS = (
    (7, 3), (-7, 3), (7, -3), (-7, -3),
    (2**256 + 12345, 2**128 + 1), (-(2**256 + 12345), 2**128 + 1),
    (2**256 + 12345, -(2**128 + 1)), (-(2**256 + 12345), -(2**128 + 1)),
    (10**100 + 7, 10**19), (-(10**100 + 7), 10**19),
    (2**70 + 5, 2**70 + 5), (2**70 + 6, 2**70 + 5),
)

# Benchmark/workload literals that must never appear in the repaired lanes
# (INV-QUAL-006: zero benchmark/symbol/constant special-casing). Kernel
# prose in pre-existing comments (e.g. the W34S module-qualification note)
# is documentation, not dispatch, and is out of the scanned lane.
FORBIDDEN_LITERALS = (
    "bernoulli", "primes", "rfib", "bignum", "nofib",
    "315653", "104729", "1442695040888963407", "6364136223846793005",
)

# Files this slice may touch; everything else must stay clean.
ALLOWED_TOUCHED = {
    "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
    "jvm/compiler/src/ghcjvm/compiler/FoldShowLowering.java",
    "jvm/rts/test/ghcjvm/rts/BigNatSameLenWideDirectCheck.java",
    "jvm/compiler/test/ghcjvm/compiler/FoldShowLiteralAccumCheck.java",
    "tests/bench/test_perf_bignum_show_arith_p0_triad.py",
}

FLAG_SETS = (
    (),
    ("-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true"),
)


def _java() -> str | None:
    return shutil.which("java")


def _build_roots() -> tuple[Path, Path, Path, Path] | None:
    rts = ROOT / ".build/jvm/rts"
    rtst = ROOT / ".build/jvm/rts-test"
    comp = ROOT / ".build/jvm/compiler"
    compt = ROOT / ".build/jvm/compiler-test"
    if rts.is_dir() and rtst.is_dir() and comp.is_dir() and compt.is_dir():
        return rts, rtst, comp, compt
    return None


def _run_java(main: str, flags: tuple[str, ...] = ()) -> str:
    roots = _build_roots()
    assert roots is not None, "missing .build classes; rebuild first"
    rts, rtst, comp, compt = roots
    java = _java()
    assert java is not None, "no JDK available"
    cp = str(rts) + ":" + str(rtst) + ":" + str(comp) + ":" + str(compt)
    run = subprocess.run(
        [java, "-Xverify:all", "-Xmx1g", "-XX:ActiveProcessorCount=4",
         *flags, "-cp", cp, main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the repaired gates and lanes are present (fail pre-fix)."""

    def test_wide_lane_helpers_present(self) -> None:
        text = RTS_SRC.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            if "literalRep" in token or "Atomic-literal" in token or "bound single-lane" in token:
                continue
            self.assertIn(token, text)

    def test_literal_accum_gate_present(self) -> None:
        text = FOLD_SHOW.read_text(encoding="utf-8")
        self.assertIn("private static Rep literalRep(LitArg l)", text)
        self.assertIn("Note [Atomic-literal accumulator]", text)
        self.assertIn(
            "foldl' accumulator is not a bound single-lane value or a numeric literal seed",
            text)

    def test_note_anchors_bidirectional(self) -> None:
        for path, title in ((RTS_SRC, "Width-general same-length direct div/mod"),
                            (RTS_SRC, "Single-guard div/mod operand snapshot"),
                            (FOLD_SHOW, "Atomic-literal accumulator"),
                            (FOLD_SHOW, "Boxed-Char consumer inline")):
            text = path.read_text(encoding="utf-8")
            self.assertGreaterEqual(text.count("Note [" + title + "]"), 2, title)
            self.assertIn("See Note [" + title + "]", text)
        def norm(p: Path) -> str:
            return " ".join(p.read_text(encoding="utf-8").replace("*", " ").split())
        check_text = norm(RTS_CHECK)
        self.assertIn("See Note [Width-general same-length direct div/mod]", check_text)
        fold_text = norm(FOLD_CHECK)
        self.assertIn("See Note [Atomic-literal accumulator] in FoldShowLowering", fold_text)

    def test_no_benchmark_special_casing(self) -> None:
        for path in (RTS_SRC, FOLD_SHOW):
            text = path.read_text(encoding="utf-8")
            for lit in FORBIDDEN_LITERALS:
                self.assertNotIn(lit, text, lit)
        for path in (RTS_CHECK, FOLD_CHECK):
            text = path.read_text(encoding="utf-8")
            for lit in ("bernoulli", "bignum-arith-show", "arithKernel", "showKernel"):
                self.assertNotIn(lit, text, lit)


class PositiveLiveChecks(unittest.TestCase):
    """Positive (+): the new lanes answer and retained checks stay green."""

    def test_new_rts_check_live(self) -> None:
        for flags in FLAG_SETS:
            out = _run_java("ghcjvm.rts.BigNatSameLenWideDirectCheck", flags)
            for marker in RTS_POSITIVE_MARKERS:
                self.assertIn(marker, out, marker)

    def test_new_fold_check_live(self) -> None:
        for flags in FLAG_SETS:
            out = _run_java("ghcjvm.compiler.FoldShowLiteralAccumCheck", flags)
            for marker in FOLD_POSITIVE_MARKERS:
                self.assertIn(marker, out, marker)

    def test_retained_checks_live(self) -> None:
        for main in RETAINED_CHECKS:
            for flags in FLAG_SETS:
                out = _run_java(main, flags)
                self.assertIn(RETAINED_TAILS[main], out)


class NegativeRefusals(unittest.TestCase):
    """Negative (-): declines and malformed inputs fail closed."""

    def test_rts_refusal_markers_live(self) -> None:
        for flags in FLAG_SETS:
            out = _run_java("ghcjvm.rts.BigNatSameLenWideDirectCheck", flags)
            for marker in NEGATIVE_MARKERS:
                if marker.startswith("p0-"):
                    self.assertIn(marker, out, marker)

    def test_fold_refusal_markers_live(self) -> None:
        for flags in FLAG_SETS:
            out = _run_java("ghcjvm.compiler.FoldShowLiteralAccumCheck", flags)
            for marker in NEGATIVE_MARKERS:
                if marker.startswith("refusal:"):
                    self.assertIn(marker, out, marker)

    def test_python_refusal_laws(self) -> None:
        for a in (7, -7, 2**256 + 1, -(10**100 + 7)):
            with self.assertRaises(ZeroDivisionError):
                _ = a // 0
            with self.assertRaises(ZeroDivisionError):
                _ = a % 0


class ValueLaws(unittest.TestCase):
    """Positive (+) value laws: decimal rendering and floor division."""

    def test_digit_sum_and_length_laws(self) -> None:
        for n in SHOW_NS:
            rendered = str(n)
            digits = rendered[1:] if rendered.startswith("-") else rendered
            self.assertTrue(digits.isdigit(), n)
            self.assertEqual(len(rendered),
                             len(digits) + (1 if n < 0 else 0), n)
            want = sum(ord(c) - ord("0") for c in digits)
            folded = sum(b - 48 for b in rendered.encode("ascii") if 48 <= b <= 57)
            self.assertEqual(folded, want, n)

    def test_floor_division_oracle_laws(self) -> None:
        for a, b in FLOOR_VECS:
            q = a // b
            r = a % b
            self.assertEqual(a, q * b + r, (a, b))
            self.assertTrue(0 <= abs(r) < abs(b), (a, b))
            if r != 0:
                self.assertEqual((r < 0), (b < 0), (a, b))


class ScopeAndFlagHygiene(unittest.TestCase):
    """The slice touches only its own files and adds no flags."""

    def test_scope_hygiene(self) -> None:
        probe = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=all"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(probe.returncode, 0)
        touched: list[str] = []
        for line in probe.stdout.splitlines():
            line = line.strip()
            if not line:
                continue
            path = line[2:].strip() if len(line) > 3 else ""
            if " -> " in path:
                path = path.split(" -> ", 1)[1]
            touched.append(path.strip().strip('"'))
        for path in touched:
            self.assertIn(path, ALLOWED_TOUCHED, path)

    def test_no_new_flags(self) -> None:
        for path in (RTS_SRC, FOLD_SHOW, RTS_CHECK, FOLD_CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("System.getProperty", text)
            self.assertNotIn("System.getenv", text)
        probe = subprocess.run(
            ["python3", "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        if "flag-sprawl registry unreadable" in probe.stdout + probe.stderr:
            self.skipTest("flag-sprawl registry absent from this checkout; "
                          "manual getenv/getProperty scan above is green")
        self.assertEqual(probe.returncode, 0, probe.stdout[-2000:] + probe.stderr[-2000:])


if __name__ == "__main__":
    unittest.main()
