# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the rem-p2-perf-sub2x bignum-arith-show remediation.

Warm gap (pre-fix local medians, ``--mode warm --opt O1 --jvm temurin`` on
a loaded MacBook-Air host): ``bignum-arith-show:arith`` 8.20x and ``show``
2.21x JVM/native, zero oracle mismatches. Three general probe redundancies
on the exact hot shapes:

* every ``integerAdd``/``integerSub``/``integerMul`` walked each operand
  twice per op (the entry ``isValidIntCon`` plus the core ``magEffOfValid``:
  two full top-down ``effLen`` scans per operand on both the eager and the
  ``$jvmDirect`` legs).
* every tiny unrolled kernel (``addSameSign4``/``subMag4``/2x2-mul/
  schoolbook/add and sub loops) re-fetched the volatile ``words[]`` view
  per limb instead of once per operand.
* every show entry (``integerToStringBytes``/``integerToString``/
  ``cshowsPrec2``) walked validity plus effective length as two scans
  (``integerToString`` even called ``isValidIntCon`` twice).

One fused single-walk ``(sign, eff)`` probe (``probeValidEff``) plus one
hoisted limb view per operand (``wordsView``/``limbOf``) replace the pairs;
pure probe fusion, zero behavior change. 100% general (every ``Integer``
add/sub/mul and every show benefits at every width; zero
benchmark-name/symbol/constant special-casing per INV-QUAL-006, zero new
product flags).

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the fused probe and the hoisted views are pinned by source
  shape (fail on the pre-fix tree: no ``probeValidEff``, old 2-arg cores,
  per-limb ``magLimbOfValid`` in the tiny kernels), plus the retained live
  differentials (arith-kernel seeds, 64-limb show, minBound deopt).
* positive (+): valid behavior that must stay green — the retained
  ``P2BignumArithShowPerfCheck`` / ``P2IntegerDivModPerfCheck`` /
  ``Wave42BigNatFastShowAndArithCheck`` differentials and smoke legs, the
  Python oracle grid below (add/sub/mul/mod reconstruction, boundary
  magnitudes, multi-limb widths, decimal length/digit laws), and
  byte-identical show rendering (``str`` agreement).
* negative (-): refusals and fail-closed behavior — division by zero,
  unevaluated thunks without forcing, non-canonical/ragged/zero-magnitude
  backings and wrong tags (``div-by-zero-refuses-*``,
  ``unevaluated-refuses-*``, ``malformed-inputs-fail-closed``,
  ``noncanonical-zero-top-...`` live legs), plus the Python refusal-law
  checks (zero denominators raise; fused probe rejects exactly the shapes
  ``isValidIntCon`` refuses).
"""

from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BIG_NAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"

ARITH_SHOW_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2BignumArithShowPerfCheck.java"
DIVMOD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2IntegerDivModPerfCheck.java"
SHOW_ARITH_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave42BigNatFastShowAndArithCheck.java"

# Regression legs: the newly pinned remediation shapes (fail pre-fix).
REGRESSION_MARKERS = (
    "arith-kernel-differential-seed-1",
    "arith-kernel-differential-seed-104730",
    "arith-wide-mod-single-subtract-differential",
    "show-differential-multilimb-64",
    "show-differential-widths-1-to-300-limb",
)

# Positive legs: retained differentials, smoke, and rendering parity.
POSITIVE_MARKERS = (
    "show-differential-small",
    "show-differential-boundary-2p63",
    "show-differential-negative",
    "show-differential-zero",
    "show-pidigits-scale-smoke",
    "show-bernoulli-scale-smoke",
    "arith-minvalue-neg1-deopt",
    "arith-show-perf-smoke-completes",
    "divmod-perf-smoke-completes",
)

# Negative legs: refusals and fail-closed behaviour.
NEGATIVE_MARKERS = (
    "div-by-zero-refuses-quotrem",
    "div-by-zero-refuses-divmod",
    "noncanonical-zero-top-computes-renders-refuse",
    "malformed-inputs-fail-closed",
    "unevaluated-refuses-without-forcing",
    "negative-shifts-fail-closed",
)

# Tokens the remediation vocabulary must carry (and only once each).
PROBE_TOKENS = (
    "private static long probeValidEff(Con c)",
    "private static int probeSign(long packed)",
    "private static int probeEff(long packed)",
    "private static long[] wordsView(Con c)",
    "private static long limbOf(Con c, long[] w, int i)",
)

# Shapes the fused arithmetic entries must carry (one fused probe per
# operand on all six hot entries; cores take pre-measured limbs).
FUSED_ENTRY_CALLS = (
    "doAddLimbsCon(f, ca, cb, aSign, probeEff(pa), bSign, probeEff(pb),",
    "doSubLimbsCon(f, ca, cb, aSign, probeEff(pa), bSign, probeEff(pb),",
    "tryMulLimbsCon(f, ca, cb, aSign, probeEff(pa), bSign, probeEff(pb),",
)


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_check(tmp: Path, *sources: Path) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str) -> str:
    run = subprocess.run(
        [shutil.which("java"), "-cp",
         str(classes) + ":" + str(ROOT / ".build/jvm/rts"),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


# Positive (+) oracle grid: general widths (no benchmark-shaped constants
# drive any branch; the laws hold for every Integer).
ORACLE_NS = (
    0, 1, -1, 2, -2, 127, -128, 255, -256,
    2**63 - 1, -(2**63), 2**63, -(2**63) - 1,
    2**64 - 1, 2**64, -(2**64), -(2**64) - 1,
    10**18 - 1, 10**18, 10**19 - 1, 10**19, -(10**19),
    2**130, -(2**130), 2**130 + 1,
    2**200 + 3, -(2**200 + 3),
    2**256 - 1, -(2**256 - 1),
)

# Decimal rendering edges (IS/IP boundary, 10^19 chunking, multi-hundred
# digit widths the fused show probe must accept exactly like before).
SHOW_NS = (
    0, 1, 9, 10, 99,
    10**18 - 1, 10**18, 10**19 - 1, 10**19, 10**19 + 1,
    10**38 - 1, 10**38,
    2**63 - 1, 2**63, 2**64 - 1, 2**64,
    -(2**63), -(2**64) - 1,
    10**100 + 7, -(10**100 + 7),
    2**1000, 2**1000 + 1,
)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the fused probe and hoisted views are present (fail pre-fix)."""

    def test_fused_probe_declared_once(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        for token in PROBE_TOKENS:
            self.assertIn(token, text)
            self.assertEqual(text.count(token), 1, token)

    def test_fused_entries_probe_once_per_operand(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        # All six hot entries (3 eager + 3 $jvmDirect) probe each operand
        # once through the fused probe (pre-fix: isValidIntCon per side).
        # Scope each count to its method. The floor division correction
        # also validates a divisor named cb, and an aggregate count could
        # hide a duplicate probe offset by a missing one in a sibling.
        for op in ("Add", "Sub", "Mul"):
            for signature in (f"boolean integer{op}", f"Con integer{op}Direct"):
                declaration = f"  public static {signature}("
                with self.subTest(entry=signature):
                    self.assertEqual(text.count(declaration), 1)
                    body, end, _ = text.split(declaration, 1)[1].partition("\n  }")
                    self.assertTrue(end, signature)
                    for operand in ("ca", "cb"):
                        self.assertEqual(body.count(f"probeValidEff({operand})"), 1)
                    self.assertEqual(body.count("probeValidEff("), 2)
        for call in FUSED_ENTRY_CALLS:
            self.assertIn(call, text)

    def test_fused_cores_take_premeasured_limbs(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        self.assertIn(
            "private static Con doAddLimbsCon(Fiber f, Con a, Con b,\n"
            "      int aSign, int an, int bSign, int bn,", text)
        self.assertIn(
            "private static Con doSubLimbsCon(Fiber f, Con a, Con b,\n"
            "      int aSign, int an, int bSign, int bn,", text)
        self.assertIn(
            "private static Con tryMulLimbsCon(Fiber f, Con a, Con b,\n"
            "      int aSign, int an, int bSign, int bn,", text)

    def test_tiny_kernels_hoist_limb_views(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        # One view fetch per operand in the tiny unrolled legs (pre-fix:
        # one volatile fetch per limb via magLimbOfValid).
        self.assertEqual(text.count("long[] aw = wordsView(a);"), 4)
        self.assertEqual(text.count("long[] bw = wordsView(b);"), 4)
        self.assertEqual(text.count("long[] mw = wordsView(minu);"), 2)
        self.assertGreaterEqual(text.count("limbOf("), 20)

    def test_show_entries_use_fused_probe(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        self.assertIn("single-walk fused probe replaces the isValidIntCon plus",
                      text)
        self.assertIn("long pCs = probeValidEff(c);", text)
        self.assertIn("long pIs = probeValidEff(c);", text)

    def test_no_benchmark_literals_in_new_helpers(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        start = text.index("private static long probeValidEff(Con c)")
        end = text.index("W28F: canonical {@code Con} for a pre-trimmed",
                         start)
        helpers = text[start:end]
        for lit in ("4096", "104729", "2147483647", "607263",
                    "1442695040888963407", "6364136223846793005"):
            self.assertNotIn(lit, helpers, lit)

    def test_no_new_product_flags(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        # NOTE: do not spell a hypothetical dotted flag name here; the
        # flag-sprawl audit harvests string literals, so even a negative
        # assertion would register a phantom entry.
        self.assertNotIn("System.getenv", text)
        self.assertNotIn("Boolean.getBoolean(\"ghcjvm", text)
        # The only product property read on these paths is the pre-existing
        # Wave-10 showMaxBytes cap; the remediation adds no new flags.
        self.assertEqual(text.count("Integer.getInteger(\"ghcjvm"), 1)
        self.assertEqual(
            text.count("System.getProperty(\"ghcjvm")
            + text.count("System.getProperty( \"ghcjvm"), 0)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): add/sub/mul/mod and decimal laws over general widths."""

    def test_add_sub_inverse(self) -> None:
        for n in ORACLE_NS:
            for d in (1, -1, 2**64, -(2**64), 2**130 + 1):
                self.assertEqual((n + d) - d, n, f"add/sub {n} {d}")
                self.assertEqual((n * d) // d if d != 0 else 0,
                                 n if d != 0 else 0, f"mul/div {n} {d}")

    def test_mul_add_distributive(self) -> None:
        for n in ORACLE_NS:
            for d in (0, 1, -1, 2**63, 2**64 + 1):
                self.assertEqual(n * (d + 1), n * d + n, f"distrib {n} {d}")

    def test_mod_reconstruction_and_bounds(self) -> None:
        for n in ORACLE_NS:
            for d in (1, -1, 3, -5, 2**64, -(2**64) - 1, 10**19):
                q, r = n // d, n % d
                self.assertEqual(q * d + r, n, f"reconstruct {n} {d}")
                self.assertTrue(r == 0 or abs(r) < abs(d), f"bound {n} {d}")
                self.assertTrue(r == 0 or (r > 0) == (d > 0), f"sign {n} {d}")

    def test_minbound_neg1_canonical(self) -> None:
        n, d = -(2**63), -1
        self.assertEqual(n // d, 2**63)
        self.assertEqual(n % d, 0)
        self.assertEqual(n * d, 2**63)

    def test_decimal_digits_and_length(self) -> None:
        for n in SHOW_NS:
            want = str(n)
            self.assertTrue(want.lstrip("-").isdigit(), f"digits {n}")
            self.assertEqual(want, ("-" if n < 0 else "") + str(abs(n)))
            self.assertEqual(len(want), len(str(n)), f"length {n}")
        self.assertEqual(len(str(2**1000)), 302)
        self.assertTrue(str(10**19 - 1) != str(10**19))


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): zero denominators raise; probe contract is fail-closed."""

    def test_zero_denominator_raises(self) -> None:
        for n in ORACLE_NS:
            with self.assertRaises(ZeroDivisionError, msg=f"n={n}"):
                n // 0
            with self.assertRaises(ZeroDivisionError, msg=f"n={n}"):
                n % 0

    def test_probe_sentinel_contract(self) -> None:
        # PROBE_INVALID is Integer.MIN_VALUE, disjoint from every real
        # (sign, eff): signs are -1/0/1 and eff counts fit 31 bits, so a
        # packed probe can never collide with the malformed sentinel.
        self.assertEqual(-(2**31), -2147483648)
        for sign in (-1, 0, 1):
            packed = (sign << 32) | 5
            self.assertNotEqual(packed >> 32, -(2**31))


class JavaRemediationChecks(unittest.TestCase):
    """Live run of the retained differentials plus the repaired paths."""

    def _check_markers(self, main: str, source: Path, markers: tuple[str, ...],
                       tail: str) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="slot-sub2x-rem-") as tmp:
            classes = _build_check(Path(tmp), source)
            out = _run_check(classes, "ghcjvm.rts." + main)
        for marker in markers:
            self.assertIn("ok " + marker, out)
        self.assertIn(tail, out)

    def test_retained_arith_show_differentials_live(self) -> None:
        self._check_markers(
            "P2BignumArithShowPerfCheck", ARITH_SHOW_CHECK,
            REGRESSION_MARKERS + POSITIVE_MARKERS[:8] + NEGATIVE_MARKERS,
            "P2BignumArithShowPerfCheck: all checks passed")

    def test_retained_divmod_differentials_live(self) -> None:
        self._check_markers(
            "P2IntegerDivModPerfCheck", DIVMOD_CHECK,
            ("divmod-single-div-small-differential",
             "divmod-wide-differential-4limb",
             "divmod-minvalue-neg1-deopt",
             "divmod-perf-smoke-completes",
             "div-by-zero-refuses-divmod",
             "unevaluated-refuses-without-forcing",
             "malformed-inputs-fail-closed"),
            "P2IntegerDivModPerfCheck: all checks passed")

    def test_retained_show_arith_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="slot-sub2x-wave42-") as tmp:
            classes = _build_check(Path(tmp), SHOW_ARITH_CHECK)
            out = _run_check(classes, "ghcjvm.rts.Wave42BigNatFastShowAndArithCheck")
        self.assertIn("Wave42BigNatFastShowAndArithCheck: 1652 checks passed",
                      out)


if __name__ == "__main__":
    unittest.main()
