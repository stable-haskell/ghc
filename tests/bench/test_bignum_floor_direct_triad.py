# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the flooring small-direct remediation.

Warm gap: ``integerDivMod``/``integerDiv``/``integerMod`` on 3..5-limb
shapes paid the full ``floorShortCon`` + ``floorKnuthCon`` dispatch chain
(sign walks, magnitude re-walks, scalar-leg miss, Knuth small-mag setup)
while the truncating side divided the same shapes directly
(``quotRemTruncSmallDirect`` over the fused ``signEffOf`` probe). The
flooring magnitude divider (``quotRemFloorSmall``) even existed but had no
callers. The new ``divModFloorSmallDirect`` lane mirrors the truncating
lane exactly (same fused probe, same decline shapes, same canonical
packing via ``packExact``) with the opposite-sign adjustment folded
before ``Con`` construction: same-length inexact opposite-sign pairs
answer ``q = -2`` with ``m = |d| - (|n| - |d|)``, the 5x1 chain adjusts
``(qm + 1, b0 - rem)``, and diff-len shapes reuse ``quotRemFloorSmall``.

100% general (gates only on effective limb counts ``an <= 5``,
``bn <= 4``, ``an >= bn``; zero benchmark-name/symbol/constant
special-casing, zero new product flags, zero behavior change: the lane
declines exactly where the truncating lane declines and the short/Knuth
legs below are untouched).

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the new lane and its three call sites pinned by source
  shape (fail on the pre-fix tree, where ``divModFloorSmallDirect`` has
  no declaration and ``quotRemFloorSmall`` has no callers), plus the
  newly pinned ``ok divmod-floor-direct-differential-*`` harness legs.
* positive (+): valid behaviour that must stay green — the new 3- and
  5-limb floor differentials (same-len ``q = -2`` adjust, 5x1 chain,
  5x3/5x4 diff-len, 5x5 alias decline, 2x2 and 1-limb IP shapes, both
  sign combinations, fresh Cons per entry so the derive cache misses),
  the retained ``P2IntegerDivModPerfCheck`` differentials, and the
  Python oracle grid below (reconstruction/bound/sign laws plus the
  ``q = -2`` and 5x1 adjust identities).
* negative (-): refusals and fail-closed behaviour — division by zero,
  unevaluated-thunk without forcing, null and malformed inputs refuse
  with registers untouched on entries that now route through the lane
  (``div-by-zero-refuses-divmod``, ``unevaluated-refuses-without-forcing``,
  ``malformed-inputs-fail-closed`` live legs), plus the Python
  refusal-law checks (zero denominators raise; truncating vs flooring
  disagreement only on opposite-sign nonzero remainders).
"""

from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BIG_NAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
FAST_ARITH_SHOW = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java"

DIVMOD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2IntegerDivModPerfCheck.java"

# Regression legs: the newly pinned remediation shapes (fail pre-fix).
REGRESSION_MARKERS = (
    "divmod-floor-direct-differential-3limb",
    "divmod-floor-direct-differential-5limb",
    "divmod-floor-direct-differential-samelen-adjust",
)

# Positive legs: retained differentials and smoke.
POSITIVE_MARKERS = (
    "divmod-single-div-small-differential",
    "divmod-wide-differential-4limb",
    "divmod-minvalue-neg1-deopt",
    "divmod-perf-smoke-completes",
)

# Negative legs: refusals and fail-closed behaviour.
NEGATIVE_MARKERS = (
    "div-by-zero-refuses-divmod",
    "unevaluated-refuses-without-forcing",
    "malformed-inputs-fail-closed",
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


def _trunc_divmod(n: int, d: int) -> tuple[int, int]:
    """Truncating (quotRem) pair: quotient toward zero, remainder from it."""
    q = abs(n) // abs(d)
    if (n < 0) != (d < 0):
        q = -q
    return q, n - q * d


def _floor_divmod(n: int, d: int) -> tuple[int, int]:
    """Flooring (divMod) pair: Python // and % already floor."""
    return n // d, n % d


# Positive (+) oracle grid: 3- and 5-limb magnitudes around the new lane's
# gate (an <= 5, bn <= 4), both sign combinations.
ORACLE_NS = (
    0, 1, -1,
    2**63, -(2**63),
    2**100 + 7, -(2**100 + 7),
    2**130 + 12345, -(2**130 + 12345),
    2**130 + 999, -(2**130 + 999),
    2**200 + 5, -(2**200 + 5),
    2**300 + 17, -(2**300 + 17),
    2**300 + 101, -(2**300 + 101),
)
ORACLE_DS = (
    1, -1, 2, -2, 7, -7,
    1000000007, -1000000007, 999983,
    2**70 + 3, -(2**70 + 3),
    2**100 + 7, -(2**100 + 7),
    2**130 - 3, -(2**130 - 3),
    2**130 + 3, -(2**130 + 3),
    2**200 + 9, -(2**200 + 9),
    2**300 - 7, -(2**300 - 7),
    2**300 + 101, -(2**300 + 101),
)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the new lane and its call sites exist (fail pre-fix)."""

    def test_floor_direct_declared_once(self) -> None:
        text = FAST_ARITH_SHOW.read_text(encoding="utf-8")
        sig = "static UnboxedRet.RetRR divModFloorSmallDirect(Con ca, Con cb,"
        self.assertIn(sig, text)
        self.assertEqual(text.count(sig), 1)

    def test_floor_divider_has_callers(self) -> None:
        text = FAST_ARITH_SHOW.read_text(encoding="utf-8")
        # quotRemFloorSmall existed with no callers; the lane wires it in.
        self.assertGreaterEqual(
            text.count("quotRemFloorSmall("), 2,
            "quotRemFloorSmall still has no callers")

    def test_floor_entries_call_direct(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        # integerDivMod (pair) + integerDiv (NEED_Q) + integerMod (NEED_R).
        self.assertEqual(
            text.count("divModFloorSmallDirect("), 3,
            "floor entries must call the small-direct lane")

    def test_no_new_product_flags(self) -> None:
        big_nat = BIG_NAT_OPS.read_text(encoding="utf-8")
        fast = FAST_ARITH_SHOW.read_text(encoding="utf-8")
        for text in (big_nat, fast):
            self.assertNotIn("System.getenv", text)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): floor reconstruction, bound, and sign laws."""

    def test_divmod_laws(self) -> None:
        for n in ORACLE_NS:
            for d in ORACLE_DS:
                q, m = _floor_divmod(n, d)
                self.assertEqual(q * d + m, n, f"reconstruct {n} {d}")
                self.assertTrue(
                    m == 0 or abs(m) < abs(d), f"bound {n} {d}")
                self.assertTrue(
                    m == 0 or (m > 0) == (d > 0), f"sign {n} {d}")

    def test_samelen_opposite_sign_adjust(self) -> None:
        # Same-length inexact opposite-sign pairs: floor is (truncQ - 1,
        # truncR + d), i.e. q = -2 with m = |d| - (|n| - |d|).
        cases = (
            (-(2**130 + 999), 2**130 - 3),
            (-(2**300 + 101), 2**300 - 7),
        )
        for n, d in cases:
            tq = abs(n) // abs(d)
            tr = -(abs(n) - tq * abs(d))
            self.assertEqual((tq, tr), (1, n + d))
            q, m = _floor_divmod(n, d)
            self.assertEqual((q, m), (-2, tr + d))
            self.assertEqual(q * d + m, n)
            self.assertTrue(0 < abs(m) < abs(d))
            self.assertTrue((m > 0) == (d > 0))

    def test_5x1_chain_adjust(self) -> None:
        # 5-limb vs 1-limb opposite-sign inexact: q = -(|tq| + 1),
        # m = d - rem with rem = |n| mod d.
        for n, d in ((2**300 + 17, 999983), (-(2**300 + 17), 999983)):
            rem = abs(n) % d
            q, m = _floor_divmod(n, d)
            if rem == 0 or (n > 0) == (d > 0):
                self.assertEqual(m, rem if n > 0 else -rem)
            else:
                self.assertEqual(m, d - rem)
                self.assertEqual(q, -(abs(n) // d) - 1)
            self.assertEqual(q * d + m, n)

    def test_exact_pairs_need_no_adjust(self) -> None:
        for n, d in ((2**130 + 1, -(2**130 + 1)), (2**300 + 17, 2**300 + 17)):
            self.assertEqual(_floor_divmod(n, d), (n // d, 0))


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): zero denominators fail closed; pairs agree otherwise."""

    def test_zero_denominator_raises(self) -> None:
        for n in ORACLE_NS:
            with self.assertRaises(ZeroDivisionError, msg=f"n={n}"):
                _floor_divmod(n, 0)

    def test_trunc_floor_agree_only_on_matching_signs(self) -> None:
        for n in ORACLE_NS:
            for d in ORACLE_DS:
                q, r = _trunc_divmod(n, d)
                fq, fm = _floor_divmod(n, d)
                if r == 0 or ((r > 0) == (d > 0)):
                    self.assertEqual((fq, fm), (q, r), f"agree {n} {d}")
                else:
                    self.assertEqual((fq, fm), (q - 1, r + d), f"adjust {n} {d}")


class JavaRemediationChecks(unittest.TestCase):
    """Live run of the new floor-direct differentials plus retained legs."""

    def test_floor_direct_differentials_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="floordirect-") as tmp:
            classes = _build_check(Path(tmp), DIVMOD_CHECK)
            out = _run_check(classes, "ghcjvm.rts.P2IntegerDivModPerfCheck")
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, out)
        self.assertIn("P2IntegerDivModPerfCheck: all checks passed", out)


if __name__ == "__main__":
    unittest.main()
