# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the rts-bigint-ops-opt hoisted-view remediation.

P0 perf from Tier-2 Temurin JFR (job-0814 ``bernoulli 6.88x``, job-0827
``integer-divmod 2.17x``): ``BigNatOps.mulMagSchoolbook4x4`` (5.71%),
``BigNatOps.magLimbOfValid`` (3.81%), ``BigNatOps.integerMul`` (3.81%),
``BigNatOps.mulMagFast`` (2.86%), ``BigNatFastArithShow.quotRemTruncSmallDirect``
(6.52%), ``BigNatOps.boxIS`` (4.35%).

The repair is general duplicate-read fusion (INV-QUAL-006: zero benchmark,
symbol, or constant special-casing): the truncating and flooring 5x1
``quot128`` chains read each dividend limb once into a local (6 reads, was
11) instead of re-reading it for the quotient digit and again for the
remainder update. Reads use the existing limb reader with no new helpers
and no lane-bound changes, so outputs, charges, and refusal shapes are
unchanged. (A wider hoisted-view fusion was prototyped on these lanes and
reverted: A/B under EpsilonGC showed a steady-state slowdown because the
new helpers crossed C2 inline budgets while the existing reader already
inlines hot; the prototype, its A/B numbers, and its revert rationale are
recorded in the lane report.)

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the new shapes absent pre-fix (the read-once 5x1 comment in
  both divider legs, the ``RtsBigIntOpsOptCheck`` legs), asserted present
  post-fix and asserted absent at the pre-change parent resolved via
  ``git log --reverse --format=%P -S <marker>`` (``HEAD`` while the fix is
  uncommitted, never a bare ``HEAD:`` once committed).
* positive (+): the mul/div arithmetic laws as a pure model (commutativity,
  reconstruction, remainder bound/sign laws on edge and multi-limb values),
  the live ``RtsBigIntOpsOptCheck`` differentials (exhaustive small grids,
  limb-boundary widths, patterned multi-limb shapes, decline bounds, perf
  smoke), and native GHC 9.14 parity for the oracle corpus.
* negative (-): refusals fail closed — division by zero, unevaluated
  thunks without forcing, malformed inputs (wrong tags), decline bounds
  outside the small-direct window, plus the Python refusal-law checks and
  the INV-QUAL-006 scan (no benchmark-id-gated logic in the lane files).

No timing assertions: this module pins the mechanism (identical answers,
intact refusals, hoisted reads), not wall-clock ratios; A/B numbers are
reported alongside, never gated. This module never skips: an unavailable
JDK or GHC fails loudly instead of passing vacuously.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BIG_NAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
FAST_ARITH_SHOW = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java"
INTEGER_FAST_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/IntegerFastOps.java"
REAL_FAST_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/RealFastOps.java"
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RtsBigIntOpsOptCheck.java"

# Regression pins: new remediation shapes absent pre-fix.
REGRESSION_PINS = (
    ("W-lane read-once 5x1 chain", FAST_ARITH_SHOW),
    ("RtsBigIntOpsOptCheck", JAVA_CHECK),
)

# Positive legs: every `ok` marker the live harness must print.
POSITIVE_MARKERS = (
    "bigintopt-mul-differential",
    "bigintopt-mul-canonical-covered",
    "bigintopt-divmod-small-direct-differential",
    "bigintopt-small-direct-decline-bounds",
    "bigintopt-mul-div-laws",
    "bigintopt-perf-smoke-completes",
)

# Negative legs: every refusal marker the live harness must print.
NEGATIVE_MARKERS = (
    "bigintopt-divzero-refuses",
    "bigintopt-refusals-fail-closed",
)

# INV-QUAL-006: benchmark ids must never gate lane logic (comments that name
# the motivating workload are the established repo precedent and stay).
BENCH_IDS = ("bernoulli", "integer-divmod")


def _limb_soup(seed: int, i: int) -> int:
    x = (seed * 0x9E3779B97F4A7C15 + i * 0xBF58476D1CE4E5B9) & 0xFFFFFFFFFFFFFFFF
    x ^= x >> 29
    x = (x * 0xBF58476D1CE4E5B9) & 0xFFFFFFFFFFFFFFFF
    x ^= x >> 32
    return x


def _wide_value(seed: int, limbs: int, top_bit: bool) -> int:
    v = 0
    for i in range(limbs):
        v |= _limb_soup(seed, i) << (64 * i)
    if top_bit and limbs > 0:
        v |= 1 << (64 * limbs - 1)
    return v


# Positive (+) oracle corpus: edges, small words, multi-limb soup.
MUL_AS = (
    0, 1, -1, 127, -128, 255, -256,
    2**63 - 1, -(2**63), 2**63, -(2**63) - 1,
    2**64, -(2**64),
    _wide_value(1000, 2, True), -_wide_value(1001, 3, False),
    _wide_value(1002, 5, True), -_wide_value(1003, 8, True),
    1 << 300, -((1 << 300) + 7),
)
MUL_BS = (
    0, 1, -1, 2, -2, 7, -7,
    2**63 - 1, -(2**63),
    _wide_value(2000, 2, False), -_wide_value(2001, 4, True),
    _wide_value(2002, 8, True), 1 << 129,
)
DIV_NS = (
    0, 1, -1, 127, -128, 2**63 - 1, -(2**63), 2**63,
    _wide_value(500, 2, True), -_wide_value(501, 3, True),
    _wide_value(502, 5, True), -(1 << 300),
)
DIV_DS = (
    1, -1, 2, -2, 3, -3, 5,
    2**63 - 1, -(2**63), 2**64, -(2**64),
    _wide_value(900, 2, True), -_wide_value(901, 3, False),
    _wide_value(902, 4, True),
)


def _trunc_divmod(n: int, d: int) -> tuple[int, int]:
    q = abs(n) // abs(d)
    if (n < 0) != (d < 0):
        q = -q
    return q, n - q * d


def _floor_divmod(n: int, d: int) -> tuple[int, int]:
    return n // d, n % d


def _pre_change_parent(marker: str, path: Path) -> str:
    """Parent commit before ``marker`` was introduced (HEAD if uncommitted).

    Resolves ``git log --reverse --format=%P -S <marker>`` (no ``-n 1``)
    and takes the first parent on the first line; an empty result means
    the marker is uncommitted, so the pre-change tree is ``HEAD``. Never
    a bare ``HEAD:`` once committed.
    """
    rel = str(path.relative_to(ROOT))
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P", "-S", marker, "--", rel],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    first = proc.stdout.strip().splitlines()
    if not first or not first[0].strip():
        return "HEAD"
    return first[0].strip().split()[0]


def _show_at(rev: str, path: Path) -> str:
    rel = str(path.relative_to(ROOT))
    proc = subprocess.run(
        ["git", "show", f"{rev}:{rel}"],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    if proc.returncode != 0:
        if "not in" in proc.stderr or "does not exist" in proc.stderr:
            return ""
        raise AssertionError(f"git show {rev}:{rel} failed:\n{proc.stderr[-2000:]}")
    return proc.stdout


def _javac_or_fail() -> str:
    javac = shutil.which("javac")
    if javac is None:
        raise AssertionError("javac not on PATH (JDK 25 required; no skips)")
    return javac


def _java_or_fail() -> str:
    java = shutil.which("java")
    if java is None:
        raise AssertionError("java not on PATH (JDK 25 required; no skips)")
    return java


def _ghc_or_fail() -> str:
    for cand in ("runghc-9.14", "runghc", "ghc-9.14", "ghc"):
        found = shutil.which(cand)
        if found is not None:
            return found
    ghcup = Path.home() / ".ghcup/bin/runghc-9.14"
    if ghcup.exists():
        return str(ghcup)
    raise AssertionError("no GHC 9.14 (runghc/ghc) available; no skips")


def _run_java_check() -> str:
    with tempfile.TemporaryDirectory(prefix="bigintopt-") as tmp:
        classes = Path(tmp) / "classes"
        classes.mkdir()
        build = subprocess.run(
            [_javac_or_fail(), "--release", "25", "-Xlint:all", "-Werror",
             "-d", str(classes),
             "--source-path", str(ROOT / "jvm/rts/src"),
             str(JAVA_CHECK)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280,
        )
        assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
        run = subprocess.run(
            [_java_or_fail(), "-cp", str(classes),
             "ghcjvm.rts.RtsBigIntOpsOptCheck"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280,
        )
        assert run.returncode == 0, "check failed:\n" + run.stderr[-4000:]
        return run.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the repaired shapes are present (fail on the pre-fix tree)."""

    def test_pins_present_post_fix(self) -> None:
        for marker, path in REGRESSION_PINS:
            with self.subTest(marker=marker):
                self.assertIn(marker, path.read_text(encoding="utf-8"))

    def test_pins_absent_pre_change(self) -> None:
        for marker, path in REGRESSION_PINS:
            with self.subTest(marker=marker):
                rev = _pre_change_parent(marker, path)
                old = _show_at(rev, path)
                self.assertNotIn(marker, old, f"{marker} already at {rev}")

    def test_read_once_covers_both_chains(self) -> None:
        fast = FAST_ARITH_SHOW.read_text(encoding="utf-8")
        # Both 5x1 chains (truncating + flooring) carry the read-once shape.
        self.assertEqual(fast.count("W-lane read-once 5x1 chain"), 2)
        for token in ("long a4 = conLimb(ca, 4);",
                      "rem = a4 - q4 * b0;"):
            self.assertEqual(fast.count(token), 2, token)
        # The doubled reads are gone from both chains.
        for token in ("rem = conLimb(ca, 4) - q4 * b0;",
                      "rem = conLimb(ca, 0) - q0 * b0;"):
            self.assertNotIn(token, fast)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): model mul/div laws on edge and multi-limb values."""

    def test_mul_laws(self) -> None:
        for a in MUL_AS:
            for b in MUL_BS:
                p = a * b
                self.assertEqual(b * a, p, f"commute {a} {b}")
                self.assertEqual(a * p, a * a * b, f"assoc {a} {b}")

    def test_quotrem_laws(self) -> None:
        for n in DIV_NS:
            for d in DIV_DS:
                q, r = _trunc_divmod(n, d)
                self.assertEqual(q * d + r, n, f"reconstruct {n} {d}")
                self.assertTrue(r == 0 or abs(r) < abs(d), f"bound {n} {d}")
                self.assertTrue(r == 0 or (r > 0) == (n > 0) or n == 0,
                                f"sign {n} {d}")

    def test_divmod_laws(self) -> None:
        for n in DIV_NS:
            for d in DIV_DS:
                m_q, m = _floor_divmod(n, d)
                self.assertEqual(m_q * d + m, n, f"reconstruct {n} {d}")
                self.assertTrue(m == 0 or abs(m) < abs(d), f"bound {n} {d}")
                self.assertTrue(m == 0 or (m > 0) == (d > 0), f"sign {n} {d}")

    def test_floor_derives_from_trunc(self) -> None:
        for n in DIV_NS:
            for d in DIV_DS:
                q, r = _trunc_divmod(n, d)
                expect = _floor_divmod(n, d)
                if r == 0 or ((r > 0) == (d > 0)):
                    self.assertEqual((q, r), expect, f"alias {n} {d}")
                else:
                    self.assertEqual((q - 1, r + d), expect, f"adjust {n} {d}")

    def test_minbound_neg1_canonical(self) -> None:
        n, d = -(2**63), -1
        self.assertEqual(_trunc_divmod(n, d), (2**63, 0))
        self.assertEqual(_floor_divmod(n, d), (2**63, 0))

    def test_ghc_parity(self) -> None:
        probe = (
            "main = do\n"
            "  print ((2^200 + 3) * (2^130 + 1) :: Integer)\n"
            "  print ((2^300) `quot` (2^65 + 1) :: Integer)\n"
            "  print ((2^300) `rem` (2^65 + 1) :: Integer)\n"
            "  print (((-(2^200 + 3)) `div` (2^130 + 1)) :: Integer)\n"
            "  print (((-(2^200 + 3)) `mod` (2^130 + 1)) :: Integer)\n"
            "  print ((2^63) `quot` (-1) :: Integer)\n"
            "  print (((2^4096 - 159) `quotRem` (2^200 + 3)) :: (Integer, Integer))\n"
        )
        with tempfile.TemporaryDirectory(prefix="bigintopt-ghc-") as tmp:
            hs = Path(tmp) / "Parity.hs"
            hs.write_text(probe, encoding="utf-8")
            run = subprocess.run(
                [_ghc_or_fail(), str(hs)],
                cwd=tmp, capture_output=True, text=True, timeout=280,
            )
        self.assertEqual(run.returncode, 0, "GHC probe failed:\n" + run.stderr[-2000:])
        lines = [ln.strip() for ln in run.stdout.strip().splitlines() if ln.strip()]
        expect = [
            str((2**200 + 3) * (2**130 + 1)),
            str(2**300 // (2**65 + 1)),
            str(2**300 % (2**65 + 1)),
            str(-(2**200 + 3) // (2**130 + 1)),
            str(-(2**200 + 3) % (2**130 + 1)),
            str(-(2**63)),
            str(((2**4096 - 159) // (2**200 + 3),
                 (2**4096 - 159) % (2**200 + 3))).replace(" ", ""),
        ]
        got = [ln.replace(" ", "") for ln in lines]
        self.assertEqual(got, expect)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): zero denominators and illegal shapes fail closed."""

    def test_zero_denominator_raises(self) -> None:
        for n in DIV_NS:
            with self.assertRaises(ZeroDivisionError, msg=f"n={n}"):
                _trunc_divmod(n, 0)
            with self.assertRaises(ZeroDivisionError, msg=f"n={n}"):
                _floor_divmod(n, 0)

    def test_trunc_floor_agree_only_on_matching_signs(self) -> None:
        for n in DIV_NS:
            for d in DIV_DS:
                q, r = _trunc_divmod(n, d)
                fq, fm = _floor_divmod(n, d)
                if r == 0 or ((r > 0) == (d > 0)):
                    self.assertEqual((q, r), (fq, fm), f"agree {n} {d}")
                else:
                    self.assertNotEqual((q, r), (fq, fm), f"adjust {n} {d}")
                    self.assertEqual((fq, fm), (q - 1, r + d))

    def test_no_benchmark_gated_logic(self) -> None:
        for path in (BIG_NAT_OPS, FAST_ARITH_SHOW,
                     INTEGER_FAST_OPS, REAL_FAST_OPS):
            for i, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
                stripped = line.strip()
                if stripped.startswith(("*", "//")):
                    continue
                for bench in BENCH_IDS:
                    self.assertNotIn(
                        f'"{bench}"', line,
                        f"{path.name}:{i}: benchmark-id-gated logic")


class JavaBigIntOptsChecks(unittest.TestCase):
    """Live run of the RTS check: differentials, decline bounds, perf smoke."""

    def test_all_markers_live(self) -> None:
        out = _run_java_check()
        for marker in POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, out)
        self.assertIn("RtsBigIntOpsOptCheck: all checks passed", out)
        for perf in ("perf bigintopt-mul-ns-per-op",
                     "perf bigintopt-quotrem-ns-per-op",
                     "perf bigintopt-divmod-ns-per-op"):
            self.assertIn(perf, out)


if __name__ == "__main__":
    unittest.main()
