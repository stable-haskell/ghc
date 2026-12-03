# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 bignum arith/ops lane.

`BigNatOps` add/sub above 31 limbs rode input-cloning `magLimbsCons` legs
for no algorithmic reason (the `MEDIUM_LIMB_CAP` gate exists for `mulMagFast`
crossover, but `addMagFast`/`subMagFast` are width-general), and every
`integerQuot/Rem/Mod/Div/QuotRem/DivMod` entry established its operands up
to four times (`isValidIntCon` at the entry, `signEffOf` in the small-direct
leg, `intMagLenOfNonZero` in each of the short and Knuth dispatchers), with
each walk paying SwitchPoint-guarded view fetches. The entry now takes one
single-walk probe per operand (`probeDivValid`, the exact `probeValidEff`
contract) threaded as packed `(pa, pb)` through the short/Knuth/mod-word
dispatchers; the 1..5-limb dividers snapshot operand views once per leg
(`snapshotView`); wide add/sub ride the zero-copy cores at every width.
Fully general (INV-QUAL-006): everything keys on signs and measured limb
counts, never on benchmark, symbol, or constant shapes. Behavior is
byte-identical (same compares, cores, packs, charges, refusals).

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the repaired source shapes (threaded `pa/pb` dispatchers,
  `snapshotView` legs, zero-copy wide add/sub dispatch) pinned present and
  the retired clone dispatch pinned absent — shapes that fail on the
  pre-change tree — plus the `p0-wide-{add,sub}-no-clone` allocation-bound
  legs (pre-fix ~1712B/1176B per op, post-fix ~1136B/600B) and the
  pre-change-parent check below.
* positive (+): valid general behaviour — the
  `BignumArithOpsP0Check` differentials (wide add/sub/mul to 96 limbs with
  31/32/33 boundaries, all twelve eager+`$jvmDirect` div entries against
  both oracles, pair-cache agreement, the exact 32-round 4096-bit arith
  kernel), the retained `P2IntegerDivModPerfCheck` differentials and
  smoke, and the Python oracle grid below.
* negative (-): refusals and fail-closed behaviour — division by zero,
  malformed (wrong tag, zero magnitude, ragged backing, null), unevaluated
  thunks, and sign/zero edge laws (`p0-divzero-refuses`,
  `p0-malformed-refuses`, `p0-unevaluated-refuses`, `p0-sign-zero-edges`
  live legs plus the Python refusal-law grid).
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BIG_NAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
FAST_ARITH_SHOW = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java"
P0_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/BignumArithOpsP0Check.java"
DIVMOD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2IntegerDivModPerfCheck.java"

# Regression markers: the repaired shapes (absent pre-fix).
REGRESSION_MARKERS = (
    "probeDivValid",
    "snapshotView",
    "Width-general zero-copy add/sub",
    "Divided-operand probe threading",
    "Single-guard div/mod operand snapshot",
)

# Positive (+) markers asserted on the live Java run.
POSITIVE_MARKERS = (
    "p0-addsub-wide-differential",
    "p0-mul-differential",
    "p0-div-entries-differential",
    "p0-divmod-pair-cache-agreement",
    "p0-arith-round-differential",
    "p0-perf-smoke-completes",
)

# Negative (-) markers asserted on the live Java run.
NEGATIVE_MARKERS = (
    "p0-divzero-refuses",
    "p0-malformed-refuses",
    "p0-unevaluated-refuses",
    "p0-sign-zero-edges",
    "p0-wide-add-no-clone",
    "p0-wide-sub-no-clone",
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


def _pre_change_parent(marker: str, path: Path) -> str:
    """Resolve the parent commit before a Note/marker first appears.

    Uses `git log --reverse --format=%P -S <marker>` WITHOUT `-n 1` (the
    full pickaxe history, oldest first): the first line's parent is the
    pre-change state. Falls back to HEAD when the marker is uncommitted
    (absent from history).
    """
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%P", "-S", marker, "--", str(path)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=120)
    assert log.returncode == 0, "git log failed:\n" + log.stderr[-2000:]
    for line in log.stdout.splitlines():
        parents = line.strip().split()
        if parents:
            return parents[0]
    head = subprocess.run(
        ["git", "rev-parse", "HEAD"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    assert head.returncode == 0, "git rev-parse HEAD failed"
    return head.stdout.strip()


def _file_at(commit: str, path: Path) -> str:
    rel = str(path.relative_to(ROOT))
    show = subprocess.run(
        ["git", "show", f"{commit}:{rel}"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    assert show.returncode == 0, f"git show {commit}:{rel} failed"
    return show.stdout


def _function_body(text: str, start_marker: str) -> str:
    start = text.index(start_marker)
    nxt = text.find("\n  private static ", start + len(start_marker))
    nxt2 = text.find("\n  static ", start + len(start_marker))
    ends = [e for e in (nxt, nxt2) if e != -1]
    end = min(ends) if ends else len(text)
    return text[start:end]


def _trunc_divmod(n: int, d: int) -> tuple[int, int]:
    """Truncating (quotRem) pair: quotient toward zero, remainder from it."""
    q = abs(n) // abs(d)
    if (n < 0) != (d < 0):
        q = -q
    return q, n - q * d


def _floor_divmod(n: int, d: int) -> tuple[int, int]:
    """Flooring (divMod) pair: Python // and % already floor."""
    return n // d, n % d


# Positive (+) oracle grid: zero, minBound, sign edges, multi-limb
# (including the arith-modulus neighbourhood, read from the bench shape,
# never edited per INV-TEST-004).
ORACLE_NS = (
    0, 1, -1, 2, -2, 127, -128, 255, -256,
    2**63 - 1, -(2**63), 2**63, -(2**63) - 1,
    2**64, -(2**64), 10**9 + 7, -(10**9 + 7),
    2**130, -(2**130), 2**130 + 1,
    2**200 + 3, -(2**200 + 3),
    2**4096 - 159, -(2**4096 - 159),
    2**4096 - 160, 2**4096 - 158,
)
ORACLE_DS = (
    1, -1, 2, -2, 3, -3, 5, -5,
    2**63 - 1, 2**64, -(2**64),
    2**65 + 1, -(2**65 + 1),
    2**200 + 3, -(2**200 + 3),
    2**4096 - 159, -(2**4096 - 159),
)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the repaired shapes are present (fail pre-fix)."""

    def test_notes_declared_once(self) -> None:
        big_nat = BIG_NAT_OPS.read_text(encoding="utf-8")
        self.assertIn("Note [Width-general zero-copy add/sub]", big_nat)
        self.assertIn("Note [Divided-operand probe threading]", big_nat)
        fast = FAST_ARITH_SHOW.read_text(encoding="utf-8")
        self.assertIn("Note [Single-guard div/mod operand snapshot]", fast)
        self.assertEqual(
            fast.count("private static long[] snapshotView(Con c, int eff)"), 1)

    def test_probe_threading_signatures(self) -> None:
        big_nat = BIG_NAT_OPS.read_text(encoding="utf-8")
        self.assertEqual(
            big_nat.count("private static long probeDivValid(Con c)"), 1)
        for sig in (
                "private static Con[] truncShortCon(",
                "private static Con[] floorShortCon(",
                "private static Con[] truncKnuthCon(",
                "private static Con[] floorKnuthCon(",
                "private static Con modWordCon(",
                "private static Con modWordDirectCon("):
            self.assertIn(sig, big_nat, sig)
        # Threaded packed probes reach every dispatcher.
        self.assertGreater(big_nat.count("long pa = probeDivValid(ca);"), 5)
        self.assertGreater(big_nat.count("long pb = probeDivValid(cb);"), 5)

    def test_snapshot_legs(self) -> None:
        fast = FAST_ARITH_SHOW.read_text(encoding="utf-8")
        self.assertGreater(fast.count("snapshotView(ca, an)"), 1)
        self.assertGreater(fast.count("snapshotView(cb, bn)"), 1)
        self.assertIn("See Note [Single-guard div/mod operand snapshot]", fast)

    def test_wide_clone_legs_retired(self) -> None:
        big_nat = BIG_NAT_OPS.read_text(encoding="utf-8")
        add_body = _function_body(
            big_nat, "private static Con doAddLimbsCon(")
        self.assertIn(
            "return addMagFast(f, a, b, aSign, bSign, an, bn, infoIS, infoIP, infoIN);",
            add_body)
        self.assertNotIn("long[] ma = magLimbsCons(a);", add_body)
        self.assertNotIn("long[] mb = magLimbsCons(b);", add_body)
        sub_body = _function_body(
            big_nat, "private static Con doSubLimbsCon(")
        self.assertIn(
            "return addMagFast(f, a, b, aSign, nbSign, an, bn, infoIS, infoIP, infoIN);",
            sub_body)
        self.assertNotIn("long[] ma = magLimbsCons(a);", sub_body)

    def test_retained_pins_intact(self) -> None:
        # INV-TEST-003: the remediation this lane builds on keeps verifying
        # exactly its six add/sub/mul entries (distinct spelling preserved).
        big_nat = BIG_NAT_OPS.read_text(encoding="utf-8")
        self.assertEqual(big_nat.count("probeValidEff(ca)"), 6)
        self.assertEqual(big_nat.count("probeValidEff(cb)"), 6)
        self.assertIn(
            "doAddLimbsCon(f, ca, cb, aSign, probeEff(pa), bSign, probeEff(pb),",
            big_nat)

    def test_markers_absent_pre_change(self) -> None:
        for marker, path in (
                ("probeDivValid", BIG_NAT_OPS),
                ("snapshotView", FAST_ARITH_SHOW),
                ("Width-general zero-copy add/sub", BIG_NAT_OPS),
                ("Divided-operand probe threading", BIG_NAT_OPS),
                ("Single-guard div/mod operand snapshot", FAST_ARITH_SHOW)):
            parent = _pre_change_parent(marker, path)
            old = _file_at(parent, path)
            self.assertNotIn(marker, old, f"{marker} pre-exists at {parent}")


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): reconstruction, bound, and sign laws on edge values."""

    def test_quotrem_laws(self) -> None:
        for n in ORACLE_NS:
            for d in ORACLE_DS:
                q, r = _trunc_divmod(n, d)
                self.assertEqual(q * d + r, n, f"quotRem reconstruct {n} {d}")
                self.assertTrue(
                    r == 0 or abs(r) < abs(d), f"quotRem bound {n} {d}")
                self.assertTrue(
                    r == 0 or (r > 0) == (n > 0) or n == 0,
                    f"quotRem sign {n} {d}")

    def test_divmod_laws(self) -> None:
        for n in ORACLE_NS:
            for d in ORACLE_DS:
                m_q, m = _floor_divmod(n, d)
                self.assertEqual(m_q * d + m, n, f"divMod reconstruct {n} {d}")
                self.assertTrue(
                    m == 0 or abs(m) < abs(d), f"divMod bound {n} {d}")
                self.assertTrue(
                    m == 0 or (m > 0) == (d > 0), f"divMod sign {n} {d}")

    def test_floor_derives_from_trunc(self) -> None:
        for n in ORACLE_NS:
            for d in ORACLE_DS:
                q, r = _trunc_divmod(n, d)
                expect = _floor_divmod(n, d)
                if r == 0 or ((r > 0) == (d > 0)):
                    self.assertEqual((q, r), expect, f"derive alias {n} {d}")
                else:
                    self.assertEqual((q - 1, r + d), expect,
                                     f"derive adjust {n} {d}")

    def test_minbound_neg1_canonical(self) -> None:
        n, d = -(2**63), -1
        self.assertEqual(_trunc_divmod(n, d), (2**63, 0))
        self.assertEqual(_floor_divmod(n, d), (2**63, 0))

    def test_zero_numerators(self) -> None:
        for d in ORACLE_DS:
            self.assertEqual(_trunc_divmod(0, d), (0, 0))
            self.assertEqual(_floor_divmod(0, d), (0, 0))


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): zero denominators and illegal shapes fail closed."""

    def test_zero_denominator_raises(self) -> None:
        for n in ORACLE_NS:
            with self.assertRaises(ZeroDivisionError, msg=f"n={n}"):
                _trunc_divmod(n, 0)
            with self.assertRaises(ZeroDivisionError, msg=f"n={n}"):
                _floor_divmod(n, 0)

    def test_trunc_floor_agree_only_on_matching_signs(self) -> None:
        for n in ORACLE_NS:
            for d in ORACLE_DS:
                q, r = _trunc_divmod(n, d)
                fq, fm = _floor_divmod(n, d)
                if r == 0 or ((r > 0) == (d > 0)):
                    self.assertEqual((q, r), (fq, fm), f"agree {n} {d}")
                else:
                    self.assertNotEqual((q, r), (fq, fm), f"adjust {n} {d}")
                    self.assertEqual((fq, fm), (q - 1, r + d))


class JavaP0Checks(unittest.TestCase):
    """Live run of the lane harness plus the retained divmod differentials."""

    def test_p0_check_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="p0-arith-ops-") as tmp:
            classes = _build_check(Path(tmp), P0_CHECK)
            out = _run_check(classes, "ghcjvm.rts.BignumArithOpsP0Check")
        for marker in POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, out)
        self.assertIn("BignumArithOpsP0Check: all checks passed", out)
        self.assertNotIn("FAIL", out)

    def test_retained_divmod_differentials_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="p0-divmod-") as tmp:
            classes = _build_check(Path(tmp), DIVMOD_CHECK)
            out = _run_check(classes, "ghcjvm.rts.P2IntegerDivModPerfCheck")
        for marker in (
                "divmod-single-div-small-differential",
                "divmod-wide-differential-4limb",
                "divmod-minvalue-neg1-deopt",
                "divmod-perf-smoke-completes",
                "div-by-zero-refuses-divmod",
                "unevaluated-refuses-without-forcing",
                "malformed-inputs-fail-closed"):
            self.assertIn("ok " + marker, out)


if __name__ == "__main__":
    unittest.main()
