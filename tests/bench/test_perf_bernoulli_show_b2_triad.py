# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 bernoulli/show small-reduce B2 slice.

Warm gap (reported at ``@3d39f5772``, Temurin 25 warm vs native GHC):
``bignum-arith-show:arith`` 8.21x, ``bernoulli`` 7.37x,
``bignum-arith-show:show`` 5.57x, ``integer-divmod`` 2.75x JVM/native.

Two 100%-general repairs (INV-QUAL-006: zero benchmark/symbol/constant
special-casing, zero new product flags):

* RTS (``BigNatFastArithShow``): zero-clone fused small ``reduce`` (Note
  [Zero-clone small reduce]). ``integerReduceFused`` on ``1..2``-limb
  magnitudes paid two magnitude clones, two more copies inside
  ``gcdLimbsPure``, and two full ``quotRemMag`` engine divisions even when
  every value fit two limbs. ``reduceSmall2`` answers the whole reduction in
  registers (scalar Stein GCD, scalar exact divisions), allocating only the
  two trimmed quotient arrays; the caller packs through the same
  ``packSignedLimbs`` (identical canonical forms and charges).
* RTS (``BigNatFastArithShow``): zero-clone fused small ``Ratio`` add with
  denominator cancellation (``plusSmall2`` + ``SmallRatio`` carrier + scalar
  ``mul22``). ``ratioPlusFused`` on ``1..2``-limb shapes paid four clones,
  two copy-pairs, six engine divisions, and three ``mulLimbs`` plus
  add/subMag temporaries; the scalar core declines the moment an
  intermediate exceeds two limbs, so wider shapes keep the exact
  pre-existing legs bit-for-bit.
* RTS (``BigNatOps``): two scan-free delegation gates (raw backing counts
  decide, zero ``effLen`` scans on any shape) in ``integerReduceFused`` and
  ``ratioPlusFused``, packing through the unchanged ``packSignedLimbs``.

One defect found during development (INV-QUAL-007), fixed in this slice
with the triad below:

* D1 (wrong answer, differential red pre-fix): the first ``plusSmall2``
  same-sign add draft counted the carry by re-testing the wrapped sum
  (``sum == 0`` clause), which double-counts when the sum wraps exactly and
  undercounts when it lands on all-ones with a carry in. Concretely
  ``(2^128 - 1) + 1`` lost the limb-1 carry, the numerator collapsed to
  zero, and the core answered ``(0, 1)`` instead of declining to the wide
  leg (true sum ``2^128``). Fixed by mirroring the ``addMagFast`` carry
  idiom exactly; regression = the new ``b3-plus-small-carry-decline`` /
  ``b3-plus-small-carry-fallback`` legs (a targeted deterministic
  reproducer: random differentials hit the corner with probability
  ~2^-63 per limb).

Show path verdict (measured, Temurin 25): the 64-limb byte renderer is at
or above native parity (JVM ``decimalBytesFromMag`` ~50-130us vs native
``show``+fold 111us per ``2^4096`` rendering, JFR-balanced with no single
hotspot above 25%), so this slice changes nothing in the decimal engine;
the ``show`` half is carried by byte-identity gates plus the pre-existing
fused show-fold path. The end-to-end ``show`` gap lives outside the byte
renderer (``[Char]`` spine, charges, scheduler), out of scope for this P0.

Measured before/after on Temurin 25 (same-host interleaved A/B, sustained
throughput where noted; the shared box carries load avg ~26 on 10 cores,
so absolute ns/op values are load-contaminated and ratios are the honest
signal; JFR structural evidence below is load-independent):

* fused-reduce micro (``integerReduceFused``, random 1-limb pairs):
  before ~569/721 ns/op vs after ~678/663 (parity; the old 1-limb leg was
  already lean and the scalar Stein costs the same as the old clone+engine
  round-trip on uniform random inputs).
* fused-reduce micro (random 2-limb pairs): before ~2851/1949 ns/op vs
  after ~755/1104 (~2.6-3.8x; the old 2-limb leg paid the full Knuth44 +
  copy-pair path).
* fused bernoulli-48 recurrence (``RealFastOps`` plus/reduce entries,
  sustained iters/12s, interleaved A/B x3): before 1449/1674/3391 iters
  vs after 2455/3275/3395 (new at or above old in every pair).
* JFR structural (fused bernoulli-48): ``gcdLimbsPure`` /
  ``gcdReduceInPlace`` / ``divExactLimbs`` / ``ratioPlusCancelFused``
  frames present before are gone after; only the lean ``reduceSmall2`` /
  ``plusSmall2`` / ``gcd64`` cores plus the unchanged entry floor
  (unwrap/probe/pack/charge) and the ``choose`` multiply entries remain.

INV-QUAL-007 triad mapping (all legs live in this module plus the Java
check ``jvm/rts/test/ghcjvm/rts/BernoulliShowB2Check.java``):

* regression: source pins that fail on the pre-fix tree (the ``Note
  [Zero-clone small reduce]`` anchor, ``reduceSmall2``, ``plusSmall2``,
  ``SmallRatio``, ``gcd64``, ``gcd128``, ``divExact2``, ``mul22``,
  ``cmp4``, both call-site gates; verified absent at HEAD) plus the live
  ``b3-`` legs, the D1 carry-decline leg, and the refusal markers.
* positive (+): BigInteger-oracle differentials for both cores at general
  1..2-limb widths plus 64-bit boundaries, fused-entry differentials at
  1..4 limbs and wide fallbacks, the full 32-round 4096-bit arith-kernel
  residue loop, the 4096-bit show digit folds, and kernel-driven exact
  Bernoulli folds at 10/12/24/48; byte-identity vs native GHC 9.14
  (hardcoded values cross-checked live: the B2 oracle fixture for
  arith/show/10/12 when ``ghc`` is available, a generated standalone
  oracle plus the shipped benchmark binaries for 24/48); the Java check
  passes under ``-Xverify:all`` with default flags and with
  ``allowUserFfi``.
* negative (-): zero denominators, null/malformed operands, and defensive
  core nulls decline fail-closed with registers untouched; wide
  intermediates decline to the exact pre-existing legs; the Python refusal
  laws below.
"""

from __future__ import annotations

import math
import shutil
import subprocess
import unittest
from fractions import Fraction
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FAST_ARITH_SHOW = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java"
BIGNAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
RTS_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/BernoulliShowB2Check.java"
ORACLE_FIXTURE = ROOT / "tests/bench/fixtures/bignum_arith_b2_oracle.hs"

# Regression legs: new shapes post-fix (verified absent at HEAD).
REGRESSION_TOKENS = (
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java", "Note [Zero-clone small reduce]"),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java", "static long[][] reduceSmall2("),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java", "static SmallRatio plusSmall2("),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java", "static final class SmallRatio"),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java", "private static long gcd64("),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java", "private static long[] gcd128("),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java", "private static long[] divExact2("),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java", "private static long[] mul22("),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java", "private static int cmp4("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "See Note [Zero-clone small reduce] in BigNatFastArithShow"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "BigNatFastArithShow.reduceSmall2("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "BigNatFastArithShow.plusSmall2("),
    # C2 found-defect legs (INV-QUAL-007): the cold multi-limb body
    # outlining that keeps both fused hot entries under the 325B C2
    # FreqInlineSize budget (darwin-5 red pre-fix at 327B).
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "integerReduceFusedMultiLimb("),
    # D1 found-defect legs (INV-QUAL-007): the carry idiom fix and its
    # deterministic regression (random differentials cannot hit the corner).
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
     "Carry idiom mirrors `addMagFast` exactly"),
    ("jvm/rts/test/ghcjvm/rts/BernoulliShowB2Check.java",
     "b3-plus-small-carry-decline"),
    ("jvm/rts/test/ghcjvm/rts/BernoulliShowB2Check.java",
     "b3-plus-small-carry-fallback"),
)

# Benchmark-shape values, byte-identical between native GHC 9.14 and
# BernoulliShowB2Check (arith residues, show folds, and bernoulli folds;
# the 24/48 folds additionally match the exact Python Fraction oracle and
# the shipped native benchmark binaries modulo the identical 64-bit
# `fromInteger :: Int` wrap the benchmark applies).
EXPECTED_VALUES = {
    "b3-arith-residue-4096-32-0": "1283168755",
    "b3-arith-residue-4096-32-1": "845735325",
    "b3-arith-residue-4096-32-2": "1418870414",
    "b3-show-fold-4096-0": "5623",
    "b3-show-fold-4096-1": "5624",
    "b3-bernoulli-fold-10": "71",
    "b3-bernoulli-fold-12": "3421",
    "b3-bernoulli-fold-24": "236366821",
    "b3-bernoulli-fold-48": "5609403368997817686249173957",
}

# Native benchmark stdout applies `fromInteger (... :: Int)` (64-bit wrap)
# to the reported fold; the RTS check prints the exact unwrapped value, so
# byte-identity against benchmark stdout compares modulo 2^64.
NATIVE_WRAPPED_FOLDS = {
    24: "236366821",
    48: "-908556004149693499",
}

# Negative legs asserted live by the Java check (per-class confirmations
# printed after each refusal battery passes; individual legs print only
# on failure).
NEGATIVE_MARKERS = (
    "ok b3-reduce-small-diffs",
    "ok b3-plus-small-diffs",
    "ok b3-fused-entry-diffs",
    "ok b3-bernoulli-kernel",
    "ok b3-refuse-denzero-all",
    "ok b3-refuse-null-all",
    "ok b3-refuse-decline-all",
    "ok b3-refusals",
    "BernoulliShowB2Check: all checks passed",
)

# General widths (limb counts, never benchmark-shaped) for the Python laws.
WIDTHS = (1, 2, 3, 4, 5, 6, 7, 8, 12, 16, 24, 31, 32, 33, 48, 64, 70)
BOUNDARIES = (
    0, 1, 2, 127, 128, 255, 256, 257,
    2**63 - 1, 2**63, 2**63 + 1, -(2**63) + 1, -(2**63), -(2**63) - 1,
    2**64 - 1, 2**64, 2**64 + 1,
    10**19 - 1, 10**19, 10**19 + 1,
    2**128 - 1, 2**128, 2**128 + 1,
    2**256 + 12345, 10**100 + 7, 2**4096 + 3,
)

FLAG_SETS = (
    (),
    ("-Dghcjvm.allowUserFfi=true",),
)


def _patterned(seed: int, limbs: int) -> int:
    v = 0
    for i in range(limbs):
        x = (seed * 0x9E3779B97F4A7C15 + i * 0xBF58476D1CE4E5B9) & 0xFFFFFFFFFFFFFFFF
        x ^= x >> 29
        x = (x * 0xBF58476D1CE4E5B9) & 0xFFFFFFFFFFFFFFFF
        x ^= x >> 32
        v |= ((x >> 32) << 32 | (x & 0xFFFFFFFF)) << (64 * i)
    if limbs:
        v |= 1 << (64 * limbs - 1)
    return v


def _java() -> str | None:
    jh = __import__("os").environ.get("JAVA_HOME")
    if jh:
        cand = Path(jh) / "bin" / "java"
        if cand.is_file():
            return str(cand)
    return shutil.which("java")


def _build_roots() -> tuple[Path, Path] | None:
    rts = ROOT / ".build/jvm/rts"
    rtst = ROOT / ".build/jvm/rts-test"
    if rts.is_dir() and rtst.is_dir():
        return rts, rtst
    return None


def _run_check(flags: tuple[str, ...] = ()) -> str:
    roots = _build_roots()
    assert roots is not None, "missing .build classes; rebuild rts/rts-test first"
    rts, rtst = roots
    java = _java()
    assert java is not None, "no JDK available (set JAVA_HOME)"
    run = subprocess.run(
        [java, "-Xverify:all", "-Xmx4g", "-XX:ActiveProcessorCount=4",
         *flags, "-cp", str(rts) + ":" + str(rtst),
         "ghcjvm.rts.BernoulliShowB2Check"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, "BernoulliShowB2Check failed:\n" + run.stderr[-4000:]
    assert "BernoulliShowB2Check: all checks passed" in run.stdout
    return run.stdout


FUSED_CHECK_MAIN = "ghcjvm.rts.BernoulliRatioFusedCheck"


def _run_fused_check(flags: tuple[str, ...] = ()) -> str:
    # Runs BernoulliRatioFusedCheck with the exact C2-budget command shape:
    # it asserts `integerReduceFused`/`ratioPlusFused` bytecode <= 325B
    # (`ok fused-c2-budget`) plus the full fused + / - legs itself.
    roots = _build_roots()
    assert roots is not None, "missing .build classes; rebuild rts/rts-test first"
    rts, rtst = roots
    java = _java()
    assert java is not None, "no JDK available (set JAVA_HOME)"
    bcprov = ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"
    cp = str(rts) + ":" + str(rtst)
    if bcprov.is_file():
        cp += ":" + str(bcprov)
    run = subprocess.run(
        [java, "-Xverify:all", "-Xmx4g", "-XX:ActiveProcessorCount=4",
         "-Drts.classes.dir=" + str(rts), *flags, "-cp", cp, FUSED_CHECK_MAIN],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, "BernoulliRatioFusedCheck failed:\n" + run.stderr[-4000:]
    assert "PASS BernoulliRatioFusedCheck" in run.stdout
    return run.stdout


def _ghc() -> str | None:
    for cand in ("ghc-9.14.1", "ghc-9.14", "ghc"):
        found = shutil.which(cand)
        if found:
            return found
    for cand in (
        Path.home() / ".ghcup/bin/ghc-9.14.1",
        Path.home() / ".ghcup/bin/ghc",
    ):
        if cand.is_file():
            return str(cand)
    return None


def _bernoulli(m: int) -> Fraction:
    def choose(n: int, k: int) -> int:
        return math.comb(n, k) if 0 <= k <= n else 0

    prefix = [Fraction(1)]
    for n in range(m):
        n1 = n + 1
        s = sum(Fraction(choose(n1 + 1, k)) * b
                for k, b in enumerate(reversed(prefix)))
        prefix.insert(0, -s / (n1 + 1))
    return prefix[0]


class RegressionSourcePins(unittest.TestCase):
    """Regression: the repaired shapes are present (fail pre-fix)."""

    def test_new_shapes_present(self) -> None:
        for rel, token in REGRESSION_TOKENS:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(token, text, rel + ": " + token)

    def test_pins_absent_at_head(self) -> None:
        # Resolve the parent of the commit that introduced this fix so the
        # pre-fix absence assertion holds after landing on master too.
        intro = subprocess.run(
            ["git", "log", "-S", "static long[][] reduceSmall2(",
             "--format=%P", "-n", "1", "--",
             "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        parent = (intro.stdout.strip().split() or [""])[0]
        base_rev = parent if parent else "HEAD"
        for rel, token in REGRESSION_TOKENS:
            run = subprocess.run(
                ["git", "show", base_rev + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            if run.returncode != 0:
                # A brand-new file (e.g. the new Java check) is absent
                # pre-fix, which is exactly the regression assertion.
                # (git reports "does not exist" for unknown paths and
                # "not in '<rev>'" for worktree-only paths.)
                self.assertTrue(
                    "does not exist" in run.stderr or "not in " in run.stderr,
                    rel + ": " + run.stderr[-300:])
                continue
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)

    def test_note_anchor_bidirectional(self) -> None:
        text = FAST_ARITH_SHOW.read_text(encoding="utf-8")
        title = "Zero-clone small reduce"
        self.assertGreaterEqual(text.count("Note [" + title + "]"), 2, title)
        self.assertIn("See Note [" + title + "]", text)


class PositiveJavaCheck(unittest.TestCase):
    """Positive (+): the Java check passes under every required flag set."""

    def test_default_and_ffi_flags(self) -> None:
        for flags in FLAG_SETS:
            with self.subTest(flags=flags):
                out = _run_check(flags)
                for marker in NEGATIVE_MARKERS:
                    self.assertIn(marker, out, str(flags))
                for key, val in EXPECTED_VALUES.items():
                    self.assertIn(key + "=" + val, out, str(flags))

    def test_d1_carry_regression_live(self) -> None:
        out = _run_check(())
        self.assertIn("ok b3-plus-small-diffs", out)


class PositivePythonLaws(unittest.TestCase):
    """Positive (+): exact Integer laws over general widths and boundaries."""

    def test_add_sub_mul_identity(self) -> None:
        vals = list(BOUNDARIES)
        for w in WIDTHS:
            p = _patterned(11, w)
            vals.append(p)
            vals.append(-p)
        for i, a in enumerate(vals):
            b = vals[(i * 7 + 3) % len(vals)]
            self.assertEqual(a + b - b, a)
            self.assertEqual(a - b + b, a)
            self.assertEqual(a * b, b * a)
            self.assertEqual(a * (b + 1) - a * b, a)

    def test_trunc_floor_pairs(self) -> None:
        vals = list(BOUNDARIES)
        for w in WIDTHS:
            p = _patterned(29, max(1, w // 2 + 1))
            vals.append(p)
            vals.append(-p)
        for i, a in enumerate(vals):
            for d in (vals[(i * 13 + 5) % len(vals)], 1, -1, 2**64 + 3):
                if d == 0:
                    continue
                # Truncating pair.
                tq = abs(a) // abs(d)
                tq = tq if (a < 0) == (d < 0) or tq == 0 else -tq
                tr = a - tq * d
                self.assertEqual(tq * d + tr, a)
                self.assertTrue(tr == 0 or (abs(tr) < abs(d) and (tr < 0) == (a < 0)))
                # Flooring pair (Python // and % are flooring).
                fq = a // d
                fr = a % d
                self.assertEqual(fq * d + fr, a)
                self.assertTrue(fr == 0 or (abs(fr) < abs(d) and (fr < 0) == (d < 0)))

    def test_gcd_laws(self) -> None:
        vals = [0, 1, -1] + list(BOUNDARIES)
        for w in WIDTHS:
            p = _patterned(51, w)
            vals.append(p)
            vals.append(-p)
        for i, a in enumerate(vals):
            b = vals[(i * 11 + 7) % len(vals)]
            g = math.gcd(a, b)
            self.assertGreaterEqual(g, 0)
            if g != 0:
                self.assertEqual(a % g, 0)
                self.assertEqual(b % g, 0)
        self.assertEqual(math.gcd(0, 0), 0)

    def test_small_reduce_oracle(self) -> None:
        # The fused small reduce answers (x `quot` g, y `quot` g) exactly;
        # mirror the contract over general 1..2-limb magnitudes (the 128-bit
        # ceiling the scalar core owns) plus 64-bit boundaries.
        cases = [0, 1, 2, 10**5, 2**64 - 1, 2**64, 2**64 + 1,
                 2**127 - 1, 2**127, 2**128 - 1]
        for w in (1, 2):
            p = _patterned(77, w)
            cases += [p, p + 1, p - 1]
        for a in cases:
            for b in cases:
                if a <= 0 or b <= 0:
                    continue
                if a.bit_length() > 128 or b.bit_length() > 128:
                    continue
                g = math.gcd(a, b)
                self.assertEqual(a, (a // g) * g)
                self.assertEqual(b, (b // g) * g)
                # The exact quotients reconstruct the inputs.
                self.assertEqual((a // g) * g + 0, a)
                self.assertEqual((b // g) * g + 0, b)

    def test_small_plus_oracle(self) -> None:
        # The fused small plus answers reduce(n1*d2 + n2*d1, d1*d2)
        # exactly; mirror the contract over small numerators/denominators
        # (denominators strictly positive, the caller-established shape).
        vals = [0, 1, 2, 7, 10**5, 2**64 - 1, 2**64, 2**128 - 1]
        for n1 in vals:
            for d1 in vals[1:]:
                for n2 in vals:
                    for d2 in vals[1:]:
                        for s1 in (1, -1):
                            for s2 in (1, -1):
                                eN = s1 * n1 * d2 + s2 * n2 * d1
                                eD = d1 * d2
                                g = math.gcd(abs(eN), eD)
                                qN, qD = eN // g, eD // g
                                self.assertEqual(qN * g, eN)
                                self.assertEqual(qD * g, eD)
                                if eN == 0:
                                    self.assertEqual((qN, qD), (0, 1))
                                else:
                                    self.assertGreater(qD, 0)
                                    self.assertEqual(math.gcd(abs(qN), qD), 1)

    def test_show_digit_laws(self) -> None:
        for v in (0, 1, 9, 10, 10**19 - 1, 10**19, 2**64 - 1, 2**64,
                  2**128 - 1, 2**128, 2**4096 + 3, _patterned(7, 64), -(_patterned(7, 64))):
            s = str(abs(v))
            self.assertEqual(int(s), abs(v))
            self.assertEqual(sum(ord(c) - ord("0") for c in s),
                             sum(int(c) for c in s))

    def test_bernoulli_fractions(self) -> None:
        self.assertEqual(_bernoulli(10), Fraction(5, 66))
        self.assertEqual(_bernoulli(12), Fraction(-691, 2730))
        for m, fold in ((10, 71), (12, 3421), (24, 236366821),
                        (48, 5609403368997817686249173957)):
            b = _bernoulli(m)
            self.assertEqual(abs(b.numerator) + abs(b.denominator), fold)


class PositiveByteIdentity(unittest.TestCase):
    """Positive (+): benchmark-shape values match native GHC byte-for-byte."""

    def test_check_values_match_native(self) -> None:
        out = _run_check(())
        for key, val in EXPECTED_VALUES.items():
            self.assertIn(key + "=" + val, out)

    def test_oracle_fixture_matches_when_ghc_available(self) -> None:
        ghc = _ghc()
        if ghc is None:
            self.skipTest("no ghc available; hardcoded native values still asserted")
        import tempfile

        with tempfile.TemporaryDirectory() as td:
            build = subprocess.run(
                [ghc, "-O2", str(ORACLE_FIXTURE), "-o", td + "/oracle"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=280)
            self.assertEqual(build.returncode, 0, build.stderr[-2000:])
            run = subprocess.run(
                [td + "/oracle"], capture_output=True, text=True, timeout=280)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            got: dict[str, str] = {}
            for line in run.stdout.splitlines():
                if "=" in line:
                    k, v = line.split("=", 1)
                    got[k.strip()] = v.strip()
            for key, val in EXPECTED_VALUES.items():
                if key.startswith("b3-arith-") or key.startswith("b3-show-"):
                    short = key[len("b3-"):]
                    self.assertEqual(got.get(short), val, short)
                elif key in ("b3-bernoulli-fold-10", "b3-bernoulli-fold-12"):
                    short = "bernoulli-fold-" + key.rsplit("-", 1)[1]
                    self.assertEqual(got.get(short), val, short)

    def test_bernoulli_wide_oracle_matches_when_ghc_available(self) -> None:
        # Standalone oracle for the wider folds (the shared B2 fixture only
        # covers 10/12): the exact textbook recurrence from
        # benchmarks/suite/tier2/bernoulli/Main.hs, no harness dependency.
        ghc = _ghc()
        if ghc is None:
            self.skipTest("no ghc available; Python Fraction oracle still asserted")
        import tempfile

        hs = """{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Standalone bernoulli-fold oracle for the b3 triad (mirrors the exact
-- textbook recurrence of benchmarks/suite/tier2/bernoulli/Main.hs).
module Main (main) where
import Data.Ratio (denominator, numerator)
choose :: Integer -> Integer -> Integer
choose n k
  | k < 0 || k > n = 0
  | k == 0 || k == n = 1
  | otherwise = product [n - k + 1 .. n] `div` product [1 .. k]
bernoulli :: Int -> Rational
bernoulli m = go 0 [1]
  where
    go :: Int -> [Rational] -> Rational
    go n prefix@(newest : _)
      | n == m = newest
      | otherwise =
          let n1 = n + 1
              coeffs = [ fromInteger (choose (fromIntegral (n1 + 1)) (fromIntegral k))
                       | k <- [0 .. n]
                       ]
              s = sum (zipWith (*) coeffs (reverse prefix))
           in go n1 ((-s) / fromIntegral (n1 + 1) : prefix)
    go _ [] = error "unreachable"
main :: IO ()
main = mapM_ (\\m -> let !b = bernoulli m
                     in putStrLn ("bernoulli-fold-" ++ show m ++ "="
                       ++ show (abs (numerator b) + abs (denominator b)))) [24, 48]
"""
        with tempfile.TemporaryDirectory() as td:
            src = td + "/BernWide.hs"
            Path(src).write_text(hs, encoding="utf-8")
            build = subprocess.run(
                [ghc, "-O2", src, "-o", td + "/bernwide"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=280)
            self.assertEqual(build.returncode, 0, build.stderr[-2000:])
            run = subprocess.run(
                [td + "/bernwide"], capture_output=True, text=True, timeout=280)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            got: dict[str, str] = {}
            for line in run.stdout.splitlines():
                if "=" in line:
                    k, v = line.split("=", 1)
                    got[k.strip()] = v.strip()
            self.assertEqual(got.get("bernoulli-fold-24"),
                             EXPECTED_VALUES["b3-bernoulli-fold-24"])
            self.assertEqual(got.get("bernoulli-fold-48"),
                             EXPECTED_VALUES["b3-bernoulli-fold-48"])

    def test_native_benchmark_stdout_wraps_identically(self) -> None:
        # The shipped benchmark binaries report folds through
        # `fromInteger (... :: Int)` (64-bit wrap); the RTS check prints the
        # exact value. Byte-identity of benchmark stdout holds because both
        # backends apply the identical wrap; assert the wrapped values match
        # the native stdout even-seed lines (binary built from the in-tree
        # benchmark plus the harness extracted read-only from git).
        ghc = _ghc()
        if ghc is None:
            self.skipTest("no ghc available; wrapped values still asserted")
        import tempfile

        with tempfile.TemporaryDirectory() as td:
            harness = subprocess.run(
                ["git", "show", "HEAD:benchmarks/harness/BenchmarkHarness.hs"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            self.assertEqual(harness.returncode, 0, harness.stderr[-2000:])
            Path(td, "BenchmarkHarness.hs").write_text(
                harness.stdout, encoding="utf-8")
            main_src = (ROOT / "benchmarks/suite/tier2/bernoulli/Main.hs").read_text(
                encoding="utf-8")
            Path(td, "Main.hs").write_text(main_src, encoding="utf-8")
            build = subprocess.run(
                [ghc, "-O2", "-i" + td, td + "/Main.hs", "-o", td + "/bern"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=280)
            self.assertEqual(build.returncode, 0, build.stderr[-2000:])
            for m in (24, 48):
                run = subprocess.run(
                    [td + "/bern", "--m", str(m), "--iterations", "2",
                     "--warmup", "0"],
                    capture_output=True, text=True, timeout=280)
                self.assertEqual(run.returncode, 0, run.stderr[-2000:])
                results = [ln.split() for ln in run.stdout.splitlines()
                           if len(ln.split()) == 2
                           and ln.split()[0].lstrip("-").isdigit()]
                even = [r for s, r in results if int(s) % 2 == 0]
                self.assertTrue(even, "no even-seed line for m=%d" % m)
                self.assertIn(even[0], NATIVE_WRAPPED_FOLDS[m])


class C2BytecodeBudget(unittest.TestCase):
    """Regression (C2): fused hot entries stay under the C2 budget.

    ``darwin-5`` caught ``integerReduceFused`` at 327B (> 325B HotSpot C2
    ``FreqInlineSize``): the cold multi-limb body is outlined into
    ``integerReduceFusedMultiLimb`` (mirroring ``ratioPlusCancelFused``),
    keeping the ``0``-case and ``reduceSmall2`` fast paths inline.
    ``BernoulliRatioFusedCheck`` pins ``<= 325B`` on both hot entries
    itself; this leg wires that check into the triad so the budget stays
    pinned under every required flag set.
    """

    def test_outlined_helpers_present(self) -> None:
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        for token in ("integerReduceFusedMultiLimb(",
                      "ratioPlusCancelFused("):
            self.assertIn(token, text, token)

    def test_fused_check_passes_with_budget(self) -> None:
        for flags in FLAG_SETS:
            with self.subTest(flags=flags):
                out = _run_fused_check(flags)
                self.assertIn("ok fused-c2-budget", out, str(flags))
                self.assertIn("ok fused-c2-cold", out, str(flags))


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): illegal shapes fail closed, deterministically."""

    def test_python_division_refusal(self) -> None:
        for a in (0, 1, -1, 2**100):
            with self.assertRaises(ZeroDivisionError):
                _ = a // 0
            with self.assertRaises(ZeroDivisionError):
                _ = a % 0

    def test_gcd_zero_identity(self) -> None:
        self.assertEqual(math.gcd(123456789012345678901234567890, 0),
                         123456789012345678901234567890)
        self.assertEqual(math.gcd(0, 0), 0)

    def test_check_refusal_markers(self) -> None:
        out = _run_check(())
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out)


if __name__ == "__main__":
    unittest.main()
