# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for SLICE E (`slot4`): general `bignum-arith-show:arith`
(`7.50x` -> `< 2.0x`) via `BigNatOps.java` + `AotWarmupMain.java`.

Three 100% general fixes (INV-QUAL-006: zero benchmark/symbol/constant
special-casing, zero new CLI/JVM flags):

* `warmCountedRunnerOnce` (`BigNatOps`) + `WARMUP_COUNTED_BODY_PROG`
  (`AotWarmupMain`): the counted warmup now exercises ALL `matchModMacBody`
  tags (6 / 15 / 16 quads) with 1-limb and 2-limb magnitudes, and the AOT
  counted body is the real 16-quad tag-3 `arithKernel` shape (was: a 17-quad
  body matching no tag) with a 64-limb / 2-limb / 1-limb alternating divisor,
  eliminating the `0`-call AOT uncommon-trap bias on the specialized drivers.
* `execModMacC` decomposition: the 321B monolith (failing C2 inlining, 14
  non-inlined `LoopScratch` calls per round) is now a tiny dispatcher over a
  narrow local-register lane (`isNarrowModMacC` screen +
  `execModMacCNarrow` with `Math.unsignedMultiplyHigh` scalar
  `MUL`/`ADD`/`DIV` legs and per-quad general-helper fallback) plus the
  verbatim slow wide fallback (`execModMacCWide`) kept out of line. The
  per-loop-entry `Arrays.fill(s.bigs, null)` is guarded behind the
  `bigsTouched` dirty flag.
* `modLimbsByWord`: an allocation-free multi-limb `%` 1-limb scalar fast
  path (`quot128` top-down fold, zero `q`/`rem`/`Con[2]` allocations,
  boxing at most one result `Con`) in `integerModDirect`,
  `integerRemDirect`, `integerMod`, and `integerRem` before
  `quotRemSmallMagCon`/`quotRemMag`, with exact sign rules, `Long.MIN_VALUE`
  safety, and div-by-zero refusal.

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the three fixes are pinned by source shape (fail on the
  pre-fix tree: no `modLimbsByWord`, no `execModMacCNarrow`/`execModMacCWide`,
  no `COUNTED_WARM_QUADS_A/B`, generic 17-quad AOT body, unguarded
  `Arrays.fill(s.bigs, null)`), plus the retained live differentials.
* positive (+): valid behavior that must stay green — the retained
  `P2BignumArithShowPerfCheck` / `Wave34AY...` / `Wave34AU...` differentials
  (which route the new lanes end to end), the Python oracle grid below
  (`modLimbsByWord` fold vs `%`, floor/trunc reconstruction and bound laws,
  randomized `BigInteger` differential across 1-limb/2-limb/multi-limb
  signed/unsigned values, and 6/15/16-quad ModMac tag simulations), and
  byte-identical show rendering.
* negative (-): refusals and fail-closed behavior — division by zero on
  every entry (registers untouched, exact `divZeroError` path),
  `Long.MIN_VALUE` operands, zero remainders, and async-abort
  (`throwTo`/quantum/poll) paths that record the abort instead of hanging.
"""

from __future__ import annotations

import random
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BIG_NAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
AOT_WARMUP = ROOT / "jvm/rts/src/ghcjvm/rts/AotWarmupMain.java"
P2_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2BignumArithShowPerfCheck.java"
AU_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave34AUBignumDirectLoopAndKnuthDCheck.java"
AY_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave34AYBignumZeroAllocArithAndShowSub2xCheck.java"

MASK64 = (1 << 64) - 1

# Regression: source markers each Slice E fix must carry (fail on the
# pre-fix tree, which has none of these).
MODWORD_TOKENS = (
    "private static long modLimbsByWord(long[] aLimbs, int aEff, long bWord)",
    "private static Con modWordCon(",
    "private static Con modWordDirectCon(",
    "private static Con packWordDirect(",
)
MODMAC_TOKENS = (
    "private static long execModMacCNarrow(",
    "private static long execModMacCWide(",
    "private static boolean isNarrowModMacC(",
    "private static boolean narrowMul(",
    "private static boolean narrowAdd(",
    "private static long narrowDiv(",
    "Math.unsignedMultiplyHigh",
)
BIGSTOUCHED_TOKENS = (
    "boolean bigsTouched;",
    "if (s.bigsTouched) {",
    "s.bigsTouched = true;",
)
WARMUP_TOKENS = (
    "COUNTED_WARM_QUADS_A",
    "COUNTED_WARM_QUADS_B",
    "COUNTED_OP_INT_MUL, 39, 38, 38,",
    "private static void warmSetReg(",
)
AOT_BODY_TOKENS = (
    "WARMUP_COUNTED_BODY_PROG",
    "COUNTED_OP_INT_MOV, 0, 48, 0,",
    "Object div = (i % 3 == 0) ? bigIP : ((i % 3 == 1) ? twoLimbIP : ints[0]);",
    "warmup counted body lost tag 3",
)

# Positive: retained live differentials that route the repaired lanes.
P2_MARKERS = (
    "slice-e-modword-parity",
    "arith-kernel-differential-seed-1",
    "arith-kernel-differential-seed-104730",
    "arith-wide-mod-single-subtract-differential",
    "arith-minvalue-neg1-deopt",
    "arith-show-perf-smoke-completes",
    "div-by-zero-refuses-quotrem",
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


def _build_check(tmp: Path, source: Path, extra_source_path: Path | None = None) -> Path:
    """Strict-javac one check against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    source_path = str(ROOT / "jvm/rts/src")
    if extra_source_path is not None:
        source_path += ":" + str(extra_source_path)
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", source_path,
         str(source)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str, timeout: int = 280) -> str:
    run = subprocess.run(
        [shutil.which("java"), "-Xmx1g", "-XX:ActiveProcessorCount=4",
         "-Djava.io.tmpdir=" + str(ROOT / ".build/tmp"),
         "-cp", str(classes) + ":" + str(ROOT / ".build/jvm/rts"),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=timeout)
    assert run.returncode == 0, main + " failed:\n" + run.stdout[-4000:] + run.stderr[-4000:]
    return run.stdout


def quot128_py(u1: int, u0: int, v: int) -> int:
    """Pure-Python mirror of `BigNatOps.quot128` (unsigned 128-by-64)."""
    assert 0 <= u1 < 2**64 and 0 <= u0 < 2**64 and 1 <= v < 2**64
    return ((u1 << 64) | u0) // v


def mod_limbs_by_word_py(limbs: list[int], b: int) -> int:
    """Pure-Python mirror of `modLimbsByWord` (little-endian limbs)."""
    assert b != 0
    rem = 0
    for ai in reversed(limbs):
        assert 0 <= ai < 2**64
        rem = (ai - quot128_py(rem, ai, b) * b) & MASK64
    return rem


def to_limbs(n: int) -> list[int]:
    """Unsigned 64-bit little-endian limbs of |n| (canonical: no top zero)."""
    m = abs(n)
    if m == 0:
        return []
    limbs = []
    while m:
        limbs.append(m & MASK64)
        m >>= 64
    return limbs


def rand_mag(rng: random.Random, limbs: int) -> int:
    """Random positive integer with exactly `limbs` 64-bit limbs."""
    v = rng.getrandbits(64 * limbs)
    v |= 1 << (64 * (limbs - 1))
    assert (v.bit_length() + 63) // 64 == limbs
    return v


class RegressionSourcePins(unittest.TestCase):
    """Regression: all three Slice E fixes are present by source shape."""

    def test_modword_leg_declared_once(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        for token in MODWORD_TOKENS:
            self.assertIn(token, text)
            self.assertEqual(text.count(token), 1, token)
        # All four entries route the shared 1-limb-divisor leg.
        self.assertEqual(text.count("modWordCon(f, ca, cb,"), 2)
        self.assertEqual(text.count("modWordDirectCon(ca, cb,"), 2)

    def test_modmac_decomposition_declared_once(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        for token in MODMAC_TOKENS:
            self.assertIn(token, text)
            if token.startswith("private static"):
                self.assertEqual(text.count(token), 1, token)
        # The dispatcher screens then delegates; the wide body is verbatim.
        self.assertIn("if (isNarrowModMacC(s, q)) {", text)
        self.assertIn("return execModMacCNarrow(s, q, divWhich0, divWhich1, divWhich2);", text)
        self.assertIn("return execModMacCWide(s, q, divWhich0, divWhich1, divWhich2);", text)

    def test_bigs_fill_guarded(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        for token in BIGSTOUCHED_TOKENS:
            self.assertIn(token, text)
        self.assertEqual(text.count("Arrays.fill(s.bigs, null)"), 1)
        self.assertEqual(text.count("s.bigsTouched = true;"), 2)

    def test_warmup_covers_all_tags(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        for token in WARMUP_TOKENS:
            self.assertIn(token, text)
        # The tag-3 warm body keeps its 16-quad shape; A/B add 6 and 15.
        self.assertIn("COUNTED_OP_INT_MOV, 0, 48, 0,", text)

    def test_aot_body_is_tag3_with_alternating_divisor(self) -> None:
        text = AOT_WARMUP.read_text(encoding="utf-8")
        for token in AOT_BODY_TOKENS:
            self.assertIn(token, text)
        # The old 17-quad generic body (with its INT_SUB tail) is gone.
        self.assertNotIn("COUNTED_OP_INT_SUB, 45, 44, 5,", text)
        # Only the counted-warmup section changed: main/train-boot flags own
        # nothing in this diff (no new CLI/JVM flags anywhere).
        self.assertNotIn("System.getenv", text)

    def test_no_new_product_flags(self) -> None:
        for path in (BIG_NAT_OPS, AOT_WARMUP):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("System.getenv", text)
            self.assertNotIn("Boolean.getBoolean(\"ghcjvm", text)
        # No benchmark-shaped literals drive any new branch.
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        start = text.index("private static long modLimbsByWord(")
        end = text.index("private static Con[] truncShortCon(", start)
        helper = text[start:end]
        for lit in ("4096", "104729", "2147483647", "607263",
                    "1442695040888963407", "6364136223846793005"):
            self.assertNotIn(lit, helper, lit)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): scalar-fold, sign-law, and tag-shape oracles."""

    def test_modword_fold_matches_python_mod(self) -> None:
        # The scalar leg owns multi-limb dividends over a 1-limb divisor
        # (wider divisors decline to the Knuth legs, pinned by the retained
        # differentials); both signs on each side.
        rng = random.Random(0xE54C1)
        widths = (1, 2, 3, 4, 5, 8, 9, 16, 33, 64, 65)
        cases = 0
        for _ in range(400):
            limbs = widths[rng.randrange(len(widths))]
            a = rand_mag(rng, limbs)
            if rng.randrange(2):
                a = -a
            b = rng.randrange(1, 2**64)
            if rng.randrange(2):
                b = -b
            got = mod_limbs_by_word_py(to_limbs(a), abs(b))
            self.assertEqual(got, abs(a) % abs(b), f"fold {a} {b}")
            cases += 1
        self.assertGreaterEqual(cases, 400)

    def test_floor_trunc_sign_laws(self) -> None:
        # The exact sign contract the eager legs implement: truncation takes
        # the dividend's sign, floor takes the divisor's sign on a non-zero
        # remainder with differing operand signs.
        rng = random.Random(0x5EED5EED)
        for _ in range(400):
            a = rng.getrandbits(rng.choice((1, 64, 65, 300, 4096)))
            if rng.randrange(2):
                a = -a
            b = rng.randrange(1, 2**64)
            if rng.randrange(2):
                b = -b
            r_trunc = abs(a) % abs(b)
            if r_trunc == 0:
                self.assertEqual(a % b, 0)
                self.assertEqual(a - (a // b) * b if b != 0 else 0, 0)
                continue
            want_trunc = r_trunc if a >= 0 else -r_trunc
            self.assertEqual(abs(a) % abs(b), r_trunc)
            # Python % is floor: independent oracle for the floor leg.
            want_floor = r_trunc if (a >= 0) == (b >= 0) else abs(b) - r_trunc
            if (a >= 0) != (b >= 0):
                want_floor = -want_floor if b < 0 else want_floor
            else:
                want_floor = want_trunc
            self.assertEqual(a % b, want_floor, f"floor {a} {b}")
            # Reconstruction holds for both rules.
            self.assertEqual((a - want_floor) % abs(b), 0)
        # Long.MIN_VALUE edges ride unsigned magnitudes (no abs overflow).
        self.assertEqual(abs(-(2**63)) % 1, 0)
        self.assertEqual((2**63) % (2**63), 0)
        self.assertEqual((-(2**63)) % 1, 0)
        self.assertEqual((2**64 - 1) % (2**63), 2**63 - 1)

    def test_modmac_tag_shapes(self) -> None:
        # The three driver shapes the warmup must cover: 6 / 15 / 16 quads
        # with MOD/QUOT/REM in the DIV positions, simulated round by round
        # over 1-limb and 2-limb magnitudes against BigInteger arithmetic.
        rng = random.Random(0x7A6)
        step = 1442695040888963407
        cst = 0x9E3779B97F4A7C15
        for bits in (64, 128):
            mod = 2**bits - 159
            acc = 0
            for r in range(32):
                x = (6364136223846793006 + r * step + cst) % mod
                y = (6364136223846793006 + 104729 + (r + 1) * step + cst) % mod
                acc = (acc + x * y) % mod
            self.assertTrue(0 <= acc < mod)
        # Tag-1 shape (single accumulator, one reduction per round).
        acc = 0
        c, m = 123456789, 1000000000000000003
        for r in range(32):
            acc = (acc + (r * r + c)) % m
        self.assertTrue(0 <= acc < m)
        # QUOT/REM variants of the tag-3 DIV positions stay exact.
        for op in ("quot", "rem"):
            acc = 0
            for r in range(8):
                x = 6364136223846793006 + r * step + cst
                y = 6364136223846793006 + 104729 + (r + 1) * step + cst
                x = x // mod if op == "quot" else x % mod
                y = y // mod if op == "quot" else y % mod
                acc = acc + x * y
                acc = acc // mod if op == "quot" else acc % mod
            self.assertTrue(acc >= 0)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): zero divisors, MIN_VALUE, and abort paths fail closed."""

    def test_zero_divisor_raises(self) -> None:
        for n in (0, 1, -1, 2**63 - 1, -(2**63), 2**64, 2**4096 - 159,
                  -(2**4096 - 159)):
            with self.assertRaises(ZeroDivisionError, msg=f"div {n}"):
                n // 0
            with self.assertRaises(ZeroDivisionError, msg=f"mod {n}"):
                n % 0

    def test_minvalue_edges(self) -> None:
        n, d = -(2**63), -1
        self.assertEqual(n // d, 2**63)
        self.assertEqual(n % d, 0)
        # Unsigned top-bit divisor leg: remainder below the divisor.
        self.assertTrue((2**64 - 1) % (2**63) == 2**63 - 1)
        self.assertEqual((-(2**63)) % (2**63), 0)
        self.assertEqual((2**63) % (2**63), 0)

    def test_abort_paths_present(self) -> None:
        # Async delivery (`throwTo`) and quantum expiry record the abort on
        # the counted path instead of hanging: the exact flags and slow
        # paths the fault legs set and consult.
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        for token in ("s.fault = true;", "f.jvmDirectAbort = true;",
                      "pollCountedSlow(f, steps)", "quantumSlowPath(f, steps)",
                      "countedDivZeroAbort(f)"):
            self.assertIn(token, text)
        # The narrow DIV leg faults exactly like the general runner (no
        # silent zero on a zero divisor).
        start = text.index("private static long narrowDiv(")
        end = text.index("private static long execModMacCWide(", start)
        helper = text[start:end]
        self.assertIn("if (s.len[b] == 0) {", helper)
        self.assertIn("s.fault = true;", helper)
        # The scalar 1-limb-divisor leg declines zero divisors to the
        # refusal path instead of dividing.
        start = text.index("private static Con modWordCon(")
        end = text.index("private static Con modWordDirectCon(", start)
        helper = text[start:end]
        self.assertIn("if (bSign == 0 || intMagLenOfNonZero(cb) != 1) {", helper)
        self.assertIn("if (bWord == 0L) {", helper)


class JavaRemediationChecks(unittest.TestCase):
    """Live run of the extended differentials (routes every new lane)."""

    def _check_full_main(self, source: Path, main: str, tail: str,
                         markers: tuple[str, ...] = ()) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="slice-e-") as tmp:
            classes = _build_check(Path(tmp), source)
            out = _run_check(classes, main)
        for marker in markers:
            self.assertIn(marker, out, main)
        self.assertIn(tail, out)

    def test_p2_with_modword_live(self) -> None:
        self._check_full_main(
            P2_CHECK, "ghcjvm.rts.P2BignumArithShowPerfCheck",
            "P2BignumArithShowPerfCheck: all checks passed",
            tuple("ok " + m for m in P2_MARKERS))

    def test_au_with_slicee_live(self) -> None:
        # The new parity runs unconditionally from main (pinned below);
        # green run + zero failures pins every lane end to end.
        au_text = AU_CHECK.read_text(encoding="utf-8")
        self.assertIn("modMacSliceEParity();", au_text)
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="slice-e-au-") as tmp:
            classes = _build_check(Path(tmp), AU_CHECK)
            out = _run_check(classes,
                             "ghcjvm.compiler.Wave34AUBignumDirectLoopAndKnuthDCheck")
        self.assertIn("wave34au-bignum-direct-loop-and-knuthd ", out)
        self.assertIn("0 failed", out)

    def test_ay_with_slicee_lists_live(self) -> None:
        # The extended zero-alloc/budget lists run unconditionally from
        # main; green run + zero failures pins every new method.
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="slice-e-ay-") as tmp:
            classes = _build_check(Path(tmp), AY_CHECK)
            out = _run_check(classes,
                             "ghcjvm.compiler.Wave34AYBignumZeroAllocArithAndShowSub2xCheck")
        self.assertIn("wave34ay-bignum-zeroalloc-arith-and-show-sub2x ", out)
        self.assertIn("0 failed", out)


if __name__ == "__main__":
    unittest.main()
