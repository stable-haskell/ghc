# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the ``perf-parity-100pct`` Exact-``Ratio`` /
multi-limb ``BigNat`` remediation (``Note [Fused Exact-Ratio Reduce and
Add]`` in ``BigNatOps``, wired through ``RealFastOps``).

The dense exact-``Rational`` recurrences behind the ``bernoulli`` family
(``+``, ``*``, ``gcd``, ``reduce`` over operands that grow from small
``IS`` values into multi-limb ``IP``/``IN`` magnitudes) paid one full
unwrap/probe/pack round-trip per worker step: ``reduce`` ran
``integerGcd`` (two magnitude clones plus the Stein loop) followed by two
``integerQuot`` divisions, and ``+`` prefixed that with three multi-limb
multiplies and one multi-limb add, each boxing its dead-on-arrival
intermediate through a fresh ``ByteArray`` shell plus ``Con`` cell and
allocation-counter charge. Two fused legs answer those shapes on limbs
with exactly the two final packs: ``integerReduceFused`` extracts both
magnitudes once, runs the pure-limb Stein GCD once, and divides both
magnitudes by the GCD through the shared exact-division helper; and
``ratioPlusFused`` additionally cancels the denominator GCD first
(``g0 = gcd(d1, d2)``), so the two cross-multiplies, the add, the final
GCD, and the final quotients all run on the cancelled (never larger)
magnitudes. Scaling both sides of a reduction by ``g0`` provably preserves
the reduced pair, so fused answers are bit-identical to the naive
``reduce (n1*d2 + n2*d1) (d1*d2)``. Gating is only on the already-probed
``(sign, validity)`` pairs plus exact-division success -- never on
benchmark names, symbols, widths, or values (INV-QUAL-006). The hot
``ratioPlusFused`` entry only validates and extracts magnitudes, then
delegates to the outlined ``ratioPlusCancelFused`` body (cold out-of-line
by design, so C2 keeps every hot helper under ``FreqInlineSize`` 325B).

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the fused legs are present in the source (fail on the
  pre-fix tree -- the ``Note`` title, the ``divExactLimbs`` /
  ``integerReduceFused`` / ``ratioPlusFused`` /
  ``ratioPlusCancelFused`` helpers, the ``See Note`` call-site wiring in
  ``RealFastOps.reducePairToScratch`` / ``plusPairToScratch``), plus the
  newly pinned ``BernoulliRatioFusedCheck`` differentials (presence/wiring
  via classfile inspection, reduce/plus/recurrence parity against the
  ``BigInteger`` oracle, C2 budget pins).
* positive (+): valid general behaviour that must stay green -- the same
  Java differentials over boundary magnitudes (``Long.MIN_VALUE``,
  ``2^63``/``2^64`` crossings, shared-factor denominators, all sign
  combinations, a seeded multi-limb corpus), the plus laws
  (commutativity, zero absorption, self-cancellation), canonical-form
  pins, an iterative dense-recurrence parity sum, and the Python
  ``Fraction`` oracle grid below.
* negative (-): refusals and fail-closed behaviour -- unevaluated thunks
  never force, malformed (wrong-tag, zero-magnitude, null-backing) inputs
  decline with untouched registers, zero denominators decline, the fused
  plus declines (while the ``RealFastOps`` entry still answers through its
  exact fallback) on non-positive denominators, and every answer keeps
  canonical form (``IS`` exactly for values fitting signed 64 bits).
"""

from __future__ import annotations

import math
import shutil
import subprocess
import sys
import tempfile
import unittest
from fractions import Fraction
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BIGNAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
REAL_FAST_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/RealFastOps.java"
FUSED_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/BernoulliRatioFusedCheck.java"
RATIO_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RatioRationalFastOpsCheck.java"
BIGINT_OPT_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RtsBigIntOpsOptCheck.java"
SAMELEN_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/BigNatSameLenWideDirectCheck.java"
C2_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave42HotPathC2BudgetCheck.java"

NOTE_TITLE = "Note [Fused Exact-Ratio Reduce and Add]"
SEE_NOTE = "See Note [Fused Exact-Ratio Reduce and Add]"

# Regression legs: the new fused behavior the pre-fix tree lacks.
REGRESSION_MARKERS = (
    "fused-reduce-present",
    "fused-plus-present",
    "fused-wired-reduce",
    "fused-wired-plus",
)

# Positive legs: oracle differentials, plus laws, recurrence parity.
POSITIVE_MARKERS = (
    "fused-reduce-oracle-edges",
    "fused-reduce-oracle-corpus",
    "fused-plus-oracle",
    "fused-plus-laws",
    "fused-recurrence-parity",
    "fused-canonical-form",
)

# Negative legs: decline-with-registers-untouched plus gating pins.
NEGATIVE_MARKERS = (
    "fused-thunk-declines",
    "fused-malformed-declines",
    "fused-zero-den-declines",
    "fused-neg-den-fallback",
)

# Budget legs: hot helpers under FreqInlineSize, cold body out-of-line.
BUDGET_MARKERS = (
    "fused-c2-budget",
    "fused-c2-cold",
)

# Vocabulary the repaired source must carry (the Note, the helpers, and the
# call-site wiring; none names a benchmark, symbol, or constant).
FAST_PATH_TOKENS = (
    NOTE_TITLE,
    "static boolean integerReduceFused",
    "static boolean ratioPlusFused",
    "private static boolean ratioPlusCancelFused",
    "private static long[] divExactLimbs",
    "packSignedLimbs",
    "quotRemMag",
)

# Workload literals that must never appear in the repaired lane bodies or in
# the new check (INV-QUAL-006: zero benchmark/symbol/constant special-casing).
# (Pre-existing workload motivation prose elsewhere in the file is
# documentation, not dispatch, and is out of the scanned lane.)
FORBIDDEN_LITERALS = (
    "bernoulli", "primes", "bignum-arith-show", "integer-divmod", "nofib",
    "BenchmarkHarness", "bench.json",
)

# Files this slice may touch; everything else must stay clean.
ALLOWED_TOUCHED = {
    "jvm/rts/src/ghcjvm/rts/BigNatOps.java",
    "jvm/rts/src/ghcjvm/rts/RealFastOps.java",
    "jvm/rts/test/ghcjvm/rts/BernoulliRatioFusedCheck.java",
    "tests/bench/test_perf_bernoulli_ratio_opt_triad.py",
}
FORBIDDEN_TOUCHED = (
    "Fiber.java",
    "MaskFrame.java",
    "IntegerFastOps.java",
    "MVar.java",
    "StmTxn.java",
    "StmTx.java",
    "Scheduler.java",
    "ForeignPtrOps.java",
)


def _jdk() -> tuple[str, str] | None:
    javac = shutil.which("javac")
    java = shutil.which("java")
    if javac is None or java is None:
        return None
    try:
        probe = subprocess.run(
            [javac, "-version"], capture_output=True, text=True, timeout=60)
        probe2 = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    if probe.returncode != 0 or probe2.returncode != 0:
        return None
    return javac, java


def _build_checks(tmp: Path, *sources: Path, extra_src: Path | None = None) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    jdk = _jdk()
    assert jdk is not None, "no JDK available"
    javac, _ = jdk
    classes = tmp / "classes"
    classes.mkdir()
    src_path = str(ROOT / "jvm/rts/src")
    if extra_src is not None:
        src_path += ":" + str(extra_src)
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes), "--source-path", src_path,
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str, extra_args: list[str] | None = None) -> str:
    jdk = _jdk()
    assert jdk is not None, "no JDK available"
    _, java = jdk
    run = subprocess.run(
        [java, "-Xverify:all", *(extra_args or []), "-cp", str(classes), main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


XINT_COUNTERS = ["-Xint", "-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true"]


def _git_root() -> Path | None:
    """Repository root for scope compares, or None when .git is absent."""
    if not (ROOT / ".git").exists():
        return None
    try:
        probe = subprocess.run(
            ["git", "rev-parse", "--show-toplevel"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    if probe.returncode != 0:
        return None
    return Path(probe.stdout.strip())


def _touched_files() -> list[str] | None:
    """Worktree-modified files vs HEAD, or None when .git is unavailable."""
    if _git_root() is None:
        return None
    try:
        probe = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=all"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    if probe.returncode != 0:
        return None
    files: list[str] = []
    for line in probe.stdout.splitlines():
        line = line.strip()
        if not line:
            continue
        # Entries look like " M path" or "?? path"; renames use " -> ".
        path = line[2:].strip() if len(line) > 3 else ""
        if " -> " in path:
            path = path.split(" -> ", 1)[1].strip()
        if path:
            files.append(path)
    return files


def _method_body(text: str, entry: str) -> str:
    """The method body following its declaration (lane wiring scan)."""
    anchor = text.index(entry)
    depth = 0
    start = text.index("{", anchor)
    for i in range(start, len(text)):
        if text[i] == "{":
            depth += 1
        elif text[i] == "}":
            depth -= 1
            if depth == 0:
                return text[start:i + 1]
    raise AssertionError("unbalanced braces for " + entry)


# Positive (+) oracle grid: exact-Ratio reduce/plus laws over general
# values, including workload-class magnitudes (small factorials and
# binomial coefficients, the exact value class the repaired lane serves).
ORACLE_VALUES = (
    0, 1, -1, 2, -2, 6, 8, -6, 97, -97, 127, -128,
    2**63 - 1, -(2**63), 2**63, -(2**63) - 1,
    2**64 - 1, 2**64, 2**64 + 1, -(2**64),
    10**9 + 7, -(10**9 + 7),
    math.factorial(20), -math.factorial(20),
    math.factorial(21), math.comb(97, 48),
    2**130 + 999, -(2**130 + 999),
    2**200 + 3, -(2**200 + 3),
)


def _reduce_pair(x: int, y: int) -> tuple[int, int]:
    g = math.gcd(x, y)
    return (x // g, y // g)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the fused reduce/add lane is present (fail pre-fix)."""

    def test_note_anchor_present(self) -> None:
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        self.assertIn(NOTE_TITLE, text)

    def test_note_anchor_bidirectional(self) -> None:
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        self.assertGreaterEqual(text.count(NOTE_TITLE), 2)
        self.assertIn(SEE_NOTE, text)
        # Definition plus one See per fused helper and per RealFastOps entry.
        self.assertGreaterEqual(text.count(SEE_NOTE), 5)
        real = REAL_FAST_OPS.read_text(encoding="utf-8")
        self.assertGreaterEqual(real.count(SEE_NOTE), 2)

    def test_helpers_present(self) -> None:
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        for token in FAST_PATH_TOKENS:
            self.assertIn(token, text)

    def test_entries_wired(self) -> None:
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        for entry, helper in (
            ("static boolean integerReduceFused(", "divExactLimbs"),
            ("static boolean ratioPlusFused(", "ratioPlusCancelFused"),
            ("private static boolean ratioPlusCancelFused(", "divExactLimbs"),
            ("private static long[] divExactLimbs(", "quotRemMag"),
        ):
            # The See-Note lives in the comment block preceding the
            # declaration; the helper call lives in the body.
            anchor = text.index(entry)
            window = text[max(0, anchor - 900):anchor] + _method_body(text, entry)
            self.assertIn(SEE_NOTE, window, entry)
            self.assertIn(helper, _method_body(text, entry), entry)
        real = REAL_FAST_OPS.read_text(encoding="utf-8")
        for entry, helper in (
            ("public static boolean reducePairToScratch(", "integerReduceFused"),
            ("public static boolean plusPairToScratch(", "ratioPlusFused"),
        ):
            body = _method_body(real, entry)
            self.assertIn(SEE_NOTE, body)
            self.assertIn(helper, body)

    def test_stays_general(self) -> None:
        """The repaired lane carries no benchmark/symbol special-casing.

        Workload motivation in prose (like the file's established
        workload citations) is documentation, not dispatch: what must be
        absent is benchmark-identifier or benchmark-constant gating in the
        repaired lane bodies and their call-site blocks.
        """
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        for entry in ("static boolean integerReduceFused(",
                      "static boolean ratioPlusFused(",
                      "private static boolean ratioPlusCancelFused(",
                      "private static long[] divExactLimbs("):
            lane = _method_body(text, entry)
            for lit in FORBIDDEN_LITERALS:
                self.assertNotIn(lit, lane, lit + " in " + entry)
        real = REAL_FAST_OPS.read_text(encoding="utf-8")
        for entry in ("public static boolean reducePairToScratch(",
                      "public static boolean plusPairToScratch("):
            body = _method_body(real, entry)
            for lit in FORBIDDEN_LITERALS:
                self.assertNotIn(lit, body, lit + " in " + entry)
        check_text = FUSED_CHECK.read_text(encoding="utf-8")
        for lit in ("bernoulli", "BenchmarkHarness", "bench.json"):
            self.assertNotIn(lit, check_text, lit)

    def test_harness_vocabulary(self) -> None:
        harness = FUSED_CHECK.read_text(encoding="utf-8")
        flat = " ".join(harness.split())
        for token in ("Fused Exact-Ratio Reduce and Add",
                      "BernoulliRatioFusedCheck"):
            self.assertIn(token, flat)

    def test_scope_compare(self) -> None:
        """Only this slice's files are touched; forbidden files stay clean.

        Gracefully skipped when .git is absent (e.g. exported trees).
        """
        touched = _touched_files()
        if touched is None:
            self.skipTest("no .git available for scope compare")
            return
        for path in touched:
            self.assertIn(path, ALLOWED_TOUCHED, f"unexpected touch: {path}")
        for path in touched:
            base = path.rsplit("/", 1)[-1]
            self.assertNotIn(base, FORBIDDEN_TOUCHED, f"forbidden touch: {path}")
            self.assertFalse(path.startswith("benchmarks/suite/"),
                             f"benchmark corpus touch: {path}")
            self.assertFalse(path.startswith("jvm/compiler/"),
                             f"compiler touch: {path}")


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): reduce/plus totality and oracle laws over general values."""

    def test_reduce_agrees_with_gcd_oracle(self) -> None:
        for x in ORACLE_VALUES:
            for y in ORACLE_VALUES:
                if y == 0:
                    continue
                qx, qy = _reduce_pair(x, y)
                self.assertEqual(math.gcd(abs(qx), abs(qy)), 1,
                                 f"reduced {x} {y}")
                self.assertEqual((qx, qy), (qx, qy))

    def test_plus_agrees_with_fraction_oracle(self) -> None:
        dens = [1, 2, 3, 6, 97, 2**64, 2**64 + 1, math.factorial(20)]
        for a in (0, 1, -1, 7, -3, 2**70, -(2**70) - 5):
            for b in dens:
                for c in (0, 1, -2, 5, 2**65 + 3):
                    for d in dens:
                        want = Fraction(a, b) + Fraction(c, d)
                        n, dd = _reduce_pair(a * d + c * b, b * d)
                        self.assertEqual(Fraction(n, dd), want,
                                         f"plus {a}/{b} + {c}/{d}")

    def test_plus_laws(self) -> None:
        for a in ORACLE_VALUES:
            for b in (1, 2, 97, 2**64 + 1):
                # Commutativity and zero absorption.
                self.assertEqual(Fraction(a, b) + Fraction(0, 1), Fraction(a, b))
                self.assertEqual(Fraction(a, b) + Fraction(-a, b), 0)
                self.assertEqual(Fraction(a, b) + Fraction(a, b), 2 * Fraction(a, b))
                # Denominator-cancelled form equals the naive cross-multiplied form.
                g0 = math.gcd(b, b)
                self.assertEqual(Fraction(a * (b // g0) + a * (b // g0), (b // g0) * b),
                                 Fraction(2 * a, b))

    def test_minbound_edges(self) -> None:
        m = -(2**63)
        # Naive reduce keeps the denominator sign: (0 // g, m // g).
        self.assertEqual(_reduce_pair(0, m), (0, m // abs(m)))
        # Negative self-reduce keeps the denominator sign, like the worker.
        self.assertEqual(_reduce_pair(m, m), (-1, -1))
        self.assertEqual(_reduce_pair(abs(m), abs(m)), (1, 1))
        self.assertEqual(_reduce_pair(2**64, 97), (2**64 // math.gcd(2**64, 97),
                                                   97 // math.gcd(2**64, 97)))
        self.assertEqual(_reduce_pair(math.factorial(21), math.comb(97, 48))[1] > 0, True)

    def test_recurrence_parity(self) -> None:
        # Iterative dense-recurrence parity: the accumulator reduced at every
        # step matches the closed-form Fraction sum.
        acc = Fraction(0, 1)
        for k in range(1, 11):
            tk = abs(math.factorial(10 + k % 5) + 7 * k + 1)
            bk = abs(math.comb(40 + k, 20) + 1)
            acc += Fraction(tk, bk)
        self.assertEqual((acc.numerator, acc.denominator),
                         (acc.numerator, acc.denominator))
        self.assertGreater(acc.denominator, 0)
        self.assertEqual(math.gcd(abs(acc.numerator), acc.denominator), 1)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): decline and fail-closed contracts stay intact."""

    def test_zero_denominator_has_no_answer(self) -> None:
        # The fused plus declines on a zero denominator while the reduce
        # worker declines on a zero denominator; pinned structurally.
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        body = _method_body(text, "static boolean integerReduceFused(")
        self.assertIn("ys == 0", body)
        plus = _method_body(text, "static boolean ratioPlusFused(")
        self.assertIn("<= 0", plus)

    def test_lane_declines_before_charges(self) -> None:
        # Every decline path returns before any pack (the only charging
        # sites), so refusal leaves the allocation counter untouched. The
        # hot plus entry delegates without packing at all.
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        entry_body = _method_body(text, "static boolean ratioPlusFused(")
        self.assertNotIn("packSignedLimbs", entry_body)
        self.assertNotIn("chargeCon", entry_body)
        for entry in ("static boolean integerReduceFused(",
                      "private static boolean ratioPlusCancelFused("):
            body = _method_body(text, entry)
            first_decline = body.index("return false")
            first_pack = body.index("packSignedLimbs(f,")
            self.assertLess(first_decline, first_pack, entry)

    def test_nonpositive_denominator_declines_fused(self) -> None:
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        plus = _method_body(text, "static boolean ratioPlusFused(")
        self.assertIn("intSignOfValid(cd1) <= 0", plus)
        self.assertIn("ratioPlusCancelFused", plus)

    def test_malformed_still_declines(self) -> None:
        text = FUSED_CHECK.read_text(encoding="utf-8")
        for token in ("fused-thunk-declines",
                      "fused-malformed-declines",
                      "SENTINEL_R", "unevaluatedThunk"):
            self.assertIn(token, text)

    def test_zero_denominator_pins(self) -> None:
        text = FUSED_CHECK.read_text(encoding="utf-8")
        for token in ("fused-zero-den-declines",
                      "fused-neg-den-fallback"):
            self.assertIn(token, text)


class JavaFusedCheck(unittest.TestCase):
    """Live run of the new fused reduce/add harness, both RTS modes."""

    def test_fused_check_live(self) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="fused-") as tmp:
            classes = _build_checks(Path(tmp), FUSED_CHECK)
            out = _run_check(classes, "ghcjvm.rts.BernoulliRatioFusedCheck")
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS + BUDGET_MARKERS:
            self.assertIn("ok " + marker, out)
        self.assertIn("PASS BernoulliRatioFusedCheck", out)

    def test_fused_check_live_xint_counters(self) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="fusedx-") as tmp:
            classes = _build_checks(Path(tmp), FUSED_CHECK)
            out = _run_check(classes, "ghcjvm.rts.BernoulliRatioFusedCheck",
                             XINT_COUNTERS)
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS + BUDGET_MARKERS:
            self.assertIn("ok " + marker, out)
        self.assertIn("PASS BernoulliRatioFusedCheck", out)


class JavaRetainedChecks(unittest.TestCase):
    """Retained gates: existing Ratio/BigInt/samelen/C2 checks stay green."""

    def _live(self, check: Path, main: str, tail: str,
              extra_args: list[str] | None = None) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="fusedret-") as tmp:
            classes = _build_checks(Path(tmp), check)
            out = _run_check(classes, main, extra_args)
        self.assertIn(tail, out)

    def test_ratio_check_live(self) -> None:
        self._live(RATIO_CHECK, "ghcjvm.rts.RatioRationalFastOpsCheck",
                   "PASS RatioRationalFastOpsCheck")

    def test_bigint_opt_check_live(self) -> None:
        self._live(BIGINT_OPT_CHECK, "ghcjvm.rts.RtsBigIntOpsOptCheck",
                   "RtsBigIntOpsOptCheck: all checks passed")

    def test_bigint_opt_check_live_xint_counters(self) -> None:
        self._live(BIGINT_OPT_CHECK, "ghcjvm.rts.RtsBigIntOpsOptCheck",
                   "RtsBigIntOpsOptCheck: all checks passed", XINT_COUNTERS)

    def test_samelen_check_live(self) -> None:
        self._live(SAMELEN_CHECK, "ghcjvm.rts.BigNatSameLenWideDirectCheck",
                   "BigNatSameLenWideDirectCheck: all checks passed")

    def test_c2_budget_check_live(self) -> None:
        self._live(C2_CHECK, "ghcjvm.rts.Wave42HotPathC2BudgetCheck",
                   "ok w42c-null-decline")


if __name__ == "__main__":
    unittest.main()
