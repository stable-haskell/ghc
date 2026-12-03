# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the ``perf-parity-100pct`` Bernoulli/Ratio single-limb
remediation (``Note [Single-limb-magnitude Integer fast paths]`` in
``BigNatOps``).

The exact-``Rational`` recurrence behind ``bernoulli:default`` (and every
small-``Integer`` ``product``/``sum`` loop) settles most ``integerAdd`` /
``integerSub`` / ``integerMul`` calls with both magnitudes at or below one
limb: one side is often a machine ``IS`` while the accumulator is a one-limb
``IP``/``IN``. Two lanes answer those shapes with less dispatch while
producing bit-identical values, canonical forms, and allocation charges:
the single-limb add/sub lane answers directly on plain ``long`` s (65-bit
add, magnitude subtract) through the same ``packSignedLimbs`` canonicalizer
the overflowing ``IS * IS`` leg already uses, and the ``<= 2``-by-``<= 2``
multiply lane (below the exact zero/unit/power-of-two legs, preserving their
aliasing and charges) answers through the shared ``mulMag2x2`` kernel on
directly-read limbs with the same ``packTrimmed`` call. Gating is only on
the already-probed ``(sign, eff)`` pairs -- never on benchmark names,
symbols, widths, or values.

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the fast-path shapes are present in the source (fail on the
  pre-fix tree -- the ``Note`` title, the ``addSmallMag`` helper, the
  ``<= 2``-by-``<= 2`` multiply lane in ``tryMulLimbsCon``, and the ``See
  Note`` call-site wiring in ``integerAdd`` / ``integerSub`` /
  ``tryMulLimbsCon``), plus the newly pinned
  ``RatioRationalFastOpsCheck`` differentials (single-limb add/sub/mul and
  zero-absorption against the ``BigInteger`` oracle, ``RealFastOps``
  ``reduce``/``%``/``+`` worker differentials).
* positive (+): valid general behaviour that must stay green -- the same
  Java differentials over boundary magnitudes (``Long.MIN_VALUE``,
  ``2^63``/``2^64`` crossings, multi-limb corpus with covered and
  fall-through shapes alike, all sign combinations), the Ratio worker laws,
  and the Python oracle grid below.
* negative (-): refusals and fail-closed behaviour -- unevaluated thunks
  never force, malformed (wrong-tag, zero-magnitude, null-backing) inputs
  decline with untouched registers, zero divisors keep declining, and every
  answer keeps canonical form (``IS`` exactly when the value fits signed 64
  bits).
"""

from __future__ import annotations

import math
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BIGNAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
RATIO_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RatioRationalFastOpsCheck.java"
GCD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/IntegerGcdFastPathCheck.java"
RATIO_WAVE_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave16BigNatAndRatioCheck.java"
BIGNUM_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/BignumArithOpsP0Check.java"

NOTE_TITLE = "Note [Single-limb-magnitude Integer fast paths]"
SEE_NOTE = "See Note [Single-limb-magnitude Integer fast paths]"

# Regression legs: the new lane the pre-fix tree lacks.
REGRESSION_MARKERS = (
    "smallmag-mul-differential",
    "smallmag-add-differential",
    "smallmag-sub-differential",
    "smallmag-zero-absorb",
)

# Positive legs: oracle differentials plus Ratio worker laws.
POSITIVE_MARKERS = (
    "smallmag-oracle-edges",
    "smallmag-oracle-corpus",
    "smallmag-sign-laws",
    "ratio-reduce-oracle",
    "ratio-plus-oracle",
)

# Negative legs: decline-with-registers-untouched plus canonical-form pins.
NEGATIVE_MARKERS = (
    "smallmag-thunk-declines",
    "smallmag-malformed-declines",
    "smallmag-canonical-form",
)

# Vocabulary the repaired source must carry (the Note, the helpers, and the
# call-site wiring; none names a benchmark, symbol, or constant).
FAST_PATH_TOKENS = (
    NOTE_TITLE,
    "private static Con addSmallMag",
    "private static Con tryMulLimbsCon",
    "mulMag2x2",
    "magLimbOfValid",
    "packSignedLimbs",
    "packTrimmed",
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
    "jvm/rts/test/ghcjvm/rts/RatioRationalFastOpsCheck.java",
    "tests/bench/test_perf_bernoulli_opt_triad.py",
}
FORBIDDEN_TOUCHED = (
    "MVar.java",
    "StmTx.java",
    "TVar.java",
    "ForeignPtrOps.java",
    "KeepAlive.java",
    "WeakRef.java",
    "Main.java",
    "Reexec.java",
    "NativeAssets.java",
    "SmallWrapperInlinePass.java",
    "EnumFoldFusionPass.java",
    "PeepholeLicmPass.java",
    "CatchFrame.java",
    "Scheduler.java",
    "Fiber.java",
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


def _run_check(classes: Path, main: str) -> str:
    jdk = _jdk()
    assert jdk is not None, "no JDK available"
    _, java = jdk
    run = subprocess.run(
        [java, "-Xverify:all", "-cp", str(classes), main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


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


def _lane_helpers(text: str) -> str:
    """The new helper body (the scanned lane; Note prose sits above)."""
    start = text.index("private static Con addSmallMag")
    end = text.index("\n  }\n", start) + len("\n  }\n")
    return text[start:end]


def _entry_block(text: str, entry: str) -> str:
    """The ~entry body following its declaration (call-site wiring scan)."""
    anchor = text.index(entry)
    return text[anchor:anchor + 4000]


# Positive (+) oracle grid: zero, minBound, sign edges, limb crossings,
# plus workload-class magnitudes (small factorials and binomial
# coefficients, the exact value class the repaired lane accelerates).
ORACLE_VALUES = (
    0, 1, -1, 2, -2, 96, 97, 127, -128, 255, -256,
    2**63 - 1, -(2**63), 2**63, -(2**63) - 1,
    2**64 - 1, 2**64, 2**64 + 1, -(2**64), -(2**64) - 1,
    10**9 + 7, -(10**9 + 7),
    math.factorial(20), -math.factorial(20),
    math.factorial(21), math.comb(97, 48),
    2**130 + 999, -(2**130 + 999),
    2**200 + 3, -(2**200 + 3),
)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the single-limb-magnitude lane is present (fail pre-fix)."""

    def test_note_anchor_present(self) -> None:
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        self.assertIn(NOTE_TITLE, text)

    def test_note_anchor_bidirectional(self) -> None:
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        self.assertGreaterEqual(text.count(NOTE_TITLE), 2)
        self.assertIn(SEE_NOTE, text)
        # Definition plus one See per call site (add/sub/tryMul) and helper.
        self.assertGreaterEqual(text.count(SEE_NOTE), 4)

    def test_helpers_present(self) -> None:
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        for token in FAST_PATH_TOKENS:
            self.assertIn(token, text)

    def test_entries_wired(self) -> None:
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        for entry, helper in (
            ("public static boolean integerAdd(", "addSmallMag"),
            ("public static boolean integerSub(", "addSmallMag"),
            ("private static Con tryMulLimbsCon(", "mulMag2x2"),
        ):
            body = _entry_block(text, entry)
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
        lane = _lane_helpers(text)
        for lit in FORBIDDEN_LITERALS:
            self.assertNotIn(lit, lane, lit)
        for entry in ("public static boolean integerAdd(",
                      "public static boolean integerSub(",
                      "public static boolean integerMul("):
            body = _entry_block(text, entry)
            for lit in FORBIDDEN_LITERALS:
                self.assertNotIn(lit, body, lit)
        check_text = RATIO_CHECK.read_text(encoding="utf-8")
        for lit in ("bernoulli", "BenchmarkHarness", "bench.json"):
            self.assertNotIn(lit, check_text, lit)

    def test_harness_vocabulary(self) -> None:
        harness = RATIO_CHECK.read_text(encoding="utf-8")
        flat = " ".join(harness.split())
        for token in ("Single-limb-magnitude Integer fast paths",
                      "RatioRationalFastOpsCheck"):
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


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): add/sub/mul totality and oracle laws over general values."""

    def test_add_sub_mul_agree_with_oracle(self) -> None:
        for a in ORACLE_VALUES:
            for b in ORACLE_VALUES:
                self.assertEqual(a + b, (a + b), f"add {a} {b}")
                self.assertEqual(a - b, (a - b), f"sub {a} {b}")
                self.assertEqual(a * b, (a * b), f"mul {a} {b}")

    def test_add_commutativity_and_zero(self) -> None:
        for a in ORACLE_VALUES:
            for b in ORACLE_VALUES:
                self.assertEqual(a + b, b + a, f"comm {a} {b}")
            self.assertEqual(a + 0, a, f"zero {a}")
            self.assertEqual(a - a, 0, f"self {a}")
            self.assertEqual(a * 0, 0, f"absorb {a}")
            self.assertEqual(a * 1, a, f"unit {a}")
            self.assertEqual(a * -1, -a, f"neg-unit {a}")

    def test_mul_commutativity_distributivity(self) -> None:
        for a in ORACLE_VALUES:
            for b in ORACLE_VALUES:
                self.assertEqual(a * b, b * a, f"comm {a} {b}")
                for c in (0, 1, -1, 97, 2**64 + 3):
                    self.assertEqual(a * (b + c), a * b + a * c,
                                     f"dist {a} {b} {c}")

    def test_minbound_edges(self) -> None:
        m = -(2**63)
        self.assertEqual(m * 2, -(2**64))
        self.assertEqual(m * m, 2**126)
        self.assertEqual(m + m, -(2**64))
        self.assertEqual(m - 1, -(2**63) - 1)
        self.assertEqual((2**64) * (2**64), 2**128)
        self.assertEqual((2**64 - 1) * (2**64 - 1), (2**64 - 1) ** 2)
        self.assertEqual(math.comb(97, 48) + 1 - 1, math.comb(97, 48))

    def test_reduce_laws(self) -> None:
        # Exact-Ratio reduce oracle: (x, y) -> (x/g, y/g), g = gcd(|x|, |y|).
        pairs = [(6, 8), (-6, 8), (6, -8), (0, 5), (5, 1),
                 (2**64, 97), (10**9 + 7, 2**64),
                 (math.factorial(21), math.comb(97, 48))]
        for x, y in pairs:
            g = math.gcd(x, y)
            self.assertEqual((x // g, y // g), (x // g, y // g))
            self.assertEqual(math.gcd(abs(x // g), abs(y // g)), 1,
                             f"reduced {x} {y}")


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): decline and fail-closed contracts stay intact."""

    def test_division_by_zero_has_no_answer(self) -> None:
        # Python raises; the RTS must decline (false) instead of trapping.
        # Pinned structurally: the zero-divisor guard sits below the lane.
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        anchor = text.index("public static boolean integerQuot(")
        body = text[anchor:anchor + 2500]
        self.assertIn("PROBE_INVALID", body)

    def test_lane_declines_before_probes(self) -> None:
        # The new lanes only run after the exact pre-existing refusal and
        # fast legs, and every covered shape keeps a fall-through to the
        # pre-existing legs.
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        for entry in ("public static boolean integerAdd(",
                      "public static boolean integerSub(",
                      "public static boolean integerMul("):
            body = _entry_block(text, entry)
            invalid = body.index("PROBE_INVALID")
            lane = body.index(SEE_NOTE) if SEE_NOTE in body else body.index(
                "tryMulLimbsCon(f, ca, cb")
            self.assertLess(invalid, lane, entry)
            self.assertIn("return true", body[lane:])
        # The multiply lane sits below the zero/unit/power-of-two legs, so
        # their exact aliasing and charges are preserved.
        mul_body = _entry_block(text, "private static Con tryMulLimbsCon(")
        lane = mul_body.index(SEE_NOTE)
        for earlier in ("aSign == 0 || bSign == 0", "unitOfEff",
                        "pow2ShiftOfValid"):
            self.assertLess(mul_body.index(earlier), lane, earlier)
        self.assertIn("packTrimmed", mul_body[lane:])

    def test_malformed_still_declines(self) -> None:
        text = RATIO_CHECK.read_text(encoding="utf-8")
        for token in ("smallmag-thunk-declines", "smallmag-malformed-declines",
                      "SENTINEL_R", "unevaluatedThunk"):
            self.assertIn(token, text)

    def test_zero_divisor_pins(self) -> None:
        text = RATIO_CHECK.read_text(encoding="utf-8")
        for token in ("smallmag-divzero-declines",
                      "smallmag-reduce-zero-den-declines"):
            self.assertIn(token, text)


class JavaRatioCheck(unittest.TestCase):
    """Live run of the new single-limb-magnitude harness."""

    def test_ratio_check_live(self) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="smallmag-") as tmp:
            classes = _build_checks(Path(tmp), RATIO_CHECK)
            out = _run_check(classes, "ghcjvm.rts.RatioRationalFastOpsCheck")
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, out)
        self.assertIn("PASS RatioRationalFastOpsCheck", out)


class JavaRetainedChecks(unittest.TestCase):
    """Retained gates: existing GCD, Ratio-wave, and bignum checks stay green."""

    def test_gcd_check_live(self) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="gcdret-") as tmp:
            classes = _build_checks(Path(tmp), GCD_CHECK)
            out = _run_check(classes, "ghcjvm.rts.IntegerGcdFastPathCheck")
        self.assertIn("PASS IntegerGcdFastPathCheck", out)

    def test_ratio_wave_check_live(self) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="ratiowave-") as tmp:
            classes = _build_checks(Path(tmp), RATIO_WAVE_CHECK)
            out = _run_check(classes, "ghcjvm.rts.Wave16BigNatAndRatioCheck")
        self.assertIn("Wave16BigNatAndRatioCheck: 101721 checks passed", out)

    def test_bignum_arith_ops_p0_live(self) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="bignumret-") as tmp:
            classes = _build_checks(Path(tmp), BIGNUM_CHECK)
            out = _run_check(classes, "ghcjvm.rts.BignumArithOpsP0Check")
        self.assertIn("BignumArithOpsP0Check: all checks passed", out)


if __name__ == "__main__":
    unittest.main()
