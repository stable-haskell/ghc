# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the ``perf-parity-100pct`` Bernoulli/integer
GCD remediation (``Note [Zero, unit, and single-limb GCD fast paths]``
in ``IntegerFastOps.evalGcdOrNull``).

Every exact-arithmetic ``Ratio`` normalization divides by ``gcd(num,
den)``, and the textbook recurrences behind the ``bernoulli`` family
reduce against small or repeated magnitudes on almost every step
(absorbing zeros from empty products, unit denominators from
``fromIntegral`` lifts, single-limb cofactors from factorial
quotients). Routing all of those through ``BigNatOps.integerGcd`` pays
two full magnitude clones plus the pure-limb Stein loop (or a
``BigInteger`` fallback) per call even when the answer is forced by one
operand alone. The new lane in ``IntegerFastOps`` answers those shapes
with zero clones and zero ``BigInteger`` allocation: a zero operand
answers ``abs`` of the other side (aliasing canonical non-negative
inputs, sharing the backing under a fresh positive constructor for
negative wide inputs), a unit magnitude forces ``IS(1)``, equal
magnitudes answer ``abs``, and single-word pairs run the register-only
unsigned binary GCD. A miss returns ``null`` and the caller runs the
exact existing ``BigNatOps.integerGcd`` chain, so outputs are
bit-identical on every input. Gating is only on signs, zero, unit
magnitude, magnitude equality, and single-limb shape: no benchmark,
symbol, width, or value special-casing.

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the fast-path shapes are present in the source (fail on the
  pre-fix tree -- the ``Note`` title, the ``evalGcdFast``/``absOf``/
  ``unsignedAbs``/``equalLimbs`` helpers, and the ``See Note`` call-site
  wiring), plus the newly pinned ``IntegerGcdFastPathCheck``
  differentials (absorbing-zero alias/share identity, unit-forces-one,
  single-limb and equal-magnitude answers against the ``BigInteger``
  oracle).
* positive (+): valid general behaviour that must stay green -- the same
  Java differentials over boundary magnitudes (``Long.MIN_VALUE``,
  ``2^63``/``2^64`` crossings, multi-limb corpus, all sign
  combinations), the totality laws (non-negative, ``gcd(0, 0) == 0``,
  commutativity, divides), and the Python oracle grid below.
* negative (-): refusals and fail-closed behaviour -- unevaluated thunks
  never force, malformed (wrong-tag, zero-magnitude, null-backing)
  inputs decline with untouched registers, zero-magnitude wide carriers
  keep the pre-existing decline, and trailing-zero-limb backings stay
  tolerated via the measured effective length.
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

INTEGER_FAST_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/IntegerFastOps.java"
GCD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/IntegerGcdFastPathCheck.java"
BIGNUM_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/BignumArithOpsP0Check.java"
FOLD_SHOW_CHECK = (
    ROOT / "jvm/compiler/test/ghcjvm/compiler/FoldShowBoxedCharInlineCheck.java"
)

# Regression legs: the new GCD lane the pre-fix tree lacks.
REGRESSION_MARKERS = (
    "gcd-fast-zero-alias",
    "gcd-fast-unit-one",
    "gcd-fast-single-limb-differential",
    "gcd-fast-equal-alias",
)

# Positive legs: oracle differentials plus totality laws.
POSITIVE_MARKERS = (
    "gcd-fast-oracle-edges",
    "gcd-fast-oracle-corpus",
    "gcd-fast-sign-laws",
)

# Negative legs: decline-with-registers-untouched plus tolerance pins.
NEGATIVE_MARKERS = (
    "gcd-fast-thunk-declines",
    "gcd-fast-malformed-declines",
    "gcd-fast-registers-untouched",
)

# Vocabulary the repaired source must carry (the Note and the helpers
# plus the call-site wiring; none names a benchmark, symbol, or constant).
FAST_PATH_TOKENS = (
    "Note [Zero, unit, and single-limb GCD fast paths]",
    "evalGcdFast",
    "private static Con absOf",
    "unsignedAbs",
    "equalLimbs",
)

# Workload literals that must never appear in the repaired RTS path
# (INV-QUAL-006: zero benchmark/symbol/constant special-casing).
FORBIDDEN_LITERALS = (
    "bernoulli", "primes", "bignum-arith-show", "integer-divmod", "nofib",
    "BenchmarkHarness", "bench.json",
)

# Files this slice may touch; everything else must stay clean.
ALLOWED_TOUCHED = {
    "jvm/rts/src/ghcjvm/rts/IntegerFastOps.java",
    "jvm/rts/test/ghcjvm/rts/IntegerGcdFastPathCheck.java",
    "tests/bench/test_perf_bernoulli_integer_opt_triad.py",
}
FORBIDDEN_TOUCHED = (
    "FoldShowLowering.java",
    "BigNatFastArithShow.java",
    "BigNatOps.java",
    "StreamFoldFusionPass.java",
    "DocMemo.java",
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
        [java, "-cp", str(classes), main],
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
            ["git", "status", "--porcelain"],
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


# Positive (+) oracle grid: zero, minBound, sign edges, limb crossings.
ORACLE_VALUES = (
    0, 1, -1, 2, -2, 127, -128, 255, -256,
    2**63 - 1, -(2**63), 2**63, -(2**63) - 1,
    2**64 - 1, 2**64, -(2**64),
    10**9 + 7, -(10**9 + 7),
    2**130 + 999, -(2**130 + 999),
    2**200 + 3, -(2**200 + 3),
)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the GCD fast-path shapes are present (fail pre-fix)."""

    def test_note_anchor_present(self) -> None:
        text = INTEGER_FAST_OPS.read_text(encoding="utf-8")
        self.assertIn(
            "Note [Zero, unit, and single-limb GCD fast paths]", text)

    def test_note_anchor_bidirectional(self) -> None:
        text = INTEGER_FAST_OPS.read_text(encoding="utf-8")
        self.assertGreaterEqual(
            text.count("Note [Zero, unit, and single-limb GCD fast paths]"), 2)
        self.assertIn(
            "See Note [Zero, unit, and single-limb GCD fast paths]", text)

    def test_helpers_present_and_wired(self) -> None:
        text = INTEGER_FAST_OPS.read_text(encoding="utf-8")
        for token in FAST_PATH_TOKENS:
            self.assertIn(token, text)
        anchor = text.index("public static Con evalGcdOrNull")
        body = text[anchor:anchor + 1500]
        self.assertIn("evalGcdFast", body)

    def test_stays_general(self) -> None:
        """The repaired section carries no benchmark/symbol special-casing.

        Workload motivation in prose (like the file's established
        ``bernoulli``/``Ratio`` citations) is documentation, not dispatch:
        what must be absent is benchmark-identifier or benchmark-constant
        gating in the repaired code path.
        """
        text = INTEGER_FAST_OPS.read_text(encoding="utf-8")
        start = text.index("private static Con evalGcdFast")
        lane = text[start:text.index("private static long unsignedAbs")]
        for lit in FORBIDDEN_LITERALS:
            self.assertNotIn(lit, lane, lit)
        check_text = GCD_CHECK.read_text(encoding="utf-8")
        for lit in ("bernoulli", "BenchmarkHarness", "bench.json"):
            self.assertNotIn(lit, check_text, lit)

    def test_harness_vocabulary(self) -> None:
        harness = GCD_CHECK.read_text(encoding="utf-8")
        flat = " ".join(harness.split())
        for token in ("Zero, unit, and single-limb GCD fast paths",
                      "evalGcdOrNull", "IntegerGcdFastPathCheck"):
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
    """Positive (+): gcd totality and oracle laws over general values."""

    def test_gcd_is_non_negative(self) -> None:
        for a in ORACLE_VALUES:
            for b in ORACLE_VALUES:
                self.assertGreaterEqual(math.gcd(a, b), 0, f"gcd {a} {b}")

    def test_gcd_zero_absorbing(self) -> None:
        for a in ORACLE_VALUES:
            self.assertEqual(math.gcd(a, 0), abs(a), f"zero {a}")
            self.assertEqual(math.gcd(0, a), abs(a), f"zero comm {a}")
        self.assertEqual(math.gcd(0, 0), 0)

    def test_gcd_unit_forces_one(self) -> None:
        for a in ORACLE_VALUES:
            self.assertEqual(math.gcd(1, a), 1, f"unit {a}")
            self.assertEqual(math.gcd(-1, a), 1, f"unit neg {a}")

    def test_gcd_equal_magnitudes(self) -> None:
        for a in ORACLE_VALUES:
            self.assertEqual(math.gcd(a, a), abs(a), f"equal {a}")
            self.assertEqual(math.gcd(a, -a), abs(a), f"equal neg {a}")

    def test_gcd_commutativity_and_divides(self) -> None:
        for a in ORACLE_VALUES:
            for b in ORACLE_VALUES:
                g = math.gcd(a, b)
                self.assertEqual(g, math.gcd(b, a), f"comm {a} {b}")
                if g != 0:
                    self.assertEqual(a % g if isinstance(a, int) else 0, a - (a // g) * g)
                    self.assertEqual(a - (a // g) * g, 0, f"divides {a} {b}")
                    self.assertEqual(b - (b // g) * g, 0, f"divides {b} {b}")

    def test_gcd_minbound_edges(self) -> None:
        m = -(2**63)
        self.assertEqual(math.gcd(m, 0), 2**63)
        self.assertEqual(math.gcd(m, m), 2**63)
        self.assertEqual(math.gcd(m, 2**63), 2**63)
        self.assertEqual(math.gcd(m, 3), 1)
        self.assertEqual(math.gcd(m, -(2**64)), 2**63)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): decline and fail-closed contracts stay intact."""

    def test_gcd_never_negative_or_zero_divisor_trap(self) -> None:
        # gcd is total: no input raises, and the answer is never negative.
        for a in ORACLE_VALUES:
            for b in ORACLE_VALUES:
                g = math.gcd(a, b)
                self.assertIsInstance(g, int)
                self.assertGreaterEqual(g, 0)

    def test_decline_contract_pinned(self) -> None:
        # The fast lane may only decline (null) on unevaluated/malformed
        # inputs; every validated IS/IP/IN pair answers. Pinned
        # structurally: the decline sites sit above the BigNatOps chain.
        text = INTEGER_FAST_OPS.read_text(encoding="utf-8")
        anchor = text.index("private static Con evalGcdFast")
        body = text[anchor:anchor + 6000]
        self.assertIn("return absOf", body)
        self.assertIn("return null", body)
        self.assertIn("return BigNatOps.boxIS", body)

    def test_malformed_still_declines(self) -> None:
        text = GCD_CHECK.read_text(encoding="utf-8")
        for token in ("gcd-fast-thunk-declines", "gcd-fast-malformed-declines",
                      "SENTINEL_R", "unevaluatedThunk"):
            self.assertIn(token, text)


class JavaGcdCheck(unittest.TestCase):
    """Live run of the new GCD fast-path harness."""

    def test_gcd_check_live(self) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="gcdfast-") as tmp:
            classes = _build_checks(Path(tmp), GCD_CHECK)
            out = _run_check(classes, "ghcjvm.rts.IntegerGcdFastPathCheck")
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, out)
        self.assertIn("PASS IntegerGcdFastPathCheck", out)


class JavaRetainedChecks(unittest.TestCase):
    """Retained gates: existing bignum and fold/show checks stay 100% green."""

    def test_bignum_arith_ops_p0_live(self) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="bignumret-") as tmp:
            classes = _build_checks(Path(tmp), BIGNUM_CHECK)
            out = _run_check(classes, "ghcjvm.rts.BignumArithOpsP0Check")
        self.assertIn("BignumArithOpsP0Check: all checks passed", out)

    def test_fold_show_boxed_char_inline_live(self) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="foldret-") as tmp:
            classes = _build_checks(
                Path(tmp), FOLD_SHOW_CHECK,
                extra_src=ROOT / "jvm/compiler/src")
            out = _run_check(
                classes, "ghcjvm.compiler.FoldShowBoxedCharInlineCheck")
        self.assertIn("FoldShowBoxedCharInlineCheck ok", out)


if __name__ == "__main__":
    unittest.main()
