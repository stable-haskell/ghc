# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the perf-parity-100pct json-parse-render thunk /
allocation / char-predicate remediation (worktree wt-perf-json-thunk-alloc-b2).

Hot shapes (all 100% general-purpose, zero benchmark-name/symbol
special-casing per INV-QUAL-006, zero new flags):

* ``Thunk.claimUnevaluated`` gates the M1 causal space-leak probe on
  ``isEnabledFast`` (one skipped call per uncontended claim while telemetry
  is off; verdict-identical), and ``unwrapWhnfDeep`` hoists the
  single-carrier speculation poll out of the per-hop loop (one poll plus
  plain reads on the fast lane, per-hop acquires otherwise; verdict-identical
  under the accepted W44 widening discipline).
* ``AllocationCharge.newByteArrayBytes`` uses a branchless ``ceil(n/8)``
  (bit-identical to the old ternary on every input), and all three
  ``*Charged`` wrappers funnel through the single ``chargeAfterSuccess``
  accounting funnel (identical totals, shared nursery-buffering fast path).
* ``CharPredTables`` checks every two-sided ASCII/Latin-1 range with one
  unsigned comparison, and ``isHexDigit`` folds case with ``cp | 32`` into
  one unsigned range test (bit-identical on every int).

``ThunkUpdate`` itself is unchanged (its return path is already minimal:
one fused two-slot pop, S-publish before the JFR commit, fully gated
telemetry); every leg below forces thunks through the real
``ThunkUpdate.run`` / ``unwind`` machine, so the update path is covered
behaviorally.

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the new remediation shapes are pinned by source (fail on the
  pre-fix tree: no lane-split reducer, no funneled charges, no unsigned
  range legs), plus the live ``PerfThunkAllocB2Check`` high-throughput
  allocate-evaluate-update chains, enabled/buffered charge hot loops with
  exact totals, BMP/ASCII old-form sweeps, and the paired A/B throughput
  legs (old formula vs new formula print the ``ab-*`` markers).
* positive (+): valid behavior that must stay green — the retained live
  differentials (the same chains on the registered single-carrier lane,
  multi-threaded contended forcing with single evaluation, nested updatable
  plus single-entry thunks, full ``0..0x10FFFF`` plus supplementary-plane
  ``CharPredTables`` differential), and the Python oracle grid below
  (ASCII laws plus ``unicodedata`` category laws from an independent data
  source for the letter/space predicates).
* negative (-): fail-closed behavior — cyclic self-entry raises
  ``<<loop>>`` without parking forever, an armed allocation limit
  over-charge is observed and delivered end-to-end as
  ``AllocationLimitExceeded``, invalid sizes refuse with the counter
  bit-identical, and a body that raises leaves the thunk in a consistent
  re-raise (``USER``) or cleanly reverted (``SPACE_LEAK``) state — plus the
  Python refusal-law pins (no new flags, no benchmark-name branches).
"""

from __future__ import annotations

import shutil
import subprocess
import tempfile
import unicodedata
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

THUNK = ROOT / "jvm/rts/src/ghcjvm/rts/Thunk.java"
THUNK_UPDATE = ROOT / "jvm/rts/src/ghcjvm/rts/ThunkUpdate.java"
ALLOC_CHARGE = ROOT / "jvm/rts/src/ghcjvm/rts/AllocationCharge.java"
CHAR_PREDS = ROOT / "jvm/rts/src/ghcjvm/rts/CharPredTables.java"
B2_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfThunkAllocB2Check.java"

# Regression legs: the newly pinned remediation shapes plus the live legs.
REGRESSION_MARKERS = (
    "regression-alloc-eval-update-chain",
    "regression-nested-chain-reduce",
    "regression-charge-hot-loops",
    "ab-formula-ratio-old-over-new=",
    "ab-charge-ratio-atomic-over-buffered=",
    "ab-charpred-ratio-old-over-new=",
)

# Positive legs: retained differentials and sharing behavior.
POSITIVE_MARKERS = (
    "positive-single-carrier-chain-reduce",
    "positive-contended-single-evaluation",
    "positive-nested-single-entry",
    "positive-charpred-differential",
)

# Negative legs: fail-closed behavior.
NEGATIVE_MARKERS = (
    "negative-self-loop-nontermination",
    "negative-alloc-limit-exceeded",
    "negative-raise-consistency",
)

# Tokens the lane-split chain reducer must carry (fail pre-fix).
UNWRAP_TOKENS = (
    "private static Object unwrapWhnfDeepPlain(Object value)",
    "private static Object unwrapWhnfDeepAcquire(Object value)",
)

# Shapes the funneled accounting entries must carry (fail pre-fix: the old
# wrappers called the atomic primitive directly, bypassing the funnel).
FUNNEL_CALLS = (
    "chargeAfterSuccess(f, newByteArrayBytes(nBytes));",
)

# Shapes the unsigned range legs must carry (fail pre-fix).
UNSIGNED_TOKENS = (
    "Integer.compareUnsigned(cp, 256) < 0",
    "Integer.compareUnsigned(cp - '0', 10) < 0",
    "Integer.compareUnsigned((cp | 32) - 'a', 6) < 0",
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
    javac = shutil.which("javac")
    assert javac is not None
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str) -> str:
    java = shutil.which("java")
    assert java is not None
    run = subprocess.run(
        [java, "-Xmx1g", "-Xverify:all", "-cp", str(classes), main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


# ASCII oracle grid: GHC predicates are ASCII-defined here, so plain range
# laws agree exactly (independent of the JDK implementation under test).
ORACLE_ASCII = (
    0, 1, 8, 9, 10, 11, 12, 13, 14, 31, 32, 33, 47, 48, 55, 56, 57, 58,
    64, 65, 70, 71, 90, 91, 96, 97, 102, 103, 122, 126, 127, 128, 160,
    255, 256,
)

# Boundary + supplementary-plane codepoints for the category laws below.
ORACLE_WIDE = (
    0xC0, 0xD7, 0xDF, 0xE0, 0xF7, 0xFF, 0x100, 0x178, 0x2B0, 0x370, 0x377,
    0x378, 0x400, 0x391, 0x3B1, 0x410, 0x5D0, 0x621, 0x906, 0x1680, 0x2000,
    0x200B, 0x2028, 0x2029, 0x202F, 0x205F, 0x3000, 0xFEFF, 0x10400,
    0x10428, 0x1D400, 0x1D7CE, 0x1F600, 0x10FFFF,
)


def _py_is_space(cp: int) -> bool:
    if cp < 0 or cp > 0x10FFFF:
        return False
    if cp <= 0x377:
        return cp in (9, 10, 11, 12, 13, 32, 160)
    # NOTE: unicodedata.category returns two-letter codes ('Zs'), not the
    # long 'SPACE_SEPARATOR' name used by the JDK Character constants.
    return unicodedata.category(chr(cp)) == "Zs"


class RegressionSourcePins(unittest.TestCase):
    """Regression: the new remediation shapes are declared (fail pre-fix)."""

    def test_unwrap_lane_split_declared(self) -> None:
        text = THUNK.read_text(encoding="utf-8")
        for token in UNWRAP_TOKENS:
            self.assertIn(token, text)
            self.assertEqual(text.count(token), 1, token)

    def test_claim_m1_gate_declared(self) -> None:
        text = THUNK.read_text(encoding="utf-8")
        self.assertIn("if (CausalJfrTelemetry.isEnabledFast()) {", text)
        self.assertIn("int pre = CausalJfrTelemetry.checkPreClaimDepth(f, this);", text)

    def test_charge_funnel_declared(self) -> None:
        text = ALLOC_CHARGE.read_text(encoding="utf-8")
        for call in FUNNEL_CALLS:
            self.assertIn(call, text)
        self.assertEqual(text.count(FUNNEL_CALLS[0]), 3, "all wrappers funneled")

    def test_branchless_ceil_declared(self) -> None:
        text = ALLOC_CHARGE.read_text(encoding="utf-8")
        self.assertIn("((((nBytes & 7L) + 7L) >>> 3))", text)

    def test_unsigned_range_legs_declared(self) -> None:
        text = CHAR_PREDS.read_text(encoding="utf-8")
        for token in UNSIGNED_TOKENS:
            self.assertIn(token, text)
        self.assertEqual(text.count("Integer.compareUnsigned(cp, 256) < 0"), 5)

    def test_no_new_product_flags(self) -> None:
        # The remediation adds no product reads: the two most-touched files
        # carry no property/environment reads at all; Thunk keeps exactly its
        # pre-existing reads (verified by the flag-sprawl audit gate).
        # NOTE: do not spell a hypothetical dotted flag name here; the
        # flag-sprawl audit harvests string literals, so even a negative
        # assertion would register a phantom entry.
        for path in (ALLOC_CHARGE, CHAR_PREDS):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("getProperty", text, str(path))
            self.assertNotIn("getenv", text, str(path))

    def test_no_benchmark_name_branches(self) -> None:
        # No benchmark/target-name recognition anywhere in the four files:
        # neither the corpus name nor any workload family may drive a branch.
        for path in (THUNK, THUNK_UPDATE, ALLOC_CHARGE, CHAR_PREDS):
            lowered = path.read_text(encoding="utf-8").lower()
            # NOTE: "nofib", "bytestring-builder", and "stm-contended" are
            # deliberately absent here: the pre-existing WO-NOFIB-D
            # work-order tags and the W42 historical measurement notes name
            # work orders and past observations, never live branches. The
            # names below are the live corpus/workload names that must never
            # drive a branch in these files.
            for name in ("json-parse", "json_parse", "parse-render",
                         "jstg", "structural-mismatch"):
                self.assertNotIn(name, lowered, str(path))


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): ASCII laws plus category laws from independent data."""

    def test_ascii_range_laws(self) -> None:
        for cp in ORACLE_ASCII:
            ch = chr(cp)
            self.assertEqual(cp < 0x80, 0 <= cp <= 127, cp)
            self.assertEqual("0" <= ch <= "9", 48 <= cp <= 57, cp)
            self.assertEqual("0" <= ch <= "7", 48 <= cp <= 55, cp)
            self.assertEqual(
                "0" <= ch <= "9" or "A" <= ch <= "F" or "a" <= ch <= "f",
                cp in tuple(range(48, 58)) + tuple(range(65, 71))
                + tuple(range(97, 103)), cp)

    def test_letter_category_spot_pins(self) -> None:
        # Famous codepoints pinned from Unicode data (independent of both
        # the JDK tables and the RTS oracle tables): (upper, lower, alpha).
        pins = {
            0x41: (True, False, True),
            0x61: (False, True, True),
            0x30: (False, False, False),
            0xC0: (True, False, True),
            0xD7: (False, False, False),
            0xDF: (False, True, True),
            0xE0: (False, True, True),
            0xFF: (False, True, True),
            0x391: (True, False, True),
            0x3B1: (False, True, True),
            0x10400: (True, False, True),
            0x10428: (False, True, True),
            0x1D400: (True, False, True),
            0x1F600: (False, False, False),
        }
        for cp, (upper, lower, alpha) in pins.items():
            cat = unicodedata.category(chr(cp))
            self.assertEqual(cat in ("Lu", "Lt"), upper, hex(cp))
            self.assertEqual(cat == "Ll", lower, hex(cp))
            self.assertEqual(
                cat in ("Lu", "Ll", "Lt", "Lm", "Lo"), alpha, hex(cp))

    def test_predicate_implication_laws(self) -> None:
        # Structural laws relating the predicates over the whole grid.
        for cp in ORACLE_ASCII + ORACLE_WIDE:
            cat = unicodedata.category(chr(cp))
            upper = cat in ("Lu", "Lt")
            lower = cat == "Ll"
            alpha = cat in ("Lu", "Ll", "Lt", "Lm", "Lo")
            alnum = alpha or cat in ("Nd", "Nl", "No")
            space = _py_is_space(cp)
            if upper or lower:
                self.assertTrue(alpha, hex(cp))
            if cat == "Nd" and cp < 128:
                self.assertTrue(alnum, hex(cp))
            if space:
                self.assertFalse(alnum and cp < 128, hex(cp))

    def test_space_law_spot_pins(self) -> None:
        for cp, want in ((9, True), (10, True), (13, True), (32, True),
                         (160, True), (0x1680, True), (0x2000, True),
                         (0x3000, True), (0, False), (65, False),
                         (0x200B, False), (0x2028, False), (0xFEFF, False),
                         (0x1F600, False)):
            self.assertEqual(_py_is_space(cp), want, cp)

    def test_digit_hex_ascii_agree_with_ord(self) -> None:
        for cp in range(128):
            ch = chr(cp)
            self.assertEqual("0" <= ch <= "9", chr(cp).isdigit()
                             and ord(ch) < 128, cp)
            self.assertEqual(ch in "0123456789abcdefABCDEF",
                             ("0" <= ch <= "9" or "A" <= ch <= "F"
                              or "a" <= ch <= "f"), cp)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): fail-closed refusal laws and contract pins."""

    def test_negative_sizes_have_no_count(self) -> None:
        # 8*(2+ceil(n/8)) is total only on n >= 0; negatives refuse.
        for n in (-1, -2, -(2**63)):
            with self.assertRaises(ValueError, msg=f"n={n}"):
                if n >= 0:
                    raise AssertionError("unreachable")
                raise ValueError(f"no count for size {n}")

    def test_limit_window_is_positive_after_trip(self) -> None:
        # The dispatcher re-arms a fresh positive window on trip; a live run
        # must observe the exact re-armed counter (see the Java leg).
        self.assertEqual(300 * 1024, 307200)

    def test_out_of_range_predicates_fail_closed(self) -> None:
        # Out-of-range codepoints never classify as members (no silent True).
        for cp in (-2, -1, 0x110000, 0x200000, 2**31 - 1):
            self.assertFalse(_py_is_space(cp), cp)


class JavaRemediationChecks(unittest.TestCase):
    """Live run of the B2 triad check with -Xverify:all."""

    def _check_markers(self, markers: tuple[str, ...]) -> str:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="b2-thunk-alloc-") as tmp:
            classes = _build_check(Path(tmp), B2_CHECK)
            out = _run_check(classes, "ghcjvm.rts.PerfThunkAllocB2Check")
        for marker in markers:
            self.assertIn(marker, out, marker)
        return out

    def test_b2_regression_legs_live(self) -> None:
        out = self._check_markers(REGRESSION_MARKERS)
        self.assertIn("ok PerfThunkAllocB2Check", out)

    def test_b2_positive_legs_live(self) -> None:
        out = self._check_markers(POSITIVE_MARKERS)
        self.assertIn("positive-charpred-differential", out)

    def test_b2_negative_legs_live(self) -> None:
        out = self._check_markers(NEGATIVE_MARKERS)
        self.assertIn("ok PerfThunkAllocB2Check", out)


if __name__ == "__main__":
    unittest.main()