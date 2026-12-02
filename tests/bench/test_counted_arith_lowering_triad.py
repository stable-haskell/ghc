# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the counted-arithmetic direct lowering.

The admitted counted-arithmetic graphs used to pay per-entry ``Object[]``
/ ``long[]`` allocation plus a ``Con[]`` preparation and a prelude
interpretation on every worker entry: the historical emission packs every
entry into invariant references plus counter/limit/invariant words, then
the RTS runner interprets two quad programs (once-per-entry prelude plus
per-round body). Small-limb counted loops therefore paid allocation and
interpretation on every entry.

The direct lane (``CountedIntegerLoopPlan.tryEmitDirect`` in
``JvmDirectWorkerLowering``) lowers structurally admitted graphs straight
to typed JVM bytecode: word registers ride ``long`` locals, int registers
ride ``Con`` locals, every quad emits inline, the loop head tests the exit
first (zero-trip exits with the initial accumulator), and any ``*Direct``
helper ``null`` rejoins a slow path that rebuilds the entry arrays and
re-runs the legacy runner from the entry formals. The legacy runner call
is retained in the bytes as the fail-closed slow path.

100% general (gates only on quad opcodes in ``isDirectOp``, register
indices, loop-invariant shapes, and a per-round helper-call budget;
zero benchmark-name/symbol/constant special-casing, zero new product
flags, zero behavior change: anything outside the direct vocabulary
— or any per-round body beyond a small handful of helper-call quads —
keeps the legacy call).

INV-QUAL-007 triad mapping (``+``/``-`` legs live in the Java gate plus
the Python oracles below; the regression legs pin the lane):

* regression: the new lane and its slow path pinned by source shape
  (fail on the pre-fix tree, where ``tryEmitDirect`` has no declaration),
  plus the newly pinned ``Wave34AVCountedArithDirectCheck`` live legs.
* positive (+): valid behaviour that must stay green — the add-loop
  closed form, the mod-loop last-round identity, and the zero-trip
  identity across negative/zero/positive starts and wide accumulators
  (Java differential legs), plus the Python oracle grid below
  (closed-form, last-round, and zero-trip laws).
* negative (-): refusals and fail-closed behaviour — division by zero
  aborts, a raising accumulator aborts on both paths, a malformed box
  is refused by the direct entry gates (abort-counter pins), and the
  zero-trip exit with a zero divisor still returns the accumulator
  (Java legs), plus the Python refusal laws below.
* end-to-end timing: the ``w34av-timing-direct`` leg runs the real
  direct-lowered loop for 200000 rounds (about 49 quantum windows, so
  the fuel slow tail is covered) with a canary result proving real
  execution; this module asserts the leg completed within budget and
  reports the measured time. This is a smoke budget, not a dashboard
  claim: nothing here is ingested into ``perf-history.json``.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

LOWERING = ROOT / "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave34AVCountedArithDirectCheck.java"

LIMIT = 5

# Regression legs: the newly pinned remediation shapes (fail pre-fix).
# The select legs pin the multi-branch stack shape behind the
# b32$jvmDirect offset-385 mismatch (a COUNTED_OP_W_SEL quad whose long
# condition the emitter must compare against zero before branching).
# The multicall legs pin the helper-call profitability budget: a
# five-link per-round add chain refuses the direct path (no
# integerAddDirect in the bytes) and keeps the legacy runner, while a
# two-link chain stays direct.
REGRESSION_MARKERS = (
    "w34av-add-direct-emitted",
    "w34av-add-slowpath-retained",
    "w34av-mod-direct-emitted",
    "w34av-mod-slowpath-retained",
    "w34av-select-direct-emitted",
    "w34av-select-slowpath-retained",
    "w34av-multicall-no-direct",
    "w34av-multicall-legacy-emitted",
)

# Positive legs: valid behaviour that must stay green.
POSITIVE_MARKERS = (
    "w34av-add-exec-agrees",
    "w34av-add-wide-acc-agrees",
    "w34av-mod-exec-agrees",
    "w34av-gate-valid-acc-zero-trip-exits",
    "w34av-select-exec-agrees",
    "w34av-select-wide-acc-agrees",
    "w34av-select-zero-trip-exits",
    "w34av-twoadd-direct-emitted",
    "w34av-twoadd-exec-agrees",
    "w34av-multicall-exec-agrees",
    "w34av-time-direct-agrees",
)

# Negative legs: refusals and fail-closed behaviour.
NEGATIVE_MARKERS = (
    "w34av-mod-zero-divisor-refuses",
    "w34av-mod-zero-trip-zero-divisor-exits",
    "w34av-gate-raising-acc-looping-refuses",
    "w34av-gate-raising-acc-zero-trip-refuses",
    "w34av-pin-bad-acc-looping-refused",
    "w34av-pin-bad-acc-zero-trip-refused",
    "w34av-select-badlit-refused-fallback",
    "w34av-select-badlit-exec-agrees",
    "w34av-multicall-zero-trip-exits",
    "w34av-multicall-raising-acc-refuses",
)


def _add_ref(acc0: int, m: int, seed: int, limit: int = LIMIT) -> int:
    if seed >= limit:
        return acc0
    return acc0 + m * (limit - seed)


def _mod_ref(seed: int, m: int, limit: int = LIMIT) -> int:
    if seed >= limit:
        return 0
    return (limit - 1) % m


def _signed_from_word(w: int) -> int:
    """Runner's signed conversion (INT_FROM_W leg, 64-bit wrap)."""
    w &= (1 << 64) - 1
    return w if w < (1 << 63) else w - (1 << 64)


def _sel_ref(acc0: int, m: int, seed: int, limit: int = 5, threshold: int = 2) -> int:
    """Reference for the select-bump recurrence (W_SEL leg, both legs)."""
    acc, r = acc0, seed
    while r < limit:
        acc += m
        r = r + 1 if r == threshold else r + 2
    return acc


def _sel_traj(seed: int, limit: int = 5, threshold: int = 2, *, good: bool):
    """Counter trajectory of the select recurrence (good vs refused)."""
    rs, r = [], seed
    while r < limit:
        rs.append(r)
        r = r + 1 if (good and r == threshold) else r + 2
    return rs


def _sel_bad_ref(acc0: int, m: int, seed: int, limit: int = 5) -> int:
    """Reference for the refused select shape: a 0/1 answer never equals
    literal 2, so the default arm (r + 2) runs every round."""
    acc, r = acc0, seed
    while r < limit:
        acc += m
        r += 2
    return acc


class RegressionSourcePins(unittest.TestCase):
    """Regression: the new lane and its slow path exist (fail pre-fix)."""

    def test_direct_lane_declared_once(self) -> None:
        text = LOWERING.read_text(encoding="utf-8")
        self.assertEqual(text.count("boolean tryEmitDirect("), 1)

    def test_direct_vocabulary_covers_division(self) -> None:
        text = LOWERING.read_text(encoding="utf-8")
        self.assertIn("COUNTED_OP_INT_MOD", text)
        self.assertIn("COUNTED_OP_INT_QUOT", text)
        self.assertIn("COUNTED_OP_INT_REM", text)
        self.assertIn("COUNTED_OP_INT_FROM_W", text)

    def test_slow_path_retained(self) -> None:
        text = LOWERING.read_text(encoding="utf-8")
        # Definition plus the legacy-entry and slow-path call sites.
        self.assertEqual(text.count("emitLegacyRunnerCall("), 3)
        self.assertIn("runCountedIntegerLoop", text)

    def test_wsel_long_condition_compared_before_branch(self) -> None:
        # The offset-385 regression: the W_SEL emitter must compare the
        # long (category-2) condition against zero before branching, so
        # the int branch consumes no residue and both successors join
        # with an empty stack. A bare ifeq on the loaded long leaves a
        # residue word on both paths and desynchronizes every join.
        text = LOWERING.read_text(encoding="utf-8")
        head = text.index("if (op == BigNatOps.COUNTED_OP_W_SEL) {", text.index("void emitDirectQuad"))
        block = text[head:head + 800]
        self.assertLess(block.index("m.cb.lconst_0"), block.index("m.cb.lcmp"))
        self.assertLess(block.index("m.cb.lcmp"), block.index("m.cb.ifeq"))

    def test_wsel_vocabulary_gates_intact(self) -> None:
        # The out-of-vocabulary refusal the negative leg pins: only 0/1
        # select literals (exactly two arms) admit the direct lane.
        text = LOWERING.read_text(encoding="utf-8")
        self.assertIn("if (litVal != 0L && litVal != 1L) {", text)
        self.assertIn("c.alts() == null || c.alts().size() != 2", text)

    def test_helper_call_budget_declared_once(self) -> None:
        # The profitability refusal the multicall legs pin: per-round
        # bodies beyond a small handful of helper-call quads keep the
        # legacy runner.
        text = LOWERING.read_text(encoding="utf-8")
        self.assertEqual(text.count("MAX_DIRECT_BODY_HELPER_CALLS"), 2)
        self.assertIn("countDirectHelperCalls(body) > MAX_DIRECT_BODY_HELPER_CALLS", text)
        self.assertEqual(text.count("boolean isDirectHelperCall("), 1)
        self.assertEqual(text.count("int countDirectHelperCalls("), 1)

    def test_no_benchmark_symbol_special_casing(self) -> None:
        text = LOWERING.read_text(encoding="utf-8")
        for lit in ('"bignum-arith-show"', '"arithKernel"', '"arith"'):
            self.assertNotIn(lit, text)

    def test_no_new_product_flags(self) -> None:
        self.assertNotIn("System.getenv", LOWERING.read_text(encoding="utf-8"))

    def test_gate_check_present(self) -> None:
        text = CHECK.read_text(encoding="utf-8")
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn('"%s"' % marker, text)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): counted-loop reference laws."""

    SEEDS = (-2, -1, 0, 1, 4, 5, 6)
    MS = (0, 1, -7, 2**70 + 12345, -(2**100))
    ACCS = (0, 7, -(2**80))

    def test_add_closed_form(self) -> None:
        for seed in self.SEEDS:
            for m in self.MS:
                for acc0 in self.ACCS:
                    want = _add_ref(acc0, m, seed)
                    rounds = max(0, LIMIT - seed)
                    acc = acc0
                    for _ in range(rounds):
                        acc += m
                    self.assertEqual(acc, want, f"add {acc0} {m} {seed}")

    def test_mod_last_round_identity(self) -> None:
        for seed in (-3, -1, 0, 4, 5, 6):
            for m in (1, 2, 3, 7, 100, 2**65 + 29):
                self.assertEqual(_mod_ref(seed, m), (LIMIT - 1) % m if seed < LIMIT else 0)

    def test_zero_trip_identity(self) -> None:
        for seed in (LIMIT, LIMIT + 1, 10**6):
            self.assertEqual(_add_ref(42, 3, seed), 42)
            self.assertEqual(_mod_ref(seed, 7), 0)

    def test_signed_from_word_legs(self) -> None:
        self.assertEqual(_signed_from_word(0), 0)
        self.assertEqual(_signed_from_word(2**63 - 1), 2**63 - 1)
        self.assertEqual(_signed_from_word(2**63), -(2**63))
        self.assertEqual(_signed_from_word(2**64 - 1), -1)
        self.assertEqual(_signed_from_word(2**64 - 3), -3)

    def test_select_both_legs(self) -> None:
        # Both select arms execute: seed 2 takes r+1 first, every other
        # seed takes r+2 first; hand-traced trajectories below.
        self.assertEqual(_sel_ref(0, 3, 2), 3 * 2)  # 2->3->5
        self.assertEqual(_sel_ref(0, 3, 1), 3 * 2)  # 1->3->5
        self.assertEqual(_sel_ref(0, 3, 0), 3 * 3)  # 0->2->3->5
        self.assertEqual(_sel_ref(0, 3, -1), 3 * 3)  # -1->1->3->5
        self.assertEqual(_sel_ref(0, 3, 4), 3 * 1)  # 4->6

    def test_select_wide_and_zero_trip(self) -> None:
        self.assertEqual(_sel_ref(7, 3, -1), 7 + 3 * 3)
        self.assertEqual(_sel_ref(-(2**80), 3, -1), -(2**80) + 3 * 3)
        for seed in (5, 6, 10**6):
            self.assertEqual(_sel_ref(42, 3, seed), 42)
            self.assertEqual(_sel_bad_ref(42, 3, seed), 42)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): refusal laws for the counted-loop contract."""

    def test_zero_divisor_raises(self) -> None:
        for n in (0, 1, -1, 2**100):
            with self.assertRaises(ZeroDivisionError, msg=f"n={n}"):
                n % 0

    def test_zero_trip_needs_no_division(self) -> None:
        # A zero-trip exit returns the accumulator without touching the
        # divisor: modelling it performs no modulo at all.
        acc = 42
        seed, limit = 5, 5
        rounds = max(0, limit - seed)
        for _ in range(rounds):
            acc %= 0  # pragma: no cover - never runs on zero-trip
        self.assertEqual(acc, 42)

    def test_mod_sign_law(self) -> None:
        # Floor-mod reference the mod loop must match (positive divisor).
        for n in (-3, -1, 0, 4):
            for d in (1, 2, 3, 7, 100):
                m = n % d
                self.assertTrue(0 <= m < d, f"bound {n} {d}")

    def test_bad_select_takes_default_every_round(self) -> None:
        # A 0/1 comparison answer never equals literal 2: the default arm
        # runs every round, so the refused shape still has an exact law.
        for seed in (-1, 0, 1, 2, 4, 5):
            want_rounds = 0
            r = seed
            while r < 5:
                want_rounds += 1
                r += 2
            self.assertEqual(_sel_bad_ref(0, 3, seed), 3 * want_rounds)
        # The two shapes are genuinely different recurrences (the good
        # shape steers through r == 2 with +1), even where the round
        # counts coincide for limit 5.
        self.assertEqual([r for r in _sel_traj(0, good=True)], [0, 2, 3])
        self.assertEqual([r for r in _sel_traj(0, good=False)], [0, 2, 4])


def _java_runs() -> bool:
    java = shutil.which("java")
    if java is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


class JavaRemediationChecks(unittest.TestCase):
    """Live run of the Wave34AV gate plus its end-to-end timing leg."""

    def test_counted_arith_direct_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        for name in ("rts", "compiler", "compiler-test"):
            if not (ROOT / ".build/jvm" / name).is_dir():
                self.skipTest("missing .build/jvm/%s" % name)
        cp = ":".join(str(ROOT / ".build/jvm" / n) for n in ("rts", "compiler", "compiler-test"))
        run = subprocess.run(
            [shutil.which("java"), "-Xmx1g", "-cp", cp,
             "ghcjvm.compiler.Wave34AVCountedArithDirectCheck"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        out = run.stdout + run.stderr
        self.assertEqual(run.returncode, 0, "gate failed:\n" + out[-4000:])
        self.assertIn("Wave34AVCountedArithDirectCheck: ", out)
        self.assertIn("0 failed", out)
        timing = re.search(r"w34av-timing-direct rounds=(\d+) ms=(\d+)", out)
        self.assertIsNotNone(timing, "timing leg missing:\n" + out[-2000:])
        assert timing is not None
        rounds, ms = int(timing.group(1)), int(timing.group(2))
        self.assertEqual(rounds, 200000)
        self.assertLess(ms, 120000, "direct loop over budget")
        print(f"\ninfo counted-arith-direct end-to-end: {rounds} rounds in {ms} ms")


if __name__ == "__main__":
    unittest.main()
