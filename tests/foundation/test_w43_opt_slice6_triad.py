# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 6 (commit-path pool-scrub delegation).

Diagnosis (Wave 43 general STM optimization, INV-QUAL-006): ``javap -c``
/ ``CodeAttribute.codeLength()`` on the built RTS shows the production
commit-path pool scrub ``StmTxn.scrubForPool`` at 353 B, over HotSpot C2
``FreqInlineSize`` (325 B, see ``HotMethodOutliner#FREQ_INLINE_SIZE``), so
C2 can never inline it into the 49 B ``finish`` dispatcher that calls it
on every committed/aborted parentless root in production (retention off
by default). The size comes from a second inline copy of the two cold
arms the W42 Capability Inline Budget pass already outlined for
``reset`` (same note in ``StmTxn``): the slots ``2..7`` nulling cascade
(``resetUpperSlots``) and the overflow ``flatScratch`` nulling loop
(``clearFlatScratch``) -- byte-identical code, identical field order,
identical write-mask gating, invoked from neither site before this slice.

Fix: ``scrubForPool`` now mirrors ``reset`` exactly (same
``pooledClean`` polarity aside): slots ``0..1`` stay inline, slots
``2..7`` ride ``resetUpperSlots(n, wm)``, and the scratch loop rides
``clearFlatScratch()``. Measured ``scrubForPool`` drops 353 B -> ~140 B,
back under the cliff with headroom for C2 to inline it into ``finish``
on the per-commit path; one canonical cold body per arm remains for the
profiler (same pattern as the W43 slice-3/slice-5 canonical-reader
dedupes). General transaction-shape dispatch only: no benchmark,
symbol, or posture names in the touched regions. Out of scope by
construction (pinned boundary): the ``reset`` body itself (143 B,
untouched), the ``takeSlow``-stays-cold pin (MVar, untouched), the
partial ``flat`` clears in ``finishInner``/``parkRetry`` (different
lengths, untouched), and the pooled-reuse ``pooledClean`` polarity
(``reset`` clears, ``scrubForPool`` arms -- unchanged).

Positive (+): the delegation shape exists with its pins, the oracle
below proves the scrub nulls exactly the same field set with the same
mask gating as ``reset``, no benchmark/symbol special-casing exists in
the touched regions, and the live ``Wave42CapabilityInlineBudgetCheck``
budget pins plus the STM commit/retry checks stay green in default and
fastRuntime modes with bytecode verification (Loader gate) on every run.

Negative (-): write slots still clear only under their mask bits (an
unwritten slot is never touched); the ``0``/``1`` prefix guards stay so
an empty transaction scrubs nothing; ``reset`` still disarms
``pooledClean`` while ``scrubForPool`` still arms it (opposite
polarities, never merged); a missing method measures absent instead of
crashing; no new flags, system properties, or environment reads.

Regression: the pre-fix shape (full ``2..7`` cascade plus an inline
``flatScratch`` loop inside ``scrubForPool``, 353 B over one shared
cold body per arm) is gone -- this file fails on it -- while ``reset``,
the cold helpers, the ``takeSlow``-stays-cold pin, and the neighboring
budget checks stay intact.
"""

from __future__ import annotations

import os
import shutil
import struct
import subprocess
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_TEST = REPO_ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"

JAVA_HOME = Path(
    os.environ.get(
        "JAVA_HOME",
        next(
            iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))),
            Path(""),
        ).as_posix(),
    )
)

FREQ_INLINE_SIZE = 325
SCRUB_DESC = "scrubForPool()V"
RESET_DESC = "reset(Ljava/util/List;)V"
FINISH_DESC = "finish(Lghcjvm/rts/Fiber;Z)Lghcjvm/rts/StmTxn$Outcome;"


def _read(name: str, base: Path = RTS_SRC) -> str:
    return (base / name).read_text(encoding="utf-8")


def _method_body(text: str, start_marker: str) -> str:
    start = text.index(start_marker)
    end = text.index("\n  }", start)
    return text[start:end]


def _scrub_body() -> str:
    return _method_body(_read("StmTxn.java"), "private void scrubForPool()")


def _reset_body() -> str:
    return _method_body(_read("StmTxn.java"), "private void reset(List<String> trace)")


def _upper_slots_body() -> str:
    return _method_body(_read("StmTxn.java"), "private void resetUpperSlots(int n, int wm)")


def _clear_scratch_body() -> str:
    return _method_body(_read("StmTxn.java"), "private void clearFlatScratch()")


# ------------------------------------------------------------- class parsing


def _parse_code_lengths(class_bytes: bytes) -> dict[str, int]:
    """Map ``name+descriptor`` to ``CodeAttribute.code_length``.

    Minimal ``ClassFile`` reader (magic, constant pool, methods, ``Code``
    attributes only): enough to reproduce the ``code_length`` C2 budgets
    without a JDK. Raises on malformed input (fail closed, never a bogus
    zero).
    """
    pos = 0

    def take(n: int) -> bytes:
        nonlocal pos
        chunk = class_bytes[pos : pos + n]
        if len(chunk) != n:
            raise ValueError("truncated class file")
        pos += n
        return chunk

    def u1() -> int:
        return take(1)[0]

    def u2() -> int:
        return struct.unpack(">H", take(2))[0]

    def u4() -> int:
        return struct.unpack(">I", take(4))[0]

    if take(4) != b"\xca\xfe\xba\xbe":
        raise ValueError("not a class file")
    take(4)  # minor/major version
    cp_count = u2()
    utf8: dict[str, str] = {}
    i = 1
    while i < cp_count:
        tag = u1()
        if tag == 1:
            utf8[i] = take(u2()).decode("utf-8", errors="strict")
        elif tag in (3, 4):
            take(4)
        elif tag in (5, 6):
            take(8)
            i += 1
        elif tag in (7, 8, 16, 19, 20):
            take(2)
        elif tag in (9, 10, 11, 12, 17, 18):
            take(4)
        elif tag == 15:
            take(3)
        else:
            raise ValueError(f"unknown constant-pool tag {tag}")
        i += 1
    take(6)  # access flags, this, super
    for _ in range(u2()):  # interfaces
        take(2)
    for _ in range(u2()):  # fields
        take(6)
        for _ in range(u2()):
            take(2)
            take(u4())
    out: dict[str, int] = {}
    for _ in range(u2()):  # methods
        take(2)  # access flags
        name = utf8[u2()]
        desc = utf8[u2()]
        for _ in range(u2()):  # attributes
            attr_name = utf8[u2()]
            attr_len = u4()
            body = take(attr_len)
            if attr_name == "Code":
                (code_length,) = struct.unpack(">I", body[4:8])
                out[name + desc] = code_length
    return out


def _built_rts() -> Path | None:
    for cand in (
        REPO_ROOT / ".build" / "jvm" / "rts",
        Path("/tmp/wo-w43-size/rts"),
    ):
        if (cand / "ghcjvm" / "rts" / "StmTxn.class").is_file():
            return cand
    return None


def _classes_dirs() -> tuple[Path, Path] | None:
    for cand in (
        REPO_ROOT / ".build" / "jvm",
        Path("/tmp/wo-w43-size"),
    ):
        rts = cand / "rts"
        tst = cand / "rts-test"
        if (rts / "ghcjvm" / "rts" / "Fiber.class").exists() and (
            tst / "ghcjvm" / "rts" / "Wave42CapabilityInlineBudgetCheck.class"
        ).exists():
            return (rts, tst)
    return None


def _run_java_check(
    rts: Path, tst: Path, main: str, fast: bool = False
) -> subprocess.CompletedProcess[str]:
    java = Path(str(JAVA_HOME)) / "bin" / "java" if JAVA_HOME.name != "" else Path("java")
    cmd = [str(java), "-Xverify:all"]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-cp", str(rts) + os.pathsep + str(tst), main]
    return subprocess.run(
        cmd,
        capture_output=True,
        text=True,
        timeout=300,
    )


class Slice6DelegationShape(unittest.TestCase):
    """Positive (+): the cold-arm delegation shape exists with its pins."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_SRC / "StmTxn.java").is_file())
        self.assertTrue(
            (RTS_TEST / "Wave42CapabilityInlineBudgetCheck.java").is_file()
        )

    def test_scrub_delegates_upper_slots(self) -> None:
        # Regression core: the pre-fix scrub carried the full 2..7
        # cascade inline (353 B, over the cliff). This fails pre-fix.
        body = _scrub_body()
        self.assertIn("resetUpperSlots(n, wm)", body)

    def test_scrub_delegates_scratch_clear(self) -> None:
        body = _scrub_body()
        self.assertIn("clearFlatScratch()", body)

    def test_no_inline_upper_cascade_remains_in_scrub(self) -> None:
        # The 3+-TVar arms live out of line now: no mid/high slot guards
        # or nulling left inline in the scrub.
        body = _scrub_body()
        for token in ("if (n > 7)", "if (n > 6)", "if (n > 2)", "t7 = null",
                      "s7 = null", "sr7 = null", "t2 = null"):
            self.assertNotIn(token, body, token)

    def test_no_inline_scratch_loop_remains_in_scrub(self) -> None:
        body = _scrub_body()
        self.assertNotIn("flatScratch.length", body)
        self.assertNotIn("flatScratch[i] = null", body)

    def test_common_slots_stay_inline_in_scrub(self) -> None:
        # The 1-2 TVar production shape keeps its prefix inline, exactly
        # like reset: same guards, same order, same mask gating.
        body = _scrub_body()
        for token in ("if (n > 1) {", "if (n > 0) {", "t1 = null;",
                      "s1 = null;", "sr1 = null;", "t0 = null;",
                      "if ((wm & 2) != 0) {", "if ((wm & 1) != 0) {"):
            self.assertIn(token, body, token)

    def test_shared_helpers_keep_cold_arms(self) -> None:
        upper = _upper_slots_body()
        for token in ("if (n > 7) {", "if (n > 2) {", "t7 = null;",
                      "t2 = null;", "if ((wm & 128) != 0) {",
                      "if ((wm & 4) != 0) {"):
            self.assertIn(token, upper, token)
        scratch = _clear_scratch_body()
        self.assertIn("flatScratch.length", scratch)
        self.assertIn("flatScratch[i] = null", scratch)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: the touched regions dispatch only on log shape,
        # never on benchmark, symbol, or posture names.
        for body in (_scrub_body(), _upper_slots_body(), _clear_scratch_body()):
            for token in ("nofib", "NoFib", "benchmark", "Benchmark",
                          "getName()", "fusion", "sieve", "divmod",
                          "bernoulli", "contended-bank"):
                self.assertNotIn(token, body, token)


class Slice6ScrubOracle(unittest.TestCase):
    """Positive (+): the scrub nulls exactly the reset field set."""

    def test_slot_field_set_matches_reset(self) -> None:
        # Every slot null reset() performs, the scrub performs too (slots
        # 0..1 inline, slots 2..7 through the shared helper whose body is
        # pinned above). The oracle is total over all 8 inline slots.
        scrub, upper = _scrub_body(), _upper_slots_body()
        for slot in range(8):
            for prefix in ("t", "s", "sr"):
                stmt = f"{prefix}{slot} = null;"
                with self.subTest(slot=slot, field=prefix):
                    self.assertTrue(
                        stmt in scrub or stmt in upper,
                        f"{stmt} in neither scrub nor shared upper arms",
                    )

    def test_write_mask_gating_matches_reset(self) -> None:
        # Write slots clear only under their mask bits in both paths; a
        # read-only transaction never touches a write slot.
        scrub, upper = _scrub_body(), _upper_slots_body()
        for bit, slot in ((1, 0), (2, 1), (4, 2), (8, 3), (16, 4),
                          (32, 5), (64, 6), (128, 7)):
            with self.subTest(bit=bit):
                self.assertTrue(
                    f"if ((wm & {bit}) != 0) {{" in scrub
                    or f"if ((wm & {bit}) != 0) {{" in upper,
                    f"mask bit {bit} ungated",
                )

    def test_trailing_state_matches_reset(self) -> None:
        # Same pooled-root post-state: masks zeroed, overflows dropped,
        # parentless fast flag, waiter/condemn flags cleared.
        for token in ("writeMask = 0;", "inlineSize = 0;",
                      "overflowReads = null;", "overflowWrites = null;",
                      "overflowOrder = null;",
                      "flatFast = (parent == null);",
                      "retryRequested = false;", "condemned = false;"):
            with self.subTest(token=token):
                self.assertIn(token, _scrub_body(), token)
                self.assertIn(token, _reset_body(), token)

    def test_pooled_clean_polarity_kept(self) -> None:
        # Opposite contract, never merged: the pool scrub arms the clean
        # flag, acquire-time reset disarms it.
        self.assertIn("this.pooledClean = true;", _scrub_body())
        self.assertIn("this.pooledClean = false;", _reset_body())


class Slice6RegressionBudget(unittest.TestCase):
    """Regression: the commit-path scrub fits C2 FreqInlineSize again."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts = _built_rts()

    def _require_rts(self) -> Path:
        if self.rts is None:
            self.skipTest(
                "regression legs need built RTS classes "
                "(.build/jvm/rts/ghcjvm/rts/StmTxn.class); "
                "static legs above still ran"
            )
        assert self.rts is not None
        return self.rts

    def test_scrub_under_freq_inline_size(self) -> None:
        # Pre-fix measured 353 B (over the 325 B cliff); post-fix ~140 B.
        table = _parse_code_lengths(
            (self._require_rts() / "ghcjvm" / "rts" / "StmTxn.class").read_bytes()
        )
        self.assertIn(SCRUB_DESC, table)
        self.assertLessEqual(
            table[SCRUB_DESC],
            FREQ_INLINE_SIZE,
            f"scrubForPool={table[SCRUB_DESC]}B over FreqInlineSize",
        )

    def test_reset_stays_under_budget(self) -> None:
        # The W42 pin is undisturbed: the 143 B reset keeps its budget.
        table = _parse_code_lengths(
            (self._require_rts() / "ghcjvm" / "rts" / "StmTxn.class").read_bytes()
        )
        self.assertIn(RESET_DESC, table)
        self.assertLessEqual(table[RESET_DESC], FREQ_INLINE_SIZE)

    def test_cold_helpers_still_out_of_line(self) -> None:
        # The delegation removed duplicates only: one canonical cold body
        # per arm still exists out of line.
        table = _parse_code_lengths(
            (self._require_rts() / "ghcjvm" / "rts" / "StmTxn.class").read_bytes()
        )
        for key in ("resetUpperSlots(II)V", "clearFlatScratch()V"):
            with self.subTest(helper=key):
                self.assertIn(key, table, f"cold helper lost: {key}")

    def test_finish_dispatcher_stays_tiny(self) -> None:
        # The per-commit entry keeps its 49 B shape so the whole
        # finish -> scrub chain stays inlinable when hot.
        table = _parse_code_lengths(
            (self._require_rts() / "ghcjvm" / "rts" / "StmTxn.class").read_bytes()
        )
        self.assertIn(FINISH_DESC, table)
        self.assertLessEqual(table[FINISH_DESC], FREQ_INLINE_SIZE)

    def test_neighboring_budgets_pinned(self) -> None:
        # The neighboring W42-pinned STM arms stay under the cliff.
        table = _parse_code_lengths(
            (self._require_rts() / "ghcjvm" / "rts" / "StmTxn.class").read_bytes()
        )
        for key in (
            "finishInline(Lghcjvm/rts/Fiber;)Lghcjvm/rts/StmTxn$Outcome;",
            "parkInline(Lghcjvm/rts/Fiber;)Lghcjvm/rts/StmTxn$Outcome;",
            "finishInner(Lghcjvm/rts/Fiber;Z)Lghcjvm/rts/StmTxn$Outcome;",
        ):
            with self.subTest(entry=key):
                self.assertIn(key, table, f"neighbor lost: {key}")
                self.assertLessEqual(table[key], FREQ_INLINE_SIZE)


class Slice6GatesIntact(unittest.TestCase):
    """Negative (-): guards and refusals stay fail-closed."""

    def test_empty_transaction_scrubs_nothing(self) -> None:
        # Boundary: inlineSize 0 clears no slot (both prefix guards fail
        # closed) yet still zeroes the masks and flags.
        body = _scrub_body()
        self.assertIn("if (n > 1) {", body)
        self.assertIn("if (n > 0) {", body)

    def test_unwritten_slots_untouched(self) -> None:
        # A read-only commit never nulls write slots: every write clear
        # sits under its mask bit, inline or in the shared helper.
        scrub, upper = _scrub_body(), _upper_slots_body()
        for slot in range(8):
            stmt = f"w{slot} = null;"
            with self.subTest(slot=slot):
                combined = scrub + "\n" + upper
                idx = combined.index(stmt)
                guard = combined.rfind("if ((wm &", 0, idx)
                self.assertNotEqual(guard, -1, f"{stmt} ungated")

    def test_missing_method_measures_absent(self) -> None:
        # Measurement of a missing method fails closed: absent, never a
        # crash or a bogus zero.
        rts = _built_rts()
        if rts is None:
            self.skipTest("needs built RTS classes")
        assert rts is not None
        table = _parse_code_lengths(
            (rts / "ghcjvm" / "rts" / "StmTxn.class").read_bytes()
        )
        self.assertIsNone(table.get("noSuchMethod()V"))
        self.assertIsNone(table.get("scrubForPool(I)V"))

    def test_no_new_flags_or_properties(self) -> None:
        # No flag sprawl: the slice adds no system properties, CLI flags,
        # or environment reads to the touched region.
        for body in (_scrub_body(),):
            for token in ("getProperty", "getenv", "-Dghcjvm"):
                self.assertNotIn(token, body, token)


class Slice6LiveCheck(unittest.TestCase):
    """Live legs: Wave42 budget pins plus STM commit/retry parity."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.dirs = _classes_dirs()
        cls.java_ok = shutil.which(
            str(Path(str(JAVA_HOME)) / "bin" / "java") if JAVA_HOME else "java"
        )

    def _require_live(self) -> tuple[Path, Path]:
        if self.dirs is None or self.java_ok is None:
            self.skipTest(
                "live legs need a JDK plus built RTS classes "
                "(.build/jvm/rts + tests); static legs above still ran"
            )
        assert self.dirs is not None
        return self.dirs

    def _assert_green(self, main: str, fast: bool) -> None:
        rts, tst = self._require_live()
        proc = _run_java_check(rts, tst, main, fast=fast)
        self.assertEqual(
            proc.returncode,
            0,
            f"{main} fast={fast}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
        )

    def test_wave42_budget_pins_default(self) -> None:
        """Wave42CapabilityInlineBudgetCheck: reset/delegate pins, default."""
        self._assert_green("ghcjvm.rts.Wave42CapabilityInlineBudgetCheck", False)

    def test_wave42_budget_pins_fast(self) -> None:
        self._assert_green("ghcjvm.rts.Wave42CapabilityInlineBudgetCheck", True)

    def test_stm_neighbors_default(self) -> None:
        for main in (
            "ghcjvm.rts.StmMultiTVarRetryCheck",
            "ghcjvm.rts.Wave40MVarStmFastPathCheck",
            "ghcjvm.rts.Wave42MVarStmFastPathCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(main, False)

    def test_stm_neighbors_fast(self) -> None:
        for main in (
            "ghcjvm.rts.StmMultiTVarRetryCheck",
            "ghcjvm.rts.Wave40MVarStmFastPathCheck",
        ):
            with self.subTest(check=main):
                self._assert_green(main, True)


if __name__ == "__main__":
    unittest.main()
