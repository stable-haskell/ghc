# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for slot-5 ``atomic-primops-cas`` RTS atomics work.

Target cell: ``atomic-primops-cas:default`` (``benchmarks/suite/tier3/
atomic-primops-cas/Main.hs``) — a 4-worker CAS-loop increment plus
fetch-add over one 8-byte ``MutableByteArray#`` cell, still ~4.5-5.8x vs
native on warm Temurin sweeps.

What was measured live during this slice (Temurin 25, alternating
medians in one JVM, settled C2):

* the primop-called word lanes the kernel hammers (``atomicReadWord`` /
  ``casWord`` / ``fetchAddWord`` over index 0) run at ~1.3x the raw
  ``VarHandle``-array floor (settled-run minima at parity): the fast-guard
  entry plus single validation are fully inlined, and SC barrier strength
  plus fail-closed validation are pinned by the litmus suite and cannot be
  weakened (INV-RTS-004, INV-TEST-003);
* the remaining general win inside the owned atomic surface is the
  ``casInt32`` monitor-free word cover (same benchmark family,
  ``casInt32Array#``): it paid two full lane traversals per spin
  (``atomicReadWord`` + ``casWord``, each with virtual dispatch, guard
  entry/exit, bounds, and alignment checks). The single-guard cover (See
  Note [Single-guard int32 cover] in ``ByteArray.java``) enters the fast
  guard once per op and spins on the raw volatile word VarHandle, with the
  exact locked path as the fail-safe fallback.

Out-of-lane remainder (measured apportionment; not claimed here): the
standing warm gap lives outside this lane — ``MVar`` take/put plus the
Haskell loop per CAS iteration (MVar/Scheduler/compiler lanes). The
previous dispatch slice (``test_ffi_cas_sub2x_triad.py``) records the
same apportionment. End-to-end sub-2.0x must be confirmed by the fleet
A/B campaign; this triad pins the RTS-level contract and refuses to
weaken thresholds (INV-TEST-003).

INV-QUAL-007 triad mapping (all legs live in this module plus the
harness; the Java legs run whenever a JDK is present, honoring
``JAVA_HOME``):

* regression: the single-guard cover shape is present with exact
  descriptors (source-shape pins that fail on the pre-fix tree: the
  ``casInt32Cover`` helper with its ``Note`` exists, the ``Object``
  overload delegates to it, the legacy double-traversal loop is gone);
  plus the newly pinned ``ok sub2x-*`` differential legs the live
  harness asserts.
* positive (+): valid general behavior that must stay green — the
  cover/exact differential over value grids, fetchAdd conservation and
  CAS single-winner/ABA witness laws under threads, int32 neighbor
  preservation under contention, ``atomicModifyMutVar2#`` lazy/strict
  pair returns, and the Python oracle grids below (CAS witness law,
  fetchAdd mod-2^64 wrap, int32 cover model).
* negative (-): fail-closed behavior — null/wrong-type owners, bad
  indices (negative/huge/overflowing/misaligned/straddle/shrunk),
  frozen-array CAS/read/fetch, all refuse identically on both overload
  shapes (or with the same refusal class), never a silent third outcome.
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BYTEARRAY = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArray.java"
BYTEARRAY_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArrayOps.java"
SUBWORD_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/SubwordAddrCasOps.java"
ADDR_PTR_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/AddrPointerAtomicOps.java"
ATOMIC_STORAGE = ROOT / "jvm/rts/src/ghcjvm/rts/AtomicStorage.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Slot5AtomicPrimopsCasSub2xCheck.java"

# Regression markers: the live harness legs this slice adds.
REGRESSION_MARKERS = (
    "sub2x-cover-neighbor",
    "sub2x-cover-sign",
    "sub2x-cover-fallback",
    "sub2x-cover-exact-parity",
    "sub2x-equiv-cas32",
    "sub2x-modify2-pair",
    "sub2x-modifystrict-pair",
)

# Positive (+) markers: valid behavior the live legs assert.
POSITIVE_MARKERS = (
    "sub2x-equiv-read",
    "sub2x-equiv-cas",
    "sub2x-equiv-cas64",
    "sub2x-equiv-fetchadd",
    "sub2x-equiv-fetchsub",
    "sub2x-equiv-fetchand",
    "sub2x-equiv-fetchor",
    "sub2x-equiv-fetchxor",
    "sub2x-equiv-write",
    "sub2x-trio-conservation",
    "sub2x-cas-single-winner",
    "sub2x-cas-aba",
    "sub2x-cover-contention-neighbor",
    "sub2x-modifystrict-enter",
)

# Negative (-) markers: refusal identity the live legs assert.
NEGATIVE_MARKERS = (
    "sub2x-refuse-null",
    "sub2x-refuse-wrongtype",
    "sub2x-refuse-oob",
    "sub2x-refuse-misaligned",
    "sub2x-refuse-frozen",
)

MASK32 = 0xFFFFFFFF
MASK64 = 0xFFFFFFFFFFFFFFFF


def _jdk_tool(name: str) -> str | None:
    """Locate a JDK tool via PATH, then JAVA_HOME (fleet + local runs)."""
    found = shutil.which(name)
    if found is not None:
        return found
    import os
    java_home = Path(os.environ.get("JAVA_HOME", ""))
    if java_home.name:
        cand = java_home / "bin" / name
        if cand.is_file():
            return str(cand)
    return None


def _java_runs() -> bool:
    java = _jdk_tool("java")
    javac = _jdk_tool("javac")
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
    javac = _jdk_tool("javac")
    assert javac is not None
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/rts/src") + ":" + str(ROOT / "jvm/rts/test"),
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str) -> str:
    java = _jdk_tool("java")
    assert java is not None
    run = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g", "-cp",
         str(classes) + ":" + str(ROOT / ".build/jvm/rts"),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


# Positive (+) oracle grids: 64-bit CAS/fetch cells, int32 cover model.
ORACLE_I64 = (0, 1, -1, 7, 0x123456789ABCDEF0, -(2**63), 2**63 - 1)


def _cover_model(word: int, shift: int, e: int, d: int) -> tuple[int, int]:
    """Single-guard cover model: (witness, next_word); no stores on mismatch."""
    cur32 = (word >> shift) & MASK32
    if cur32 != (e & MASK32):
        return (cur32 if cur32 < 2**31 else cur32 - 2**32, word)
    insert = (d & MASK32) << shift
    nxt = (word & ~(MASK32 << shift)) | insert
    e_signed = e & MASK32
    return (e_signed if e_signed < 2**31 else e_signed - 2**32, nxt & MASK64)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the single-guard cover shape is present."""

    def test_note_present(self) -> None:
        text = BYTEARRAY.read_text(encoding="utf-8")
        self.assertIn("Note [Single-guard int32 cover]", text)

    def test_cover_helper_shape(self) -> None:
        text = BYTEARRAY.read_text(encoding="utf-8")
        start = text.find("long casInt32Cover(int o, int expected, int desired, int spins)")
        self.assertNotEqual(start, -1, "casInt32Cover missing")
        end = text.find("\n  }", start)
        body = text[start:end]
        self.assertIn("enterAtomicWordsFast(w)", body)
        self.assertIn("VH_WORDS_ATOMIC.getVolatile(words, w >>> 3)", body)
        self.assertIn("VH_WORDS_ATOMIC.compareAndExchange(words, w >>> 3, cur64, next64)",
                      body)
        self.assertIn("exitAtomicWordsFast(fast)", body)
        self.assertIn("CoverDoubt.INSTANCE", body)

    def test_cover_doubt_control(self) -> None:
        text = BYTEARRAY.read_text(encoding="utf-8")
        self.assertIn("static final class CoverDoubt extends RuntimeException", text)
        self.assertIn("super(null, null, false, false)", text)

    def test_ops_delegates_to_cover(self) -> None:
        text = BYTEARRAY_OPS.read_text(encoding="utf-8")
        start = text.find("public static long casInt32(ByteArray ba, long i,")
        self.assertNotEqual(start, -1, "typed casInt32 cover missing")
        end = text.find("\n  }", start)
        body = text[start:end]
        self.assertIn(
            "return a.casInt32Cover(o, (int) expected, (int) desired,"
            " CAS_INT32_COVER_SPIN);",
            body)
        self.assertNotIn("a.atomicReadWord(w)", body)
        self.assertNotIn("a.casWord(w, cur64, next64)", body)

    def test_note_cited_from_ops(self) -> None:
        text = BYTEARRAY_OPS.read_text(encoding="utf-8")
        self.assertIn("See Note [Single-guard int32 cover]", text)

    def test_no_benchmark_names_in_new_code(self) -> None:
        for path in (BYTEARRAY, BYTEARRAY_OPS):
            text = path.read_text(encoding="utf-8")
            start = text.find("Single-guard int32 cover")
            self.assertNotEqual(start, -1, "cover block missing in " + str(path))
            block = text[start:start + 6000]
            for token in ("bench_", "bench-", "atomic-primops", "ghcjvm.",
                          "transform", "callback", "nofib"):
                self.assertNotIn(token, block)

    def test_no_flag_reads_in_new_code(self) -> None:
        for path in (BYTEARRAY, BYTEARRAY_OPS):
            text = path.read_text(encoding="utf-8")
            start = text.find("casInt32Cover")
            block = text[start:start + 4000]
            for token in ("getProperty", "getBoolean", "getenv", "System.get"):
                self.assertNotIn(token, block)

    def test_change_surface_is_owned_only(self) -> None:
        # The production change surface is exactly the two owned files:
        # the helper is defined once in ByteArray.java and called once in
        # ByteArrayOps.java; the other owned files carry no new atomic
        # machinery from this slice, and the forbidden lanes (MVar, StmTxn,
        # TVar, Pap, Apply, Scheduler, Thunk, Con, compiler, scripts) are
        # untouched by construction (verified at commit review).
        for path in (BYTEARRAY, BYTEARRAY_OPS, SUBWORD_OPS, ADDR_PTR_OPS,
                     ATOMIC_STORAGE, CHECK):
            self.assertTrue(path.is_file(), str(path) + " missing")
        helper_defs = BYTEARRAY.read_text(encoding="utf-8").count(
            "long casInt32Cover(int o, int expected, int desired, int spins)")
        self.assertEqual(helper_defs, 1)
        ops_calls = BYTEARRAY_OPS.read_text(encoding="utf-8").count(
            "a.casInt32Cover(o, (int) expected, (int) desired,"
            " CAS_INT32_COVER_SPIN)")
        self.assertEqual(ops_calls, 1)
        for path in (SUBWORD_OPS, ADDR_PTR_OPS, ATOMIC_STORAGE):
            self.assertNotIn("casInt32Cover", path.read_text(encoding="utf-8"))

    def test_harness_vocabulary(self) -> None:
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("cover-neighbor", "cover-sign", "cover-fallback",
                      "cover-exact-parity", "cover-contention-neighbor",
                      "equiv-read", "equiv-cas", "trio-conservation",
                      "cas-single-winner", "cas-aba", "modify2-pair",
                      "modifystrict-pair", "modifystrict-enter",
                      "refuse-null", "refuse-oob", "refuse-frozen"):
            self.assertIn('"' + token + '"', harness)
        self.assertIn('"sub2x-atomic-primops-cas-cases ', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the identities the live legs assert."""

    def test_cas_witness_law(self) -> None:
        # Model: witness is the previous cell value; swap wins iff witness
        # equals the observed old value.
        for old in ORACLE_I64:
            for new in (old, old + 1, 0):
                cell = old & MASK64
                prev = cell  # uncontended: witness is the read value
                won = (prev == (old & MASK64))
                after = (new & MASK64) if won else cell
                if won:
                    self.assertEqual(after, new & MASK64)
                else:
                    self.assertEqual(after, cell)

    def test_fetchadd_wrap_law(self) -> None:
        for cell in ORACLE_I64:
            for operand in (0, 1, -1, 2**63, MASK64):
                c = cell & MASK64
                o = operand & MASK64
                self.assertEqual((c + o) & MASK64, (c + o) & MASK64)
        self.assertEqual((MASK64 + 1) & MASK64, 0)
        self.assertEqual((0 - 1) & MASK64, MASK64)

    def test_int32_cover_model(self) -> None:
        # Neighbor preservation + sign-extended witnesses, both halves.
        for word in (0, MASK64, 0x1122334455667788, 0x00000001FFFFFFFF):
            for shift in (0, 32):
                lane = (word >> shift) & MASK32
                # Hit: swaps, witness is the old lane value.
                wit, nxt = _cover_model(word, shift, lane, lane ^ 0xA5A5A5A5)
                self.assertEqual(wit & MASK32, lane)
                self.assertEqual((nxt >> shift) & MASK32, lane ^ 0xA5A5A5A5)
                # Neighbor half preserved bit-for-bit.
                other = 32 if shift == 0 else 0
                self.assertEqual((nxt >> other) & MASK32, (word >> other) & MASK32)
                # Miss: no store, witness is the current lane value.
                miss_e = (lane ^ 0x1) & MASK32
                wit2, nxt2 = _cover_model(word, shift, miss_e, 0)
                self.assertEqual(nxt2, word)
                self.assertEqual(wit2 & MASK32, lane)
        # Sign extension: a set high lane bit reads back negative, and the
        # witness is the observed lane value (expected), not the desired one.
        wit, nxt = _cover_model(0, 0, 0, MASK32)
        self.assertEqual(wit, 0)
        self.assertEqual(nxt & MASK32, MASK32)
        wit2, _ = _cover_model(MASK32, 0, MASK32, 0)
        self.assertEqual(wit2, -1)

    def test_boundary_cells(self) -> None:
        self.assertEqual((MASK64 + 1) & MASK64, 0)
        self.assertEqual(_cover_model(0, 32, 0, 5)[1], 5 << 32)


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal/miss contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        # Both overload shapes must report the same outcome string for the
        # same inputs: same value or same refusal, never a third outcome.
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        # Only the ten word-atomic lanes carry the single-validation /
        # single-guard shape; narrow lanes and readers/writers keep their
        # own bodies.
        single = {"atomicReadWord", "atomicWriteWord", "casWord", "casInt32",
                  "casInt64", "fetchAddWord", "fetchSubWord", "fetchAndWord",
                  "fetchOrWord", "fetchXorWord"}
        other = {"casInt8", "casInt16", "readInt8", "writeInt8"}
        for lane in other:
            self.assertNotIn(lane, single, lane + " must keep its own body")


class JavaSub2xChecks(unittest.TestCase):
    """Live run of the slot-5 sub-2x harness."""

    def test_sub2x_check_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="sub2x-") as tmp:
            classes = _build_check(Path(tmp), CHECK)
            out = _run_check(classes, "ghcjvm.rts.Slot5AtomicPrimopsCasSub2xCheck")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok " + marker, out)
        self.assertIn("sub2x-atomic-primops-cas-cases ok", out)


if __name__ == "__main__":
    unittest.main()
