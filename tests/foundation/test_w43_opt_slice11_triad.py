# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 11 (int64 lanes under FreqInlineSize).

Diagnosis (Wave 43 general compiler/RTS optimization, INV-QUAL-006):
``CodeAttribute.code_length`` on the built RTS shows the per-element int64
lanes ``ByteArray.readInt64``/``writeInt64`` at 336 B / 434 B, over HotSpot
C2 ``FreqInlineSize`` (325 B), so C2 can never inline them into 64-bit
bytestring loops. ``readInt64`` keeps its three hottest zero-volatile/zero-fence
lanes inline and delegates the rest verbatim to ``readInt64Slow``;
``writeInt64`` (W13-fix, INV-RTS-004) delegates every store verbatim to
``writeInt64Slow`` because the retired unenrolled ``words[]`` /
``store64Heap`` store lanes skipped the striped epoch (late stores vs
pin-copy/shrink-zero, same-word RMW tearing). Both Slow companions carry
the D2a epoch fallback lane plus the exact D2 locked tail (same gate
order, same ``synchronized (ensurePin())`` monitor, same epoch
enter/re-check/drain discipline, same frozen/bounds/lifted precedence,
aligned ``words[]`` fast lane plus straddling ``load64Heap`` composition
on the read side and the exact-width ``VH_I64_PLAIN`` lane on the write
side). Measured readInt64 drops 336 B -> 177 B and writeInt64 drops
434 B -> 217 B; one canonical slow body per lane remains out of line.

General lane dispatch only: no benchmark, symbol, or posture names in the
touched regions. Out of scope by construction (pinned boundary): the int8
Slow pair (slice 9), ``Selector``, ``Pap.enterFromStack``,
``ApplyBootstrap`` lanes, ``BigNatOps.naturalQuotRem``,
``StmTxn.scrubForPool``, ``Apply.combineDrained`` (slices 1-9 pins), the
explicit-order ``readInt64``/``writeInt64`` overloads, and the
cold-by-design ``takeSlow``/``forceDirectBodySlow``/
``enterForCaseReturnSlow`` helpers.

Defect found in development (same-commit fix, INV-QUAL-007): building
this slice's oracle exposed a pre-existing word-composition defect in
``store64Heap`` (untouched since before Wave 43): the second-word mask
shifted by ``(64 - shift)`` instead of ``shift``, so the ``OR`` value
(``v >>> (64 - shift)``, spanning the low ``shift`` bits) merged stale
high-word bytes into the stored value for ``(i & 7) > 4`` and zeroed
live neighbor bytes for ``(i & 7) < 4``. The 16/32-bit siblings use
exact complementary masks and are unaffected (verified by inspection).
The same commit corrects the mask to ``>>> shift << shift``; the oracle
below is the defect's failing-first reproducer (pre-fix it reports
``MISMATCH`` on the seeded bulk stream; the deterministic all-residue
sweep over nonzero neighbors pins every ``(i & 7)`` through both
entries), the ``+`` legs cover aligned/straddling lanes, pin/frozen
parity, and existing RTS checks, and the ``-`` legs cover
bounds/frozen/truncation/absence refusals.

Positive (+): the chaining shape exists with its pins, the bytecode
metrics below prove the epoch/monitor tails are gone from both hot
entries (``javap -c`` corroboration, exactly one slow call each, no
``monitorenter``/``monitorexit`` inline), the live driver below proves
the slow helpers answer exactly like the inline lanes on general
programs (seeded bulk traffic mixing public and slow entries, aligned
plus straddling lanes, heap-born and pinned-born arrays, pin transition,
frozen reads), no benchmark/symbol special-casing exists in the touched
region, and every emitted classfile verifies (``ClassFile`` parse plus
``-Xverify:all`` on every run).

Negative (-): out-of-bounds and negative indices refuse on both entries
(``IndexOutOfBoundsException``), frozen stores refuse on both entries
(``IllegalStateException``) while frozen reads still succeed, truncated
and non-class bytes measure refused instead of a bogus zero, a missing
method measures absent, and no new flags, system properties, or
environment reads exist in the touched region.

Regression: both int64 fast paths sit under C2 ``FreqInlineSize``
(325 B) and strictly improve on their pre-fix sizes; the slow helpers
remain present out of line.
"""

from __future__ import annotations

import os
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"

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
READ_DESC = "readInt64(I)J"
WRITE_DESC = "writeInt64(IJ)V"
READ_SLOW_DESC = "readInt64Slow(I)J"
WRITE_SLOW_DESC = "writeInt64Slow(IJ)V"
# Pre-fix over-budget sizes (CodeAttribute.code_length on the built RTS).
PREFIX_READ_LEN = 336
PREFIX_WRITE_LEN = 434
NOTE_TITLE = "W43 Int64 Inline Budget"

# Pinned cold/out-of-scope neighbors that this slice must not disturb.
PINNED_METHODS = (
    ("ByteArray.java", "readInt8Slow"),
    ("ByteArray.java", "writeInt8Slow"),
    ("MVar.java", "takeSlow"),
    ("Thunk.java", "forceDirectBodySlow"),
    ("Thunk.java", "enterForCaseReturnSlow"),
    ("Apply.java", "combineDrainedGeneral"),
)

DRIVER_SRC = """\
import ghcjvm.rts.ByteArray;
import java.lang.reflect.Method;
import java.nio.ByteBuffer;

public class Slice11Int64Driver {
  static long lcg(long x) {
    return x * 6364136223846793005L + 1442695040888963407L;
  }

  static void putLe(byte[] model, int i, long v) {
    for (int b = 0; b < 8; b++) {
      model[i + b] = (byte) (v >>> (8 * b));
    }
  }

  static void refuseCheck(String tag, Runnable r, Class<?> want) {
    try {
      r.run();
    } catch (Throwable t) {
      if (want.isInstance(t)) {
        System.out.println("REFUSAL_OK " + tag + " " + t.getClass().getSimpleName());
        return;
      }
      System.out.println("REFUSAL_WRONG " + tag + " " + t.getClass().getName());
      System.exit(1);
    }
    System.out.println("REFUSAL_MISSING " + tag);
    System.exit(1);
  }

  public static void main(String[] args) throws Exception {
    int cap = Integer.parseInt(args[0]);
    long seed = Long.parseUnsignedLong(args[1]);
    int n = Integer.parseInt(args[2]);
    boolean pinnedBorn = args[3].equals("pinned");
    ByteArray ba = pinnedBorn ? new ByteArray(cap, true) : new ByteArray(cap);
    Method readSlow =
        ByteArray.class.getDeclaredMethod("readInt64Slow", int.class);
    Method writeSlow =
        ByteArray.class.getDeclaredMethod("writeInt64Slow", int.class, long.class);
    readSlow.setAccessible(true);
    writeSlow.setAccessible(true);
    long x = seed;
    byte[] model = new byte[cap];
    int span = cap - 7;
    for (int k = 0; k < n; k++) {
      x = lcg(x);
      int i = (int) Long.remainderUnsigned(x >>> 11, span);
      x = lcg(x);
      long v = x;
      x = lcg(x);
      if ((k & 1) == 0) {
        ba.writeInt64(i, v);
      } else {
        writeSlow.invoke(ba, i, v);
      }
      putLe(model, i, v);
      long got = ((k & 3) == 3)
          ? (long) readSlow.invoke(ba, i)
          : ba.readInt64(i);
      if (got != v) {
        System.out.println("MISMATCH " + k + " " + i + " " + v + " " + got);
        System.exit(1);
      }
    }
    // Explicit aligned lane (words[] fast path) plus a straddling lane
    // (word-boundary composition), written through one entry and read
    // through the other.
    long laneA = 0x0102030405060708L;
    ba.writeInt64(0, laneA);
    putLe(model, 0, laneA);
    if (ba.readInt64(0) != laneA) {
      System.out.println("LANE_A_MISMATCH");
      System.exit(1);
    }
    if ((long) readSlow.invoke(ba, 0) != laneA) {
      System.out.println("LANE_A_SLOW_MISMATCH");
      System.exit(1);
    }
    long laneB = 0x191A1B1C1D1E1F20L;
    writeSlow.invoke(ba, 1, laneB);
    putLe(model, 1, laneB);
    if (ba.readInt64(1) != laneB) {
      System.out.println("LANE_B_MISMATCH");
      System.exit(1);
    }
    if ((long) readSlow.invoke(ba, 1) != laneB) {
      System.out.println("LANE_B_SLOW_MISMATCH");
      System.exit(1);
    }
    System.out.println("LANES_OK");
    // Deterministic residue sweep: every (i & 7) straddling over nonzero
    // neighbors, alternating entries, verified on both entries each step.
    // A stale-merge composer fails here even when bulk seeds miss it.
    for (int q = 0; q < cap; q++) {
      ba.writeInt8(q, (byte) 0xA5);
      model[q] = (byte) 0xA5;
    }
    int base = 8;
    for (int d = 0; d < 8; d++) {
      int j = base + d;
      long w = 0x000000FF00000000L + (d + 1);
      if ((d & 1) == 0) {
        ba.writeInt64(j, w);
      } else {
        writeSlow.invoke(ba, j, w);
      }
      putLe(model, j, w);
      long r1 = ba.readInt64(j);
      long r2 = (long) readSlow.invoke(ba, j);
      if (r1 != w || r2 != w) {
        System.out.println("RESIDUE_MISMATCH " + d + " " + j + " " + w + " " + r1 + " " + r2);
        System.exit(1);
      }
    }
    System.out.println("RESIDUE_OK");
    StringBuilder sb = new StringBuilder();
    for (int i = 0; i < cap; i++) {
      byte got = ba.readInt8(i);
      if (got != model[i]) {
        System.out.println("FINAL_MISMATCH " + i + " " + model[i] + " " + got);
        System.exit(1);
      }
      sb.append(String.format("%02x", got & 0xFF));
    }
    System.out.println("FINAL " + sb);
    // Pin transition: pin, then every lane still reads back on both entries.
    ByteBuffer view = ba.pin();
    if (view == null) {
      System.out.println("PIN_NULL");
      System.exit(1);
    }
    for (int i = 0; i + 8 <= cap; i++) {
      long want = 0;
      for (int b = 7; b >= 0; b--) {
        want = (want << 8) | (model[i + b] & 0xFF);
      }
      if (ba.readInt64(i) != want || (long) readSlow.invoke(ba, i) != want) {
        System.out.println("PINNED_MISMATCH " + i);
        System.exit(1);
      }
    }
    System.out.println("PIN_OK");
    // Frozen refusal on both write entries; reads still succeed.
    ByteArray fr = ba.freeze();
    refuseCheck(
        "frozen-public", () -> fr.writeInt64(0, 7L), IllegalStateException.class);
    refuseCheck(
        "frozen-slow",
        () -> {
          try {
            writeSlow.invoke(fr, 0, 7L);
          } catch (Exception e) {
            Throwable c = e.getCause() == null ? e : e.getCause();
            if (c instanceof RuntimeException re) {
              throw re;
            }
            throw new RuntimeException(c);
          }
        },
        IllegalStateException.class);
    long frWant = 0;
    for (int b = 7; b >= 0; b--) {
      frWant = (frWant << 8) | (model[b] & 0xFF);
    }
    if (fr.readInt64(0) != frWant || (long) readSlow.invoke(fr, 0) != frWant) {
      System.out.println("FROZEN_READ_MISMATCH");
      System.exit(1);
    }
    System.out.println("FROZEN_READ_OK");
    // Bounds refusal on both entries (last legal start is cap - 8).
    ByteArray live = pinnedBorn ? new ByteArray(cap, true) : new ByteArray(cap);
    refuseCheck(
        "oob-read-public", () -> live.readInt64(cap - 7), IndexOutOfBoundsException.class);
    refuseCheck(
        "oob-write-public",
        () -> live.writeInt64(cap - 7, 1L), IndexOutOfBoundsException.class);
    refuseCheck(
        "neg-read-public", () -> live.readInt64(-1), IndexOutOfBoundsException.class);
    refuseCheck(
        "neg-write-public",
        () -> live.writeInt64(-1, 1L), IndexOutOfBoundsException.class);
    refuseCheck(
        "oob-read-slow",
        () -> {
          try {
            readSlow.invoke(live, cap - 7);
          } catch (Exception e) {
            Throwable c = e.getCause() == null ? e : e.getCause();
            if (c instanceof RuntimeException re) {
              throw re;
            }
            throw new RuntimeException(c);
          }
        },
        IndexOutOfBoundsException.class);
    System.out.println("DRIVER_OK");
  }
}
"""


def _read(name: str, base: Path = RTS_SRC) -> str:
    return (base / name).read_text(encoding="utf-8")


def _method_body(text: str, start_marker: str) -> str:
    start = text.index(start_marker)
    end = text.index("\n  }", start)
    return text[start:end]


def _bytearray_src() -> str:
    return _read("ByteArray.java")


def _read_body() -> str:
    return _method_body(_bytearray_src(), "public long readInt64(int i)")


def _write_body() -> str:
    return _method_body(_bytearray_src(), "public void writeInt64(int i, long v)")


def _read_slow_body() -> str:
    return _method_body(_bytearray_src(), "private long readInt64Slow(int i)")


def _write_slow_body() -> str:
    return _method_body(
        _bytearray_src(), "private void writeInt64Slow(int i, long v)"
    )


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
        if (cand / "ghcjvm" / "rts" / "ByteArray.class").is_file():
            return cand
    return None


def _built_rts_test() -> Path | None:
    for cand in (
        REPO_ROOT / ".build" / "jvm" / "rts-test",
        Path("/tmp/wo-w43-size/rts-test"),
    ):
        if (cand / "ghcjvm" / "rts" / "ByteArrayAtomicCheck.class").is_file():
            return cand
    return None


def _java_bin(name: str) -> Path | None:
    if JAVA_HOME.name != "":
        cand = JAVA_HOME / "bin" / name
        if cand.is_file():
            return cand
    found = shutil.which(name)
    return Path(found) if found else None


def _run_java_check(
    rts: Path, tst: Path, main: str, fast: bool = False
) -> subprocess.CompletedProcess[str]:
    java = _java_bin("java") or Path("java")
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


def _javap_bytearray() -> str | None:
    """Disassemble ``ghcjvm.rts.ByteArray`` (``javap -c`` audit)."""
    javap = _java_bin("javap")
    rts = _built_rts()
    if javap is None or rts is None:
        return None
    proc = subprocess.run(
        [str(javap), "-c", "-p", "-cp", str(rts), "ghcjvm.rts.ByteArray"],
        capture_output=True,
        text=True,
        timeout=120,
    )
    if proc.returncode != 0:
        return None
    return proc.stdout


def _javap_section(dump: str, header_sub: str) -> str | None:
    lines = dump.splitlines()
    for idx, line in enumerate(lines):
        if header_sub in line:
            body = []
            for follow in lines[idx:]:
                if follow == "" and body:
                    break
                body.append(follow)
            return "\n".join(body)
    return None


class Slice11DelegationShape(unittest.TestCase):
    """Positive (+): the cold-arm delegation shape exists with its pins."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_SRC / "ByteArray.java").is_file())
        self.assertTrue((RTS_SRC / "ByteArrayOps.java").is_file())

    def test_hot_entries_delegate_to_slow(self) -> None:
        # Pre-fix these calls do not exist (monolithic lanes).
        self.assertIn("return readInt64Slow(i);", _read_body(), "read delegate")
        self.assertIn("writeInt64Slow(i, v);", _write_body(), "write delegate")
        self.assertIn("private long readInt64Slow(int i)", _bytearray_src())
        self.assertIn(
            "private void writeInt64Slow(int i, long v)", _bytearray_src()
        )

    def test_hot_entries_keep_three_lanes_inline(self) -> None:
        # The hottest zero-volatile/zero-fence lanes stay in the hot READ
        # body. The hot WRITE body (W13-fix) enrolls every fast store in
        # the striped epoch via writeInt64Slow, so no unenrolled lane may
        # remain inline there (see the negative leg below).
        for marker in (
            "unpinnedBirthFast()",
            "singleCapWords()",
            "zeroFence()",
        ):
            with self.subTest(marker=marker):
                self.assertIn(marker, _read_body(), "read/" + marker)

    def test_hot_write_rejects_unenrolled_lanes(self) -> None:
        # Negative (-): stale unenrolled store claims fail closed. The hot
        # write body must not pin any retired zero-volatile/zero-fence
        # lane or words[] composer; it delegates verbatim to the enrolled
        # epoch lane.
        write = _write_body()
        for marker in (
            "unpinnedBirthFast()",
            "singleCapWords()",
            "zeroFence()",
            "store64Heap",
        ):
            with self.subTest(marker=marker):
                self.assertNotIn(marker, write, "write/" + marker)
        self.assertIn("writeInt64Slow(i, v);", write, "write delegate")
        self.assertIn("W13-fix", write, "write enrollment pin")

    def test_hot_entries_run_no_locked_tail(self) -> None:
        # The D2a epoch lane and the D2 locked tail moved out: no monitor,
        # no bounds/refusal machinery, no epoch RMWs inline.
        for body, tag in ((_read_body(), "read"), (_write_body(), "write")):
            for token in (
                "synchronized",
                "bounds(",
                "mutate(",
                "EPOCH.getAndIncrement",
                "EPOCH.getAndDecrement",
                "ensurePin()",
                "refuseIfLifted",
            ):
                with self.subTest(entry=tag, token=token):
                    self.assertNotIn(token, body, tag + "/" + token)

    def test_slow_helpers_keep_exact_tail(self) -> None:
        read_slow = _read_slow_body()
        write_slow = _write_slow_body()
        for token in (
            "RtsSwitchPoints.isNoPinOrShrink()",
            "EPOCH.getAndIncrement(slot);",
            "EPOCH.getAndDecrement(slot);",
            "synchronized (ensurePin()) {",
            "bounds(i, 8);",
            "liveSegmentLocked()",
        ):
            with self.subTest(token=token):
                self.assertIn(token, read_slow, "read-slow/" + token)
                self.assertIn(token, write_slow, "write-slow/" + token)
        self.assertIn("mutate();", write_slow, "write-slow frozen guard")
        self.assertIn(
            'refuseIfLiftedIntersect("writeInt64", i, 8);', write_slow
        )
        # The aligned words[] lane plus straddling composition survive.
        self.assertIn("load64Heap(words, i)", read_slow)
        self.assertIn("VH_I64_PLAIN", read_slow)
        self.assertIn("VH_I64_PLAIN", write_slow)
        # The locked tail stores exact-width lanes, never a words[] RMW
        # (W13-fix): the composer lives on the hot zero-volatile lanes.
        self.assertNotIn("store64Heap", write_slow, "no RMW under monitor")

    def test_hot_read_uses_fixed_composer(self) -> None:
        # Both hot zero-volatile read lanes compose straddling loads
        # through load64Heap (whose second-word mask this slice corrects);
        # the hot write body carries no composer at all (W13-fix: the
        # write Slow helper stores exact-width VH lanes, never a words[]
        # RMW -- see above).
        self.assertEqual(_read_body().count("load64Heap(words, i)"), 2)
        self.assertNotIn("store64Heap", _write_body(), "no RMW inline")
        self.assertNotIn("load64Heap", _write_body(), "no composer inline")

    def test_gate_order_preserved(self) -> None:
        # W13-fix: the hot write body carries no store lane at all, so the
        # frozen guard lives entirely in the slow helper: !frozen on the
        # epoch lane plus mutate() under the monitor (same precedence).
        write = _write_body()
        self.assertIn("writeInt64Slow(i, v);", write, "write delegate")
        self.assertNotIn("!frozen", write, "no inline frozen check")
        write_slow = _write_slow_body()
        self.assertLess(
            write_slow.index("!frozen"), write_slow.index("synchronized (ensurePin()) {")
        )
        self.assertLess(
            write_slow.index("synchronized (ensurePin()) {"), write_slow.index("mutate();")
        )

    def test_note_crossrefs(self) -> None:
        src = _bytearray_src()
        # Exactly one definition (the read javadoc) plus three See
        # references (the hot read body plus both slow-helper javadocs).
        # The hot write body carries the W13-fix enrollment comment and
        # no Note crossref of its own.
        self.assertEqual(src.count("Note [" + NOTE_TITLE + "]"), 4)
        self.assertEqual(src.count("See Note [" + NOTE_TITLE + "]"), 3)
        self.assertIn("See Note [" + NOTE_TITLE + "]", _read_body())
        self.assertNotIn("See Note [" + NOTE_TITLE + "]", _write_body())
        # The slow helpers' See references live in their javadoc headers,
        # just above the method bodies.
        self.assertIn(
            "See Note [" + NOTE_TITLE + "]: the epoch fallback lane plus the exact\n"
            "   * D2 locked tail of {@link #readInt64}",
            src,
        )
        self.assertIn(
            "See Note [" + NOTE_TITLE + "]: the epoch fallback lane plus the exact\n"
            "   * D2 locked tail of {@link #writeInt64}",
            src,
        )

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: general lane dispatch only.
        for body, tag in (
            (_read_body(), "read"),
            (_write_body(), "write"),
            (_read_slow_body(), "read-slow"),
            (_write_slow_body(), "write-slow"),
        ):
            for token in (
                "benchmark",
                "Benchmark",
                "BENCH",
                "bytestring-builder",
                "nofib",
                "Nofib",
            ):
                with self.subTest(entry=tag, token=token):
                    self.assertNotIn(token, body, tag + "/" + token)

    def test_no_new_flags_or_env_reads(self) -> None:
        # The touched regions add no configuration surface.
        for body, tag in (
            (_read_body(), "read"),
            (_write_body(), "write"),
            (_read_slow_body(), "read-slow"),
            (_write_slow_body(), "write-slow"),
        ):
            for token in ("System.getProperty", "System.getenv", "getenv("):
                with self.subTest(entry=tag, token=token):
                    self.assertNotIn(token, body, tag + "/" + token)

    def test_pinned_neighbors_untouched(self) -> None:
        # Slices 1-9 pins stay intact: cold-by-design slows and the
        # STM/Apply cold bodies this slice must not reclassify.
        for path, marker in PINNED_METHODS:
            with self.subTest(pin=path + ":" + marker):
                self.assertIn(marker, _read(path), marker)


def _lcg(x: int) -> int:
    return (x * 6364136223846793005 + 1442695040888963407) & 0xFFFFFFFFFFFFFFFF


def _put_le(model: bytearray, i: int, v: int) -> None:
    for b in range(8):
        model[i + b] = (v >> (8 * b)) & 0xFF


def _model_final(cap: int, seed: int, n: int) -> bytes:
    """Reference model for the driver op stream (heap and pinned agree)."""
    model = bytearray(cap)
    x = seed
    span = cap - 7
    for _ in range(n):
        x = _lcg(x)
        i = ((x >> 11) % span + span) % span
        x = _lcg(x)
        v = x
        x = _lcg(x)
        _put_le(model, i, v)
    _put_le(model, 0, 0x0102030405060708)
    _put_le(model, 1, 0x191A1B1C1D1E1F20)
    for q in range(cap):
        model[q] = 0xA5
    base = 8
    for d in range(8):
        _put_le(model, base + d, 0x000000FF00000000 + (d + 1))
    return bytes(model)


class Slice11Int64Oracle(unittest.TestCase):
    """Positive (+): slow helpers answer exactly like the inline lanes."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts = _built_rts()
        cls.tst = _built_rts_test()

    def _require_dirs(self) -> tuple[Path, Path]:
        if self.rts is None or self.tst is None:
            self.skipTest(
                "live oracle needs built RTS classes "
                "(.build/jvm/rts + .build/jvm/rts-test); "
                "static legs above still ran"
            )
        assert self.rts is not None and self.tst is not None
        return (self.rts, self.tst)

    def _run_driver(self, cap: int, seed: int, n: int, mode: str) -> str:
        rts, _ = self._require_dirs()
        javac = _java_bin("javac")
        java = _java_bin("java")
        if javac is None or java is None:
            self.skipTest("live oracle needs javac+java from the pinned JDK")
        with tempfile.TemporaryDirectory(prefix="w43-slice11-oracle-") as tmp:
            src = Path(tmp) / "Slice11Int64Driver.java"
            src.write_text(DRIVER_SRC, encoding="utf-8")
            comp = subprocess.run(
                [str(javac), "-cp", str(rts), "-d", tmp, str(src)],
                capture_output=True,
                text=True,
                timeout=300,
            )
            self.assertEqual(comp.returncode, 0, comp.stderr)
            cmd = [str(java), "-Xverify:all"]
            cmd += ["-cp", str(rts) + os.pathsep + str(tmp),
                    "Slice11Int64Driver", str(cap), str(seed), str(n), mode]
            run = subprocess.run(cmd, capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
            return run.stdout

    def _check_driver(self, cap: int, seed: int, n: int, mode: str) -> None:
        out = self._run_driver(cap, seed, n, mode)
        expect = _model_final(cap, seed, n).hex()
        self.assertIn("LANES_OK", out, out[-2000:])
        self.assertIn("RESIDUE_OK", out, out[-2000:])
        self.assertIn("FINAL " + expect, out, out[-2000:])
        self.assertIn("PIN_OK", out, out[-2000:])
        self.assertIn("REFUSAL_OK frozen-public IllegalStateException", out)
        self.assertIn("REFUSAL_OK frozen-slow IllegalStateException", out)
        self.assertIn("FROZEN_READ_OK", out)
        self.assertIn("REFUSAL_OK oob-read-public IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK oob-write-public IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK neg-read-public IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK neg-write-public IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK oob-read-slow IndexOutOfBoundsException", out)
        self.assertIn("DRIVER_OK", out, out[-2000:])

    def test_heap_round_trip_and_refusals(self) -> None:
        self._check_driver(64, 0x9E3779B97F4A7C15, 5000, "heap")

    def test_pinned_born_round_trip_and_refusals(self) -> None:
        self._check_driver(64, 0x243F6A8885A308D3, 5000, "pinned")

    def test_small_cap_straddling_parity(self) -> None:
        # Odd capacity forces unaligned/straddling offsets through both entries.
        self._check_driver(37, 0xB5297A4D, 3000, "heap")

    def test_existing_bytearray_checks_green(self) -> None:
        rts, tst = self._require_dirs()
        for main in (
            "ghcjvm.rts.ByteArrayAtomicCheck",
            "ghcjvm.rts.AlignedPinnedByteArrayCheck",
            "ghcjvm.rts.ByteArrayLockFreeLitmusCheck",
        ):
            for fast in (False, True):
                with self.subTest(main=main, fast=fast):
                    proc = _run_java_check(rts, tst, main, fast=fast)
                    self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)

    def test_javap_corroborates_delegation(self) -> None:
        dump = _javap_bytearray()
        if dump is None:
            self.skipTest("javap -c unavailable; source-shape legs above still ran")
        read = _javap_section(dump, "public long readInt64(int)")
        write = _javap_section(dump, "public void writeInt64(int, long)")
        self.assertIsNotNone(read, "no readInt64 section in javap -c")
        self.assertIsNotNone(write, "no writeInt64 section in javap -c")
        assert read is not None and write is not None
        # The overloads take ByteOrder: pin the single-arg lane sections.
        self.assertNotIn("ByteOrder", read.splitlines()[0], "wrong overload")
        self.assertNotIn("ByteOrder", write.splitlines()[0], "wrong overload")
        # Delegation: exactly one slow call each, no locked tail inline.
        self.assertEqual(read.count("readInt64Slow"), 1, read)
        self.assertEqual(write.count("writeInt64Slow"), 1, write)
        for section, tag in ((read, "read"), (write, "write")):
            with self.subTest(entry=tag):
                self.assertNotIn("monitorenter", section, tag)
                self.assertNotIn("monitorexit", section, tag)


class Slice11RegressionBudget(unittest.TestCase):
    """Regression: both int64 fast paths sit under C2 FreqInlineSize."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts = _built_rts()

    def _require_rts(self) -> Path:
        if self.rts is None:
            self.skipTest(
                "regression legs need built RTS classes "
                "(.build/jvm/rts/ghcjvm/rts/ByteArray.class); "
                "static legs above still ran"
            )
        assert self.rts is not None
        return self.rts

    def _table(self) -> dict[str, int]:
        return _parse_code_lengths(
            (self._require_rts() / "ghcjvm" / "rts" / "ByteArray.class").read_bytes()
        )

    def test_read_under_freq_inline_size(self) -> None:
        # Pre-fix measured 336 B (over the 325 B cliff); post-fix 177 B.
        table = self._table()
        self.assertIn(READ_DESC, table)
        self.assertLess(
            table[READ_DESC], PREFIX_READ_LEN, f"readInt64={table[READ_DESC]}B not improved"
        )
        self.assertLessEqual(
            table[READ_DESC],
            FREQ_INLINE_SIZE,
            f"readInt64={table[READ_DESC]}B over FreqInlineSize",
        )

    def test_write_under_freq_inline_size(self) -> None:
        # Pre-fix measured 434 B (over the 325 B cliff); post-fix 217 B.
        table = self._table()
        self.assertIn(WRITE_DESC, table)
        self.assertLess(
            table[WRITE_DESC],
            PREFIX_WRITE_LEN,
            f"writeInt64={table[WRITE_DESC]}B not improved",
        )
        self.assertLessEqual(
            table[WRITE_DESC],
            FREQ_INLINE_SIZE,
            f"writeInt64={table[WRITE_DESC]}B over FreqInlineSize",
        )

    def test_slow_helpers_present_out_of_line(self) -> None:
        # The delegation removed no logic: one canonical slow body per lane
        # still exists out of line (non-trivial: epoch lane + locked tail).
        table = self._table()
        for desc in (READ_SLOW_DESC, WRITE_SLOW_DESC):
            with self.subTest(helper=desc):
                self.assertIn(desc, table, "cold helper lost")
                self.assertGreater(table[desc], 100, desc + " looks gutted")

    def test_absent_method_measures_absent(self) -> None:
        # Negative: a missing method measures absent, never a bogus zero.
        table = self._table()
        self.assertNotIn("readInt64X(I)J", table)
        self.assertIsNone(table.get("readInt64X(I)J"))

    def test_malformed_class_bytes_refuse(self) -> None:
        # Negative: truncated and non-class bytes fail closed, never a
        # bogus zero-length table.
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"\xca\xfe\xba\xbe\x00\x01")
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"definitely not a class file........")


if __name__ == "__main__":
    unittest.main()
