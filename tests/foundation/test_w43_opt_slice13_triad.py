# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 13 (int32 lanes under FreqInlineSize).

Diagnosis (Wave 43 general compiler/RTS optimization, INV-QUAL-006):
``CodeAttribute.code_length`` on the built RTS shows the per-element int32
write lane ``ByteArray.writeInt32`` at 377 B, over HotSpot C2
``FreqInlineSize`` (325 B), so C2 can never inline it into 32-bit loops;
its ``readInt32`` sibling sits at 303 B, uncomfortably close to the cliff
with no headroom. ``readInt32`` keeps its three hottest
zero-volatile/zero-fence lanes inline and delegates the rest verbatim to
``readInt32Slow``; ``writeInt32`` (W13-fix, INV-RTS-004) delegates every
store verbatim to ``writeInt32Slow`` because the retired unenrolled
``words[]``/``store32Heap`` store lanes skipped the striped epoch (late
stores vs pin-copy/shrink-zero, same-word RMW tearing). Both Slow
companions carry the D2a epoch fallback lane plus the exact D2 locked
tail (same gate order, same ``synchronized (ensurePin())`` monitor, same
epoch enter/re-check/drain discipline, same frozen/bounds/lifted
precedence, aligned ``words[]`` fast lane plus straddling ``load32Heap``
composition on the read side and the exact-width ``VH_I32_PLAIN`` lane on
the write side). Measured readInt32 drops 303 B -> 145 B and writeInt32
drops 377 B -> 172 B; one canonical slow body per lane remains out of
line.

The 32-bit word composers were inspected bit by bit for the Slice 11
``store64Heap`` defect class (second-word mask shifted by ``64 - shift``
instead of ``shift``): ``store32Heap`` keeps the second word's top
``32 + done`` bits (``>>> (32 - done) << (32 - done)``) and ORs the
``(32 - done)``-bit value ``v >>> done``, the exact complementary mask,
and ``load32Heap`` composes ``(words[wi] >>> shift) |
(words[wi + 1] << (64 - shift))`` with the ``(int)`` cast taking exactly
the low 32 bits; no defect found, so this slice ships no composer fix.
The deterministic all-residue sweep below pins every ``(i & 7)`` through
both entries over nonzero neighbors as the standing guard.

General lane dispatch only: no benchmark, symbol, or posture names in the
touched regions. Out of scope by construction (pinned boundary): the int8
Slow pair (slice 9), the int64 Slow pair (slice 11), ``Selector``,
``Pap.enterFromStack``, ``ApplyBootstrap`` lanes,
``BigNatOps.naturalQuotRem``, ``StmTxn.scrubForPool``,
``Apply.combineDrained`` (slices 1-11 pins), the explicit-order
``readInt32``/``writeInt32`` overloads, the float/double/int16 lanes
(remaining over-budget lanes for later slices), and the cold-by-design
``takeSlow``/``forceDirectBodySlow``/``enterForCaseReturnSlow`` helpers.

Positive (+): the chaining shape exists with its pins, the bytecode
metrics below prove the epoch/monitor tails are gone from both hot
entries (``javap -c`` corroboration, exactly one slow call each, no
``monitorenter``/``monitorexit`` inline), the live driver below proves
the slow helpers answer exactly like the inline lanes on general
programs (seeded bulk traffic mixing public and slow entries, aligned
plus straddling lanes, heap-born and pinned-born arrays, pin transition,
frozen reads), no benchmark/symbol special-casing exists in the touched
regions, and every emitted classfile verifies (``ClassFile`` parse plus
``-Xverify:all`` on every run).

Negative (-): out-of-bounds and negative indices refuse on both entries
(``IndexOutOfBoundsException``), frozen stores refuse on both entries
(``IllegalStateException``) while frozen reads still succeed, truncated
and non-class bytes measure refused instead of a bogus zero, a missing
method measures absent, and no new flags, system properties, or
environment reads exist in the touched region.

Regression: both int32 fast paths sit under C2 ``FreqInlineSize``
(325 B) and strictly improve on their pre-fix sizes (303 B / 377 B);
the slow helpers remain present out of line.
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
READ_DESC = "readInt32(I)I"
WRITE_DESC = "writeInt32(II)V"
READ_SLOW_DESC = "readInt32Slow(I)I"
WRITE_SLOW_DESC = "writeInt32Slow(II)V"
# Pre-fix over-budget sizes (CodeAttribute.code_length on the built RTS).
PREFIX_READ_LEN = 303
PREFIX_WRITE_LEN = 377
NOTE_TITLE = "W43 Int32 Inline Budget"

# Pinned cold/out-of-scope neighbors that this slice must not disturb.
PINNED_METHODS = (
    ("ByteArray.java", "readInt8Slow"),
    ("ByteArray.java", "writeInt8Slow"),
    ("ByteArray.java", "readInt64Slow"),
    ("ByteArray.java", "writeInt64Slow"),
    ("MVar.java", "takeSlow"),
    ("Thunk.java", "forceDirectBodySlow"),
    ("Thunk.java", "enterForCaseReturnSlow"),
    ("Apply.java", "combineDrainedGeneral"),
)

DRIVER_SRC = """\
import ghcjvm.rts.ByteArray;
import java.lang.reflect.Method;
import java.nio.ByteBuffer;

public class Slice13Int32Driver {
  static long lcg(long x) {
    return x * 6364136223846793005L + 1442695040888963407L;
  }

  static void putLe(byte[] model, int i, int v) {
    for (int b = 0; b < 4; b++) {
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
        ByteArray.class.getDeclaredMethod("readInt32Slow", int.class);
    Method writeSlow =
        ByteArray.class.getDeclaredMethod("writeInt32Slow", int.class, int.class);
    readSlow.setAccessible(true);
    writeSlow.setAccessible(true);
    long x = seed;
    byte[] model = new byte[cap];
    int span = cap - 3;
    for (int k = 0; k < n; k++) {
      x = lcg(x);
      int i = (int) Long.remainderUnsigned(x >>> 11, span);
      x = lcg(x);
      int v = (int) x;
      x = lcg(x);
      if ((k & 1) == 0) {
        ba.writeInt32(i, v);
      } else {
        writeSlow.invoke(ba, i, v);
      }
      putLe(model, i, v);
      int got = ((k & 3) == 3)
          ? (int) readSlow.invoke(ba, i)
          : ba.readInt32(i);
      if (got != v) {
        System.out.println("MISMATCH " + k + " " + i + " " + v + " " + got);
        System.exit(1);
      }
    }
    // Explicit aligned lane (words[] fast path) plus a straddling lane
    // (word-boundary composition at offset 5), written through one entry
    // and read through the other.
    int laneA = 0x01020304;
    ba.writeInt32(0, laneA);
    putLe(model, 0, laneA);
    if (ba.readInt32(0) != laneA) {
      System.out.println("LANE_A_MISMATCH");
      System.exit(1);
    }
    if ((int) readSlow.invoke(ba, 0) != laneA) {
      System.out.println("LANE_A_SLOW_MISMATCH");
      System.exit(1);
    }
    int laneB = 0x191A1B1C;
    writeSlow.invoke(ba, 5, laneB);
    putLe(model, 5, laneB);
    if (ba.readInt32(5) != laneB) {
      System.out.println("LANE_B_MISMATCH");
      System.exit(1);
    }
    if ((int) readSlow.invoke(ba, 5) != laneB) {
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
      int w = 0x00FF0000 + (d + 1);
      if ((d & 1) == 0) {
        ba.writeInt32(j, w);
      } else {
        writeSlow.invoke(ba, j, w);
      }
      putLe(model, j, w);
      int r1 = ba.readInt32(j);
      int r2 = (int) readSlow.invoke(ba, j);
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
    for (int i = 0; i + 4 <= cap; i++) {
      int want = 0;
      for (int b = 3; b >= 0; b--) {
        want = (want << 8) | (model[i + b] & 0xFF);
      }
      if (ba.readInt32(i) != want || (int) readSlow.invoke(ba, i) != want) {
        System.out.println("PINNED_MISMATCH " + i);
        System.exit(1);
      }
    }
    System.out.println("PIN_OK");
    // Frozen refusal on both write entries; reads still succeed.
    ByteArray fr = ba.freeze();
    refuseCheck(
        "frozen-public", () -> fr.writeInt32(0, 7), IllegalStateException.class);
    refuseCheck(
        "frozen-slow",
        () -> {
          try {
            writeSlow.invoke(fr, 0, 7);
          } catch (Exception e) {
            Throwable c = e.getCause() == null ? e : e.getCause();
            if (c instanceof RuntimeException re) {
              throw re;
            }
            throw new RuntimeException(c);
          }
        },
        IllegalStateException.class);
    int frWant = 0;
    for (int b = 3; b >= 0; b--) {
      frWant = (frWant << 8) | (model[b] & 0xFF);
    }
    if (fr.readInt32(0) != frWant || (int) readSlow.invoke(fr, 0) != frWant) {
      System.out.println("FROZEN_READ_MISMATCH");
      System.exit(1);
    }
    System.out.println("FROZEN_READ_OK");
    // Bounds refusal on both entries (last legal start is cap - 4).
    ByteArray live = pinnedBorn ? new ByteArray(cap, true) : new ByteArray(cap);
    refuseCheck(
        "oob-read-public", () -> live.readInt32(cap - 3), IndexOutOfBoundsException.class);
    refuseCheck(
        "oob-write-public",
        () -> live.writeInt32(cap - 3, 1), IndexOutOfBoundsException.class);
    refuseCheck(
        "neg-read-public", () -> live.readInt32(-1), IndexOutOfBoundsException.class);
    refuseCheck(
        "neg-write-public",
        () -> live.writeInt32(-1, 1), IndexOutOfBoundsException.class);
    refuseCheck(
        "oob-read-slow",
        () -> {
          try {
            readSlow.invoke(live, cap - 3);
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
    return _method_body(_bytearray_src(), "public int readInt32(int i)")


def _write_body() -> str:
    return _method_body(_bytearray_src(), "public void writeInt32(int i, int v)")


def _read_slow_body() -> str:
    return _method_body(
        _bytearray_src(), "private int readInt32Slow(int i)"
    )


def _write_slow_body() -> str:
    return _method_body(
        _bytearray_src(), "private void writeInt32Slow(int i, int v)"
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


class Slice13DelegationShape(unittest.TestCase):
    """Positive (+): the cold-arm delegation shape exists with its pins."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_SRC / "ByteArray.java").is_file())
        self.assertTrue((RTS_SRC / "ByteArrayOps.java").is_file())

    def test_hot_entries_delegate_to_slow(self) -> None:
        # Pre-fix these calls do not exist (monolithic lanes).
        self.assertIn("return readInt32Slow(i);", _read_body(), "read delegate")
        self.assertIn("writeInt32Slow(i, v);", _write_body(), "write delegate")
        self.assertIn("private int readInt32Slow(int i)", _bytearray_src())
        self.assertIn(
            "private void writeInt32Slow(int i, int v)", _bytearray_src()
        )

    def test_hot_entries_keep_three_lanes_inline(self) -> None:
        # The hottest zero-volatile/zero-fence lanes stay in the hot READ
        # body. The hot WRITE body (W13-fix) enrolls every fast store in
        # the striped epoch via writeInt32Slow, so no unenrolled lane may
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
            "store32Heap",
            "load32Heap",
        ):
            with self.subTest(marker=marker):
                self.assertNotIn(marker, write, "write/" + marker)
        self.assertIn("writeInt32Slow(i, v);", write, "write delegate")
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
            "bounds(i, 4);",
            "liveSegmentLocked()",
        ):
            with self.subTest(token=token):
                self.assertIn(token, read_slow, "read-slow/" + token)
                self.assertIn(token, write_slow, "write-slow/" + token)
        self.assertIn("mutate();", write_slow, "write-slow frozen guard")
        self.assertIn(
            'refuseIfLiftedIntersect("writeInt32", i, 4);', write_slow
        )
        # The aligned words[] lane plus straddling composition survive.
        self.assertIn("load32Heap(words, i)", read_slow)
        self.assertIn("VH_I32_PLAIN", read_slow)
        self.assertIn("VH_I32_PLAIN", write_slow)
        # The locked tail stores exact-width lanes, never a words[] RMW
        # (W13-fix): the composer lives on the hot zero-volatile lanes.
        self.assertNotIn("store32Heap", write_slow, "no RMW under monitor")

    def test_hot_lanes_use_fixed_composers(self) -> None:
        # Both hot zero-volatile read lanes compose through load32Heap
        # (whose masks this slice audits and finds correct); the D2b read
        # lane goes straight through the exact-width VarHandle. The hot
        # write body carries no composer at all (W13-fix: the write Slow
        # helper stores exact-width VH lanes, never a words[] RMW).
        self.assertEqual(_read_body().count("load32Heap(words, i)"), 2)
        self.assertNotIn("store32Heap(words, i, v)", _write_body())
        self.assertNotIn("load32Heap(words, i)", _write_body())

    def test_load_store32_composer_masks(self) -> None:
        # Slice-11 defect-class guard: the 32-bit composers use exact
        # complementary masks (second word keeps its top bits, OR value
        # spans the low bits); a (64 - shift)-style stale merge would
        # fail the residue sweep below.
        src = _bytearray_src()
        self.assertIn(
            "(words[wi] >>> shift) | (words[wi + 1] << (64 - shift))", src
        )
        self.assertIn(
            "words[wi + 1] = (words[wi + 1] >>> (32 - done) << (32 - done))"
            " | ((v & 0xFFFFFFFFL) >>> done);",
            src,
        )

    def test_gate_order_preserved(self) -> None:
        # W13-fix: the hot write body carries no store lane at all, so the
        # frozen guard lives entirely in the slow helper: !frozen on the
        # epoch lane plus mutate() under the monitor (same precedence).
        write = _write_body()
        self.assertIn("writeInt32Slow(i, v);", write, "write delegate")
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
        # Two definitions (the read javadoc plus the write delegation
        # javadoc) plus three See references (the hot read body plus both
        # slow-helper javadocs). The hot write body carries the W13-fix
        # enrollment comment and no Note crossref of its own.
        self.assertEqual(src.count("Note [" + NOTE_TITLE + "]"), 5)
        self.assertEqual(src.count("See Note [" + NOTE_TITLE + "]"), 3)
        self.assertIn("See Note [" + NOTE_TITLE + "]", _read_body())
        self.assertNotIn("See Note [" + NOTE_TITLE + "]", _write_body())
        self.assertIn(
            "Note [" + NOTE_TITLE + "]: Wave 43 delegates to",
            src,
        )
        self.assertIn("{@link #writeInt32Slow}", src)
        # The slow helpers' See references live in their javadoc headers,
        # just above the method bodies.
        self.assertIn(
            "See Note [" + NOTE_TITLE + "]: the epoch fallback lane plus the exact\n"
            "   * D2 locked tail of {@link #readInt32}",
            src,
        )
        self.assertIn(
            "See Note [" + NOTE_TITLE + "]: the epoch fallback lane plus the exact\n"
            "   * D2 locked tail of {@link #writeInt32}",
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
        # Slices 1-11 pins stay intact: cold-by-design slows and the
        # STM/Apply cold bodies this slice must not reclassify.
        for path, marker in PINNED_METHODS:
            with self.subTest(pin=path + ":" + marker):
                self.assertIn(marker, _read(path), marker)


def _lcg(x: int) -> int:
    return (x * 6364136223846793005 + 1442695040888963407) & 0xFFFFFFFFFFFFFFFF


def _put_le32(model: bytearray, i: int, v: int) -> None:
    for b in range(4):
        model[i + b] = (v >> (8 * b)) & 0xFF


def _model_final(cap: int, seed: int, n: int) -> bytes:
    """Reference model for the driver op stream (heap and pinned agree)."""
    model = bytearray(cap)
    x = seed
    span = cap - 3
    for _ in range(n):
        x = _lcg(x)
        i = ((x >> 11) % span + span) % span
        x = _lcg(x)
        v = x & 0xFFFFFFFF
        x = _lcg(x)
        _put_le32(model, i, v)
    _put_le32(model, 0, 0x01020304)
    _put_le32(model, 5, 0x191A1B1C)
    for q in range(cap):
        model[q] = 0xA5
    base = 8
    for d in range(8):
        _put_le32(model, base + d, 0x00FF0000 + (d + 1))
    return bytes(model)


class Slice13Int32Oracle(unittest.TestCase):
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
        with tempfile.TemporaryDirectory(prefix="w43-slice13-oracle-") as tmp:
            src = Path(tmp) / "Slice13Int32Driver.java"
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
                    "Slice13Int32Driver", str(cap), str(seed), str(n), mode]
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
        read = _javap_section(dump, "public int readInt32(int)")
        write = _javap_section(dump, "public void writeInt32(int, int)")
        self.assertIsNotNone(read, "no readInt32 section in javap -c")
        self.assertIsNotNone(write, "no writeInt32 section in javap -c")
        assert read is not None and write is not None
        # The overloads take ByteOrder: pin the single-arg lane sections.
        self.assertNotIn("ByteOrder", read.splitlines()[0], "wrong overload")
        self.assertNotIn("ByteOrder", write.splitlines()[0], "wrong overload")
        # Delegation: exactly one slow call each, no locked tail inline.
        self.assertEqual(read.count("readInt32Slow"), 1, read)
        self.assertEqual(write.count("writeInt32Slow"), 1, write)
        for section, tag in ((read, "read"), (write, "write")):
            with self.subTest(entry=tag):
                self.assertNotIn("monitorenter", section, tag)
                self.assertNotIn("monitorexit", section, tag)


class Slice13RegressionBudget(unittest.TestCase):
    """Regression: both int32 fast paths sit under C2 FreqInlineSize."""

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
        # Pre-fix measured 303 B (near the 325 B cliff); post-fix 145 B.
        table = self._table()
        self.assertIn(READ_DESC, table)
        self.assertLess(
            table[READ_DESC], PREFIX_READ_LEN, f"readInt32={table[READ_DESC]}B not improved"
        )
        self.assertLessEqual(
            table[READ_DESC],
            FREQ_INLINE_SIZE,
            f"readInt32={table[READ_DESC]}B over FreqInlineSize",
        )

    def test_write_under_freq_inline_size(self) -> None:
        # Pre-fix measured 377 B (over the 325 B cliff); post-fix 172 B.
        table = self._table()
        self.assertIn(WRITE_DESC, table)
        self.assertLess(
            table[WRITE_DESC],
            PREFIX_WRITE_LEN,
            f"writeInt32={table[WRITE_DESC]}B not improved",
        )
        self.assertLessEqual(
            table[WRITE_DESC],
            FREQ_INLINE_SIZE,
            f"writeInt32={table[WRITE_DESC]}B over FreqInlineSize",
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
        self.assertNotIn("readInt32X(I)I", table)
        self.assertIsNone(table.get("readInt32X(I)I"))

    def test_malformed_class_bytes_refuse(self) -> None:
        # Negative: truncated and non-class bytes fail closed, never a
        # bogus zero-length table.
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"\xca\xfe\xba\xbe\x00\x01")
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"definitely not a class file........")


if __name__ == "__main__":
    unittest.main()
