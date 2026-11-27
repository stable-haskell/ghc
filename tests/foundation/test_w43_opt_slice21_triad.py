# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 21 (elemIndex lane under FreqInlineSize).

Diagnosis (Wave 43 general compiler/RTS optimization, INV-QUAL-006):
``CodeAttribute.code_length`` on the built RTS shows the byte-search lane
``ByteArray.elemIndex`` at 331 B, 6 B over HotSpot C2 ``FreqInlineSize``
(325 B), so C2 can never inline it into byte-scan loops. It keeps its two
hottest zero-volatile/zero-fence SWAR lanes inline (the single-capability
``words[]`` SWAR scan with its dual-mode ``SimdVectorOps.indexOfByte``
threshold dispatch, and the zero-fence segment ``scanSwar`` lane) and
delegates the rest verbatim to its Slow companion (``elemIndexSlow``): the
D2a epoch-guarded SWAR lane plus the exact D2 locked tail (same gate order,
same ``synchronized (ensurePin())`` monitor, same epoch enter/re-check/drain
discipline, same bounds-throw precedence, frozen sources reading identically
on every tier since reads never mutate). Measured elemIndex drops
331 B -> 149 B; one canonical slow body (190 B) remains out of line.

The SWAR composers were inspected bit by bit for the Slice 11
``store64Heap`` defect class (second-word mask shifted by ``64 - shift``
instead of ``shift``): the broadcast pattern zero-extends the needle before
replicating (``((long) (needle & 0xFF)) * 0x0101...`` so a negative needle
never sign-fills the pattern), the zero-byte trick ``(d - LO) & ~d & HI``
flags every matching lane, ``Long.numberOfTrailingZeros(t) >>> 3`` selects
the lowest matching little-endian lane address, ``wordEnd =
off + ((len >>> 3) << 3)`` floors the vector span so no word load reads
outside ``[off, off + len)``, and the scalar tail truncates each lane to a
byte (``(byte) (words[p >>> 3] >>> ((p & 7) << 3))``) before comparing. The
``SimdVectorOps`` threshold arm returns an absolute index and translates it
(``hit - off``) to the relative convention every other tier uses. No
composer fix ships here; the deterministic residue sweep pins every
``off & 7`` plus the 63/64/65 threshold boundary through both entries, and
the final byte-exact model pins scan results over a seeded fill, as the
standing guard.

General lane dispatch only: no benchmark, symbol, or posture names in the
touched regions. Out of scope by construction (pinned boundary): the int8
Slow pair (slice 9), the int64 Slow pair (slice 11), the int32 Slow pair
(slice 13), the double Slow pair (slice 15), the float Slow pair
(slice 17), the int16 Slow pair (slice 19), ``Selector``,
``Pap.enterFromStack``, ``ApplyBootstrap`` lanes,
``BigNatOps.naturalQuotRem``, ``StmTxn.scrubForPool``,
``Apply.combineDrained`` (slices 1-17 pins), the shared ``scanSwar`` /
``scanSwarWords`` kernels both tiers call, and the cold-by-design
``takeSlow``/``forceDirectBodySlow``/``enterForCaseReturnSlow`` helpers.

Positive (+): the chaining shape exists with its pins, the bytecode
metrics below prove the epoch/monitor tails are gone from the hot entry
(``javap -c`` corroboration: exactly one slow call, no
``monitorenter``/``monitorexit`` inline), the live driver below proves the
slow helper answers exactly like the inline lane on general programs
(seeded fill plus seeded query traffic mixing public and slow entries,
aligned plus straddling offsets, threshold-crossing spans, signed needle
extremes, heap-born and pinned-born arrays, pin transition, frozen reads),
no benchmark/symbol special-casing exists in the touched regions, and every
emitted classfile verifies (``ClassFile`` parse plus ``-Xverify:all`` on
every run).

Negative (-): out-of-bounds and negative offsets/lengths refuse on both
entries (``IndexOutOfBoundsException``), frozen sources still read
identically on both entries (reads never refuse), truncated and non-class
bytes measure refused instead of a bogus zero, a missing method measures
absent, and no new flags, system properties, or environment reads exist in
the touched region.

Regression: the hot ``elemIndex`` fast path sits under C2 ``FreqInlineSize``
(325 B) and strictly improves on its pre-fix size (331 B); the slow helper
remains present out of line.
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
HOT_DESC = "elemIndex(IIB)I"
SLOW_DESC = "elemIndexSlow(IIB)I"
# Pre-fix over-budget size (CodeAttribute.code_length on the built RTS).
PREFIX_HOT_LEN = 331
NOTE_TITLE = "W43 ElemIndex Inline Budget"

# Pinned cold/out-of-scope neighbors that this slice must not disturb.
PINNED_METHODS = (
    ("ByteArray.java", "readInt8Slow"),
    ("ByteArray.java", "writeInt8Slow"),
    ("ByteArray.java", "readInt16Slow"),
    ("ByteArray.java", "writeInt16Slow"),
    ("ByteArray.java", "readInt32Slow"),
    ("ByteArray.java", "writeInt32Slow"),
    ("ByteArray.java", "readInt64Slow"),
    ("ByteArray.java", "writeInt64Slow"),
    ("ByteArray.java", "readFloatSlow"),
    ("ByteArray.java", "writeFloatSlow"),
    ("ByteArray.java", "readDoubleSlow"),
    ("ByteArray.java", "writeDoubleSlow"),
    ("ByteArray.java", "scanSwarWords"),
    ("ByteArray.java", "scanSwar"),
    ("MVar.java", "takeSlow"),
    ("Thunk.java", "forceDirectBodySlow"),
    ("Thunk.java", "enterForCaseReturnSlow"),
    ("Apply.java", "combineDrainedGeneral"),
)

DRIVER_SRC = """\
import ghcjvm.rts.ByteArray;
import java.lang.reflect.Method;
import java.nio.ByteBuffer;

public class Slice21ElemIndexDriver {
  static long lcg(long x) {
    return x * 6364136223846793005L + 1442695040888963407L;
  }

  static int slowQuery(Method slow, ByteArray ba, int off, int len, byte n) {
    try {
      return (int) slow.invoke(ba, off, len, n);
    } catch (Exception e) {
      Throwable c = e.getCause() == null ? e : e.getCause();
      if (c instanceof RuntimeException re) {
        throw re;
      }
      throw new RuntimeException(c);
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

  static int modelScan(byte[] model, int off, int len, byte n) {
    for (int k = 0; k < len; k++) {
      if (model[off + k] == n) {
        return k;
      }
    }
    return -1;
  }

  static void checkQuery(
      String tag, Method slow, ByteArray ba, byte[] model,
      int off, int len, byte n) {
    int want = modelScan(model, off, len, n);
    int r1 = ba.elemIndex(off, len, n);
    int r2 = slowQuery(slow, ba, off, len, n);
    if (r1 != want || r2 != want) {
      System.out.println("MISMATCH " + tag + " off=" + off + " len=" + len
          + " n=" + (n & 0xFF) + " want=" + want + " pub=" + r1 + " slow=" + r2);
      System.exit(1);
    }
  }

  public static void main(String[] args) throws Exception {
    int cap = Integer.parseInt(args[0]);
    long seed = Long.parseUnsignedLong(args[1]);
    int n = Integer.parseInt(args[2]);
    boolean pinnedBorn = args[3].equals("pinned");
    ByteArray ba = pinnedBorn ? new ByteArray(cap, true) : new ByteArray(cap);
    Method slow =
        ByteArray.class.getDeclaredMethod("elemIndexSlow", int.class, int.class, byte.class);
    slow.setAccessible(true);
    long x = seed;
    byte[] model = new byte[cap];
    for (int k = 0; k < n; k++) {
      x = lcg(x);
      int i = (int) Long.remainderUnsigned(x >>> 11, cap);
      x = lcg(x);
      byte v = (byte) (x & 0xFF);
      x = lcg(x);
      ba.writeInt8(i, v);
      model[i] = v;
    }
    System.out.println("FILL_OK");
    // Seeded query traffic mixing both entries against the model.
    for (int k = 0; k < n; k++) {
      x = lcg(x);
      int off = (int) Long.remainderUnsigned(x >>> 11, cap);
      x = lcg(x);
      int maxLen = cap - off;
      int len = maxLen == 0 ? 0
          : (int) Long.remainderUnsigned(x >>> 17, maxLen + 1);
      x = lcg(x);
      byte needle = (byte) (x & 0xFF);
      x = lcg(x);
      checkQuery("seed" + k, slow, ba, model, off, len, needle);
    }
    System.out.println("QUERIES_OK");
    // Bit-exact specials over a uniform background: present/absent
    // needles, edges, empty spans, signed extremes, threshold boundary.
    for (int q = 0; q < cap; q++) {
      ba.writeInt8(q, (byte) 0xA5);
      model[q] = (byte) 0xA5;
    }
    int[] spots = {0, 7, 8, 63, 64, cap - 1};
    for (int s : spots) {
      ba.writeInt8(s, (byte) 0x3C);
      model[s] = (byte) 0x3C;
    }
    checkQuery("full", slow, ba, model, 0, cap, (byte) 0x3C);
    checkQuery("from1", slow, ba, model, 1, cap - 1, (byte) 0x3C);
    checkQuery("absent", slow, ba, model, 0, cap, (byte) 0xC3);
    checkQuery("empty0", slow, ba, model, 0, 0, (byte) 0x3C);
    checkQuery("emptyCap", slow, ba, model, cap, 0, (byte) 0x3C);
    checkQuery("negNeedle", slow, ba, model, 0, cap, (byte) 0xFF);
    checkQuery("bgNeedle", slow, ba, model, 0, cap, (byte) 0xA5);
    checkQuery("tail", slow, ba, model, cap - 1, 1, (byte) 0x3C);
    checkQuery("cross64", slow, ba, model, 0, Math.min(cap, 65), (byte) 0x3C);
    System.out.println("SPECIALS_OK");
    // Deterministic residue sweep: every (off & 7) and short/tail spans
    // plus the 63/64/65 SIMD-threshold boundary, on both entries.
    int[] lens = {1, 2, 3, 7, 8, 9, 15, 16, 63, 64, 65};
    for (int b = 0; b < 8; b++) {
      for (int len : lens) {
        int off = Math.min(b, cap);
        int use = Math.min(len, cap - off);
        checkQuery("res" + b + "x" + len, slow, ba, model, off, use, (byte) 0x3C);
        checkQuery("resA" + b + "x" + len, slow, ba, model, off, use, (byte) 0xA5);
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
    // Pin transition: every lane still scans back on both entries.
    ByteBuffer view = ba.pin();
    if (view == null) {
      System.out.println("PIN_NULL");
      System.exit(1);
    }
    checkQuery("pinned-full", slow, ba, model, 0, cap, (byte) 0x3C);
    checkQuery("pinned-absent", slow, ba, model, 0, cap, (byte) 0xC3);
    System.out.println("PIN_OK");
    // Frozen sources read identically on both entries (reads never refuse).
    ByteArray fr = ba.freeze();
    Method slowFr =
        ByteArray.class.getDeclaredMethod("elemIndexSlow", int.class, int.class, byte.class);
    slowFr.setAccessible(true);
    int f1 = fr.elemIndex(0, cap, (byte) 0x3C);
    int f2 = slowQuery(slowFr, fr, 0, cap, (byte) 0x3C);
    if (f1 != 0 || f2 != 0) {
      System.out.println("FROZEN_READ_MISMATCH " + f1 + " " + f2);
      System.exit(1);
    }
    System.out.println("FROZEN_READ_OK");
    // Bounds refusal on both entries.
    ByteArray live = pinnedBorn ? new ByteArray(cap, true) : new ByteArray(cap);
    refuseCheck(
        "oob-public", () -> live.elemIndex(0, cap + 1, (byte) 1),
        IndexOutOfBoundsException.class);
    refuseCheck(
        "neg-off-public", () -> live.elemIndex(-1, 4, (byte) 1),
        IndexOutOfBoundsException.class);
    refuseCheck(
        "neg-len-public", () -> live.elemIndex(0, -1, (byte) 1),
        IndexOutOfBoundsException.class);
    refuseCheck(
        "oob-slow", () -> slowQuery(slow, live, 0, cap + 1, (byte) 1),
        IndexOutOfBoundsException.class);
    refuseCheck(
        "neg-off-slow", () -> slowQuery(slow, live, -1, 4, (byte) 1),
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


def _hot_body() -> str:
    return _method_body(
        _bytearray_src(), "public int elemIndex(int off, int len, byte needle)"
    )


def _slow_body() -> str:
    return _method_body(
        _bytearray_src(), "private int elemIndexSlow(int off, int len, byte needle)"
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


class Slice21DelegationShape(unittest.TestCase):
    """Positive (+): the cold-arm delegation shape exists with its pins."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_SRC / "ByteArray.java").is_file())
        self.assertTrue((RTS_SRC / "ByteArrayOps.java").is_file())

    def test_hot_entry_delegates_to_slow(self) -> None:
        # Pre-fix this call does not exist (monolithic lane).
        self.assertIn("return elemIndexSlow(off, len, needle);", _hot_body())
        self.assertIn(
            "private int elemIndexSlow(int off, int len, byte needle)",
            _bytearray_src(),
        )

    def test_hot_entry_keeps_two_lanes_inline(self) -> None:
        # The hottest zero-volatile/zero-fence SWAR lanes stay in the hot body.
        for marker in (
            "singleCapWords()",
            "scanSwarWords(words, off, len, needle)",
            "SimdVectorOps.indexOfByte(words, off, len, needle)",
            "zeroFence()",
            "scanSwar(seg, off, len, needle)",
        ):
            with self.subTest(marker=marker):
                self.assertIn(marker, _hot_body(), "hot/" + marker)

    def test_hot_entry_runs_no_locked_tail(self) -> None:
        # The D2a epoch lane and the D2 locked tail moved out: no monitor,
        # no epoch RMWs, no locked-segment read inline.
        for token in (
            "synchronized",
            "EPOCH.getAndIncrement",
            "EPOCH.getAndDecrement",
            "ensurePin()",
            "liveSegmentLocked()",
        ):
            with self.subTest(token=token):
                self.assertNotIn(token, _hot_body(), "hot/" + token)

    def test_slow_helper_keeps_exact_tail(self) -> None:
        slow = _slow_body()
        for token in (
            "RtsSwitchPoints.isNoPinOrShrink()",
            "EPOCH.getAndIncrement(slot);",
            "EPOCH.getAndDecrement(slot);",
            "synchronized (ensurePin()) {",
            "scanSwar(fast, off, len, needle)",
            "scanSwar(liveSegmentLocked(), off, len, needle)",
        ):
            with self.subTest(token=token):
                self.assertIn(token, slow, "slow/" + token)
        self.assertIn(
            'throw new IndexOutOfBoundsException("elemIndex " + off',
            slow,
            "slow bounds refusal",
        )

    def test_hot_lanes_use_fixed_swars(self) -> None:
        # The hot zero-volatile lane composes words[] SWAR plus the
        # threshold-dispatched absolute-index kernel; the D2b lane goes
        # straight through the segment SWAR. Both translators agree on
        # the relative-offset convention.
        self.assertEqual(_hot_body().count("scanSwarWords(words, off, len, needle)"), 1)
        self.assertIn("return hit < 0 ? -1 : hit - off;", _hot_body())

    def test_swar_composer_masks(self) -> None:
        # Slice-11 defect-class guard: the SWAR composers broadcast a
        # zero-extended needle, flag matches with the (d - LO) & ~d & HI
        # trick, and select the lowest little-endian lane; the vector span
        # floors to whole words so no load reads out of range, and the
        # scalar tail truncates each lane to a byte before comparing.
        src = _bytearray_src()
        self.assertIn(
            "long pat = ((long) (needle & 0xFF)) * 0x0101010101010101L;", src
        )
        self.assertIn(
            "long t = (d - 0x0101010101010101L) & ~d & 0x8080808080808080L;",
            src,
        )
        self.assertIn("(Long.numberOfTrailingZeros(t) >>> 3)", src)
        self.assertIn(
            "int wordEnd = off + ((len >>> 3) << 3);", src
        )
        self.assertIn(
            "if ((byte) (words[p >>> 3] >>> ((p & 7) << 3)) == needle) {", src
        )

    def test_gate_order_preserved(self) -> None:
        # The range guard precedes every scan on the hot path, and the slow
        # helper re-checks the range inside the epoch and throws under the
        # monitor -- reads serve frozen sources identically (no mutate).
        hot = _hot_body()
        self.assertLess(
            hot.index("(long) off + len <= cur"),
            hot.index("scanSwarWords(words, off, len, needle)"),
        )
        slow = _slow_body()
        self.assertLess(
            slow.index("synchronized (ensurePin()) {"),
            slow.index("liveSegmentLocked()"),
        )
        self.assertNotIn("mutate()", hot, "reads never mutate")
        self.assertNotIn("mutate()", slow, "reads never mutate")

    def test_note_crossrefs(self) -> None:
        src = _bytearray_src()
        # One definition (hot javadoc) plus two See references (hot body,
        # slow javadoc).
        self.assertEqual(src.count("Note [" + NOTE_TITLE + "]"), 3)
        self.assertEqual(src.count("See Note [" + NOTE_TITLE + "]"), 2)
        self.assertIn("See Note [" + NOTE_TITLE + "]", _hot_body())
        self.assertIn(
            "See Note [" + NOTE_TITLE + "]: the epoch-guarded SWAR lane plus the exact\n"
            "   * D2 locked tail of {@link #elemIndex}",
            src,
        )

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: general lane dispatch only.
        for body, tag in ((_hot_body(), "hot"), (_slow_body(), "slow")):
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
        for body, tag in ((_hot_body(), "hot"), (_slow_body(), "slow")):
            for token in ("System.getProperty", "System.getenv", "getenv("):
                with self.subTest(entry=tag, token=token):
                    self.assertNotIn(token, body, tag + "/" + token)

    def test_pinned_neighbors_untouched(self) -> None:
        # Slices 1-19 pins stay intact: scalar Slow pairs, the shared SWAR
        # kernels both tiers call, and the STM/Apply cold bodies this
        # slice must not reclassify.
        for path, marker in PINNED_METHODS:
            with self.subTest(pin=path + ":" + marker):
                self.assertIn(marker, _read(path), marker)


def _lcg(x: int) -> int:
    return (x * 6364136223846793005 + 1442695040888963407) & 0xFFFFFFFFFFFFFFFF


def _model_final(cap: int, seed: int, n: int) -> bytes:
    """Reference model for the driver fill (queries check live in-driver)."""
    model = bytearray(cap)
    x = seed
    for _ in range(n):
        x = _lcg(x)
        i = (x >> 11) % cap
        x = _lcg(x)
        v = x & 0xFF
        x = _lcg(x)
        model[i] = v
    for q in range(cap):
        model[q] = 0xA5
    for s in (0, 7, 8, 63, 64, cap - 1):
        model[s] = 0x3C
    return bytes(model)


class Slice21ElemIndexOracle(unittest.TestCase):
    """Positive (+): slow helper answers exactly like the inline lane."""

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
        with tempfile.TemporaryDirectory(prefix="w43-slice21-oracle-") as tmp:
            src = Path(tmp) / "Slice21ElemIndexDriver.java"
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
                    "Slice21ElemIndexDriver", str(cap), str(seed), str(n), mode]
            run = subprocess.run(cmd, capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
            return run.stdout

    def _check_driver(self, cap: int, seed: int, n: int, mode: str) -> None:
        out = self._run_driver(cap, seed, n, mode)
        expect = _model_final(cap, seed, n).hex()
        self.assertIn("FILL_OK", out, out[-2000:])
        self.assertIn("QUERIES_OK", out, out[-2000:])
        self.assertIn("SPECIALS_OK", out, out[-2000:])
        self.assertIn("RESIDUE_OK", out, out[-2000:])
        self.assertIn("FINAL " + expect, out, out[-2000:])
        self.assertIn("PIN_OK", out, out[-2000:])
        self.assertIn("FROZEN_READ_OK", out, out[-2000:])
        self.assertIn("REFUSAL_OK oob-public IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK neg-off-public IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK neg-len-public IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK oob-slow IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK neg-off-slow IndexOutOfBoundsException", out)
        self.assertIn("DRIVER_OK", out, out[-2000:])

    def test_heap_fill_query_and_refusals(self) -> None:
        self._check_driver(96, 0x9E3779B97F4A7C15, 3000, "heap")

    def test_pinned_born_fill_query_and_refusals(self) -> None:
        self._check_driver(96, 0x243F6A8885A308D3, 3000, "pinned")

    def test_small_cap_threshold_parity(self) -> None:
        # Odd capacity forces unaligned/straddling offsets through both
        # entries, crossing the 64 B SIMD threshold arm.
        self._check_driver(70, 0xB5297A4D, 2000, "heap")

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
        hot = _javap_section(dump, "public int elemIndex(int, int, byte)")
        self.assertIsNotNone(hot, "no elemIndex section in javap -c")
        assert hot is not None
        # Delegation: exactly one slow call, no locked tail inline.
        self.assertEqual(hot.count("elemIndexSlow"), 1, hot)
        self.assertNotIn("monitorenter", hot)
        self.assertNotIn("monitorexit", hot)


class Slice21RegressionBudget(unittest.TestCase):
    """Regression: the hot elemIndex lane sits under C2 FreqInlineSize."""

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

    def test_hot_under_freq_inline_size(self) -> None:
        # Pre-fix measured 331 B (6 B over the 325 B cliff); post-fix 149 B.
        table = self._table()
        self.assertIn(HOT_DESC, table)
        self.assertLess(
            table[HOT_DESC], PREFIX_HOT_LEN, f"elemIndex={table[HOT_DESC]}B not improved"
        )
        self.assertLessEqual(
            table[HOT_DESC],
            FREQ_INLINE_SIZE,
            f"elemIndex={table[HOT_DESC]}B over FreqInlineSize",
        )

    def test_slow_helper_present_out_of_line(self) -> None:
        # The delegation removed no logic: one canonical slow body still
        # exists out of line (non-trivial: epoch lane + locked tail).
        table = self._table()
        self.assertIn(SLOW_DESC, table, "cold helper lost")
        self.assertGreater(table[SLOW_DESC], 100, SLOW_DESC + " looks gutted")

    def test_absent_method_measures_absent(self) -> None:
        # Negative: a missing method measures absent, never a bogus zero.
        table = self._table()
        self.assertNotIn("elemIndexX(IIB)I", table)
        self.assertIsNone(table.get("elemIndexX(IIB)I"))

    def test_malformed_class_bytes_refuse(self) -> None:
        # Negative: truncated and non-class bytes fail closed, never a
        # bogus zero-length table.
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"\xca\xfe\xba\xbe\x00\x01")
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"definitely not a class file........")


if __name__ == "__main__":
    unittest.main()



