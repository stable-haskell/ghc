# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 24 (ByteArray setRange inline budget).

Diagnosis (Wave 43 general compiler/RTS optimization, INV-QUAL-006):
the ``CodeAttribute.code_length`` audit of ``ghcjvm.rts.ByteArray``
(``MVar``/``Capability``/``Thunk``/``Weak``/``StmTxn`` audited alongside;
``readInt*``/``writeInt*``/``readDouble``/``writeDouble``/
``readFloat``/``writeFloat``/``elemIndex`` already outlined by Slices
6-21, ``StmTxn.scrubForPool`` and ``Apply.combineDrained`` likewise
pinned) finds one remaining over-budget hot fast path in the cohesive
``ByteArray`` fill family: ``setRange`` at 438 B against HotSpot C2
``FreqInlineSize`` (325 B), so C2 can never inline it into fill loops.
Siblings ``copy`` (262 B), ``tryCopyFast`` (319 B) and ``compare``
(253 B) already sit under the cliff; cold-by-design ``MVar.takeSlow``
(474 B), ``Thunk.forceDirectBodySlow`` (541 B),
``Thunk.enterForCaseReturnSlow`` (901 B) and ``Weak.addC`` (350 B) stay
pinned out of scope for this slice.

Fix: ``setRange`` (W13-fix, INV-RTS-004) delegates every fill verbatim
to its ``Slow`` companion (``setRangeSlow``) because the retired
unenrolled fill lanes tore against concurrent same-word stores (the
``words[]`` masked fill) and could land after a concurrent shrink-zero
(the zero-fence slice fill). The Slow body carries the D2a
epoch-guarded slice-fill lane plus the exact D2 locked tail (same gate
order, same ``synchronized (ensurePin())`` monitor, same epoch
enter/re-check/drain discipline, same frozen/bounds/lifted precedence).
Measured ``setRange`` drops 438 B -> 189 B, back under the cliff with
headroom for C2 to inline it; one canonical slow body (257 B) remains
out of line. General lane dispatch only: no benchmark, symbol, or
posture names in the touched regions. No ``VarHandle`` ordering changes
(INV-RTS-004): the fill path uses ``MemorySegment.fill`` (no volatile
lane) and the epoch enter/re-check/drain moves verbatim.

Positive (+): the delegation shape exists with its pins, the oracle
below proves the slow helper answers exactly like the pre-fix inline
lane (an embedded Java driver round-trips heap and pinned-born arrays
through both the public entry and the ``Slow`` helper via reflection
over a seeded LCG fill stream checked against a Python reference model,
plus pin-transition fills and zero-length edge fills), the fixed
workload below prints byte-identical hex to the native GHC 9.14
``setByteArray#`` oracle, no benchmark/symbol special-casing exists in
the touched regions, and the live ``ByteArray`` checks stay green in
default and fastRuntime modes with bytecode verification
(``-Xverify:all`` Loader gate) on every run.

Negative (-): frozen fills fail closed with ``IllegalStateException``
(never a silent store) on both the public and ``Slow`` entries;
out-of-range, negative, and overrunning fills fail closed with
``IndexOutOfBoundsException`` (never a wrap or a silent partial fill);
the hot body runs no locked tail itself (no ``synchronized``/
``bounds``/``mutate``/epoch RMWs inline, verified in source and via
``javap -c``); a missing method measures absent instead of timing out
or returning a bogus zero; no new flags, system properties, or
environment reads.

Regression: the pre-fix shape (monolithic ``setRange`` at 438 B, no
``Slow`` helper, locked tail inline) is gone -- this file fails on it --
while the enrolled delegation, the cold tail, the refusal precedence,
and the neighboring budget pins stay intact.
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
HOT_DESC = "setRange(IIB)V"
SLOW_DESC = "setRangeSlow(IIB)V"
# Pre-fix over-budget size (CodeAttribute.code_length on the built RTS).
PREFIX_HOT_LEN = 438
NOTE_TITLE = "W43 SetRange Inline Budget"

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
    ("ByteArray.java", "elemIndexSlow"),
    ("ByteArray.java", "scanSwarWords"),
    ("ByteArray.java", "scanSwar"),
    ("MVar.java", "takeSlow"),
    ("Thunk.java", "forceDirectBodySlow"),
    ("Thunk.java", "enterForCaseReturnSlow"),
    ("Apply.java", "combineDrainedGeneral"),
)

DRIVER_SRC = """\
import ghcjvm.rts.ByteArray;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.ByteBuffer;

public class Slice24SetRangeDriver {
  static long lcg(long x) {
    return x * 6364136223846793005L + 1442695040888963407L;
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

  static void slowFill(Method slow, ByteArray ba, int off, int len, byte v) {
    try {
      slow.invoke(ba, off, len, v);
    } catch (InvocationTargetException e) {
      Throwable c = e.getCause() == null ? e : e.getCause();
      if (c instanceof RuntimeException re) {
        throw re;
      }
      throw new RuntimeException(c);
    } catch (Exception e) {
      throw new RuntimeException(e);
    }
  }

  public static void main(String[] args) throws Exception {
    int cap = Integer.parseInt(args[0]);
    long seed = Long.parseUnsignedLong(args[1]);
    int n = Integer.parseInt(args[2]);
    boolean pinnedBorn = args[3].equals("pinned");
    ByteArray ba = pinnedBorn ? new ByteArray(cap, true) : new ByteArray(cap);
    Method slow =
        ByteArray.class.getDeclaredMethod("setRangeSlow", int.class, int.class, byte.class);
    slow.setAccessible(true);
    long x = seed;
    byte[] model = new byte[cap];
    for (int k = 0; k < n; k++) {
      x = lcg(x);
      int off = (int) Long.remainderUnsigned(x >>> 11, cap + 1);
      x = lcg(x);
      int maxLen = cap - off;
      int len = (int) Long.remainderUnsigned(x >>> 17, maxLen + 1);
      x = lcg(x);
      byte v = (byte) (x >>> 23);
      if ((k & 1) == 0) {
        ba.setRange(off, len, v);
      } else {
        slowFill(slow, ba, off, len, v);
      }
      java.util.Arrays.fill(model, off, off + len, v);
      if (len > 0) {
        byte got = ba.readInt8(off + (k % len));
        if (got != v) {
          System.out.println("MISMATCH " + k + " " + off + " " + len + " " + v + " " + got);
          System.exit(1);
        }
      }
    }
    // Zero-length fills are legal no-ops on both entries, edges included.
    ba.setRange(0, 0, (byte) 7);
    ba.setRange(cap, 0, (byte) 7);
    slowFill(slow, ba, 0, 0, (byte) 7);
    slowFill(slow, ba, cap, 0, (byte) 7);
    System.out.println("ZEROLEN_OK");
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
    // Pin transition: pin, fill once more through the public entry, recheck.
    ByteBuffer view = ba.pin();
    if (view == null) {
      System.out.println("PIN_NULL");
      System.exit(1);
    }
    ba.setRange(0, cap, (byte) 0x5A);
    java.util.Arrays.fill(model, 0, cap, (byte) 0x5A);
    for (int i = 0; i < cap; i++) {
      if (ba.readInt8(i) != model[i]) {
        System.out.println("PINNED_MISMATCH " + i);
        System.exit(1);
      }
    }
    System.out.println("PIN_OK");
    // Frozen refusal on both entries.
    ByteArray fr = ba.freeze();
    refuseCheck(
        "frozen-public", () -> fr.setRange(0, 1, (byte) 7), IllegalStateException.class);
    refuseCheck(
        "frozen-slow",
        () -> slowFill(slow, fr, 0, 1, (byte) 7),
        IllegalStateException.class);
    if (fr.readInt8(0) != model[0]) {
      System.out.println("FROZEN_READ_MISMATCH");
      System.exit(1);
    }
    System.out.println("FROZEN_READ_OK");
    // Bounds refusal on both entries.
    ByteArray live = pinnedBorn ? new ByteArray(cap, true) : new ByteArray(cap);
    refuseCheck(
        "oob-public", () -> live.setRange(cap, 1, (byte) 1), IndexOutOfBoundsException.class);
    refuseCheck(
        "neg-public", () -> live.setRange(-1, 1, (byte) 1), IndexOutOfBoundsException.class);
    refuseCheck(
        "overrun-public",
        () -> live.setRange(cap - 1, 2, (byte) 1), IndexOutOfBoundsException.class);
    refuseCheck(
        "neglen-public",
        () -> live.setRange(0, -1, (byte) 1), IndexOutOfBoundsException.class);
    refuseCheck(
        "oob-slow",
        () -> slowFill(slow, live, cap, 1, (byte) 1), IndexOutOfBoundsException.class);
    refuseCheck(
        "neg-slow",
        () -> slowFill(slow, live, -1, 1, (byte) 1), IndexOutOfBoundsException.class);
    System.out.println("DRIVER_OK");
  }
}
"""

WORKLOAD_SRC = """\
import ghcjvm.rts.ByteArray;

public class Slice24SetRangeWorkload {
  public static void main(String[] args) {
    ByteArray ba = new ByteArray(64);
    ba.setRange(0, 64, (byte) 0);
    ba.setRange(8, 16, (byte) 65);
    ba.setRange(40, 8, (byte) 90);
    ba.setRange(7, 9, (byte) 66);
    ba.setRange(0, 0, (byte) 7);
    ba.setRange(63, 1, (byte) 67);
    StringBuilder sb = new StringBuilder();
    for (int i = 0; i < 64; i++) {
      sb.append(String.format("%02x", ba.readInt8(i) & 0xFF));
    }
    System.out.println("FINAL " + sb);
  }
}
"""

GHC_SRC = """\
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main (main) where

import GHC.Exts
import GHC.IO (IO (..))

hexDigit :: Int -> Char
hexDigit n = "0123456789abcdef" !! n

hexByte :: Int -> String
hexByte n = [hexDigit (n `div` 16), hexDigit (n `mod` 16)]

dump :: ByteArray# -> Int# -> Int# -> String
dump ba i n = go i
  where
    go j = case j ==# n of
      1# -> ""
      _ -> hexByte (I# (word2Int# (word8ToWord# (indexWord8Array# ba j)))) ++ go (j +# 1#)

main :: IO ()
main = do
  hex <- IO $ \\s0 -> case newByteArray# 64# s0 of
    (# s1, mba #) ->
      case setByteArray# mba 0# 64# 0# s1 of
        s2 -> case setByteArray# mba 8# 16# 65# s2 of
          s3 -> case setByteArray# mba 40# 8# 90# s3 of
            s4 -> case setByteArray# mba 7# 9# 66# s4 of
              s5 -> case setByteArray# mba 0# 0# 7# s5 of
                s6 -> case setByteArray# mba 63# 1# 67# s6 of
                  s7 -> case unsafeFreezeByteArray# mba s7 of
                    (# s8, ba #) -> (# s8, dump ba 0# 64# #)
  putStrLn ("FINAL " ++ hex)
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
        _bytearray_src(), "public void setRange(int offset, int len, byte value) {"
    )


def _slow_body() -> str:
    return _method_body(
        _bytearray_src(), "private void setRangeSlow(int offset, int len, byte value) {"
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
    for cand in (REPO_ROOT / ".build" / "jvm" / "rts",):
        if (cand / "ghcjvm" / "rts" / "ByteArray.class").is_file():
            return cand
    return None


def _built_rts_test() -> Path | None:
    for cand in (REPO_ROOT / ".build" / "jvm" / "rts-test",):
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


def _find_ghc() -> Path | None:
    # Live GHC 9.14 oracle: the pinned Nix native-oracle package, never
    # a cold `nix develop` shell and never a PATH `ghc`.
    cands = sorted(Path("/nix/store").glob("*-ghc-jvm-native-oracle-9.14/bin/ghc"))
    for cand in cands:
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    return None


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


class Slice24DelegationShape(unittest.TestCase):
    """Positive (+): the cold-arm delegation shape exists with its pins."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_SRC / "ByteArray.java").is_file())

    def test_hot_entry_delegates_to_slow(self) -> None:
        # Pre-fix this call does not exist (monolithic fill lane).
        self.assertIn("setRangeSlow(offset, len, value);", _hot_body(), "delegate")
        self.assertIn(
            "private void setRangeSlow(int offset, int len, byte value)",
            _bytearray_src(),
        )

    def test_hot_entry_delegates_to_enrolled_lane(self) -> None:
        # W13-fix: the hot body carries no fill lane at all; every fill
        # enrolls in the striped epoch via setRangeSlow (same gate order,
        # bounds, frozen/lifted precedence).
        hot = _hot_body()
        self.assertIn("setRangeSlow(offset, len, value);", hot, "delegate")
        self.assertIn("W13-fix", hot, "enrollment pin")

    def test_hot_entry_rejects_unenrolled_fill_lanes(self) -> None:
        # Negative (-): stale unenrolled fill claims fail closed. The hot
        # body must not pin any retired zero-volatile/zero-fence fill
        # lane or words[] fill helper.
        hot = _hot_body()
        for marker in (
            "singleCapWords()",
            "zeroFence()",
            "fillWords(words, offset, len, value)",
        ):
            with self.subTest(marker=marker):
                self.assertNotIn(marker, hot, "hot/" + marker)

    def test_hot_entry_runs_no_locked_tail(self) -> None:
        # The D2a epoch lane and the D2 locked tail moved out: no monitor,
        # no bounds/refusal machinery, no epoch RMWs inline.
        for token in (
            "synchronized",
            "bounds(",
            "mutate(",
            "EPOCH.getAndIncrement",
            "EPOCH.getAndDecrement",
            "ensurePin()",
            "refuseIfLifted",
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
            "mutate();",
            "bounds(offset, len == 0 ? 0 : 1);",
            'refuseIfLiftedIntersect("setByteArray#", offset, len);',
            "liveSegmentLocked().asSlice(offset, len).fill(value);",
        ):
            with self.subTest(token=token):
                self.assertIn(token, slow, "slow/" + token)

    def test_gate_order_preserved(self) -> None:
        # W13-fix: the hot body carries no fill lane at all, so the frozen
        # guard lives entirely in the slow helper: !frozen on the epoch
        # lane plus mutate() under the monitor (same precedence).
        hot = _hot_body()
        self.assertIn("setRangeSlow(offset, len, value);", hot, "delegate")
        self.assertNotIn("!frozen", hot, "no inline frozen check")
        slow = _slow_body()
        self.assertLess(
            slow.index("!frozen"), slow.index("synchronized (ensurePin()) {")
        )
        self.assertLess(
            slow.index("synchronized (ensurePin()) {"), slow.index("mutate();")
        )

    def test_note_crossrefs(self) -> None:
        src = _bytearray_src()
        # Exactly one definition (the setRange delegation javadoc) plus
        # one See reference (the slow-helper javadoc). The hot body
        # carries the W13-fix enrollment comment and no Note crossref.
        self.assertEqual(src.count("Note [" + NOTE_TITLE + "]"), 2)
        self.assertEqual(src.count("See Note [" + NOTE_TITLE + "]"), 1)
        self.assertNotIn("See Note [" + NOTE_TITLE + "]", _hot_body())
        self.assertIn(
            "See Note [" + NOTE_TITLE + "]: the epoch-guarded slice-fill lane plus the exact\n"
            "   * D2 locked tail of {@link #setRange}",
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
        # Earlier-slice pins stay intact: per-element Slow pairs, SWAR
        # kernels, and the cold-by-design slows this slice must not
        # reclassify.
        for path, marker in PINNED_METHODS:
            with self.subTest(pin=path + ":" + marker):
                self.assertIn(marker, _read(path), marker)


def _lcg(x: int) -> int:
    return (x * 6364136223846793005 + 1442695040888963407) & 0xFFFFFFFFFFFFFFFF


def _model_final(cap: int, seed: int, n: int) -> bytes:
    """Reference model for the driver op stream (heap and pinned agree)."""
    model = bytearray(cap)
    x = seed
    for _ in range(n):
        x = _lcg(x)
        off = (x >> 11) % (cap + 1)
        x = _lcg(x)
        ln = (x >> 17) % (cap - off + 1)
        x = _lcg(x)
        v = (x >> 23) & 0xFF
        model[off : off + ln] = bytes([v]) * ln
    return bytes(model)


class Slice24SetRangeOracle(unittest.TestCase):
    """Positive (+): slow helper answers exactly like the inline lanes."""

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

    def _run_driver(
        self, src: str, cls_name: str, args: list[str], fast: bool
    ) -> str:
        rts, _ = self._require_dirs()
        javac = _java_bin("javac")
        java = _java_bin("java")
        if javac is None or java is None:
            self.skipTest("live oracle needs javac+java from the pinned JDK")
        with tempfile.TemporaryDirectory(prefix="w43-slice24-oracle-") as tmp:
            src_path = Path(tmp) / (cls_name + ".java")
            src_path.write_text(src, encoding="utf-8")
            comp = subprocess.run(
                [str(javac), "-cp", str(rts), "-d", tmp, str(src_path)],
                capture_output=True,
                text=True,
                timeout=300,
            )
            self.assertEqual(comp.returncode, 0, comp.stderr)
            cmd = [str(java), "-Xverify:all"]
            if fast:
                cmd.append("-Dghcjvm.fastRuntime=true")
            cmd += ["-cp", str(rts) + os.pathsep + str(tmp), cls_name, *args]
            run = subprocess.run(cmd, capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
            return run.stdout

    def _check_driver(self, cap: int, seed: int, n: int, mode: str, fast: bool) -> None:
        out = self._run_driver(
            DRIVER_SRC, "Slice24SetRangeDriver",
            [str(cap), str(seed), str(n), mode], fast,
        )
        expect = _model_final(cap, seed, n)  # FINAL prints pre-pin
        self.assertIn("ZEROLEN_OK", out, out[-2000:])
        self.assertIn("FINAL " + expect.hex(), out, out[-2000:])
        self.assertIn("PIN_OK", out, out[-2000:])
        self.assertIn("REFUSAL_OK frozen-public IllegalStateException", out)
        self.assertIn("REFUSAL_OK frozen-slow IllegalStateException", out)
        self.assertIn("FROZEN_READ_OK", out, out[-2000:])
        self.assertIn("REFUSAL_OK oob-public IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK neg-public IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK overrun-public IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK neglen-public IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK oob-slow IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK neg-slow IndexOutOfBoundsException", out)
        self.assertIn("DRIVER_OK", out, out[-2000:])

    def test_heap_round_trip_and_refusals(self) -> None:
        self._check_driver(64, 0x9E3779B97F4A7C15, 5000, "heap", False)

    def test_pinned_born_round_trip_and_refusals(self) -> None:
        self._check_driver(64, 0x243F6A8885A308D3, 5000, "pinned", False)

    def test_fast_runtime_parity(self) -> None:
        self._check_driver(37, 0xB5297A4D, 3000, "heap", True)

    def test_workload_matches_ghc_setbytearray_oracle(self) -> None:
        # Live parity: the fixed fill workload prints byte-identical hex
        # to the native GHC 9.14 `setByteArray#` oracle program.
        ghc = _find_ghc()
        if ghc is None:
            self.skipTest(
                "needs the native GHC 9.14 oracle "
                "(*-ghc-jvm-native-oracle-9.14/bin/ghc)"
            )
        assert ghc is not None
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice24-ghc-"))
        src = work / "Oracle.hs"
        binary = work / "oracle"
        src.write_text(GHC_SRC, encoding="utf-8")
        proc = subprocess.run(
            [str(ghc), "-O2", "-o", str(binary), str(src)],
            capture_output=True,
            text=True,
            timeout=300,
        )
        if proc.returncode != 0:
            raise AssertionError(f"GHC oracle build failed:\n{proc.stderr}")
        proc = subprocess.run(
            [str(binary)], capture_output=True, text=True, timeout=120
        )
        if proc.returncode != 0:
            raise AssertionError(
                f"GHC oracle failed rc={proc.returncode}\n{proc.stderr}"
            )
        jvm_out = self._run_driver(WORKLOAD_SRC, "Slice24SetRangeWorkload", [], False)
        self.assertEqual(
            jvm_out, proc.stdout,
            f"JVM setRange diverges from GHC 9.14 oracle:\n"
            f"jvm={jvm_out!r}\nghc={proc.stdout!r}",
        )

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
        hot = _javap_section(dump, "public void setRange(int, int, byte)")
        self.assertIsNotNone(hot, "no setRange section in javap -c")
        assert hot is not None
        # Delegation: exactly one slow call, no locked tail inline.
        self.assertEqual(hot.count("setRangeSlow"), 1, hot)
        self.assertNotIn("monitorenter", hot)
        self.assertNotIn("monitorexit", hot)


class Slice24Negative(unittest.TestCase):
    """Negative (-): refusals stay fail-closed, metrics never guess."""

    def test_frozen_fill_refused_live(self) -> None:
        # Covered live by Slice24SetRangeOracle REFUSAL_OK legs; the static
        # pin here is the frozen guard order (mutate under the monitor).
        self.assertIn("mutate();", _slow_body(), "slow frozen guard")

    def test_truncated_bytes_refused(self) -> None:
        table_src = REPO_ROOT / ".build" / "jvm" / "rts" / "ghcjvm" / "rts"
        raw = (table_src / "ByteArray.class").read_bytes()
        with self.assertRaises(ValueError):
            _parse_code_lengths(raw[: len(raw) // 2])

    def test_non_class_bytes_refused(self) -> None:
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"\x00" * 64)

    def test_no_monitor_inline(self) -> None:
        self.assertNotIn("synchronized", _hot_body())


class Slice24RegressionBudget(unittest.TestCase):
    """Regression: the setRange fast path sits under C2 FreqInlineSize."""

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
        # Pre-fix measured 438 B (over the 325 B cliff); post-fix 189 B.
        table = self._table()
        self.assertIn(HOT_DESC, table)
        self.assertLess(
            table[HOT_DESC], PREFIX_HOT_LEN, f"setRange={table[HOT_DESC]}B not improved"
        )
        self.assertLessEqual(
            table[HOT_DESC],
            FREQ_INLINE_SIZE,
            f"setRange={table[HOT_DESC]}B over FreqInlineSize",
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
        self.assertNotIn("setRangeX(IIB)V", table)
        self.assertIsNone(table.get("setRangeX(IIB)V"))


if __name__ == "__main__":
    unittest.main()


