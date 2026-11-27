# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 25 (ByteArray tryCompareFast inline budget).

Diagnosis (Wave 43 general compiler/RTS optimization, INV-QUAL-006):
the ``CodeAttribute.code_length`` audit of ``ghcjvm.rts.ByteArray``,
``ghcjvm.rts.Capability``, ``ghcjvm.rts.MVar``, ``ghcjvm.rts.Thunk``,
``ghcjvm.rts.Scheduler`` and ``ghcjvm.rts.Apply`` (JDK 25 ``javap -c -p``,
``FreqInlineSize=325B`` cliff, ``<= 35B`` leaf-dispatcher cliff; Slices
1-24 pins skipped: ``readInt*``/``writeInt*``/``readDouble``/
``writeDouble``/``readFloat``/``writeFloat``/``elemIndex``/``setRange``,
``StmTxn.scrubForPool``, ``Apply.combineDrained``/``combineDrainedGeneral``,
``MVar.takeSlow``, ``Thunk.forceDirectBodySlow``/
``enterForCaseReturnSlow``) finds one remaining over-budget hot fast path
in the cohesive ``ByteArray`` compare family: ``tryCompareFast`` at 417 B,
so C2 can never inline the memcmp probe into compare loops. Siblings
``compare`` (253 B), ``copy`` (262 B) and ``tryCopyFast`` (319 B) already
sit under the cliff; ``Capability`` peaks at ``drainInbox`` (141 B);
cold-by-design ``MVar.takeSlow`` (474 B),
``Thunk.forceDirectBodySlow`` (541 B) and
``Thunk.enterForCaseReturnSlow`` (901 B) stay pinned out of scope, as do
the over-budget non-family dispatchers (``Scheduler.*``,
``Thunk.parkWaiter``, ``Apply.tryDirectVoid``/``foldDrained``/
``combineDrained2``), which belong to later slices.

Fix: ``tryCompareFast`` keeps the zero-fence lane inline (entry gate,
single-capability pin-virginity verdict, pin-transition re-check, then
the shared segment verdict) and delegates the enrolled-epoch lane
verbatim to ``tryCompareFastEnrolledSlow`` (same slot-enroll /
gate-recheck / drain-in-``finally`` discipline, same verdict via the
shared ``compareSegmentsFast`` core: same cached ``heapViewFast`` fetches,
same ``copyRangeFast`` doubts, same ``mismatch`` unsigned verdict).
Measured ``tryCompareFast`` drops 417 B -> 88 B, back under the cliff
with headroom; the shared core (168 B) and the enrolled lane (72 B)
remain out of line, each independently inlinable. General lane dispatch
only: no benchmark, symbol, or posture names in the touched regions. No
``VarHandle`` ordering changes (INV-RTS-004): the volatile ``heapView``
reads, the ``inlineLength`` snapshots and the EPOCH enter/re-check/drain
move verbatim into the shared core and the enrolled lane.

Positive (+): the delegation shape exists with its pins, the oracle
below proves both out-of-line entries answer exactly like the pre-fix
inline probe (an embedded Java driver round-trips heap and pinned-born
arrays through the public entry, the enrolled lane and the shared core
via reflection over a seeded LCG compare stream checked against a Python
reference model -- heap rounds agree on all three entries, pinned rounds
prove the public verdict plus legal probe doubt -- plus pin-transition,
frozen-alias and zero-length/self edge compares), the fixed workload
below prints byte-identical exact
``memcmp`` verdicts to the native GHC 9.14 ``compareByteArrays#``
oracle, no benchmark/symbol special-casing exists in the touched
regions, and the live ``ByteArray`` checks stay green in default and
fastRuntime modes with bytecode verification (``-Xverify:all`` Loader
gate) on every run.

Negative (-): negative-length, out-of-range, negative-offset and
overrunning compares fail closed with ``IndexOutOfBoundsException``
(never a wrap or a silent partial verdict) on the public entry, while
the probe entries fail soft exactly as before (``null`` doubt, never a
throw: the D2 body owns the throw); the hot body runs no epoch
machinery itself (no ``synchronized``/``EPOCH``/``mismatch``/``try``/
``finally`` inline, verified in source and via ``javap -c``); a missing
method measures absent instead of timing out or returning a bogus zero;
no new flags, system properties, or environment reads.

Regression: the pre-fix shape (monolithic ``tryCompareFast`` at 417 B,
epoch scaffolding and verdict inline, no enrolled/core helpers) is gone
-- this file fails on it -- while the zero-fence lane, the verdict
order, the doubt contract, and the neighboring budget pins stay intact.
"""

from __future__ import annotations

import os
import re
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
HOT_DESC = (
    "tryCompareFast(Lghcjvm/rts/ByteArray;ILghcjvm/rts/ByteArray;II)"
    "Ljava/lang/Integer;"
)
SLOW_DESC = (
    "tryCompareFastEnrolledSlow(Lghcjvm/rts/ByteArray;ILghcjvm/rts/ByteArray;II)"
    "Ljava/lang/Integer;"
)
CORE_DESC = (
    "compareSegmentsFast(Lghcjvm/rts/ByteArray;ILghcjvm/rts/ByteArray;II)"
    "Ljava/lang/Integer;"
)
# Pre-fix over-budget size (CodeAttribute.code_length on the built RTS).
PREFIX_HOT_LEN = 417
NOTE_TITLE = "W43 Compare Inline Budget"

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
    ("ByteArray.java", "setRangeSlow"),
    ("ByteArray.java", "scanSwarWords"),
    ("ByteArray.java", "scanSwar"),
    ("ByteArray.java", "tryCopyFast"),
    ("ByteArray.java", "compareBothLocked"),
    ("ByteArray.java", "copyBothLocked"),
    ("MVar.java", "takeSlow"),
    ("Thunk.java", "forceDirectBodySlow"),
    ("Thunk.java", "enterForCaseReturnSlow"),
    ("Apply.java", "combineDrainedGeneral"),
)

DRIVER_SRC = """\
import ghcjvm.rts.ByteArray;
import java.lang.reflect.Method;
import java.nio.ByteBuffer;

public class Slice25CompareDriver {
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

  static Integer probe(
      Method m, ByteArray a, int aOff, ByteArray b, int bOff, int n) {
    try {
      return (Integer) m.invoke(null, a, aOff, b, bOff, n);
    } catch (Exception e) {
      System.out.println("PROBE_THROW " + e);
      System.exit(1);
      return null;
    }
  }

  static void doubtCheck(String tag, Integer got) {
    if (got == null) {
      System.out.println("DOUBT_OK " + tag + " null");
      return;
    }
    System.out.println("DOUBT_UNEXPECTED " + tag + " " + got);
    System.exit(1);
  }

  static String hexOf(ByteArray ba, int cap) {
    StringBuilder sb = new StringBuilder();
    for (int i = 0; i < cap; i++) {
      sb.append(String.format("%02x", ba.readInt8(i) & 0xFF));
    }
    return sb.toString();
  }

  public static void main(String[] args) throws Exception {
    int cap = Integer.parseInt(args[0]);
    long seed = Long.parseUnsignedLong(args[1]);
    int nMut = Integer.parseInt(args[2]);
    int n = Integer.parseInt(args[3]);
    boolean pinnedBorn = args[4].equals("pinned");
    ByteArray a = pinnedBorn ? new ByteArray(cap, true) : new ByteArray(cap);
    ByteArray b = pinnedBorn ? new ByteArray(cap, true) : new ByteArray(cap);
    Method enrolled =
        ByteArray.class.getDeclaredMethod(
            "tryCompareFastEnrolledSlow",
            ByteArray.class, int.class, ByteArray.class, int.class, int.class);
    Method core =
        ByteArray.class.getDeclaredMethod(
            "compareSegmentsFast",
            ByteArray.class, int.class, ByteArray.class, int.class, int.class);
    enrolled.setAccessible(true);
    core.setAccessible(true);
    long x = seed;
    for (int i = 0; i < cap; i++) {
      x = lcg(x);
      byte v = (byte) (x >>> 23);
      a.writeInt8(i, v);
    }
    ByteArray.copy(a, 0, b, 0, cap);
    for (int k = 0; k < nMut; k++) {
      x = lcg(x);
      int idx = (int) Long.remainderUnsigned(x >>> 11, cap);
      x = lcg(x);
      b.writeInt8(idx, (byte) (x >>> 23));
    }
    System.out.println("INIT_A " + hexOf(a, cap));
    System.out.println("INIT_B " + hexOf(b, cap));
    // Probe entries may legally doubt (null) wherever the D2 body owns the
    // span (pinned views, lifted cells); a non-null probe verdict must equal
    // the public verdict exactly. Heap arrays agree on every round.
    int agree = 0;
    for (int k = 0; k < n; k++) {
      x = lcg(x);
      int aOff = (int) Long.remainderUnsigned(x >>> 11, cap);
      x = lcg(x);
      int bOff = (int) Long.remainderUnsigned(x >>> 17, cap);
      x = lcg(x);
      int maxLen = cap - Math.max(aOff, bOff);
      int len = (int) Long.remainderUnsigned(x >>> 23, maxLen + 1);
      int vPublic = ByteArray.compare(a, aOff, b, bOff, len);
      Integer vSlow = probe(enrolled, a, aOff, b, bOff, len);
      Integer vCore = probe(core, a, aOff, b, bOff, len);
      if ((vSlow != null && vSlow.intValue() != vPublic)
          || (vCore != null && vCore.intValue() != vPublic)) {
        System.out.println(
            "MISMATCH " + k + " " + aOff + " " + bOff + " " + len
                + " public=" + vPublic + " slow=" + vSlow + " core=" + vCore);
        System.exit(1);
      }
      if (vSlow != null && vCore != null) {
        agree++;
      }
      System.out.println("V " + k + " " + vPublic);
    }
    System.out.println("AGREE " + agree + "/" + n);
    // Zero-length compares return 0 on the public entry on every edge; the
    // probe entries return 0 or a legal null doubt.
    for (int[] edge : new int[][] {{0, 0}, {cap, cap}}) {
      int vPublic = ByteArray.compare(a, edge[0], b, edge[1], 0);
      Integer vSlow = probe(enrolled, a, edge[0], b, edge[1], 0);
      Integer vCore = probe(core, a, edge[0], b, edge[1], 0);
      if (vPublic != 0
          || (vSlow != null && vSlow.intValue() != 0)
          || (vCore != null && vCore.intValue() != 0)) {
        System.out.println("ZEROLEN_MISMATCH " + edge[0]);
        System.exit(1);
      }
    }
    System.out.println("ZEROLEN_OK");
    // Self-compares agree at 0 on the public entry; probes agree or doubt.
    if (ByteArray.compare(a, 3, a, 3, cap - 3) != 0) {
      System.out.println("SELF_MISMATCH");
      System.exit(1);
    }
    Integer selfCore = probe(core, b, 1, b, 1, cap - 1);
    if (selfCore != null && selfCore.intValue() != 0) {
      System.out.println("SELF_MISMATCH");
      System.exit(1);
    }
    System.out.println("SELF_OK");
    System.out.println("FINAL_A " + hexOf(a, cap));
    System.out.println("FINAL_B " + hexOf(b, cap));
    // Pin transition: the public entry falls through to D2 and still agrees.
    ByteBuffer view = a.pin();
    if (view == null) {
      System.out.println("PIN_NULL");
      System.exit(1);
    }
    System.out.println("PIN_OK");
    // Frozen aliases compare identically through the public entry.
    ByteArray fr = b.freeze();
    if (ByteArray.compare(fr, 0, b, 0, cap) != 0) {
      System.out.println("FROZEN_CMP_MISMATCH");
      System.exit(1);
    }
    System.out.println("FROZEN_CMP_OK");
    // Bounds refusal on the public entry; soft doubt (null, never a throw)
    // on the probe entries, which leave the throw to the D2 body.
    ByteArray live = pinnedBorn ? new ByteArray(cap, true) : new ByteArray(cap);
    refuseCheck(
        "oob-public",
        () -> ByteArray.compare(live, cap, live, 0, 1),
        IndexOutOfBoundsException.class);
    refuseCheck(
        "neg-public",
        () -> ByteArray.compare(live, -1, live, 0, 1),
        IndexOutOfBoundsException.class);
    refuseCheck(
        "overrun-public",
        () -> ByteArray.compare(live, cap - 1, live, 0, 2),
        IndexOutOfBoundsException.class);
    refuseCheck(
        "neglen-public",
        () -> ByteArray.compare(live, 0, live, 0, -1),
        IndexOutOfBoundsException.class);
    doubtCheck("oob-slow", probe(enrolled, live, cap, live, 0, 1));
    doubtCheck("neg-core", probe(core, live, -1, live, 0, 1));
    System.out.println("DRIVER_OK");
  }
}
"""

WORKLOAD_SRC = """\
import ghcjvm.rts.ByteArray;

public class Slice25CompareWorkload {
  public static void main(String[] args) {
    ByteArray a = new ByteArray(64);
    a.setRange(0, 64, (byte) 0);
    a.setRange(8, 16, (byte) 65);
    a.setRange(40, 8, (byte) 90);
    ByteArray b = new ByteArray(64);
    ByteArray.copy(a, 0, b, 0, 64);
    b.setRange(7, 9, (byte) 66);
    System.out.println("CMP " + ByteArray.compare(a, 0, b, 0, 64));
    System.out.println("CMP " + ByteArray.compare(a, 8, b, 8, 16));
    System.out.println("CMP " + ByteArray.compare(b, 16, b, 16, 8));
    System.out.println("CMP " + ByteArray.compare(b, 7, a, 7, 9));
    System.out.println("CMP " + ByteArray.compare(a, 0, a, 8, 8));
    System.out.println("CMP " + ByteArray.compare(a, 5, b, 9, 0));
  }
}
"""

GHC_SRC = """\
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main (main) where

import GHC.Exts
import GHC.IO (IO (..))

fillA :: MutableByteArray# s -> State# s -> State# s
fillA mba s0 =
  case setByteArray# mba 0# 64# 0# s0 of
    s1 -> case setByteArray# mba 8# 16# 65# s1 of
      s2 -> case setByteArray# mba 40# 8# 90# s2 of s3 -> s3

main :: IO ()
main = do
  out <- IO $ \\s0 -> case newByteArray# 64# s0 of
    (# s1, mba #) -> case fillA mba s1 of
      s2 -> case unsafeFreezeByteArray# mba s2 of
        (# s3, ba #) -> case newByteArray# 64# s3 of
          (# s4, mbb #) -> case copyByteArray# ba 0# mbb 0# 64# s4 of
            s5 -> case setByteArray# mbb 7# 9# 66# s5 of
              s6 -> case unsafeFreezeByteArray# mbb s6 of
                (# s7, bb #) ->
                  let c1 = I# (compareByteArrays# ba 0# bb 0# 64#)
                      c2 = I# (compareByteArrays# ba 8# bb 8# 16#)
                      c3 = I# (compareByteArrays# bb 16# bb 16# 8#)
                      c4 = I# (compareByteArrays# bb 7# ba 7# 9#)
                      c5 = I# (compareByteArrays# ba 0# ba 8# 8#)
                      c6 = I# (compareByteArrays# ba 5# bb 9# 0#)
                  in (# s7, unlines ["CMP " ++ show c | c <- [c1, c2, c3, c4, c5, c6]] #)
  putStr out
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
        _bytearray_src(),
        "private static Integer tryCompareFast(",
    )


def _slow_body() -> str:
    return _method_body(
        _bytearray_src(),
        "private static Integer tryCompareFastEnrolledSlow(",
    )


def _core_body() -> str:
    return _method_body(
        _bytearray_src(),
        "private static Integer compareSegmentsFast(",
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


class Slice25DelegationShape(unittest.TestCase):
    """Positive (+): the cold-arm delegation shape exists with its pins."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_SRC / "ByteArray.java").is_file())

    def test_hot_entry_delegates_to_slow_and_core(self) -> None:
        # Pre-fix this tail call does not exist (monolithic probe lane).
        self.assertIn(
            "return tryCompareFastEnrolledSlow(a, aOff, b, bOff, n);",
            _hot_body(),
            "delegate",
        )
        self.assertIn(
            "return compareSegmentsFast(a, aOff, b, bOff, n);",
            _hot_body(),
            "core",
        )
        self.assertIn(
            "private static Integer tryCompareFastEnrolledSlow(",
            _bytearray_src(),
        )
        self.assertIn(
            "private static Integer compareSegmentsFast(",
            _bytearray_src(),
        )

    def test_hot_entry_keeps_zero_fence_lane_inline(self) -> None:
        # The hottest verdict inputs stay in the hot body: the entry gate,
        # the single-capability pin-virginity verdict, and the pin-transition
        # re-check. The epoch scaffolding and the segment verdict moved out.
        for marker in (
            "RtsSwitchPoints.isNoPinOrShrink()",
            "RtsSwitchPoints.isSingleCapability()",
            "a.lengthOwner.pin != null || b.lengthOwner.pin != null",
        ):
            with self.subTest(marker=marker):
                self.assertIn(marker, _hot_body(), "hot/" + marker)

    def test_hot_entry_runs_no_epoch_or_verdict_inline(self) -> None:
        # The enrolled lane and the segment verdict moved out: no monitor,
        # no epoch RMWs/slot, no mismatch, no try/finally inline.
        for token in (
            "synchronized",
            "EPOCH.",
            "getAndIncrement",
            "getAndDecrement",
            "epochSlot()",
            "mismatch",
            "try {",
            "finally",
        ):
            with self.subTest(token=token):
                self.assertNotIn(token, _hot_body(), "hot/" + token)

    def test_slow_helper_keeps_exact_enrolled_lane(self) -> None:
        slow = _slow_body()
        for token in (
            "int slot = epochSlot();",
            "EPOCH.getAndIncrement(slot);",
            "RtsSwitchPoints.isNoPinOrShrink()",
            "return compareSegmentsFast(a, aOff, b, bOff, n);",
            "EPOCH.getAndDecrement(slot);",
        ):
            with self.subTest(token=token):
                self.assertIn(token, slow, "slow/" + token)
        # The verdict lives in the shared core, not in the enrolled lane.
        self.assertNotIn("mismatch", slow, "slow/mismatch")

    def test_core_helper_keeps_exact_verdict(self) -> None:
        core = _core_body()
        for token in (
            "a.heapViewFast()",
            "b.heapViewFast()",
            "copyRangeFast(a.lengthOwner.inlineLength, aOff, n)",
            "copyRangeFast(b.lengthOwner.inlineLength, bOff, n)",
            "MemorySegment.mismatch(",
            "Byte.toUnsignedInt(",
        ):
            with self.subTest(token=token):
                self.assertIn(token, core, "core/" + token)
        for token in ("EPOCH.", "synchronized", "tryCompareFastEnrolledSlow"):
            with self.subTest(token=token):
                self.assertNotIn(token, core, "core/" + token)

    def test_gate_order_preserved(self) -> None:
        # The entry gate still precedes the lane verdict; the enrolled lane
        # still enrolls, re-checks the gate, runs the verdict, then drains.
        hot = _hot_body()
        self.assertLess(
            hot.index("RtsSwitchPoints.isNoPinOrShrink()"),
            hot.index("return tryCompareFastEnrolledSlow(a, aOff, b, bOff, n);"),
        )
        slow = _slow_body()
        self.assertLess(
            slow.index("EPOCH.getAndIncrement(slot);"),
            slow.index("return compareSegmentsFast(a, aOff, b, bOff, n);"),
        )
        self.assertLess(
            slow.index("return compareSegmentsFast(a, aOff, b, bOff, n);"),
            slow.index("EPOCH.getAndDecrement(slot);"),
        )
        gate_checks = [m.start() for m in re.finditer("isNoPinOrShrink", slow)]
        self.assertTrue(
            any(
                slow.index("EPOCH.getAndIncrement(slot);") < g
                < slow.index("return compareSegmentsFast(a, aOff, b, bOff, n);")
                for g in gate_checks
            ),
            "enrolled gate re-check must sit between enroll and verdict",
        )

    def test_note_crossrefs(self) -> None:
        src = _bytearray_src()
        # Exactly one definition (hot javadoc) plus three See references
        # (hot inline comment, slow javadoc, core javadoc).
        self.assertEqual(src.count("Note [" + NOTE_TITLE + "]"), 4)
        self.assertEqual(src.count("See Note [" + NOTE_TITLE + "]"), 3)
        self.assertIn("See Note [" + NOTE_TITLE + "]", _hot_body())
        self.assertIn(
            "See Note [" + NOTE_TITLE + "]: the enrolled-epoch lane of {@link\n"
            "   * #tryCompareFast}",
            src,
        )

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: general lane dispatch only.
        for body, tag in (
            (_hot_body(), "hot"),
            (_slow_body(), "slow"),
            (_core_body(), "core"),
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
            (_hot_body(), "hot"),
            (_slow_body(), "slow"),
            (_core_body(), "core"),
        ):
            for token in ("System.getProperty", "System.getenv", "getenv("):
                with self.subTest(entry=tag, token=token):
                    self.assertNotIn(token, body, tag + "/" + token)

    def test_pinned_neighbors_untouched(self) -> None:
        # Earlier-slice pins stay intact: per-element Slow pairs, SWAR
        # kernels, the setRange tail, the copy locked bodies, and the
        # cold-by-design slows this slice must not reclassify.
        for path, marker in PINNED_METHODS:
            with self.subTest(pin=path + ":" + marker):
                self.assertIn(marker, _read(path), marker)


def _lcg(x: int) -> int:
    return (x * 6364136223846793005 + 1442695040888963407) & 0xFFFFFFFFFFFFFFFF


def _verdict(a: bytes, a_off: int, b: bytes, b_off: int, n: int) -> int:
    """Exact memcmp-style verdict both entries must print."""
    for i in range(n):
        if a[a_off + i] != b[b_off + i]:
            return a[a_off + i] - b[b_off + i]
    return 0


def _model_stream(
    cap: int, seed: int, n_mut: int, n: int
) -> tuple[bytes, bytes, list[tuple[int, int, int, int]]]:
    """Reference model for the driver op stream (heap and pinned agree)."""
    ma = bytearray(cap)
    x = seed
    for i in range(cap):
        x = _lcg(x)
        ma[i] = (x >> 23) & 0xFF
    mb = bytearray(ma)
    for _ in range(n_mut):
        x = _lcg(x)
        idx = (x >> 11) % cap
        x = _lcg(x)
        mb[idx] = (x >> 23) & 0xFF
    rounds = []
    for _ in range(n):
        x = _lcg(x)
        a_off = (x >> 11) % cap
        x = _lcg(x)
        b_off = (x >> 17) % cap
        x = _lcg(x)
        max_len = cap - max(a_off, b_off)
        ln = (x >> 23) % (max_len + 1)
        rounds.append((a_off, b_off, ln, _verdict(ma, a_off, mb, b_off, ln)))
    return (bytes(ma), bytes(mb), rounds)


class Slice25CompareOracle(unittest.TestCase):
    """Positive (+): out-of-line entries answer exactly like the probe."""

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
        with tempfile.TemporaryDirectory(prefix="w43-slice25-oracle-") as tmp:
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

    def _check_driver(
        self, cap: int, seed: int, n_mut: int, n: int, mode: str, fast: bool
    ) -> None:
        out = self._run_driver(
            DRIVER_SRC, "Slice25CompareDriver",
            [str(cap), str(seed), str(n_mut), str(n), mode], fast,
        )
        ma, mb, rounds = _model_stream(cap, seed, n_mut, n)
        self.assertIn("INIT_A " + ma.hex(), out)
        self.assertIn("INIT_B " + mb.hex(), out)
        for k, (a_off, b_off, ln, expect) in enumerate(rounds):
            self.assertIn(f"V {k} {expect}", out, f"round {k}")
        if mode == "pinned":
            # Pinned views are D2-owned: probes may doubt every round while
            # the public entry still answers exactly (checked per round).
            self.assertIn("AGREE ", out)
        else:
            # Heap arrays: both out-of-line entries agree on every round.
            self.assertIn(f"AGREE {n}/{n}", out)
        self.assertIn("ZEROLEN_OK", out, out[-2000:])
        self.assertIn("SELF_OK", out, out[-2000:])
        self.assertIn("FINAL_A " + ma.hex(), out, out[-2000:])
        self.assertIn("FINAL_B " + mb.hex(), out, out[-2000:])
        self.assertIn("PIN_OK", out, out[-2000:])
        self.assertIn("FROZEN_CMP_OK", out, out[-2000:])
        self.assertIn("REFUSAL_OK oob-public IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK neg-public IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK overrun-public IndexOutOfBoundsException", out)
        self.assertIn("REFUSAL_OK neglen-public IndexOutOfBoundsException", out)
        self.assertIn("DOUBT_OK oob-slow null", out)
        self.assertIn("DOUBT_OK neg-core null", out)
        self.assertIn("DRIVER_OK", out, out[-2000:])

    def test_heap_round_trip_and_refusals(self) -> None:
        self._check_driver(64, 0x9E3779B97F4A7C15, 8, 5000, "heap", False)

    def test_pinned_born_round_trip_and_refusals(self) -> None:
        self._check_driver(64, 0x243F6A8885A308D3, 8, 5000, "pinned", False)

    def test_fast_runtime_parity(self) -> None:
        self._check_driver(37, 0xB5297A4D, 4, 3000, "heap", True)

    def test_workload_matches_ghc_comparebytearrays_oracle(self) -> None:
        # Live parity: the fixed compare workload prints byte-identical
        # exact verdicts to the native GHC 9.14 `compareByteArrays#` oracle
        # program.
        ghc = _find_ghc()
        if ghc is None:
            self.skipTest(
                "needs the native GHC 9.14 oracle "
                "(*-ghc-jvm-native-oracle-9.14/bin/ghc)"
            )
        assert ghc is not None
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice25-ghc-"))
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
        jvm_out = self._run_driver(WORKLOAD_SRC, "Slice25CompareWorkload", [], False)
        self.assertEqual(
            jvm_out, proc.stdout,
            f"JVM compare diverges from GHC 9.14 oracle:\n"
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
        hot = _javap_section(dump, "Integer tryCompareFast(")
        self.assertIsNotNone(hot, "no tryCompareFast section in javap -c")
        assert hot is not None
        # Delegation: exactly one enrolled-lane call and one shared-core
        # call, no epoch or monitor machinery inline.
        self.assertEqual(hot.count("tryCompareFastEnrolledSlow"), 1, hot)
        self.assertEqual(hot.count("compareSegmentsFast"), 1, hot)
        self.assertNotIn("monitorenter", hot)
        self.assertNotIn("monitorexit", hot)
        self.assertNotIn("getAndIncrement", hot)
        self.assertNotIn("getAndDecrement", hot)
        slow = _javap_section(dump, "tryCompareFastEnrolledSlow(")
        self.assertIsNotNone(slow, "no enrolled-slow section in javap -c")
        assert slow is not None
        self.assertEqual(slow.count("compareSegmentsFast"), 1, slow)
        self.assertIn("getAndIncrement", slow)
        self.assertIn("getAndDecrement", slow)
        self.assertNotIn("monitorenter", slow)
        core = _javap_section(dump, "compareSegmentsFast(")
        self.assertIsNotNone(core, "no core section in javap -c")
        assert core is not None
        self.assertIn("mismatch", core)
        self.assertNotIn("monitorenter", core)
        self.assertNotIn("getAndIncrement", core)


class Slice25Negative(unittest.TestCase):
    """Negative (-): refusals stay fail-closed, metrics never guess."""

    def test_public_throws_live(self) -> None:
        # Covered live by Slice25CompareOracle REFUSAL_OK legs; the static
        # pin here is the D2 ownership of the throw (probes never throw).
        for body, tag in ((_slow_body(), "slow"), (_core_body(), "core")):
            self.assertNotIn("throw", body, tag + " must not throw")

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
        self.assertNotIn("synchronized", _slow_body())


class Slice25RegressionBudget(unittest.TestCase):
    """Regression: the compare probe sits under C2 FreqInlineSize."""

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
        # Pre-fix measured 417 B (over the 325 B cliff); post-fix 88 B.
        table = self._table()
        self.assertIn(HOT_DESC, table)
        self.assertLess(
            table[HOT_DESC], PREFIX_HOT_LEN, f"tryCompareFast={table[HOT_DESC]}B not improved"
        )
        self.assertLessEqual(
            table[HOT_DESC],
            FREQ_INLINE_SIZE,
            f"tryCompareFast={table[HOT_DESC]}B over FreqInlineSize",
        )

    def test_helpers_present_out_of_line(self) -> None:
        # The delegation removed no logic: one canonical enrolled lane and
        # one canonical shared core still exist out of line (non-trivial),
        # and the core itself stays inlinable.
        table = self._table()
        self.assertIn(SLOW_DESC, table, "enrolled lane lost")
        self.assertGreater(table[SLOW_DESC], 40, SLOW_DESC + " looks gutted")
        self.assertIn(CORE_DESC, table, "shared core lost")
        self.assertGreater(table[CORE_DESC], 100, CORE_DESC + " looks gutted")
        self.assertLessEqual(
            table[CORE_DESC],
            FREQ_INLINE_SIZE,
            f"compareSegmentsFast={table[CORE_DESC]}B over FreqInlineSize",
        )

    def test_absent_method_measures_absent(self) -> None:
        # Negative: a missing method measures absent, never a bogus zero.
        table = self._table()
        self.assertNotIn("tryCompareFastX(IIII)Ljava/lang/Integer;", table)
        self.assertIsNone(table.get("tryCompareFastX(IIII)Ljava/lang/Integer;"))


if __name__ == "__main__":
    unittest.main()

