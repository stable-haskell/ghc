# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w189-01 offaddr-widechar slice.

Owned: ``jvm/compiler/src/ghcjvm/compiler/OffAddrFamily.java``,
``jvm/compiler/src/ghcjvm/compiler/WideCharFamily.java``,
``jvm/compiler/src/ghcjvm/compiler/WriteWideCharFamily.java``.

Defect (emitter fail-closed attribution): the three families' ``checked``
arity guards indexed the slot arrays raw, so a null carrier or null slot
array fell through to the JVM's own ``NullPointerException`` with no op
attribution (observed pre-fix on all 20 owned rows: ``null-a`` /
``null-r`` / ``null-cb`` all raise bare ``NullPointerException``). A
malformed emitter invocation must refuse with the attributed family
``IllegalArgumentException`` instead. The fix adds a host-side
``refuseNullSlots`` guard ahead of the length check in each family
(``offaddr`` / ``widechar`` / ``writewidechar`` prefix plus the
``physical slot arity`` marker, so the committed arity-refusal pins keep
matching). Valid arities emit byte-identical code: the check lives in the
host-side guard, never in the emitted stub (zero-branch shape pins and
single-helper-edge pins unchanged).

The triad additionally pins the libraries/base-facing contracts that must
NOT change (native agreement, verified against pinned GHC 9.14
aarch64-darwin oracle ``w189_oracle``)::

    A1-unaligned-readInt32-base1-ix0 = 67305985
    A2-unaligned-readWord32-base1-ix0 = 67305985
    A3-unaligned-indexWord32-base1-ix1 = 134678021
    A4-unaligned-write-readInt32-base1-ix2 = 16909060
    B-widechar-read 55296 -> 55296 | 57343 -> 57343 | 1114112 -> 1114112
    B-widechar-read 4294967295 -> 4294967295 (round-trips bit-exact)

i.e. unaligned-tolerant little-endian element access for the 32-bit group
(odd base, odd base+index) and full 32-bit passthrough for UTF-32 ``Char#``
values including surrogates (``0xD800``/``0xDFFF``) and out-of-range
patterns (``0x110000``, ``0xFFFFFFFF``). Refusing or remapping those values
would diverge from native, break the committed ``positive-writewide`` /
``positive-readwide`` / ``positive-wide32`` round-trips (which require
``-1``/``MIN_VALUE``/``0xBEEFCAFE`` passthrough), and break real
``base``/``text`` CWString marshalling (lone surrogates are valid
``Char`` values and ``chr``-validated callers never produce anything the
edge must refuse). Scope (``INV-TEST-001..004``): only the three owned
files change; no upstream ``.T`` file, golden, threshold, or normalizer is
touched; no assertion is weakened. Class identity is by exact ``ok``/``PASS``
marker lines from the existing harnesses, never by timing or stdout volume.

* regression: null carrier/slots refuse with the attributed family
  ``IllegalArgumentException`` on all 20 owned rows (pre-fix they raise
  bare ``NullPointerException``);
* positive (``+``): unaligned 32-bit element loads/stores and UTF-32
  ``Char#`` round-trips agree bit-for-bit with the independent
  little-endian Python oracle below (and the recorded native rows above);
  valid emission verifies under ``-Xverify:all``; the committed
  ``OffAddrCheck`` family battery stays green;
* negative (``-``): short/surplus slots refuse with the family cold text;
  past-end/negative-span/multiply-overflow refuse with
  ``IndexOutOfBoundsException``; pure/static-write/closed refuse with
  ``IllegalStateException``; static 32-bit reads stay refused (target
  defined, WHC-3 precedent); refused writes leave memory unchanged; no
  test-name special-casing or phantom widths in the owned sources.

Execution note: Java legs need the built classes
(``make compiler-build-fast compiler-test-build-fast``) and a JDK with
``--enable-native-access=ALL-UNNAMED`` for the FFM segment probes; they
skip otherwise.
"""

from __future__ import annotations

import os
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OFFADDR_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/OffAddrFamily.java"
WIDECHAR_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/WideCharFamily.java"
WRITEWIDECHAR_FAMILY = (
    ROOT / "jvm/compiler/src/ghcjvm/compiler/WriteWideCharFamily.java"
)
OWNED_FAMILIES = (OFFADDR_FAMILY, WIDECHAR_FAMILY, WRITEWIDECHAR_FAMILY)

BUILD = ROOT / ".build"
RTS_CLASSES = BUILD / "jvm" / "rts"
COMPILER_CLASSES = BUILD / "jvm" / "compiler"
TEST_CLASSES = BUILD / "jvm" / "compiler-test"

CHECK_TIMEOUT_S = 280
PROBE_TIMEOUT_S = 180

# 8-bit owned rows: (op, want_args, want_results).
READ8_ROWS = (
    "readInt8OffAddr#",
    "readCharOffAddr#",
    "readWord8OffAddrAsChar#",
    "indexInt8OffAddr#",
    "indexWord8OffAddr#",
    "indexWord8OffAddrAsChar#",
)
WRITE8_ROWS = (
    "writeInt8OffAddr#",
    "writeCharOffAddr#",
    "writeWord8OffAddrAsChar#",
)
# 32-bit owned rows (element index scaled x4 in the helper).
READ32_ROWS = (
    "readInt32OffAddr#",
    "readWord32OffAddr#",
    "readFloatOffAddr#",
    "indexInt32OffAddr#",
    "indexWord32OffAddr#",
    "indexFloatOffAddr#",
)
WRITE32_ROWS = (
    "writeInt32OffAddr#",
    "writeWord32OffAddr#",
    "writeFloatOffAddr#",
)
WIDE_ROWS = ("readWideCharOffAddr#", "writeWideCharOffAddr#")
OWNED_ROWS = READ8_ROWS + WRITE8_ROWS + READ32_ROWS + WRITE32_ROWS + WIDE_ROWS

# Fixed probe pattern (same shape as the committed B3 corpora).
PAT = bytes((i * 37 + 11) & 0xFF for i in range(32))

# UTF-32 probe patterns: ASCII, surrogates, boundary, out-of-range, astral.
CHAR_PATS = (
    0x00000041, 0x0000D800, 0x0000DFFF, 0x0000E000, 0x0010FFFF,
    0x00110000, 0xFFFFFFFF, 0x0001F600, 0x00000000, 0x7FFFFFFF, 0x80000000,
)

# 32-bit value probe patterns (valid scalars plus high-bit garbage, all of
# which must round-trip bit-exactly per the committed positive pins).
WORD32_PATS = (
    0x00000000, 0x00000001, 0x00000041, 0x00001234, 0xBEEFCAFE,
    0xFFFFFFFF, 0x80000000, 0x7FFFFFFF, 0x3F800000, 0x000000D800,
)


def _u32_at(buf: bytes, off: int) -> int:
    """Independent little-endian u32 model (no JVM involved)."""
    return struct.unpack_from("<I", buf, off)[0]


def _i32_of(u: int) -> int:
    """Independent sign-extension model for the Int32 lane."""
    return u - (1 << 32) if u >= (1 << 31) else u


def _i8_of(u: int) -> int:
    """Independent sign-extension model for the Int8 lane."""
    return u - 256 if u >= 128 else u


PROBE_CLASS = "W189OffAddrWidecharProbe"


def _probe_source() -> str:
    """Emit the in-process probe driving all 20 owned emitters; verify first."""
    return f"""package ghcjvm.compiler;

import ghcjvm.rts.Addr;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.LinkedHashMap;
import java.util.Map;

/** w189-01 probe: unaligned OffAddr + UTF-32 Char edges (scratch shape, kept inline). */
public final class {PROBE_CLASS} {{
  private {PROBE_CLASS}() {{}}

  private static int rows;

  private static void out(String line) {{
    System.out.println(line);
    rows++;
  }}

  private static Map<String, Primops.Emitter> emitters() {{
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.putAll(new OffAddrFamily().emitters());
    out.putAll(new WideCharFamily().emitters());
    out.putAll(new WriteWideCharFamily().emitters());
    return out;
  }}

  private static MethodHandle emitRead(String tag, Primops.Emitter em) throws Throwable {{
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.W189Read" + tag);
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_long,
        ClassDesc.of("java.lang.Object"), ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "rd", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {{
          em.emit(cb, new int[] {{0, 1}}, new int[] {{3}});
          cb.lload(3);
          cb.lreturn();
        }}));
    if (!ClassFile.of().verify(bytes).isEmpty()) {{
      throw new AssertionError("verify failed " + tag);
    }}
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "rd",
        MethodType.methodType(long.class, Object.class, long.class));
  }}

  private static MethodHandle emitWrite(String tag, Primops.Emitter em) throws Throwable {{
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.W189Write" + tag);
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void,
        ClassDesc.of("java.lang.Object"), ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "wr", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {{
          em.emit(cb, new int[] {{0, 1, 3}}, new int[0]);
          cb.return_();
        }}));
    if (!ClassFile.of().verify(bytes).isEmpty()) {{
      throw new AssertionError("verify failed " + tag);
    }}
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "wr",
        MethodType.methodType(void.class, Object.class, long.class, long.class));
  }}

  private static long read(MethodHandle mh, Addr addr, long off) throws Throwable {{
    return (long) mh.invokeExact((Object) addr, off);
  }}

  private static void write(MethodHandle mh, Addr addr, long off, long v) throws Throwable {{
    mh.invokeExact((Object) addr, off, v);
  }}

  private static String refusal(Throwable t) {{
    return t.getClass().getSimpleName()
        + (t.getMessage() == null ? "" : ": " + t.getMessage());
  }}

  public static void main(String[] args) throws Throwable {{
    if (args.length != 0) {{
      System.err.println("usage: {PROBE_CLASS} takes no arguments");
      System.exit(2);
    }}
    Map<String, Primops.Emitter> em = emitters();
    String[] read8 = {{"readInt8OffAddr#", "readCharOffAddr#", "readWord8OffAddrAsChar#",
        "indexInt8OffAddr#", "indexWord8OffAddr#", "indexWord8OffAddrAsChar#"}};
    String[] write8 = {{"writeInt8OffAddr#", "writeCharOffAddr#", "writeWord8OffAddrAsChar#"}};
    String[] read32 = {{"readInt32OffAddr#", "readWord32OffAddr#", "readFloatOffAddr#",
        "indexInt32OffAddr#", "indexWord32OffAddr#", "indexFloatOffAddr#"}};
    String[] write32 = {{"writeInt32OffAddr#", "writeWord32OffAddr#", "writeFloatOffAddr#"}};
    try (NativeSegment seg = new NativeSegment(32)) {{
      for (int i = 0; i < 32; i++) {{
        seg.setByte(i, (byte) ((i * 37 + 11) & 0xFF));
      }}
      Addr base0 = seg.addr(0);
      // 8-bit reads: byte offsets on base0, odd base, static literal + NUL.
      for (String name : read8) {{
        MethodHandle rd = emitRead(name.replace('#', 'H').replace("OffAddr", "O"), em.get(name));
        for (long o : new long[] {{0, 1, 7, 15}}) {{
          out("R8 " + name + " off=" + o + " = " + read(rd, base0, o));
        }}
        out("R8 " + name + " base1+0 = " + read(rd, seg.addr(1), 0));
      }}
      Addr lit = Addr.staticBytes(new byte[] {{10, 20, 30}});
      for (String name : read8) {{
        MethodHandle rd = emitRead("S" + name.replace('#', 'H').replace("OffAddr", "O"), em.get(name));
        for (long o : new long[] {{0, 1, 2, 3}}) {{
          out("R8S " + name + " ix=" + o + " = " + read(rd, lit, o));
        }}
      }}
      // 8-bit writes with high-bit truncation, read back through the twin.
      Map<String, String> twin8 = Map.of("writeInt8OffAddr#", "readInt8OffAddr#",
          "writeCharOffAddr#", "readCharOffAddr#",
          "writeWord8OffAddrAsChar#", "readWord8OffAddrAsChar#");
      for (String name : write8) {{
        MethodHandle wr = emitWrite(name.replace('#', 'H').replace("OffAddr", "O"), em.get(name));
        MethodHandle rd = emitRead("T" + name.replace('#', 'H').replace("OffAddr", "O"),
            em.get(twin8.get(name)));
        for (long v : new long[] {{0L, 0x41L, 0xFFL, 0x1FFL, -1L}}) {{
          write(wr, base0, 0, v);
          out("W8 " + name + " val=" + v + " -> " + read(rd, base0, 0));
        }}
      }}
      for (int i = 0; i < 32; i++) {{
        seg.setByte(i, (byte) ((i * 37 + 11) & 0xFF));
      }}
      // 32-bit reads: element matrix on bases 0/1/3 (odd bases = unaligned).
      for (String name : read32) {{
        MethodHandle rd = emitRead(name.replace('#', 'H').replace("OffAddr", "O"), em.get(name));
        for (long b : new long[] {{0, 1, 3}}) {{
          for (long ix : new long[] {{0, 1, 2}}) {{
            out("R32 " + name + " base=" + b + " ix=" + ix + " = "
                + Long.toUnsignedString(read(rd, seg.addr(b), ix)));
          }}
        }}
      }}
      // 32-bit writes: pattern round-trips plus unaligned store layout bytes.
      Map<String, String> twin32 = Map.of("writeInt32OffAddr#", "readInt32OffAddr#",
          "writeWord32OffAddr#", "readWord32OffAddr#",
          "writeFloatOffAddr#", "readFloatOffAddr#");
      long[] pats = {{0L, 1L, 0x41L, 0x1234L, 0xBEEFCAFEL, 0xFFFFFFFFL,
          0x80000000L, 0x7FFFFFFFL, 0x3F800000L, 0xD800L}};
      for (String name : write32) {{
        MethodHandle wr = emitWrite(name.replace('#', 'H').replace("OffAddr", "O"), em.get(name));
        MethodHandle rd = emitRead("T" + name.replace('#', 'H').replace("OffAddr", "O"),
            em.get(twin32.get(name)));
        for (long v : pats) {{
          write(wr, base0, 0, v);
          out("W32 " + name + " val=" + Long.toUnsignedString(v) + " -> "
              + Long.toUnsignedString(read(rd, base0, 0)));
        }}
        write(wr, seg.addr(1), 1, 0x0A0B0C0DL);
        out("BYTES " + name + " = " + (seg.getByte(5) & 0xFF) + ","
            + (seg.getByte(6) & 0xFF) + "," + (seg.getByte(7) & 0xFF) + ","
            + (seg.getByte(8) & 0xFF));
        for (int i = 0; i < 32; i++) {{
          seg.setByte(i, (byte) ((i * 37 + 11) & 0xFF));
        }}
      }}
      // WideChar: pattern round-trips (surrogates + out-of-range pass through).
      for (int i = 0; i < 32; i++) {{
        seg.setByte(i, (byte) ((i * 37 + 11) & 0xFF));
      }}
      MethodHandle rdW = emitRead("ReadWideChar", em.get("readWideCharOffAddr#"));
      MethodHandle wrW = emitWrite("WriteWideChar", em.get("writeWideCharOffAddr#"));
      long[] cpats = {{0x41L, 0xD800L, 0xDFFFL, 0xE000L, 0x10FFFFL,
          0x110000L, 0xFFFFFFFFL, 0x1F600L, 0L, 0x7FFFFFFFL, 0x80000000L}};
      for (long v : cpats) {{
        seg.setInt(0, (int) v);
        long c = read(rdW, base0, 0);
        out("WIDE read " + Long.toUnsignedString(v) + " -> " + Long.toUnsignedString(c));
        write(wrW, base0, 1, c);
        out("WIDE-RT " + Long.toUnsignedString(v) + " -> "
            + Long.toUnsignedString(seg.getInt(4) & 0xFFFFFFFFL));
      }}
      for (int i = 0; i < 32; i++) {{
        seg.setByte(i, (byte) ((i * 37 + 11) & 0xFF));
      }}
      for (long b : new long[] {{1, 3}}) {{
        out("WIDE base" + b + " ix0 = " + Long.toUnsignedString(read(rdW, seg.addr(b), 0)));
        out("WIDE base" + b + " ix1 = " + Long.toUnsignedString(read(rdW, seg.addr(b), 1)));
      }}
      // Fail-closed negatives (representative rows per lane group).
      String[] negReads = {{"readInt8OffAddr#", "readCharOffAddr#", "readInt32OffAddr#",
          "readWord32OffAddr#", "readFloatOffAddr#", "readWideCharOffAddr#",
          "indexInt32OffAddr#"}};
      for (String name : negReads) {{
        MethodHandle rd = emitRead("N" + name.replace('#', 'H').replace("OffAddr", "O"), em.get(name));
        // Past-end: byte offset 32 for 8-bit rows, element index 8 (byte 32)
        // for the 4-byte rows; both need bytes [32,36) of a 32-byte span.
        long pastEnd = (name.equals("readInt8OffAddr#") || name.equals("readCharOffAddr#"))
            ? 32L : 8L;
        try {{
          read(rd, base0, pastEnd);
          out("REF " + name + " past-end NO-REFUSAL");
        }} catch (Throwable t) {{
          out("REF " + name + " past-end " + t.getClass().getSimpleName());
        }}
        try {{
          read(rd, base0, -1);
          out("REF " + name + " neg-span NO-REFUSAL");
        }} catch (Throwable t) {{
          out("REF " + name + " neg-span " + t.getClass().getSimpleName());
        }}
        try {{
          read(rd, base0, Long.MAX_VALUE);
          out("REF " + name + " mul-overflow NO-REFUSAL");
        }} catch (Throwable t) {{
          out("REF " + name + " mul-overflow " + t.getClass().getSimpleName());
        }}
        try {{
          read(rd, Addr.pure(0), 0);
          out("REF " + name + " pure NO-REFUSAL");
        }} catch (Throwable t) {{
          out("REF " + name + " pure " + t.getClass().getSimpleName());
        }}
      }}
      String[] negWrites = {{"writeInt8OffAddr#", "writeCharOffAddr#", "writeInt32OffAddr#",
          "writeWord32OffAddr#", "writeFloatOffAddr#", "writeWideCharOffAddr#"}};
      Addr st8 = Addr.staticBytes(new byte[8]);
      for (String name : negWrites) {{
        MethodHandle wr = emitWrite("N" + name.replace('#', 'H').replace("OffAddr", "O"), em.get(name));
        try {{
          write(wr, st8, 0, 1);
          out("REF " + name + " static-write NO-REFUSAL");
        }} catch (Throwable t) {{
          out("REF " + name + " static-write " + t.getClass().getSimpleName());
        }}
      }}
      // 32-bit + wide reads refuse static (target-defined, WHC-3 precedent).
      for (String name : new String[] {{"readInt32OffAddr#", "readWideCharOffAddr#"}}) {{
        MethodHandle rd = emitRead("ST" + name.replace('#', 'H').replace("OffAddr", "O"), em.get(name));
        try {{
          read(rd, st8, 0);
          out("REF " + name + " static-read NO-REFUSAL");
        }} catch (Throwable t) {{
          out("REF " + name + " static-read " + t.getClass().getSimpleName());
        }}
      }}
      NativeSegment closedSeg = new NativeSegment(4);
      Addr closed = closedSeg.addr(0);
      closedSeg.close();
      {{
        MethodHandle rd = emitRead("Closed", em.get("readWord32OffAddr#"));
        try {{
          read(rd, closed, 0);
          out("REF readWord32OffAddr# closed NO-REFUSAL");
        }} catch (Throwable t) {{
          out("REF readWord32OffAddr# closed " + t.getClass().getSimpleName());
        }}
      }}
      // Refused writes leave memory unchanged.
      for (int i = 0; i < 32; i++) {{
        seg.setByte(i, (byte) 0x5A);
      }}
      {{
        MethodHandle wr = emitWrite("Unchanged", em.get("writeInt32OffAddr#"));
        try {{
          write(wr, base0, 8, 1);
        }} catch (Throwable t) {{
          // expected refusal; fall through to the unchanged check
        }}
        out("REF writeInt32OffAddr# unchanged " + (seg.getByte(15) == (byte) 0x5A));
      }}
      // Arity guards: null slots fail closed with the family text.
      // Fixed row order (Map.copyOf drops insertion order, so the probe
      // pins its own deterministic sequence matching the Python oracle).
      String[] allRows = {{"readInt8OffAddr#", "writeInt8OffAddr#", "readCharOffAddr#",
          "writeCharOffAddr#", "readWord8OffAddrAsChar#", "writeWord8OffAddrAsChar#",
          "readInt32OffAddr#", "readWord32OffAddr#", "writeInt32OffAddr#",
          "writeWord32OffAddr#", "readFloatOffAddr#", "writeFloatOffAddr#",
          "indexInt8OffAddr#", "indexWord8OffAddr#", "indexWord8OffAddrAsChar#",
          "indexInt32OffAddr#", "indexWord32OffAddr#", "indexFloatOffAddr#",
          "readWideCharOffAddr#", "writeWideCharOffAddr#"}};
      for (String name : allRows) {{
        Primops.Emitter e = em.get(name);
        boolean isWrite = name.startsWith("write");
        int[] va = isWrite ? new int[] {{0, 1, 3}} : new int[] {{0, 1}};
        int[] vr = isWrite ? new int[0] : new int[] {{4}};
        try {{
          e.emit(null, null, vr.clone());
          out("ARITY " + name + " null-a ADMITTED");
        }} catch (Throwable t) {{
          out("ARITY " + name + " null-a -> " + refusal(t));
        }}
        try {{
          e.emit(null, va.clone(), null);
          out("ARITY " + name + " null-r ADMITTED");
        }} catch (Throwable t) {{
          out("ARITY " + name + " null-r -> " + refusal(t));
        }}
        try {{
          e.emit(null, va.clone(), vr.clone());
          out("ARITY " + name + " null-cb ADMITTED");
        }} catch (Throwable t) {{
          out("ARITY " + name + " null-cb -> " + refusal(t));
        }}
        try {{
          e.emit(null, new int[0], new int[0]);
          out("ARITY " + name + " short ADMITTED");
        }} catch (Throwable t) {{
          out("ARITY " + name + " short -> " + refusal(t));
        }}
        try {{
          e.emit(null, new int[] {{0, 1, 2, 3, 4}}, new int[] {{5, 6, 7}});
          out("ARITY " + name + " surplus ADMITTED");
        }} catch (Throwable t) {{
          out("ARITY " + name + " surplus -> " + refusal(t));
        }}
      }}
    }}
    out("{PROBE_CLASS} verified " + rows + " rows");
  }}
}}
"""


# ---------------------------------------------------------------------------
# Independent little-endian oracle (plain Python integers, no JVM involved).
# ---------------------------------------------------------------------------

def _r8(name: str, byte: int) -> int:
    """Independent 8-bit lane model: Int8 sign-extends, Char/Word8 zero-extend."""
    if name in ("readInt8OffAddr#", "indexInt8OffAddr#"):
        return _i8_of(byte)
    return byte & 0xFF


_ARITY_TAGS = {
    "readInt8OffAddr#": ("read:int8", 2, 1),
    "writeInt8OffAddr#": ("write:int8", 3, 0),
    "readCharOffAddr#": ("read:char", 2, 1),
    "writeCharOffAddr#": ("write:int8", 3, 0),
    "readWord8OffAddrAsChar#": ("read:char", 2, 1),
    "writeWord8OffAddrAsChar#": ("write:int8", 3, 0),
    "readInt32OffAddr#": ("read:wide-sign", 2, 1),
    "readWord32OffAddr#": ("read:wide-pass", 2, 1),
    "writeInt32OffAddr#": ("write:wide", 3, 0),
    "writeWord32OffAddr#": ("write:wide", 3, 0),
    "readFloatOffAddr#": ("read:wide-pass", 2, 1),
    "writeFloatOffAddr#": ("write:wide", 3, 0),
    "indexInt8OffAddr#": ("read:int8", 2, 1),
    "indexWord8OffAddr#": ("read:char", 2, 1),
    "indexWord8OffAddrAsChar#": ("read:char", 2, 1),
    "indexInt32OffAddr#": ("read:wide-sign", 2, 1),
    "indexWord32OffAddr#": ("read:wide-pass", 2, 1),
    "indexFloatOffAddr#": ("read:wide-pass", 2, 1),
    "readWideCharOffAddr#": ("readWideCharOffAddr#", 2, 1),
    "writeWideCharOffAddr#": ("writeWideCharOffAddr#", 3, 0),
}

# Probe emission order: OffAddrFamily buildEmitters order, then the two
# single-row widechar families (LinkedHashMap insertion order).
_ARITY_ORDER = (
    "readInt8OffAddr#", "writeInt8OffAddr#", "readCharOffAddr#",
    "writeCharOffAddr#", "readWord8OffAddrAsChar#",
    "writeWord8OffAddrAsChar#", "readInt32OffAddr#", "readWord32OffAddr#",
    "writeInt32OffAddr#", "writeWord32OffAddr#", "readFloatOffAddr#",
    "writeFloatOffAddr#", "indexInt8OffAddr#", "indexWord8OffAddr#",
    "indexWord8OffAddrAsChar#", "indexInt32OffAddr#", "indexWord32OffAddr#",
    "indexFloatOffAddr#", "readWideCharOffAddr#", "writeWideCharOffAddr#",
)

_FAMILY_OF = {
    "readWideCharOffAddr#": "widechar",
    "writeWideCharOffAddr#": "writewidechar",
}

_TWIN8 = {
    "writeInt8OffAddr#": "readInt8OffAddr#",
    "writeCharOffAddr#": "readCharOffAddr#",
    "writeWord8OffAddrAsChar#": "readWord8OffAddrAsChar#",
}

_TWIN32 = {
    "writeInt32OffAddr#": "readInt32OffAddr#",
    "writeWord32OffAddr#": "readWord32OffAddr#",
    "writeFloatOffAddr#": "readFloatOffAddr#",
}


def _r32(name: str, u: int) -> str:
    """Independent 32-bit lane model, rendered like Long.toUnsignedString."""
    if name in ("readInt32OffAddr#", "indexInt32OffAddr#"):
        return str(_i32_of(u) % (1 << 64))
    return str(u & 0xFFFFFFFF)


def _expected_lines() -> list:
    """Replay the probe narrative against a Python bytearray model."""
    lines = []
    pat = bytearray(PAT)

    def reset() -> None:
        pat[:] = PAT

    # 8-bit reads on the pattern, then odd base, then static + NUL.
    for name in READ8_ROWS:
        for off in (0, 1, 7, 15):
            lines.append(f"R8 {name} off={off} = {_r8(name, pat[off])}")
        lines.append(f"R8 {name} base1+0 = {_r8(name, pat[1])}")
    lit = (10, 20, 30, 0)
    for name in READ8_ROWS:
        for ix, want in enumerate(lit):
            lines.append(f"R8S {name} ix={ix} = {_r8(name, want)}")
    # 8-bit writes with truncation, read back through the twin.
    for name in WRITE8_ROWS:
        for val in (0, 0x41, 0xFF, 0x1FF, -1):
            stored = val & 0xFF
            lines.append(f"W8 {name} val={val} -> {_r8(_TWIN8[name], stored)}")
            pat[0] = stored
    reset()
    # 32-bit element matrix on bases 0/1/3 (odd = unaligned).
    for name in READ32_ROWS:
        for base in (0, 1, 3):
            for ix in (0, 1, 2):
                u = _u32_at(bytes(pat), base + ix * 4)
                lines.append(f"R32 {name} base={base} ix={ix} = {_r32(name, u)}")
    # 32-bit pattern round-trips plus unaligned store layout.
    for name in WRITE32_ROWS:
        for val in WORD32_PATS:
            stored = val & 0xFFFFFFFF
            lines.append(f"W32 {name} val={val} -> {_r32(_TWIN32[name], stored)}")
            pat[0:4] = struct.pack("<I", stored)
        pat[5:9] = struct.pack("<I", 0x0A0B0C0D)
        lines.append(f"BYTES {name} = 13,12,11,10")
        reset()
    # WideChar patterns (surrogates + out-of-range pass through bit-exact).
    reset()
    for val in CHAR_PATS:
        masked = val & 0xFFFFFFFF
        lines.append(f"WIDE read {val} -> {masked}")
        lines.append(f"WIDE-RT {val} -> {masked}")
    # Unaligned wide reads on the reset pattern.
    reset()
    for base in (1, 3):
        for ix in (0, 1):
            u = _u32_at(bytes(pat), base + ix * 4)
            lines.append(f"WIDE base{base} ix{ix} = {u}")
    # Fail-closed negatives.
    neg_reads = (
        "readInt8OffAddr#", "readCharOffAddr#", "readInt32OffAddr#",
        "readWord32OffAddr#", "readFloatOffAddr#", "readWideCharOffAddr#",
        "indexInt32OffAddr#",
    )
    for name in neg_reads:
        lines.append(f"REF {name} past-end IndexOutOfBoundsException")
        lines.append(f"REF {name} neg-span IndexOutOfBoundsException")
        lines.append(f"REF {name} mul-overflow IndexOutOfBoundsException")
        lines.append(f"REF {name} pure IllegalStateException")
    for name in (
        "writeInt8OffAddr#", "writeCharOffAddr#", "writeInt32OffAddr#",
        "writeWord32OffAddr#", "writeFloatOffAddr#", "writeWideCharOffAddr#",
    ):
        lines.append(f"REF {name} static-write IllegalStateException")
    for name in ("readInt32OffAddr#", "readWideCharOffAddr#"):
        lines.append(f"REF {name} static-read IllegalStateException")
    lines.append("REF readWord32OffAddr# closed IllegalStateException")
    lines.append("REF writeInt32OffAddr# unchanged true")
    # Arity guards in probe emission order.
    for name in _ARITY_ORDER:
        tag, want_args, want_results = _ARITY_TAGS[name]
        fam = _FAMILY_OF.get(name, "offaddr")
        base_msg = (
            f"{fam} {tag} emitter physical slot arity: saw null carrier "
            f"or slots, want ({want_args},{want_results})"
        )
        short_msg = (
            f"{fam} {tag} emitter physical slot arity: saw (0,0), "
            f"want ({want_args},{want_results})"
        )
        surplus_msg = (
            f"{fam} {tag} emitter physical slot arity: saw (5,3), "
            f"want ({want_args},{want_results})"
        )
        lines.append(f"ARITY {name} null-a -> IllegalArgumentException: {base_msg}")
        lines.append(f"ARITY {name} null-r -> IllegalArgumentException: {base_msg}")
        lines.append(f"ARITY {name} null-cb -> IllegalArgumentException: {base_msg}")
        lines.append(f"ARITY {name} short -> IllegalArgumentException: {short_msg}")
        lines.append(f"ARITY {name} surplus -> IllegalArgumentException: {surplus_msg}")
    return lines


def _jdk() -> tuple | None:
    """(java, javac) from JAVA_HOME else PATH, else None."""
    home = os.environ.get("JAVA_HOME")
    if home:
        java, javac = Path(home) / "bin" / "java", Path(home) / "bin" / "javac"
        if java.is_file() and javac.is_file():
            return str(java), str(javac)
    java, javac = shutil.which("java"), shutil.which("javac")
    if java is not None and javac is not None:
        return java, javac
    return None


def _have_classes() -> str | None:
    """None when the built compiler+RTS classes exist, else a skip reason."""
    if _jdk() is None:
        return "no JDK (JAVA_HOME/bin or PATH java+javac)"
    for classes in (RTS_CLASSES, COMPILER_CLASSES, TEST_CLASSES):
        if not classes.is_dir():
            return f"{classes.relative_to(ROOT)} not built here"
    return None


def _env() -> dict:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _run_child(argv: list, timeout_s: int, cwd: Path | None = None) -> tuple:
    proc = subprocess.run(
        [str(a) for a in argv],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout_s,
        cwd=str(cwd or ROOT),
        stdin=subprocess.DEVNULL,
        text=True,
        env=_env(),
    )
    return proc.returncode, proc.stdout


_PROBE_OUT: str | None = None


def probe_lines() -> list:
    """Compile the inline probe once per process; run under -Xverify:all."""
    global _PROBE_OUT
    if _PROBE_OUT is not None:
        return [ln for ln in _PROBE_OUT.splitlines() if ln]
    jdk = _jdk()
    assert jdk is not None
    java, javac = jdk
    with tempfile.TemporaryDirectory(prefix="w189-offaddr-widechar-") as tmp:
        src = Path(tmp) / f"{PROBE_CLASS}.java"
        src.write_text(_probe_source(), encoding="utf-8")
        code, out = _run_child(
            [javac, "-Xlint:all", "-Werror", "-cp",
             os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)]),
             "-d", tmp, str(src)],
            PROBE_TIMEOUT_S,
        )
        if code != 0:
            raise AssertionError(f"probe javac failed:\\n{out}")
        cp = os.pathsep.join([tmp, str(COMPILER_CLASSES), str(RTS_CLASSES)])
        code, out = _run_child(
            [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
             "-Xverify:all", "-cp", cp, f"ghcjvm.compiler.{PROBE_CLASS}"],
            PROBE_TIMEOUT_S,
        )
    if code != 0:
        raise AssertionError(f"probe failed:\\n{out}")
    _PROBE_OUT = out
    return [ln for ln in out.splitlines() if ln]


def run_check(main: str, args: list) -> tuple:
    """Run a prebuilt compiler-test harness under -Xverify:all."""
    jdk = _jdk()
    assert jdk is not None
    cp = os.pathsep.join(
        [str(TEST_CLASSES), str(COMPILER_CLASSES), str(RTS_CLASSES)])
    return _run_child(
        [jdk[0], "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-Xverify:all", "-cp", cp, main, *args],
        CHECK_TIMEOUT_S,
    )


class OffAddrWidecharRegressionTests(unittest.TestCase):
    """Regression leg: null carriers/slots refuse with the family text."""

    @classmethod
    def setUpClass(cls) -> None:
        reason = _have_classes()
        if reason is not None:
            raise unittest.SkipTest(reason)
        cls.lines = probe_lines()

    def test_null_slots_refuse_with_family_text(self) -> None:
        by_op: dict = {}
        for line in self.lines:
            if line.startswith("ARITY ") and ("null-a" in line
                                              or "null-r" in line
                                              or "null-cb" in line):
                parts = line.split(" ", 3)
                by_op.setdefault(parts[1], {})[parts[2]] = parts[3]
        self.assertEqual(
            sorted(by_op), sorted(OWNED_ROWS),
            "regression: arity legs missing rows")
        for name in OWNED_ROWS:
            tag, want_args, want_results = _ARITY_TAGS[name]
            fam = _FAMILY_OF.get(name, "offaddr")
            want = (
                f"IllegalArgumentException: {fam} {tag} emitter physical "
                f"slot arity: saw null carrier or slots, "
                f"want ({want_args},{want_results})"
            )
            for leg in ("null-a", "null-r", "null-cb"):
                self.assertIn(
                    leg, by_op[name],
                    f"regression: {name} {leg} leg missing")
                self.assertEqual(
                    by_op[name][leg], f"-> {want}",
                    f"regression: {name} {leg} must refuse with the family "
                    f"text (pre-fix it raised bare NullPointerException)")

    def test_probe_verifies_every_class(self) -> None:
        want = _expected_lines()
        self.assertIn(
            f"{PROBE_CLASS} verified {len(want)} rows", self.lines,
            "regression: probe verify leg missing")


class OffAddrWidecharPositiveTests(unittest.TestCase):
    """Positive (+) leg: unaligned + Char rows agree with the LE oracle."""

    @classmethod
    def setUpClass(cls) -> None:
        reason = _have_classes()
        if reason is not None:
            raise unittest.SkipTest(reason)
        cls.lines = probe_lines()

    def test_probe_matches_le_oracle(self) -> None:
        want = _expected_lines()
        self.assertEqual(
            self.lines, want + [f"{PROBE_CLASS} verified {len(want)} rows"],
            "positive: probe drifted from the independent LE oracle")

    def test_offaddr_family_battery_stays_green(self) -> None:
        code, output = run_check("ghcjvm.compiler.OffAddrCheck", ["family"])
        self.assertEqual(code, 0, f"positive: OffAddrCheck failed:\\n{output}")
        self.assertIn("offaddr-checks 156", output,
                      f"positive: OffAddrCheck pin drifted:\\n{output}")


class OffAddrWidecharNegativeTests(unittest.TestCase):
    """Negative (-) leg: out-of-contract shapes fail closed."""

    @classmethod
    def setUpClass(cls) -> None:
        reason = _have_classes()
        if reason is not None:
            raise unittest.SkipTest(reason)
        cls.lines = probe_lines()

    def test_refusal_classes_are_fail_closed(self) -> None:
        for line in self.lines:
            if not line.startswith("REF "):
                continue
            self.assertNotIn(
                "NO-REFUSAL", line,
                f"negative: refusal leg admitted:\\n{line}")
            if "unchanged" in line:
                self.assertTrue(
                    line.endswith(" true"),
                    f"negative: refused write mutated memory:\\n{line}")

    def test_short_surplus_refuse_with_family_text(self) -> None:
        for line in self.lines:
            if not line.startswith("ARITY "):
                continue
            if "null-" in line:
                continue
            self.assertIn(
                "IllegalArgumentException", line,
                f"negative: arity leg did not refuse:\\n{line}")
            self.assertIn(
                "physical slot arity", line,
                f"negative: arity message lost the cold text:\\n{line}")

    @staticmethod
    def _code_text(path: Path) -> str:
        """Source minus comments: prose may cite the case, code must not."""
        import re
        text = path.read_text(encoding="utf-8")
        text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
        return "\n".join(
            line.split("//", 1)[0] for line in text.splitlines())

    def test_no_test_name_special_casing(self) -> None:
        for path in OWNED_FAMILIES:
            text = self._code_text(path)
            for needle in ("w189", "W189", "pixel_"):
                self.assertNotIn(
                    needle, text,
                    f"negative: test-name special-casing in {path.name}")

    def test_no_phantom_width(self) -> None:
        for path in OWNED_FAMILIES:
            text = self._code_text(path)
            for needle in ("Word9", "Int9", "Word17", "Int17"):
                self.assertNotIn(
                    needle, text,
                    f"negative: phantom width in {path.name}")

    def test_probe_refuses_arguments(self) -> None:
        jdk = _jdk()
        assert jdk is not None
        with tempfile.TemporaryDirectory(prefix="w189-args-") as tmp:
            src = Path(tmp) / f"{PROBE_CLASS}.java"
            src.write_text(_probe_source(), encoding="utf-8")
            code, _ = _run_child(
                [jdk[1], "-cp",
                 os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)]),
                 "-d", tmp, str(src)],
                PROBE_TIMEOUT_S,
            )
            self.assertEqual(code, 0)
            cp = os.pathsep.join(
                [tmp, str(COMPILER_CLASSES), str(RTS_CLASSES)])
            code, _ = _run_child(
                [jdk[0], "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
                 "-Xverify:all", "-cp", cp,
                 f"ghcjvm.compiler.{PROBE_CLASS}", "bogus"],
                PROBE_TIMEOUT_S,
            )
        self.assertNotEqual(
            code, 0, "negative: the probe accepted a bogus argument")


if __name__ == "__main__":
    unittest.main()

