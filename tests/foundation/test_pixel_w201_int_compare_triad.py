# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w201-03 int-compare slice.

Audit scope (owned paths only): ``CompareFamily.java`` (6 signed ``Int#``
relations via ``lcmp``), ``IntFamily.java`` (30 int-lane rows: arithmetic,
overflow, shifts, conversions, plus the 6 ``CompareFamily`` re-exports),
``CharFamily.java`` (``ord#`` plus 6 ``Char#`` relations: equality on the
signed lane, order on the unsigned lane per ``StgToCmm/Prim.hs``) and
``MinMaxFamily.java`` (4 ``Math.min``/``Math.max`` rows). The slice answers
the ``codeGen/should_run`` (``cgrun*``) and ``numeric/should_run``
integer/char/unsigned-comparison and overflow parity risk: signed order must
never be computed by subtraction (``Long.MIN_VALUE - 1`` wraps while
``lcmp`` cannot), ``Char#`` order must be unsigned, and the overflow lanes
(``addIntC#``/``subIntC#``/``timesInt2#``/``mulIntMayOflo#``,
``quotInt#``/``quotRemInt#`` ``(MIN_VALUE, -1)``) must match the pinned
native contract.

Defects (fail-closed slot guards; every pre-fix probe below refused with
the JVM's own error instead of an op-attributed diagnostic):

* ``CompareFamily`` guarded arity only on the slot arrays and never the
  ``CodeBuilder``: a null builder escaped as a raw ``NullPointerException``
  and a negative or past-limit (``> 0xFFFF``) slot value was silently
  emitted into the classfile far from the offending primop site.
* ``IntFamily`` guarded null/arity but had no slot-value gate, so the same
  negative/past-limit values flowed through all 30 rows unchecked.
* ``MinMaxFamily`` guarded arity only: null carriers/arrays escaped as the
  raw ``NullPointerException`` and out-of-bounds slot values were silently
  emitted on all 4 rows.
* ``CharFamily`` already carried the full null/arity/slot discipline
  (``Note [W193-04 Char Emitter Slot Guards]``); it is audited unchanged
  and pins the message shape the other three families now share.

Fix (owned paths only): a ``refuseNull`` + ``MAX_LOCAL``/``refuseSlot`` /
``checkSlots`` gate behind the existing ``checked(op, wantArgs, wantResults)``
wrapper in ``CompareFamily``, ``IntFamily`` and ``MinMaxFamily``
(precedence: null, arity, slot values, emit; valid arities with in-bounds
slots emit byte-identical bodies; the guards fire before the ``CodeBuilder``
is touched).

Audit (no change, pinned here): ``Int#``/``Char#`` are full 64-bit lanes,
so no sub-word masking applies; ``chr#``/``int2Word#`` stay the pinned
identity (``chr#`` does no range check); ``uncheckedIShift*`` keeps raw JVM
masking (count ``& 63``) under the unchecked contract; ``quotInt#`` /
``remInt#`` / ``quotRemInt#`` keep the div-zero (``/ by zero``) and
``(MIN_VALUE, -1)`` raise-before-store contract with
``remInt#(MIN,-1) == 0``; ``minDouble#``/``maxDouble#``/``minFloat#`` /
``maxFloat#`` follow ``Math.min``/``Math.max`` exactly (NaN propagates,
mixed zeros yield -0 for min and +0 for max); NaN payload bits stay
observation-only per the frozen P1-P5 policy, never required patterns.

* Regression: every emitter in all four families refuses short-args,
  long-results, empty carrier shapes, the combined ``(null, [], [])``
  audit probe, null-builder, null-args, null-results and negative /
  past-limit slot values with ``IllegalArgumentException`` naming the
  family and the primop; census and ``Primops`` spec arities are pinned.
* Positive (+): signed/unsigned comparison grids, the overflow/div wide
  grids and the min/max grids agree with the independent Python oracles
  (plus the ``compare``-vs-``int`` lane parity leg), and the sibling
  harnesses stay green.
* Negative (-): div-zero and ``MIN/-1`` raise (never silent); malformed
  shapes never escape as raw JVM refusals; no test/benchmark
  special-casing ships in the four families.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

COMPARE_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "CompareFamily.java"
INT_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "IntFamily.java"
CHAR_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "CharFamily.java"
MINMAX_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "MinMaxFamily.java"

BUILD = ROOT / ".build"
RTS_CLASSES = BUILD / "jvm" / "rts"
COMPILER_CLASSES = BUILD / "jvm" / "compiler"
TEST_CLASSES = BUILD / "jvm" / "compiler-test"

CHECK_TIMEOUT_S = 280
PROBE_TIMEOUT_S = 280

LONG_MIN = -(1 << 63)
LONG_MAX = (1 << 63) - 1
MASK64 = (1 << 64) - 1
PAST_LIMIT = 0x10000

PROBE_CLASS = "W201IntCompareProbe"

SIGNED_CMP_OPS = ("==#", "/=#", "<#", "<=#", ">#", ">=#")
CHAR_REL_OPS = ("eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#")
MINMAX_OPS = ("minDouble#", "maxDouble#", "minFloat#", "maxFloat#")

EXPECTED_COMPARE_OPS = frozenset(SIGNED_CMP_OPS)
EXPECTED_INT_OPS = frozenset({
    "+#", "-#", "*#", "addIntC#", "subIntC#", "timesInt2#", "mulIntMayOflo#",
    "quotInt#", "remInt#", "andI#", "orI#", "xorI#", "negateInt#", "notI#",
    "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#",
    "==#", "/=#", "<#", "<=#", ">#", ">=#",
    "quotRemInt#", "int2Word#", "chr#",
    "int2Double#", "word2Double#", "int2Float#", "word2Float#",
})
EXPECTED_CHAR_OPS = frozenset({"ord#", *CHAR_REL_OPS})
EXPECTED_MINMAX_OPS = frozenset(MINMAX_OPS)

INT_ARITY = {
    **{op: (2, 1) for op in (
        "+#", "-#", "*#", "quotInt#", "remInt#", "andI#", "orI#", "xorI#",
        "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#",
        "==#", "/=#", "<#", "<=#", ">#", ">=#", "mulIntMayOflo#")},
    **{op: (1, 1) for op in (
        "negateInt#", "notI#", "int2Word#", "chr#",
        "int2Double#", "word2Double#", "int2Float#", "word2Float#")},
    **{op: (2, 2) for op in ("addIntC#", "subIntC#", "quotRemInt#")},
    "timesInt2#": (2, 3),
}
COMPARE_ARITY = {op: (2, 1) for op in SIGNED_CMP_OPS}
CHAR_ARITY = {**{op: (2, 1) for op in CHAR_REL_OPS}, "ord#": (1, 1)}
MINMAX_ARITY = {op: (2, 1) for op in MINMAX_OPS}

FAMILY_ARITY = {"compare": COMPARE_ARITY, "int": INT_ARITY,
                "char": CHAR_ARITY, "minmax": MINMAX_ARITY}
FAMILY_OPS = {"compare": EXPECTED_COMPARE_OPS, "int": EXPECTED_INT_OPS,
              "char": EXPECTED_CHAR_OPS, "minmax": EXPECTED_MINMAX_OPS}

CMP_SIGNED_ROWS = [(-1, 1), (1, -1), (0, 0), (LONG_MIN, LONG_MAX),
                   (LONG_MAX, LONG_MIN), (LONG_MAX, LONG_MAX), (LONG_MIN, LONG_MIN)]
CHAR_ROWS = [(0, 0), (0x41, 0x41), (0x41, 0x42), (0x42, 0x41),
             (0, 0x10FFFF), (0x10FFFF, 0), (0xD800, 0xDFFF),
             (0xD800, 0xD800), (0x110000, 0), (0, -1), (-1, 1),
             (LONG_MIN, LONG_MAX), (0x10FFFF, 0x110000)]
ORD_VALUES = [0, 1, 0x41, 0x10FFFF, 0x110000, -1, LONG_MIN]
ADD_SUB_C_ROWS = [(LONG_MAX, 1), (-1, 1), (0, 0), (LONG_MIN, 1), (LONG_MIN, -1)]
WIDE_MUL_ROWS = [(2, 3), (LONG_MAX, 2), (-1, -1), (LONG_MIN, -1), (0, LONG_MAX)]
QUOT_ROWS = [
    (LONG_MIN, -1), (LONG_MIN, 1), (LONG_MAX, -1),
    (-7, 3), (7, -3), (7, 3), (LONG_MIN, LONG_MIN), (-7, -3),
    (0, -1), (0, 1), (1, 0), (LONG_MIN, 0), (7, 0),
]

P0Z = 0x0000000000000000
N0Z = 0x8000000000000000
B15 = 0x3FF8000000000000
B25 = 0x4004000000000000
NB25 = 0xC004000000000000
NAN64 = 0x7FF8000000000000
PINF64 = 0x7FF0000000000000
NINF64 = 0xFFF0000000000000
DPAIRS = [(P0Z, N0Z), (N0Z, P0Z), (B15, B25), (B25, B15), (NB25, B15),
          (B15, NAN64), (NAN64, B15), (PINF64, NINF64), (NINF64, NINF64),
          (NAN64, NAN64)]

F_P0 = 0x00000000
F_N0 = 0x80000000
F_15 = 0x3FC00000
F_25 = 0x40200000
F_NAN = 0x7FC00000
F_PINF = 0x7F800000
F_NINF = 0xFF800000
FPAIRS = [(F_P0, F_N0), (F_N0, F_P0), (F_15, F_25), (F_25, F_15),
          (F_15, F_NAN), (F_NAN, F_15), (F_PINF, F_NINF), (F_NAN, F_NAN)]


def _j64(value: int) -> str:
    """Render a 64-bit pattern as a compilable Java long literal (hex past int64)."""
    if value == LONG_MIN:
        return "0x8000000000000000L"
    if 0 <= value <= LONG_MAX:
        return f"{value}L"
    if LONG_MIN < value < 0:
        return f"{value}L"
    return f"0x{(value & MASK64):X}L"


def _wrap64(value: int) -> int:
    """Two's-complement 64-bit wrap (independent of the emitters)."""
    value &= MASK64
    return value - (1 << 64) if value >= (1 << 63) else value


def _u64(value: int) -> int:
    """Unsigned 64-bit view of a signed probe row value."""
    return value & MASK64


def _signed_cmp_expected(op: str, a: int, b: int) -> str:
    table = {"==#": a == b, "/=#": a != b, "<#": a < b,
             "<=#": a <= b, ">#": a > b, ">=#": a >= b}
    return f"{op}({_wrap64(a)},{_wrap64(b)}) = {1 if table[op] else 0}"


def _char_expected(op: str, a: int, b: int) -> str:
    if op == "eqChar#":
        return f"{op}({_wrap64(a)},{_wrap64(b)}) = {1 if a == b else 0}"
    if op == "neChar#":
        return f"{op}({_wrap64(a)},{_wrap64(b)}) = {1 if a != b else 0}"
    au, bu = _u64(a), _u64(b)
    table = {"ltChar#": au < bu, "leChar#": au <= bu,
             "gtChar#": au > bu, "geChar#": au >= bu}
    return f"{op}({_wrap64(a)},{_wrap64(b)}) = {1 if table[op] else 0}"


def _trunc_quot(a: int, b: int) -> int:
    magnitude = abs(a) // abs(b)
    return -magnitude if (a < 0) != (b < 0) else magnitude


def _int_div_expected(op: str, a: int, b: int) -> str:
    """Signed quot/rem oracle with the native raise contract."""
    tag = f"{op}({_wrap64(a)},{_wrap64(b)})"
    if op in ("quotInt#", "quotRemInt#") and b == -1 and a == LONG_MIN:
        return f"{tag} RAISED {op}: signed quotient overflow"
    if b == 0:
        return f"{tag} RAISED / by zero"
    quotient = _trunc_quot(a, b)
    remainder = a - quotient * b
    if op == "quotInt#":
        return f"{tag} = {quotient}"
    if op == "remInt#":
        return f"{tag} = {remainder}"
    return f"{tag} = ({quotient},{remainder})"


def _signed_carry_expected(op: str, a: int, b: int) -> str:
    """Signed add/sub overflow oracle mirroring the emitter sign test."""
    low = _wrap64(a + b) if op == "addIntC#" else _wrap64(a - b)
    sign_a, sign_b, sign_r = a < 0, b < 0, low < 0
    if op == "addIntC#":
        overflow = 1 if sign_a == sign_b and sign_r != sign_a else 0
    else:
        overflow = 1 if sign_a != sign_b and sign_r != sign_a else 0
    return f"{op}({_wrap64(a)},{_wrap64(b)}) = ({low},{overflow})"


def _wide_expected(op: str, a: int, b: int) -> str:
    """Signed 64x64->128 multiply oracle with the sign-extension need flag."""
    product = a * b
    low = _wrap64(product)
    high = _wrap64(product >> 64)
    need = 0 if high == (low >> 63) else 1
    if op == "timesInt2#":
        return f"{op}({_wrap64(a)},{_wrap64(b)}) = ({need},{high},{low})"
    return f"{op}({_wrap64(a)},{_wrap64(b)}) = {need}"


def _is_nan_bits(bits: int, is_float: bool) -> bool:
    import math
    import struct
    if is_float:
        return math.isnan(struct.unpack(">f", struct.pack(">I", bits & 0xFFFFFFFF))[0])
    return math.isnan(struct.unpack(">d", struct.pack(">Q", bits & MASK64))[0])


def _minmax_expected(op: str, a: int, b: int, is_float: bool) -> str:
    """Math.min/max oracle over raw bits; NaN stays observation-only."""
    import math
    import struct
    if is_float:
        fa = struct.unpack(">f", struct.pack(">I", a & 0xFFFFFFFF))[0]
        fb = struct.unpack(">f", struct.pack(">I", b & 0xFFFFFFFF))[0]
    else:
        fa = struct.unpack(">d", struct.pack(">Q", a & MASK64))[0]
        fb = struct.unpack(">d", struct.pack(">Q", b & MASK64))[0]
    tag = f"{op}({_wrap64(a)},{_wrap64(b)})"
    if math.isnan(fa) or math.isnan(fb):
        return f"{tag} = NaN"
    want_min = op.startswith("min")
    if fa == 0.0 and fb == 0.0 and math.copysign(1.0, fa) != math.copysign(1.0, fb):
        winner = -0.0 if want_min else 0.0
    else:
        winner = min(fa, fb) if want_min else max(fa, fb)
    if is_float:
        # storeFloat zero-extends the 32-bit pattern into the word lane.
        bits = struct.unpack(">I", struct.pack(">f", winner))[0]
        return f"{tag} = {bits}"
    bits = struct.unpack(">q", struct.pack(">d", winner))[0]
    return f"{tag} = {bits}"


def _probe_source() -> str:
    """Emit signed/unsigned compare, overflow and min/max rows through the guarded emitters."""
    cmp = ",\n        ".join(f"{{{_j64(a)}, {_j64(b)}}}" for a, b in CMP_SIGNED_ROWS)
    chrows = ",\n        ".join(f"{{{_j64(a)}, {_j64(b)}}}" for a, b in CHAR_ROWS)
    ordv = ",\n        ".join(_j64(v) for v in ORD_VALUES)
    addsub = ",\n        ".join(f"{{{_j64(a)}, {_j64(b)}}}" for a, b in ADD_SUB_C_ROWS)
    wide = ",\n        ".join(f"{{{_j64(a)}, {_j64(b)}}}" for a, b in WIDE_MUL_ROWS)
    quot = ",\n        ".join(f"{{{_j64(a)}, {_j64(b)}}}" for a, b in QUOT_ROWS)
    dpairs = ",\n        ".join(f"{{{_j64(a)}, {_j64(b)}}}" for a, b in DPAIRS)
    fpairs = ",\n        ".join(f"{{{_j64(a)}, {_j64(b)}}}" for a, b in FPAIRS)
    return f"""package ghcjvm.compiler;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

/** w201-03 probe: guarded int/char/compare/minmax emitter edges (kept inline). */
public final class {PROBE_CLASS} {{
  private {PROBE_CLASS}() {{}}

  private static final long[][] CMP = {{
        {cmp}
  }};
  private static final long[][] CHROWS = {{
        {chrows}
  }};
  private static final long[] ORDV = {{
        {ordv}
  }};
  private static final long[][] ADDSUB = {{
        {addsub}
  }};
  private static final long[][] WIDE = {{
        {wide}
  }};
  private static final long[][] QUOT = {{
        {quot}
  }};
  private static final long[][] DPAIRS = {{
        {dpairs}
  }};
  private static final long[][] FPAIRS = {{
        {fpairs}
  }};

  private record Fam(PrimopFamilySpi spi) {{}}
  private static final List<Fam> FAMS = List.of(
      new Fam(new CompareFamily()), new Fam(new IntFamily()),
      new Fam(new CharFamily()), new Fam(new MinMaxFamily()));

  private static int verified = 0;

  private static Map<String, Primops.Emitter> emittersOf(String id) {{
    for (Fam f : FAMS) {{
      if (f.spi().id().equals(id)) {{
        return f.spi().emitters();
      }}
    }}
    throw new AssertionError("unknown family: " + id);
  }}

  private static void census() {{
    for (Fam f : FAMS) {{
      Map<String, Primops.Emitter> m = f.spi().emitters();
      List<String> names = new ArrayList<>(new TreeMap<>(m).keySet());
      System.out.println("census " + f.spi().id() + " " + m.size()
          + " " + String.join(",", names));
      System.out.println("handlers " + f.spi().id() + " " + f.spi().handlers().size()
          + " codegenOwned " + f.spi().codegenOwned().size()
          + " controlEffects " + f.spi().controlEffects().size());
    }}
  }}

  private static void specs() {{
    for (Fam f : FAMS) {{
      for (Map.Entry<String, Primops.Emitter> en : new TreeMap<>(f.spi().emitters()).entrySet()) {{
        String op = en.getKey();
        Primops.Spec spec = Primops.specOrNull(op);
        if (spec == null) {{
          System.out.println("spec " + op + " SPEC-MISSING");
        }} else {{
          System.out.println("spec " + op + " " + spec.arity() + " " + spec.results());
        }}
      }}
    }}
  }}

  private static void refuseLive(String op, Primops.Emitter e, int[] a, int[] r, String shape) {{
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.W201RefuseStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
    try {{
      ClassFile.of().build(cd, clb -> clb.withMethodBody(
          "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, (CodeBuilder cb) -> {{
            e.emit(cb, a, r);
            cb.return_();
          }}));
      System.out.println("refuse " + op + " " + shape + " ACCEPTED");
    }} catch (Throwable t) {{
      String msg = t.getMessage();
      System.out.println("refuse " + op + " " + shape + " " + t.getClass().getName()
          + (msg == null ? "" : ":" + msg));
    }}
  }}

  private static void refuseNull(String op, Primops.Emitter e, int[] a, int[] r, String shape,
      boolean nullArgs, boolean nullResults) {{
    try {{
      e.emit(null, nullArgs ? null : a, nullResults ? null : r);
      System.out.println("refuse " + op + " " + shape + " ACCEPTED");
    }} catch (Throwable t) {{
      String msg = t.getMessage();
      System.out.println("refuse " + op + " " + shape + " " + t.getClass().getName()
          + (msg == null ? "" : ":" + msg));
    }}
  }}

  private static void refusals() {{
    for (Fam f : FAMS) {{
      for (Map.Entry<String, Primops.Emitter> en : new TreeMap<>(f.spi().emitters()).entrySet()) {{
        String op = en.getKey();
        Primops.Emitter e = en.getValue();
        Primops.Spec spec = Primops.specOrNull(op);
        if (spec == null) {{
          System.out.println("refuse " + op + " SPEC-MISSING");
          continue;
        }}
        int wantArgs = spec.arity();
        int wantResults = spec.results();
        int[] goodA = new int[wantArgs];
        int[] goodR = new int[wantResults];
        for (int i = 0; i < wantArgs; i++) {{
          goodA[i] = i * 2;
        }}
        for (int i = 0; i < wantResults; i++) {{
          goodR[i] = 4 + i * 2;
        }}
        int[] shortA = new int[Math.max(0, wantArgs - 1)];
        int[] longR = new int[wantResults + 1];
        int[] empty = new int[0];
        refuseLive(op, e, shortA, goodR, "short-args");
        refuseLive(op, e, goodA, longR, "long-results");
        refuseNull(op, e, goodA, goodR, "null-cb", false, false);
        refuseNull(op, e, goodA, goodR, "null-args", true, false);
        refuseNull(op, e, goodA, goodR, "null-results", false, true);
        refuseNull(op, e, empty, empty, "null-empty", false, false);
        refuseLive(op, e, empty, goodR, "empty-args");
        refuseLive(op, e, goodA, empty, "empty-results");
        int[] negA = goodA.clone();
        negA[0] = -1;
        refuseLive(op, e, negA, goodR, "neg-arg-slot");
        int[] bigA = goodA.clone();
        bigA[0] = 0x10000;
        refuseLive(op, e, bigA, goodR, "past-limit-arg-slot");
        int[] negR = goodR.clone();
        negR[0] = -1;
        refuseLive(op, e, goodA, negR, "neg-result-slot");
        int[] bigR = goodR.clone();
        bigR[0] = 0x10000;
        refuseLive(op, e, goodA, bigR, "past-limit-result-slot");
      }}
    }}
  }}

  private static MethodHandle buildSingle(String fam, String name, int nargs) throws Throwable {{
    Primops.Emitter e = emittersOf(fam).get(name);
    if (e == null) {{
      throw new AssertionError("missing family emitter: " + fam + " " + name);
    }}
    int[] a = nargs == 1 ? new int[] {{0}} : new int[] {{0, 2}};
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.W201SingleStub");
    MethodTypeDesc mt = nargs == 1
        ? MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long)
        : MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, (CodeBuilder cb) -> {{
          e.emit(cb, a, new int[] {{nargs == 1 ? 2 : 4}});
          cb.lload(nargs == 1 ? 2 : 4);
          cb.lreturn();
        }}));
    if (!ClassFile.of().verify(bytes).isEmpty()) {{
      throw new AssertionError("verification failed: " + name);
    }}
    verified++;
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op", nargs == 1
        ? MethodType.methodType(long.class, long.class)
        : MethodType.methodType(long.class, long.class, long.class));
  }}

  private static MethodHandle buildMulti(String fam, String name, int nresults) throws Throwable {{
    Primops.Emitter e = emittersOf(fam).get(name);
    if (e == null) {{
      throw new AssertionError("missing family emitter: " + fam + " " + name);
    }}
    int[] r = new int[nresults];
    for (int i = 0; i < nresults; i++) {{
      r[i] = 4 + i * 2;
    }}
    final int[] rr = r;
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.W201MultiStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"),
        ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, (CodeBuilder cb) -> {{
          e.emit(cb, new int[] {{0, 2}}, rr);
          if (nresults == 2) {{
            cb.iconst_2();
          }} else {{
            cb.iconst_3();
          }}
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          for (int i = 0; i < rr.length; i++) {{
            cb.dup();
            if (i == 0) {{
              cb.iconst_0();
            }} else if (i == 1) {{
              cb.iconst_1();
            }} else {{
              cb.iconst_2();
            }}
            cb.lload(rr[i]);
            cb.lastore();
          }}
          cb.areturn();
        }}));
    if (!ClassFile.of().verify(bytes).isEmpty()) {{
      throw new AssertionError("verification failed: " + name);
    }}
    verified++;
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long[].class, long.class, long.class));
  }}

  private static void runSingle(String fam, String name, long a, long b) throws Throwable {{
    MethodHandle op = buildSingle(fam, name, 2);
    try {{
      long got = (long) op.invokeExact(a, b);
      System.out.println("run " + name + "(" + a + "," + b + ") = " + got);
    }} catch (ArithmeticException ex) {{
      System.out.println("run " + name + "(" + a + "," + b + ") RAISED " + ex.getMessage());
    }}
  }}

  private static void runUnary(String fam, String name, long a) throws Throwable {{
    MethodHandle op = buildSingle(fam, name, 1);
    try {{
      long got = (long) op.invokeExact(a);
      System.out.println("un " + name + "(" + a + ") = " + got);
    }} catch (ArithmeticException ex) {{
      System.out.println("un " + name + "(" + a + ") RAISED " + ex.getMessage());
    }}
  }}

  private static void runMulti(String fam, String name, int nresults, long a, long b)
      throws Throwable {{
    MethodHandle op = buildMulti(fam, name, nresults);
    String tag = nresults == 3 ? "trip " : "pair ";
    try {{
      long[] got = (long[]) op.invokeExact(a, b);
      StringBuilder sb = new StringBuilder();
      sb.append(tag).append(name).append("(").append(a).append(",").append(b).append(") = (");
      for (int i = 0; i < got.length; i++) {{
        if (i > 0) {{
          sb.append(",");
        }}
        sb.append(got[i]);
      }}
      sb.append(")");
      System.out.println(sb);
    }} catch (ArithmeticException ex) {{
      System.out.println(tag + name + "(" + a + "," + b + ") RAISED " + ex.getMessage());
    }}
  }}

  public static void main(String[] args) throws Throwable {{
    if (args.length != 0) {{
      System.err.println("usage: W201IntCompareProbe takes no arguments");
      System.exit(2);
    }}
    census();
    specs();
    refusals();
    String[] signedOps = {{"==#", "/=#", "<#", "<=#", ">#", ">=#"}};
    for (String fam : new String[] {{"int", "compare"}}) {{
      for (String op : signedOps) {{
        for (long[] row : CMP) {{
          runSingle(fam, op, row[0], row[1]);
        }}
      }}
    }}
    for (String op : new String[] {{"eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#"}}) {{
      for (long[] row : CHROWS) {{
        runSingle("char", op, row[0], row[1]);
      }}
    }}
    for (long v : ORDV) {{
      runUnary("char", "ord#", v);
    }}
    for (long[] row : ADDSUB) {{
      runMulti("int", "addIntC#", 2, row[0], row[1]);
      runMulti("int", "subIntC#", 2, row[0], row[1]);
    }}
    for (long[] row : WIDE) {{
      runMulti("int", "timesInt2#", 3, row[0], row[1]);
      runSingle("int", "mulIntMayOflo#", row[0], row[1]);
    }}
    for (long[] row : QUOT) {{
      runSingle("int", "quotInt#", row[0], row[1]);
      runSingle("int", "remInt#", row[0], row[1]);
      runMulti("int", "quotRemInt#", 2, row[0], row[1]);
    }}
    for (String op : new String[] {{"minDouble#", "maxDouble#"}}) {{
      for (long[] row : DPAIRS) {{
        runSingle("minmax", op, row[0], row[1]);
      }}
    }}
    for (String op : new String[] {{"minFloat#", "maxFloat#"}}) {{
      for (long[] row : FPAIRS) {{
        runSingle("minmax", op, row[0], row[1]);
      }}
    }}
    System.out.println("W201IntCompareProbe: every class verified, " + verified + " rows");
  }}
}}
"""


def _expected_census() -> list:
    lines = []
    for fam in ("compare", "int", "char", "minmax"):
        names = ",".join(sorted(FAMILY_OPS[fam]))
        lines.append(f"census {fam} {len(FAMILY_OPS[fam])} {names}")
        lines.append(f"handlers {fam} 0 codegenOwned 0 controlEffects 0")
    return lines


def _expected_specs() -> list:
    lines = []
    for fam in ("compare", "int", "char", "minmax"):
        for op in sorted(FAMILY_OPS[fam]):
            args, results = FAMILY_ARITY[fam][op]
            lines.append(f"spec {op} {args} {results}")
    return lines


def _null_message(fam: str, op: str) -> str:
    args, results = FAMILY_ARITY[fam][op]
    if fam == "char":
        return (f"char {op} emitter physical slot arity: saw null carrier "
                f"or slots, want ({args},{results})")
    return f"{fam} {op} emitter null slot: refusing null builder or slot array"


def _expected_refusals() -> list:
    out = []
    for fam in ("compare", "int", "char", "minmax"):
        for op in sorted(FAMILY_OPS[fam]):
            args, results = FAMILY_ARITY[fam][op]
            base = (f"refuse {op} {{shape}} java.lang.IllegalArgumentException:"
                    f"{fam} {op} emitter {{msg}}")
            out.append(base.format(
                shape="short-args",
                msg=(f"physical slot arity: saw ({args - 1},{results}), "
                     f"want ({args},{results})")))
            out.append(base.format(
                shape="long-results",
                msg=(f"physical slot arity: saw ({args},{results + 1}), "
                     f"want ({args},{results})")))
            for shape in ("null-cb", "null-args", "null-results", "null-empty"):
                out.append(
                    f"refuse {op} {shape} java.lang.IllegalArgumentException:"
                    f"{_null_message(fam, op)}")
            out.append(base.format(
                shape="empty-args",
                msg=(f"physical slot arity: saw (0,{results}), "
                     f"want ({args},{results})")))
            out.append(base.format(
                shape="empty-results",
                msg=(f"physical slot arity: saw ({args},0), "
                     f"want ({args},{results})")))
            for shape, lane, saw in (
                    ("neg-arg-slot", "arg 0", -1),
                    ("past-limit-arg-slot", "arg 0", PAST_LIMIT),
                    ("neg-result-slot", "result 0", -1),
                    ("past-limit-result-slot", "result 0", PAST_LIMIT)):
                out.append(base.format(
                    shape=shape,
                    msg=(f"slot index out of bounds: {lane} saw {saw}, "
                         f"want [0, 65535]")))
    return out


def _expected_runs() -> list:
    out = []
    for _fam in ("int", "compare"):
        for op in SIGNED_CMP_OPS:
            for a, b in CMP_SIGNED_ROWS:
                out.append("run " + _signed_cmp_expected(op, a, b))
    for op in CHAR_REL_OPS:
        for a, b in CHAR_ROWS:
            out.append("run " + _char_expected(op, a, b))
    for v in ORD_VALUES:
        out.append(f"un ord#({_wrap64(v)}) = {_wrap64(v)}")
    for a, b in ADD_SUB_C_ROWS:
        out.append("pair " + _signed_carry_expected("addIntC#", a, b))
        out.append("pair " + _signed_carry_expected("subIntC#", a, b))
    for a, b in WIDE_MUL_ROWS:
        out.append("trip " + _wide_expected("timesInt2#", a, b))
        out.append("run " + _wide_expected("mulIntMayOflo#", a, b))
    for a, b in QUOT_ROWS:
        out.append("run " + _int_div_expected("quotInt#", a, b))
        out.append("run " + _int_div_expected("remInt#", a, b))
        out.append("pair " + _int_div_expected("quotRemInt#", a, b))
    return out


def _expected_minmax_rows() -> list:
    """(op, a, b, is_float) rows in probe emission order."""
    rows = []
    for op in ("minDouble#", "maxDouble#"):
        for a, b in DPAIRS:
            rows.append((op, a, b, False))
    for op in ("minFloat#", "maxFloat#"):
        for a, b in FPAIRS:
            rows.append((op, a, b, True))
    return rows


def _expected_verified_count() -> int:
    return (2 * len(SIGNED_CMP_OPS) * len(CMP_SIGNED_ROWS)
            + len(CHAR_REL_OPS) * len(CHAR_ROWS) + len(ORD_VALUES)
            + 2 * len(ADD_SUB_C_ROWS)
            + 2 * len(WIDE_MUL_ROWS)
            + 3 * len(QUOT_ROWS)
            + 2 * len(DPAIRS) + 2 * len(FPAIRS))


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
    """None when the built compiler+RTS+test classes exist, else a skip reason."""
    if _jdk() is None:
        return "no JDK (JAVA_HOME/bin or PATH java+javac)"
    for classes in (RTS_CLASSES, COMPILER_CLASSES, TEST_CLASSES):
        if not classes.is_dir():
            return f"{classes.relative_to(ROOT)} not built here"
    return None


def _run_child(argv: list, timeout_s: int, cwd: Path | None = None) -> tuple:
    proc = subprocess.run(
        [str(a) for a in argv],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout_s,
        cwd=str(cwd or ROOT),
        stdin=subprocess.DEVNULL,
        text=True,
    )
    return proc.returncode, proc.stdout


def run_probe(extra_args: list) -> tuple:
    """Compile the inline probe once per call under tmp, run under -Xverify:all."""
    jdk = _jdk()
    assert jdk is not None
    java, javac = jdk
    with tempfile.TemporaryDirectory(prefix="w201-int-compare-probe-") as tmp:
        src = Path(tmp) / f"{PROBE_CLASS}.java"
        src.write_text(_probe_source(), encoding="utf-8")
        code, out = _run_child(
            [javac, "-Xlint:all", "-Werror", "-cp",
             os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)]),
             "-d", tmp, str(src)],
            PROBE_TIMEOUT_S,
        )
        if code != 0:
            return code, f"probe javac failed:\n{out}"
        cp = os.pathsep.join([tmp, str(COMPILER_CLASSES), str(RTS_CLASSES)])
        return _run_child(
            [java, "-Xmx1g", "-Xverify:all", "-cp", cp,
             f"ghcjvm.compiler.{PROBE_CLASS}", *extra_args],
            PROBE_TIMEOUT_S,
        )


def run_check(main: str, args: list) -> tuple:
    """Run a prebuilt compiler-test harness under -Xverify:all."""
    jdk = _jdk()
    assert jdk is not None
    cp = os.pathsep.join(
        [str(TEST_CLASSES), str(COMPILER_CLASSES), str(RTS_CLASSES)])
    return _run_child(
        [jdk[0], "-Xmx1g", "-Xverify:all", "-cp", cp, main, *args],
        CHECK_TIMEOUT_S,
    )


class IntCompareRegressionTests(unittest.TestCase):
    """Regression leg: the raw JVM refusals stay gone."""

    def test_census_pins_handlers_and_emitters(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"regression: probe failed:\n{output}")
        lines = [line for line in output.splitlines()
                 if line.startswith("census ") or line.startswith("handlers ")]
        self.assertEqual(lines, _expected_census(),
                         "regression: family census drifted (handlers/emitters):"
                         f"\n{output}")

    def test_spec_arities_match_registry(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"regression: probe failed:\n{output}")
        lines = [line for line in output.splitlines()
                 if line.startswith("spec ")]
        self.assertEqual(lines, _expected_specs(),
                         "regression: emitter arity drifted from Primops Specs:"
                         f"\n{output}")

    def test_every_malformed_shape_refuses_attributed(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"regression: probe failed:\n{output}")
        lines = [line for line in output.splitlines()
                 if line.startswith("refuse ")]
        self.assertEqual(lines, _expected_refusals(),
                         "regression: malformed slots no longer refuse attributed "
                         "(pre-fix they surfaced as ArrayIndexOutOfBoundsException, "
                         f"raw NullPointerException or silent emission):\n{output}")

    def test_null_empty_audit_probe_parity(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"regression: probe failed:\n{output}")
        lines = [line for line in output.splitlines()
                 if line.startswith("refuse ") and " null-empty " in line]
        self.assertEqual(len(lines), sum(len(v) for v in FAMILY_OPS.values()),
                         f"regression: null-empty probe missing rows:\n{output}")
        for line in lines:
            self.assertIn("java.lang.IllegalArgumentException", line,
                          f"regression: null-empty probe not fail-closed:\n{output}")
            self.assertNotIn("ACCEPTED", line,
                             f"regression: null-empty probe accepted:\n{output}")

    def test_probe_verifies_every_class(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"regression: probe failed:\n{output}")
        self.assertIn(
            f"{PROBE_CLASS}: every class verified, {_expected_verified_count()} rows",
            output, f"regression: probe verify leg missing:\n{output}")

    def test_div_zero_and_overflow_raise_before_store(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"regression: probe failed:\n{output}")
        for needle in (f"run quotInt#({LONG_MIN},-1) RAISED quotInt#: signed quotient overflow",
                       f"pair quotRemInt#({LONG_MIN},-1) RAISED quotRemInt#: signed quotient overflow",
                       "run quotInt#(7,0) RAISED / by zero",
                       f"run remInt#({LONG_MIN},-1) = 0"):
            self.assertIn(needle, output,
                          f"regression: div/overflow contract drifted ({needle}):\n{output}")

    def test_probe_refuses_arguments(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, _ = run_probe(["bogus"])
        self.assertNotEqual(code, 0,
                            "regression: the probe accepted a bogus argument")


class IntComparePositiveTests(unittest.TestCase):
    """Positive (+) leg: boundary rows agree with the independent oracles."""

    def test_signed_compare_matches_oracle_both_lanes(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"positive: probe failed:\n{output}")
        actual = [line for line in output.splitlines()
                  if re.match(r"run (==#|/=#|<#|<=#|>#|>=#)\(", line)]
        want: list = []
        for _fam in ("int", "compare"):
            for op in SIGNED_CMP_OPS:
                for a, b in CMP_SIGNED_ROWS:
                    want.append("run " + _signed_cmp_expected(op, a, b))
        self.assertEqual(actual, want,
                         "positive: signed compare drifted from the oracle, "
                         "or the int/compare lanes disagree")

    def test_char_order_matches_unsigned_oracle(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"positive: probe failed:\n{output}")
        actual = [line for line in output.splitlines()
                  if re.match(r"run (eq|ne|lt|le|gt|ge)Char#\(", line)]
        want = ["run " + _char_expected(op, a, b)
                for op in CHAR_REL_OPS for a, b in CHAR_ROWS]
        self.assertEqual(actual, want,
                         "positive: Char# order drifted from the unsigned oracle")
        ord_actual = [line for line in output.splitlines()
                      if line.startswith("un ord#(")]
        ord_want = [f"un ord#({_wrap64(v)}) = {_wrap64(v)}" for v in ORD_VALUES]
        self.assertEqual(ord_actual, ord_want,
                         "positive: ord# drifted from the identity")

    def test_overflow_and_div_match_oracles(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"positive: probe failed:\n{output}")
        actual = [line for line in output.splitlines()
                  if re.match(r"(run|pair|trip) (addIntC#|subIntC#|timesInt2#|"
                              r"mulIntMayOflo#|quotInt#|remInt#|quotRemInt#)\(", line)]
        want = [line for line in _expected_runs()
                if re.match(r"(run|pair|trip) (addIntC#|subIntC#|timesInt2#|"
                            r"mulIntMayOflo#|quotInt#|remInt#|quotRemInt#)\(", line)]
        self.assertEqual(actual, want,
                         "positive: overflow/div drifted from oracles")

    def test_minmax_matches_math_oracle(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"positive: probe failed:\n{output}")
        by_line = {}
        for line in output.splitlines():
            if re.match(r"run (min|max)(Double|Float)#\(", line):
                head = line.split(" = ")[0]
                by_line.setdefault(head, []).append(line)
        self.assertEqual(len(by_line), 2 * (len(DPAIRS) + len(FPAIRS)),
                         f"positive: minmax rows missing:\n{output}")
        for op, a, b, is_float in _expected_minmax_rows():
            head = f"run {op}({_wrap64(a)},{_wrap64(b)})"
            self.assertIn(head, by_line, f"positive: minmax row missing ({head}):\n{output}")
            (line,) = by_line[head]
            if _is_nan_bits(a, is_float) or _is_nan_bits(b, is_float):
                got = int(line.split(" = ")[1])
                self.assertTrue(_is_nan_bits(got, is_float),
                                f"positive: NaN must propagate ({line}):\n{output}")
            else:
                self.assertEqual(line, "run " + _minmax_expected(op, a, b, is_float),
                                 f"positive: minmax drifted from Math.min/max:\n{output}")

    def test_sibling_harnesses_stay_green(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        harnesses = [
            ("ghcjvm.compiler.IntegerArithmeticCheck", [],
             ("ok addIntC# verified emit/run", "ok subIntC# verified emit/run",
              "ok adjacent quotRemInt#")),
            ("ghcjvm.compiler.IntegerArithmeticCheck", ["--registered"],
             ("ok addIntC# verified emit/run and admission",
              "ok subIntC# verified emit/run and admission")),
            ("ghcjvm.compiler.IntegerWideCheck", ["--registered"],
             ("ok timesInt2# verified emit/run against BigInteger",)),
            ("ghcjvm.compiler.MinMaxCheck", ["family"],
             ("minmax checks passed: 4 verified emitters,",)),
            ("ghcjvm.compiler.MinMaxCheck", ["registered"],
             ("minmax registered/admission checks passed",)),
            ("ghcjvm.compiler.MinMaxCheck", ["refusals"],
             ("minmax refusals passed: 24 inline shape refusals,",)),
        ]
        for main, args, needles in harnesses:
            code, output = run_check(main, args)
            self.assertEqual(code, 0,
                             f"positive: {main}{args} failed:\n{output}")
            for needle in needles:
                self.assertIn(needle, output,
                              f"positive: harness leg missing ({main} {needle}):\n{output}")


class IntCompareNegativeTests(unittest.TestCase):
    """Negative (-) leg: out-of-contract shapes fail closed."""

    @staticmethod
    def _code_text(path: Path) -> str:
        """Source minus comments: prose may cite the case, code must not."""
        text = path.read_text(encoding="utf-8")
        text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
        return "\n".join(
            line.split("//", 1)[0] for line in text.splitlines())

    def test_no_test_or_benchmark_special_casing(self) -> None:
        for path in (COMPARE_FAMILY, INT_FAMILY, CHAR_FAMILY, MINMAX_FAMILY):
            text = self._code_text(path)
            for needle in ("w201", "W201", "pixel_", "nofib", "NoFib",
                           "nanoTime", "currentTimeMillis", "benchmark"):
                self.assertNotIn(needle, text,
                                 f"negative: special-casing in {path.name}")

    def test_no_raw_jvm_refusal_escapes(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"negative: probe failed:\n{output}")
        for line in output.splitlines():
            if not line.startswith("refuse "):
                continue
            self.assertIn("java.lang.IllegalArgumentException", line,
                          f"negative: raw JVM refusal escaped ({line}):\n{output}")
            self.assertNotIn("ACCEPTED", line,
                             f"negative: malformed shape accepted ({line}):\n{output}")
        self.assertNotIn("SPEC-MISSING", output,
                         f"negative: emitter missing from Primops Specs:\n{output}")

    def test_rem_must_not_raise_on_min_neg1(self) -> None:
        # Guards against over-correction: a MIN/-1 guard on remInt# would
        # refuse a natively defined 0 (the native oracle stays 0 there).
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"negative: probe failed:\n{output}")
        hits = [line for line in output.splitlines()
                if line.startswith(f"run remInt#({LONG_MIN},-1)")]
        self.assertEqual(hits, [f"run remInt#({LONG_MIN},-1) = 0"],
                         f"negative: remInt#(MIN,-1) must stay a defined 0:\n{output}")

    def test_overflow_messages_name_the_primop(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"negative: probe failed:\n{output}")
        for op in ("quotInt#", "quotRemInt#"):
            hits = [line for line in output.splitlines()
                    if line.startswith(f"run {op}(") or line.startswith(f"pair {op}(")]
            raised = [line for line in hits if "RAISED" in line]
            self.assertTrue(raised, f"negative: {op} lost its raise leg:\n{output}")
            for line in raised:
                if "/ by zero" in line:
                    continue
                self.assertIn(f"{op}: signed quotient overflow", line,
                              f"negative: {op} overflow names no primop:\n{output}")


if __name__ == "__main__":
    unittest.main()

