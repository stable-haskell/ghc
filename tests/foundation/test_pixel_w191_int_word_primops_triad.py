# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w191-01 int/word slice.

Defect (fail-closed slot guards): ``IntFamily`` registered all 30 emitters
raw, so a malformed slot shape surfaced as the JVM's own refusal instead of
an op-attributed fail-closed error, and ``WordFamily`` /
``WordArithmeticFamily`` (arity-guarded since B3) still dereferenced null
slots raw. Pre-fix probe (``W191PrefixProbe`` against pre-fix
``compiler-build-fast`` classes)::

    int +# short-args ArrayIndexOutOfBoundsException: Index 1 out of bounds ...
    int +# short-results ArrayIndexOutOfBoundsException: Index 0 out of bounds ...
    int quotRemInt# short-args ArrayIndexOutOfBoundsException: Index 1 ...
    int +# null-cb NullPointerException: ... CodeBuilder.lload ... null
    word plusWord# null-cb NullPointerException: ... null
    wordarith addWordC# null-cb NullPointerException: ... null

Fix (owned paths only): ``IntFamily.java`` gains the same ``checked`` /
``refuseArity`` discipline the word lanes carry (every one of the 30 rows,
including the 6 ``CompareFamily`` re-exports, registered with its
``Primops``-spec arity), and all three families gain a ``refuseNull``
fail-closed guard before any emission. Valid arities emit byte-identical
code; the guards fire before the ``CodeBuilder`` is touched.

Audit (no change, pinned here): Int#/Word# are full 64-bit lanes, so no
sub-word masking applies; ``chr#``/``int2Word#``/``word2Int#`` are the
pinned identity (``chr#`` does no range check, ``Primops`` codegen note);
``uncheckedIShift*``/``uncheckedShift*`` keep raw JVM masking (count &
63, matching x86-64) under the unchecked contract, so counts >= 64 wrap
rather than refuse; ``quotInt#``/``remInt#``/``quotRemInt#`` keep the w187
div-zero (``/ by zero``) and ``(MIN_VALUE, -1)`` raise-before-store
contract with ``remInt#(MIN,-1) == 0``; the unsigned ``quotWord#`` /
``remWord#`` / ``quotRemWord#`` raise ``/ by zero`` (``Long.divideUnsigned``)
before any store.

* Regression: every emitter in all three families refuses short-args,
  long-results, null-builder, null-args and null-results with
  ``IllegalArgumentException`` naming the family and the primop.
* Positive (+): shift/mask/identity/div/carry runtime grids agree with the
  independent Python oracle, and the sibling harnesses stay green.
* Negative (-): div-zero and MIN/-1 raise (never silent); malformed shapes
  never escape as raw JVM refusals; no test/benchmark special-casing ships
  in the three families; emitter census is exactly 30/53/4.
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

INT_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "IntFamily.java"
WORD_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "WordFamily.java"
WORD_ARITH_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                     / "WordArithmeticFamily.java")

BUILD = ROOT / ".build"
RTS_CLASSES = BUILD / "jvm" / "rts"
COMPILER_CLASSES = BUILD / "jvm" / "compiler"
TEST_CLASSES = BUILD / "jvm" / "compiler-test"

CHECK_TIMEOUT_S = 280
PROBE_TIMEOUT_S = 280

LONG_MIN = -(1 << 63)
LONG_MAX = (1 << 63) - 1
MASK64 = (1 << 64) - 1

PROBE_CLASS = "W191IntWordProbe"

FAMILY_PREFIX = {"int": "int", "word": "word", "wordarithmetic": "wordarithmetic"}

EXPECTED_INT_OPS = frozenset({
    "+#", "-#", "*#", "addIntC#", "subIntC#", "timesInt2#", "mulIntMayOflo#",
    "quotInt#", "remInt#", "andI#", "orI#", "xorI#", "negateInt#", "notI#",
    "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#",
    "==#", "/=#", "<#", "<=#", ">#", ">=#",
    "quotRemInt#", "int2Word#", "chr#",
    "int2Double#", "word2Double#", "int2Float#", "word2Float#",
})
EXPECTED_WORD_OPS = frozenset({
    "plusWord#", "minusWord#", "timesWord#", "quotWord#", "remWord#",
    "and#", "or#", "xor#", "not#", "uncheckedShiftL#", "uncheckedShiftRL#",
    "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#",
    "quotRemWord#",
    "popCnt8#", "popCnt16#", "popCnt32#", "popCnt#", "clz#", "ctz#",
    "byteSwap16#", "byteSwap32#", "byteSwap#",
    "bitReverse#", "bitReverse8#", "bitReverse16#", "bitReverse32#",
    "clz8#", "clz16#", "clz32#", "ctz8#", "ctz16#", "ctz32#",
    "word2Int#", "pdep#", "pext#",
    "pdep8#", "pdep16#", "pdep32#", "pext8#", "pext16#", "pext32#",
    "popCnt64#", "clz64#", "ctz64#", "byteSwap64#", "bitReverse64#",
    "pdep64#", "pext64#",
})
EXPECTED_WORD_ARITH_OPS = frozenset({
    "addWordC#", "subWordC#", "plusWord2#", "timesWord2#",
})

SHIFT_VALUES = [0, 1, -1, LONG_MIN, 0x0123456789ABCDEF]
SHIFT_COUNTS = [0, 1, 63, 64, 65, 127]
IDENTITY_VALUES = [0, 1, -1, LONG_MIN, LONG_MAX, 0x8000000000000000]
QUOT_ROWS = [
    (LONG_MIN, -1), (LONG_MIN, 1), (LONG_MAX, -1),
    (-7, 3), (7, -3), (7, 3), (LONG_MIN, LONG_MIN), (-7, -3),
    (0, -1), (0, 1), (1, 0), (LONG_MIN, 0), (7, 0),
]
WORD_DIV_ROWS = [
    (7, 3), (LONG_MAX, 3), (MASK64, 3), (MASK64, MASK64),
    (0, 1), (1, 0), (7, 0), (0, 0), (MASK64, 1),
]
CARRY_ROWS = [
    (0, 0), (LONG_MAX, 1), (MASK64, 1), (MASK64, MASK64),
    (LONG_MIN, LONG_MIN), (1, 2), (0, MASK64), (LONG_MIN, 1),
]
ADD_SUB_C_ROWS = [(LONG_MAX, 1), (-1, 1), (0, 0), (LONG_MIN, 1), (LONG_MIN, -1)]
WIDE_MUL_ROWS = [(2, 3), (LONG_MAX, 2), (-1, -1), (LONG_MIN, -1), (0, LONG_MAX)]
COMPARE_ROWS = [(-1, 1), (1, -1), (0, 0), (LONG_MIN, LONG_MAX), (LONG_MAX, LONG_MIN)]
FLOAT_CONV_VALUES = [0, 1, -1, LONG_MIN, LONG_MAX]


def _j64(value: int) -> str:
    """Render a 64-bit pattern as a compilable Java long literal (hex past int64)."""
    if value == LONG_MIN:
        return "0x8000000000000000L"
    if 0 <= value <= LONG_MAX:
        return f"{value}L"
    if LONG_MIN < value < 0:
        return f"{value}L"
    return f"0x{(value & MASK64):X}L"


def _probe_source() -> str:
    """Emit shift/identity/div/carry rows through the guarded family emitters."""
    shift = ",\n        ".join(f"{{{_j64(v)}, {_j64(c)}}}" for v in SHIFT_VALUES for c in SHIFT_COUNTS)
    ident = ",\n        ".join(_j64(v) for v in IDENTITY_VALUES)
    quot = ",\n        ".join(f"{{{_j64(a)}, {_j64(b)}}}" for a, b in QUOT_ROWS)
    wdiv = ",\n        ".join(f"{{{_j64(a)}, {_j64(b)}}}" for a, b in WORD_DIV_ROWS)
    carry = ",\n        ".join(f"{{{_j64(a)}, {_j64(b)}}}" for a, b in CARRY_ROWS)
    addsub = ",\n        ".join(f"{{{_j64(a)}, {_j64(b)}}}" for a, b in ADD_SUB_C_ROWS)
    wide = ",\n        ".join(f"{{{_j64(a)}, {_j64(b)}}}" for a, b in WIDE_MUL_ROWS)
    cmp = ",\n        ".join(f"{{{_j64(a)}, {_j64(b)}}}" for a, b in COMPARE_ROWS)
    fconv = ",\n        ".join(_j64(v) for v in FLOAT_CONV_VALUES)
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

/** w191-01 probe: guarded Int#/Word# emitter edges (scratch shape, kept inline). */
public final class {PROBE_CLASS} {{
  private {PROBE_CLASS}() {{}}

  private static final long[][] SHIFT = {{
        {shift}
  }};
  private static final long[] IDENT = {{
        {ident}
  }};
  private static final long[][] QUOT = {{
        {quot}
  }};
  private static final long[][] WDIV = {{
        {wdiv}
  }};
  private static final long[][] CARRY = {{
        {carry}
  }};
  private static final long[][] ADDSUB = {{
        {addsub}
  }};
  private static final long[][] WIDE = {{
        {wide}
  }};
  private static final long[][] CMP = {{
        {cmp}
  }};
  private static final long[] FCONV = {{
        {fconv}
  }};

  private record Fam(PrimopFamilySpi spi) {{}}
  private static final List<Fam> FAMS = List.of(
      new Fam(new IntFamily()), new Fam(new WordFamily()), new Fam(new WordArithmeticFamily()));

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
        Primops.Spec spec = Primops.specOrNull(en.getKey());
        if (spec == null) {{
          System.out.println("spec " + en.getKey() + " SPEC-MISSING");
        }} else {{
          System.out.println("spec " + en.getKey() + " " + spec.arity() + " " + spec.results());
        }}
      }}
    }}
  }}

  private static void refuseLive(String op, Primops.Emitter e, int[] a, int[] r, String shape) {{
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.W191RefuseStub");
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
        refuseLive(op, e, shortA, goodR, "short-args");
        refuseLive(op, e, goodA, longR, "long-results");
        refuseNull(op, e, goodA, goodR, "null-cb", false, false);
        refuseNull(op, e, goodA, goodR, "null-args", true, false);
        refuseNull(op, e, goodA, goodR, "null-results", false, true);
      }}
    }}
  }}

  private static MethodHandle buildSingle(String fam, String name, int nargs) throws Throwable {{
    Primops.Emitter e = emittersOf(fam).get(name);
    if (e == null) {{
      throw new AssertionError("missing family emitter: " + fam + " " + name);
    }}
    int[] a = nargs == 1 ? new int[] {{0}} : new int[] {{0, 2}};
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.W191SingleStub");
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
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.W191MultiStub");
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
      System.err.println("usage: W191IntWordProbe takes no arguments");
      System.exit(2);
    }}
    census();
    specs();
    refusals();
    String[] intShifts = {{"uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#"}};
    for (String op : intShifts) {{
      for (long[] row : SHIFT) {{
        runSingle("int", op, row[0], row[1]);
      }}
    }}
    String[] wordShifts = {{"uncheckedShiftL#", "uncheckedShiftRL#"}};
    for (String op : wordShifts) {{
      for (long[] row : SHIFT) {{
        runSingle("word", op, row[0], row[1]);
      }}
    }}
    for (long v : IDENT) {{
      runUnary("int", "int2Word#", v);
      runUnary("word", "word2Int#", v);
      runUnary("int", "chr#", v);
    }}
    for (long[] row : QUOT) {{
      runSingle("int", "quotInt#", row[0], row[1]);
      runSingle("int", "remInt#", row[0], row[1]);
      runMulti("int", "quotRemInt#", 2, row[0], row[1]);
    }}
    for (long[] row : WDIV) {{
      runSingle("word", "quotWord#", row[0], row[1]);
      runSingle("word", "remWord#", row[0], row[1]);
      runMulti("word", "quotRemWord#", 2, row[0], row[1]);
    }}
    for (long[] row : CARRY) {{
      runMulti("wordarithmetic", "addWordC#", 2, row[0], row[1]);
      runMulti("wordarithmetic", "subWordC#", 2, row[0], row[1]);
      runMulti("wordarithmetic", "plusWord2#", 2, row[0], row[1]);
      runMulti("wordarithmetic", "timesWord2#", 2, row[0], row[1]);
    }}
    for (long[] row : ADDSUB) {{
      runMulti("int", "addIntC#", 2, row[0], row[1]);
      runMulti("int", "subIntC#", 2, row[0], row[1]);
    }}
    for (long[] row : WIDE) {{
      runMulti("int", "timesInt2#", 3, row[0], row[1]);
      runSingle("int", "mulIntMayOflo#", row[0], row[1]);
    }}
    for (long[] row : CMP) {{
      runSingle("int", "==#", row[0], row[1]);
      runSingle("int", "<#", row[0], row[1]);
      runSingle("word", "eqWord#", row[0], row[1]);
      runSingle("word", "ltWord#", row[0], row[1]);
    }}
    for (long v : FCONV) {{
      runUnary("int", "int2Double#", v);
      runUnary("int", "word2Double#", v);
      runUnary("int", "int2Float#", v);
      runUnary("int", "word2Float#", v);
    }}
    System.out.println("W191IntWordProbe: every class verified, " + verified + " rows");
  }}
}}
"""


def _wrap64(value: int) -> int:
    """Two's-complement 64-bit wrap (independent of the emitters)."""
    value &= MASK64
    return value - (1 << 64) if value >= (1 << 63) else value


def _u64(value: int) -> int:
    """Unsigned 64-bit view of a signed probe row value."""
    return value & MASK64


def _shift_expected(op: str, value: int, count: int) -> str:
    """Unchecked-shift oracle: the JVM masks the count to 6 bits (JLS 15.19)."""
    mask = count & 63
    if op in ("uncheckedIShiftL#", "uncheckedShiftL#"):
        return str(_wrap64(value << mask))
    if op in ("uncheckedIShiftRA#",):
        return str(value >> mask)
    return str(_wrap64(_u64(value) >> mask))


def _trunc_quot(a: int, b: int) -> int:
    magnitude = abs(a) // abs(b)
    return -magnitude if (a < 0) != (b < 0) else magnitude


def _int_div_expected(op: str, a: int, b: int) -> str:
    """Signed quot/rem oracle with the native raise contract (w187)."""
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


def _word_div_expected(op: str, a: int, b: int) -> str:
    """Unsigned quot/rem oracle: Long.divideUnsigned raises before any store."""
    tag = f"{op}({_wrap64(a)},{_wrap64(b)})"
    if _u64(b) == 0:
        return f"{tag} RAISED / by zero"
    quotient = _u64(a) // _u64(b)
    remainder = _u64(a) - quotient * _u64(b)
    if op == "quotWord#":
        return f"{tag} = {_wrap64(quotient)}"
    if op == "remWord#":
        return f"{tag} = {_wrap64(remainder)}"
    return f"{tag} = ({_wrap64(quotient)},{_wrap64(remainder)})"


def _carry_expected(op: str, a: int, b: int) -> str:
    """Unsigned add/sub carry oracle: carry iff the truncated sum wrapped."""
    au, bu = _u64(a), _u64(b)
    if op in ("addWordC#", "plusWord2#"):
        low = _wrap64(a + b)
        carry = 1 if _u64(low) < au else 0
        if op == "addWordC#":
            return f"{op}({_wrap64(a)},{_wrap64(b)}) = ({low},{carry})"
        return f"{op}({_wrap64(a)},{_wrap64(b)}) = ({carry},{low})"
    if op == "subWordC#":
        low = _wrap64(a - b)
        borrow = 1 if au < bu else 0
        return f"{op}({_wrap64(a)},{_wrap64(b)}) = ({low},{borrow})"
    product = au * bu
    high = _wrap64(product >> 64)
    low = _wrap64(product)
    return f"{op}({_wrap64(a)},{_wrap64(b)}) = ({high},{low})"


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


def _compare_expected(op: str, a: int, b: int) -> str:
    if op == "==#":
        return f"{op}({_wrap64(a)},{_wrap64(b)}) = {1 if a == b else 0}"
    if op == "<#":
        return f"{op}({_wrap64(a)},{_wrap64(b)}) = {1 if a < b else 0}"
    if op == "eqWord#":
        return f"{op}({_wrap64(a)},{_wrap64(b)}) = {1 if _u64(a) == _u64(b) else 0}"
    return f"{op}({_wrap64(a)},{_wrap64(b)}) = {1 if _u64(a) < _u64(b) else 0}"


def _float_expected(op: str, value: int) -> str:
    """Float/double conversion oracle over raw bits (struct, no JVM)."""
    import struct
    if op == "int2Double#":
        bits = struct.unpack(">q", struct.pack(">d", float(value)))[0]
        return f"{op}({_wrap64(value)}) = {bits}"
    if op == "word2Double#":
        vu = _u64(value)
        if vu < (1 << 63):
            number = float(vu)
        else:
            half = (vu >> 1) | (vu & 1)
            number = float(_wrap64(half)) * 2.0
        bits = struct.unpack(">q", struct.pack(">d", number))[0]
        return f"{op}({_wrap64(value)}) = {bits}"
    if op == "int2Float#":
        bits = struct.unpack(">I", struct.pack(">f", float(value)))[0]
        return f"{op}({_wrap64(value)}) = {bits}"
    vu = _u64(value)
    if vu < (1 << 63):
        number = float(vu)
    else:
        half = (vu >> 1) | (vu & 1)
        number = float(_wrap64(half)) * 2.0
    bits = struct.unpack(">I", struct.pack(">f", number))[0]
    return f"{op}({_wrap64(value)}) = {bits}"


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
WORD_ARITY = {
    **{op: (2, 1) for op in (
        "plusWord#", "minusWord#", "timesWord#", "quotWord#", "remWord#",
        "and#", "or#", "xor#", "uncheckedShiftL#", "uncheckedShiftRL#",
        "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#",
        "pdep#", "pext#", "pdep8#", "pdep16#", "pdep32#", "pdep64#",
        "pext8#", "pext16#", "pext32#", "pext64#")},
    **{op: (1, 1) for op in (
        "not#", "popCnt8#", "popCnt16#", "popCnt32#", "popCnt#",
        "clz#", "ctz#", "byteSwap16#", "byteSwap32#", "byteSwap#",
        "bitReverse#", "bitReverse8#", "bitReverse16#", "bitReverse32#",
        "clz8#", "clz16#", "clz32#", "ctz8#", "ctz16#", "ctz32#",
        "word2Int#", "popCnt64#", "clz64#", "ctz64#",
        "byteSwap64#", "bitReverse64#")},
    "quotRemWord#": (2, 2),
}
WORD_ARITH_ARITY = {
    op: (2, 2) for op in ("addWordC#", "subWordC#", "plusWord2#", "timesWord2#")}

FAMILY_ARITY = {"int": INT_ARITY, "word": WORD_ARITY,
                "wordarithmetic": WORD_ARITH_ARITY}
FAMILY_OPS = {"int": EXPECTED_INT_OPS, "word": EXPECTED_WORD_OPS,
              "wordarithmetic": EXPECTED_WORD_ARITH_OPS}


def _expected_census() -> list:
    lines = []
    for fam in ("int", "word", "wordarithmetic"):
        names = ",".join(sorted(FAMILY_OPS[fam]))
        lines.append(f"census {fam} {len(FAMILY_OPS[fam])} {names}")
        lines.append(f"handlers {fam} 0 codegenOwned 0 controlEffects 0")
    return lines


def _expected_specs() -> list:
    lines = []
    for fam in ("int", "word", "wordarithmetic"):
        for op in sorted(FAMILY_OPS[fam]):
            args, results = FAMILY_ARITY[fam][op]
            lines.append(f"spec {op} {args} {results}")
    return lines


def _expected_refusals() -> list:
    out = []
    for fam in ("int", "word", "wordarithmetic"):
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
            for shape in ("null-cb", "null-args", "null-results"):
                out.append(base.format(
                    shape=shape,
                    msg="null slot: refusing null builder or slot array"))
    return out


def _expected_runs() -> list:
    out = []
    for op in ("uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#"):
        for v in SHIFT_VALUES:
            for c in SHIFT_COUNTS:
                out.append(f"run {op}({v},{c}) = {_shift_expected(op, v, c)}")
    for op in ("uncheckedShiftL#", "uncheckedShiftRL#"):
        for v in SHIFT_VALUES:
            for c in SHIFT_COUNTS:
                out.append(f"run {op}({v},{c}) = {_shift_expected(op, v, c)}")
    for v in IDENTITY_VALUES:
        out.append(f"un int2Word#({_wrap64(v)}) = {_wrap64(v)}")
        out.append(f"un word2Int#({_wrap64(v)}) = {_wrap64(v)}")
        out.append(f"un chr#({_wrap64(v)}) = {_wrap64(v)}")
    for a, b in QUOT_ROWS:
        out.append("run " + _int_div_expected("quotInt#", a, b))
        out.append("run " + _int_div_expected("remInt#", a, b))
        out.append("pair " + _int_div_expected("quotRemInt#", a, b))
    for a, b in WORD_DIV_ROWS:
        out.append("run " + _word_div_expected("quotWord#", a, b))
        out.append("run " + _word_div_expected("remWord#", a, b))
        out.append("pair " + _word_div_expected("quotRemWord#", a, b))
    for a, b in CARRY_ROWS:
        out.append("pair " + _carry_expected("addWordC#", a, b))
        out.append("pair " + _carry_expected("subWordC#", a, b))
        out.append("pair " + _carry_expected("plusWord2#", a, b))
        out.append("pair " + _carry_expected("timesWord2#", a, b))
    for a, b in ADD_SUB_C_ROWS:
        out.append("pair " + _signed_carry_expected("addIntC#", a, b))
        out.append("pair " + _signed_carry_expected("subIntC#", a, b))
    for a, b in WIDE_MUL_ROWS:
        out.append("trip " + _wide_expected("timesInt2#", a, b))
        out.append("run " + _wide_expected("mulIntMayOflo#", a, b))
    for a, b in COMPARE_ROWS:
        out.append("run " + _compare_expected("==#", a, b))
        out.append("run " + _compare_expected("<#", a, b))
        out.append("run " + _compare_expected("eqWord#", a, b))
        out.append("run " + _compare_expected("ltWord#", a, b))
    for v in FLOAT_CONV_VALUES:
        for op in ("int2Double#", "word2Double#", "int2Float#", "word2Float#"):
            out.append("un " + _float_expected(op, v))
    return out


def _expected_verified_count() -> int:
    return (3 * len(SHIFT_VALUES) * len(SHIFT_COUNTS)
            + 2 * len(SHIFT_VALUES) * len(SHIFT_COUNTS)
            + 3 * len(IDENTITY_VALUES)
            + 3 * len(QUOT_ROWS) + 3 * len(WORD_DIV_ROWS)
            + 4 * len(CARRY_ROWS) + 2 * len(ADD_SUB_C_ROWS)
            + 2 * len(WIDE_MUL_ROWS) + 4 * len(COMPARE_ROWS)
            + 4 * len(FLOAT_CONV_VALUES))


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
    with tempfile.TemporaryDirectory(prefix="w191-int-word-probe-") as tmp:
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


class IntWordRegressionTests(unittest.TestCase):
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
                         "(pre-fix they surfaced as ArrayIndexOutOfBoundsException "
                         f"or raw NullPointerException):\n{output}")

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
                       "run remWord#(7,0) RAISED / by zero",
                       "pair quotRemWord#(0,0) RAISED / by zero",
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


class IntWordPositiveTests(unittest.TestCase):
    """Positive (+) leg: boundary rows agree with the independent oracles."""

    def test_probe_matches_shift_mask_oracle(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"positive: probe failed:\n{output}")
        for op in ("uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#",
                   "uncheckedShiftL#", "uncheckedShiftRL#"):
            got = [line for line in output.splitlines()
                   if line.startswith(f"run {op}(")]
            want = [f"run {op}({v},{c}) = {_shift_expected(op, v, c)}"
                    for v in SHIFT_VALUES for c in SHIFT_COUNTS]
            self.assertEqual(got, want,
                             f"positive: {op} drifted from the mask oracle")

    def test_probe_matches_div_carry_wide_oracles(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"positive: probe failed:\n{output}")
        actual = [line for line in output.splitlines()
                  if line.startswith(("run quot", "run rem", "pair quot",
                                      "pair add", "pair sub", "pair plus",
                                      "pair times", "trip times", "run mul",
                                      "run ==#", "run <#", "run eqWord#",
                                      "run ltWord#", "un "))]
        want = [line for line in _expected_runs()
                if not line.startswith(("run unchecked",))]
        self.assertEqual(actual, want,
                         "positive: div/carry/wide/compare/conv drifted from oracles")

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
            ("ghcjvm.compiler.Word64BitOpsCheck", [],
             ("Word64BitOpsCheck: PASS", "13 refusal probes")),
            ("ghcjvm.compiler.Word64BitOpsCheck", ["--registered"],
             ("Word64BitOpsCheck: PASS", "registered")),
            ("ghcjvm.compiler.NarrowPdepPextCheck", [],
             ("NarrowPdepPextCheck: PASS",)),
            ("ghcjvm.compiler.NarrowPdepPextCheck", ["--registered"],
             ("narrow-pdep-pext registered/admission checks passed",)),
        ]
        for main, args, needles in harnesses:
            code, output = run_check(main, args)
            self.assertEqual(code, 0,
                             f"positive: {main}{args} failed:\n{output}")
            for needle in needles:
                self.assertIn(needle, output,
                              f"positive: harness leg missing ({main} {needle}):\n{output}")


class IntWordNegativeTests(unittest.TestCase):
    """Negative (-) leg: out-of-contract shapes fail closed."""

    @staticmethod
    def _code_text(path: Path) -> str:
        """Source minus comments: prose may cite the case, code must not."""
        text = path.read_text(encoding="utf-8")
        text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
        return "\n".join(
            line.split("//", 1)[0] for line in text.splitlines())

    def test_no_test_or_benchmark_special_casing(self) -> None:
        for path in (INT_FAMILY, WORD_FAMILY, WORD_ARITH_FAMILY):
            text = self._code_text(path)
            for needle in ("w191", "W191", "pixel_", "nofib", "NoFib",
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

