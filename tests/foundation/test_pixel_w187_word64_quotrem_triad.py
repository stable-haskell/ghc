# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w187-02 word64 slice.

Owned scope: ``jvm/compiler/src/ghcjvm/compiler/WordQuotRem2Family.java``,
``jvm/compiler/src/ghcjvm/compiler/WordArithmeticFamily.java``,
``jvm/compiler/src/ghcjvm/compiler/WordFamily.java`` plus this file.

Defect: every unsigned 64-bit emitter in ``wordarithmetic`` and ``word``
indexed its physical slot arrays directly, so a malformed slot shape
surfaced as the JVM's own unattributed ``ArrayIndexOutOfBoundsException``.
Only ``quotRemWord2#`` carried an op-attributed arity refusal.

Fix: both families wrap every row in the shared ``checked`` guard backed
by one outlined cold ``refuseArity`` builder (the ``SizedFamily``
discipline), so malformed slots refuse fail-closed with
``"<family> <op> emitter physical slot arity: saw (a,r), want (wa,wr)"``.
Valid arities emit byte-identical code. Runtime unsigned semantics are
unchanged and were verified exact (see below); this slice pins them:

* slot-arity: truncated/empty/wrong-count slot arrays refuse with the
  op-naming ``IllegalArgumentException`` on ``addWordC#``, ``subWordC#``,
  ``plusWord2#``, ``timesWord2#``, ``quotRemWord#``,
  ``uncheckedShiftL#``/``uncheckedShiftRL#``, ``plusWord#``,
  ``popCnt#`` and the ``Word64Ops`` shard rows (``pdep64#`` et al);
  ``quotRemWord2#`` keeps its ``wordquotrem2`` refusal.
* signedness: the carry is the UNSIGNED wrap (``addWordC#(maxBound,1)``
  carries while ``addWordC#(2^63-1,1)`` -- signed overflow -- does not);
  the borrow is ``a < b`` unsigned; ``timesWord2#`` high is
  ``unsignedMultiplyHigh`` (``(-1,-1)`` gives high ``-2``, where the
  signed ``multiplyHigh`` would give ``0``); all divides use
  ``divideUnsigned``/``remainderUnsigned``/``compareUnsigned`` -- no
  ``ldiv``/``lrem``/``lshr``/signed-``multiplyHigh`` in the owned lanes.
* width/shift boundary: narrow popcounts ignore high bits
  (``popCnt8#(0x1FF) == 8``); ``clz8#(0) == ctz8#(0) == 8``;
  ``byteSwap16#``/``bitReverse8#`` keep only the low lane;
  ``uncheckedShiftL#``/``uncheckedShiftRL#`` follow JVM masking at the
  boundary (shift ``64`` behaves as shift ``0``), matching native
  hardware masking for the in-contract ``0..63`` range exactly.
* negative runtime: zero divisors raise ``ArithmeticException``
  ``"/ by zero"`` on ``quotRemWord#``/``quotRemWord2#``;
  ``quotRemWord2#`` with ``high >= divisor`` raises
  ``ArithmeticException("quotRemWord2#: high word >= divisor")``.

* Regression: malformed slot arrays refuse with the op-attributed arity
  error (previously ``ArrayIndexOutOfBoundsException``); ``quotRemWord2#``
  keeps its arity/div-zero/high-overflow refusals.
* Positive (+): valid shapes emit and verify; unsigned carry/borrow/wide
  multiply/divide lanes agree with ``java.math.BigInteger`` over a
  deterministic 1500-vector grid plus signedness-discriminating fixed
  vectors; shift and narrow-bitop boundaries pin the exact values.
* Negative (-): wrong result counts, zero divisors, and ``high >=
  divisor`` all refuse deterministically.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

ARITH_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "WordArithmeticFamily.java")
WORD_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
               / "compiler" / "WordFamily.java")
QUOTREM2_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                   / "compiler" / "WordQuotRem2Family.java")

# Markers printed by the single W187Word64QuotRemProbe run below.
_ARITH_OPS = ("addWordC#", "subWordC#", "plusWord2#", "timesWord2#")
_WORD_BINOPS = ("quotRemWord#", "uncheckedShiftL#", "uncheckedShiftRL#",
                "plusWord#", "pdep64#")

REGRESSION_MARKERS = tuple(
    "regression arity-refusal %s (%s)" % (op, shape)
    for op in _ARITH_OPS + _WORD_BINOPS
    for shape in ("1,1", "0,0")
) + (
    "regression arity-refusal popCnt# (0,0)",
    "regression arity-refusal popCnt# (2,1)",
    "regression arity-refusal quotRemWord2# (2,2)",
)

POSITIVE_MARKERS = (
    "positive emitted class parses",
    "positive valid addWordC# emits",
    "positive valid timesWord2# emits",
    "positive valid quotRemWord# emits",
    "positive valid shiftL emits",
    "positive valid quotRemWord2# emits",
    "positive addC wrap carry",
    "positive addC signed-overflow no-carry",
    "positive subC borrow",
    "positive subC exact",
    "positive plus2 carry-out",
    "positive times2 unsigned-high",
    "positive times2 high-bit shift",
    "positive qrW small",
    "positive qrW unsigned-max",
    "positive quotW single",
    "positive remW single",
    "positive qr2 fast-path",
    "positive qr2 full-loop",
    "positive shiftL boundary 63",
    "positive shiftL boundary 64 masks",
    "positive shiftL boundary -1 masks",
    "positive shiftRL logical",
    "positive shiftRL boundary 63",
    "positive width popCnt8 ignores-high",
    "positive width popCnt64",
    "positive width clz8 zero",
    "positive width ctz8 zero",
    "positive width clz64",
    "positive width ctz64",
    "positive width byteSwap16",
    "positive width byteSwap64",
    "positive width bitReverse8",
    "positive width bitReverse64",
    "positive diff-grid-1500 clean",
)

NEGATIVE_MARKERS = tuple(
    "negative result-shape %s (%s) refused" % (op, shape)
    for op in _ARITH_OPS + ("quotRemWord#",)
    for shape in ("2,1", "2,3")
) + (
    "negative result-shape uncheckedShiftL# (2,0) refused",
    "negative result-shape uncheckedShiftL# (2,2) refused",
    "negative div-zero quotRemWord# raises",
    "negative div-zero quotRemWord2# raises",
    "negative high-overflow quotRemWord2# raises",
)

FORBIDDEN_TOKENS = (
    "benchmark",
    "nofib",
    "w187",
    "special-case",
)

HARNESS_JAVA = r"""import ghcjvm.compiler.Primops;
import ghcjvm.compiler.WordArithmeticFamily;
import ghcjvm.compiler.WordFamily;
import ghcjvm.compiler.WordQuotRem2Family;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.TypeKind;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

public final class W187Word64QuotRemProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w187-word64: " + name);
    } else {
      System.out.println("FAIL w187-word64: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static int[] slots(int n) {
    int[] s = new int[n];
    for (int i = 0; i < n; i++) {
      s[i] = i;
    }
    return s;
  }

  static String tryEmit(Primops.Emitter e, int na, int nr) {
    try {
      ClassDesc cd = ClassDesc.of("w187.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody("p", mt,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          (Consumer<CodeBuilder>) cb -> {
            e.emit(cb, slots(na), slots(nr));
            cb.return_();
          }));
      return "emitted";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  static final Map<String, Primops.Emitter> ARITH = new WordArithmeticFamily().emitters();
  static final Map<String, Primops.Emitter> WORD = new WordFamily().emitters();
  static final Map<String, Primops.Emitter> QR2 = new WordQuotRem2Family().emitters();

  static void expectRefusal(String marker, Primops.Emitter e, String op, int na, int nr) {
    String got = tryEmit(e, na, nr);
    check(got.startsWith("java.lang.IllegalArgumentException:")
        && got.contains(op) && got.contains("arity"),
        marker, "saw " + got);
  }

  static void arityLegs() {
    String[] arithOps = {"addWordC#", "subWordC#", "plusWord2#", "timesWord2#"};
    for (String op : arithOps) {
      Primops.Emitter e = ARITH.get(op);
      check(e != null, "regression emitter-registered " + op, "missing");
      expectRefusal("regression arity-refusal " + op + " (1,1)", e, op, 1, 1);
      expectRefusal("regression arity-refusal " + op + " (0,0)", e, op, 0, 0);
      expectRefusal("negative result-shape " + op + " (2,1) refused", e, op, 2, 1);
      expectRefusal("negative result-shape " + op + " (2,3) refused", e, op, 2, 3);
    }
    String[] wordBinOps =
        {"quotRemWord#", "uncheckedShiftL#", "uncheckedShiftRL#", "plusWord#", "pdep64#"};
    for (String op : wordBinOps) {
      Primops.Emitter e = WORD.get(op);
      check(e != null, "regression emitter-registered " + op, "missing");
      expectRefusal("regression arity-refusal " + op + " (1,1)", e, op, 1, 1);
      expectRefusal("regression arity-refusal " + op + " (0,0)", e, op, 0, 0);
    }
    // popCnt# is the unary (1,1) lane: its malformed shapes are empty slots
    // and a two-slot argument array.
    check(WORD.get("popCnt#") != null, "regression emitter-registered popCnt#",
        "missing");
    expectRefusal("regression arity-refusal popCnt# (0,0)", WORD.get("popCnt#"),
        "popCnt#", 0, 0);
    expectRefusal("regression arity-refusal popCnt# (2,1)", WORD.get("popCnt#"),
        "popCnt#", 2, 1);
    expectRefusal("negative result-shape quotRemWord# (2,1) refused",
        WORD.get("quotRemWord#"), "quotRemWord#", 2, 1);
    expectRefusal("negative result-shape quotRemWord# (2,3) refused",
        WORD.get("quotRemWord#"), "quotRemWord#", 2, 3);
    expectRefusal("negative result-shape uncheckedShiftL# (2,0) refused",
        WORD.get("uncheckedShiftL#"), "uncheckedShiftL#", 2, 0);
    expectRefusal("negative result-shape uncheckedShiftL# (2,2) refused",
        WORD.get("uncheckedShiftL#"), "uncheckedShiftL#", 2, 2);
    expectRefusal("regression arity-refusal quotRemWord2# (2,2)",
        QR2.get("quotRemWord2#"), "quotRemWord2#", 2, 2);
    check("emitted".equals(tryEmit(ARITH.get("addWordC#"), 2, 2)),
        "positive valid addWordC# emits", "");
    check("emitted".equals(tryEmit(ARITH.get("timesWord2#"), 2, 2)),
        "positive valid timesWord2# emits", "");
    check("emitted".equals(tryEmit(WORD.get("quotRemWord#"), 2, 2)),
        "positive valid quotRemWord# emits", "");
    check("emitted".equals(tryEmit(WORD.get("uncheckedShiftL#"), 2, 1)),
        "positive valid shiftL emits", "");
    check("emitted".equals(tryEmit(QR2.get("quotRemWord2#"), 3, 2)),
        "positive valid quotRemWord2# emits", "");
  }

  // ---------------------------------------------------------- exec legs

  static final ClassDesc CD_FN = ClassDesc.of("w187.Fn");
  static final MethodTypeDesc JJ_ARR =
      MethodTypeDesc.of(ConstantDescs.CD_long.arrayType(), ConstantDescs.CD_long,
          ConstantDescs.CD_long);
  static final MethodTypeDesc JJJ_ARR =
      MethodTypeDesc.of(ConstantDescs.CD_long.arrayType(), ConstantDescs.CD_long,
          ConstantDescs.CD_long, ConstantDescs.CD_long);
  static final MethodTypeDesc JJ_J =
      MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long,
          ConstantDescs.CD_long);
  static final MethodTypeDesc J_J =
      MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long);

  static void pairMethod(ClassBuilder clb, String name, Primops.Emitter e) {
    clb.withMethodBody(name, JJ_ARR, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        (Consumer<CodeBuilder>) cb -> {
          e.emit(cb, new int[] {0, 2}, new int[] {4, 6});
          cb.lload(4);
          cb.lload(6);
          cb.invokestatic(CD_FN, "box2", JJ_ARR);
          cb.areturn();
        });
  }

  static void singleMethod(ClassBuilder clb, String name, MethodTypeDesc desc,
      Primops.Emitter e, int[] args, int[] results) {
    clb.withMethodBody(name, desc, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        (Consumer<CodeBuilder>) cb -> {
          e.emit(cb, args, results);
          cb.lload(results[0]);
          cb.lreturn();
        });
  }

  static void unaMethod(ClassBuilder clb, String name, Primops.Emitter e) {
    singleMethod(clb, name, J_J, e, new int[] {0}, new int[] {2});
  }

  static byte[] fnBytes() {
    return ClassFile.of().build(CD_FN, clb -> {
      pairMethod(clb, "addC", ARITH.get("addWordC#"));
      pairMethod(clb, "subC", ARITH.get("subWordC#"));
      pairMethod(clb, "plus2", ARITH.get("plusWord2#"));
      pairMethod(clb, "times2", ARITH.get("timesWord2#"));
      pairMethod(clb, "qrW", WORD.get("quotRemWord#"));
      singleMethod(clb, "quotW", JJ_J, WORD.get("quotWord#"), new int[] {0, 2},
          new int[] {4});
      singleMethod(clb, "remW", JJ_J, WORD.get("remWord#"), new int[] {0, 2},
          new int[] {4});
      singleMethod(clb, "shiftL", JJ_J, WORD.get("uncheckedShiftL#"), new int[] {0, 2},
          new int[] {4});
      singleMethod(clb, "shiftRL", JJ_J, WORD.get("uncheckedShiftRL#"),
          new int[] {0, 2}, new int[] {4});
      clb.withMethodBody("qr2", JJJ_ARR, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          (Consumer<CodeBuilder>) cb -> {
            QR2.get("quotRemWord2#").emit(cb, new int[] {0, 2, 4}, new int[] {6, 8});
            cb.lload(6);
            cb.lload(8);
            cb.invokestatic(CD_FN, "box2", JJ_ARR);
            cb.areturn();
          });
      clb.withMethodBody("box2", JJ_ARR, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          (Consumer<CodeBuilder>) cb -> {
            cb.iconst_2();
            cb.newarray(TypeKind.LONG);
            cb.dup();
            cb.iconst_0();
            cb.lload(0);
            cb.lastore();
            cb.dup();
            cb.iconst_1();
            cb.lload(2);
            cb.lastore();
            cb.areturn();
          });
      unaMethod(clb, "pop8", WORD.get("popCnt8#"));
      unaMethod(clb, "pop64", WORD.get("popCnt#"));
      unaMethod(clb, "clz8", WORD.get("clz8#"));
      unaMethod(clb, "ctz8", WORD.get("ctz8#"));
      unaMethod(clb, "clz", WORD.get("clz#"));
      unaMethod(clb, "ctz", WORD.get("ctz#"));
      unaMethod(clb, "bswap16", WORD.get("byteSwap16#"));
      unaMethod(clb, "bswap", WORD.get("byteSwap#"));
      unaMethod(clb, "brev8", WORD.get("bitReverse8#"));
      unaMethod(clb, "brev", WORD.get("bitReverse#"));
    });
  }

  static final class FnLoader extends ClassLoader {
    FnLoader() {
      super(W187Word64QuotRemProbe.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass("w187.Fn", bytes, 0, bytes.length);
    }
  }

  static long[] pair(java.lang.reflect.Method m, long a, long b) throws Throwable {
    try {
      return (long[]) m.invoke(null, a, b);
    } catch (java.lang.reflect.InvocationTargetException e) {
      throw e.getCause();
    }
  }

  static long[] triple(java.lang.reflect.Method m, long a, long b, long c) throws Throwable {
    try {
      return (long[]) m.invoke(null, a, b, c);
    } catch (java.lang.reflect.InvocationTargetException e) {
      throw e.getCause();
    }
  }

  static long one(java.lang.reflect.Method m, long a) throws Throwable {
    try {
      return (Long) m.invoke(null, a);
    } catch (java.lang.reflect.InvocationTargetException e) {
      throw e.getCause();
    }
  }

  static long two(java.lang.reflect.Method m, long a, long b) throws Throwable {
    try {
      return (Long) m.invoke(null, a, b);
    } catch (java.lang.reflect.InvocationTargetException e) {
      throw e.getCause();
    }
  }

  static BigInteger toU(long v) {
    byte[] b = new byte[8];
    for (int i = 0; i < 8; i++) {
      b[i] = (byte) (v >>> (56 - 8 * i));
    }
    return new BigInteger(1, b);
  }

  static void execLegs() throws Throwable {
    byte[] bytes = fnBytes();
    ClassFile.of().parse(bytes);
    check(true, "positive emitted class parses", "");
    Class<?> cls = new FnLoader().define(bytes);
    java.lang.reflect.Method addC = cls.getMethod("addC", long.class, long.class);
    java.lang.reflect.Method subC = cls.getMethod("subC", long.class, long.class);
    java.lang.reflect.Method plus2 = cls.getMethod("plus2", long.class, long.class);
    java.lang.reflect.Method times2 = cls.getMethod("times2", long.class, long.class);
    java.lang.reflect.Method qrW = cls.getMethod("qrW", long.class, long.class);
    java.lang.reflect.Method quotW = cls.getMethod("quotW", long.class, long.class);
    java.lang.reflect.Method remW = cls.getMethod("remW", long.class, long.class);
    java.lang.reflect.Method shiftL = cls.getMethod("shiftL", long.class, long.class);
    java.lang.reflect.Method shiftRL = cls.getMethod("shiftRL", long.class, long.class);
    java.lang.reflect.Method qr2m = cls.getMethod("qr2", long.class, long.class, long.class);
    // Signedness-discriminating fixed vectors (unsigned, never signed).
    long[] r = pair(addC, -1L, 1L);
    check(r[0] == 0L && r[1] == 1L, "positive addC wrap carry", r[0] + "/" + r[1]);
    r = pair(addC, 0x7FFFFFFFFFFFFFFFL, 1L);
    check(r[0] == 0x8000000000000000L && r[1] == 0L,
        "positive addC signed-overflow no-carry", r[0] + "/" + r[1]);
    r = pair(subC, 0L, 1L);
    check(r[0] == -1L && r[1] == 1L, "positive subC borrow", r[0] + "/" + r[1]);
    r = pair(subC, 5L, 5L);
    check(r[0] == 0L && r[1] == 0L, "positive subC exact", r[0] + "/" + r[1]);
    r = pair(plus2, -1L, 1L);
    check(r[0] == 1L && r[1] == 0L, "positive plus2 carry-out", r[0] + "/" + r[1]);
    r = pair(times2, -1L, -1L);
    check(r[0] == -2L && r[1] == 1L, "positive times2 unsigned-high",
        r[0] + "/" + r[1]);
    r = pair(times2, 0x8000000000000000L, 2L);
    check(r[0] == 1L && r[1] == 0L, "positive times2 high-bit shift",
        r[0] + "/" + r[1]);
    r = pair(qrW, 7L, 2L);
    check(r[0] == 3L && r[1] == 1L, "positive qrW small", r[0] + "/" + r[1]);
    r = pair(qrW, -1L, 3L);
    check(r[0] == Long.divideUnsigned(-1L, 3L)
        && r[1] == Long.remainderUnsigned(-1L, 3L),
        "positive qrW unsigned-max", r[0] + "/" + r[1]);
    check(two(quotW, 7L, 2L) == 3L, "positive quotW single", "quot");
    check(two(remW, 7L, 2L) == 1L, "positive remW single", "rem");
    r = triple(qr2m, 0L, 7L, 2L);
    check(r[0] == 3L && r[1] == 1L, "positive qr2 fast-path", r[0] + "/" + r[1]);
    r = triple(qr2m, 1L, 0L, 2L);
    check(r[0] == 0x8000000000000000L && r[1] == 0L, "positive qr2 full-loop",
        r[0] + "/" + r[1]);
    // Shift boundaries: exact at 63, JVM masking at 64 (documented pin).
    check(two(shiftL, 1L, 63L) == 0x8000000000000000L,
        "positive shiftL boundary 63", "");
    check(two(shiftL, 0xABL, 64L) == 0xABL, "positive shiftL boundary 64 masks", "");
    check(two(shiftL, 1L, -1L) == 0x8000000000000000L,
        "positive shiftL boundary -1 masks", "-1 masks to 63");
    check(two(shiftRL, -1L, 1L) == 0x7FFFFFFFFFFFFFFFL,
        "positive shiftRL logical", "");
    check(two(shiftRL, -1L, 63L) == 1L, "positive shiftRL boundary 63", "");
    // Narrow widths ignore high bits; zero inputs count the full width.
    check(one(cls.getMethod("pop8", long.class), 0x1FFL) == 8L,
        "positive width popCnt8 ignores-high", "");
    check(one(cls.getMethod("pop64", long.class), -1L) == 64L,
        "positive width popCnt64", "pop64");
    check(one(cls.getMethod("clz8", long.class), 0L) == 8L,
        "positive width clz8 zero", "");
    check(one(cls.getMethod("ctz8", long.class), 0L) == 8L,
        "positive width ctz8 zero", "");
    check(one(cls.getMethod("bswap16", long.class), 0x1234L) == 0x3412L,
        "positive width byteSwap16", "");
    check(one(cls.getMethod("brev8", long.class), 0x12L) == 0x48L,
        "positive width bitReverse8", "");
    check(one(cls.getMethod("clz", long.class), -1L) == 0L,
        "positive width clz64", "clz");
    check(one(cls.getMethod("ctz", long.class), 0L) == 64L,
        "positive width ctz64", "ctz");
    check(one(cls.getMethod("bswap", long.class), 0x0102030405060708L)
        == 0x0807060504030201L, "positive width byteSwap64", "bswap64");
    check(one(cls.getMethod("brev", long.class), 1L) == 0x8000000000000000L,
        "positive width bitReverse64", "brev64");
    // Deterministic differential grid vs BigInteger (independent oracle).
    BigInteger mod = BigInteger.ONE.shiftLeft(64);
    long x = 0x9E3779B97F4A7C15L;
    boolean diffOk = true;
    String diffDetail = "";
    for (int i = 0; i < 1500; i++) {
      x = x * 6364136223846793005L + 1442695040888963407L;
      long hi = x;
      x = x * 6364136223846793005L + 1442695040888963407L;
      long lo = x;
      x = x * 6364136223846793005L + 1442695040888963407L;
      long d = x;
      x = x * 6364136223846793005L + 1442695040888963407L;
      long a = x;
      x = x * 6364136223846793005L + 1442695040888963407L;
      long b = x;
      BigInteger ua = toU(a);
      BigInteger ub = toU(b);
      long[] ac = pair(addC, a, b);
      BigInteger sum = ua.add(ub);
      if (ac[0] != sum.mod(mod).longValue()
          || ac[1] != (sum.compareTo(mod) >= 0 ? 1L : 0L)) {
        diffOk = false;
        diffDetail = "addC " + a + " " + b;
        break;
      }
      long[] sc = pair(subC, a, b);
      if (sc[0] != ua.subtract(ub).mod(mod).longValue()
          || sc[1] != (ua.compareTo(ub) < 0 ? 1L : 0L)) {
        diffOk = false;
        diffDetail = "subC " + a + " " + b;
        break;
      }
      long[] t2 = pair(times2, a, b);
      BigInteger prod = ua.multiply(ub);
      if (!toU(t2[0]).equals(prod.shiftRight(64))
          || !toU(t2[1]).equals(prod.mod(mod))) {
        diffOk = false;
        diffDetail = "times2 " + a + " " + b;
        break;
      }
      if (d != 0L) {
        long[] qw = pair(qrW, a, d);
        if (qw[0] != Long.divideUnsigned(a, d)
            || qw[1] != Long.remainderUnsigned(a, d)) {
          diffOk = false;
          diffDetail = "qrW " + a + " " + d;
          break;
        }
      }
      if (d != 0L && toU(hi).compareTo(toU(d)) < 0) {
        BigInteger n = toU(hi).shiftLeft(64).or(toU(lo));
        BigInteger[] qr = n.divideAndRemainder(toU(d));
        long[] g2 = triple(qr2m, hi, lo, d);
        if (!toU(g2[0]).equals(qr[0]) || !toU(g2[1]).equals(qr[1])) {
          diffOk = false;
          diffDetail = "qr2 " + hi + " " + lo + " " + d;
          break;
        }
      }
    }
    check(diffOk, "positive diff-grid-1500 clean", diffDetail);
    // Negative runtime refusals.
    try {
      pair(qrW, 7L, 0L);
      check(false, "negative div-zero quotRemWord# raises", "admitted");
    } catch (ArithmeticException e) {
      check("/ by zero".equals(e.getMessage()),
          "negative div-zero quotRemWord# raises", "" + e.getMessage());
    } catch (Throwable e) {
      check(false, "negative div-zero quotRemWord# raises", "" + e);
    }
    try {
      triple(qr2m, 0L, 1L, 0L);
      check(false, "negative div-zero quotRemWord2# raises", "admitted");
    } catch (ArithmeticException e) {
      check("/ by zero".equals(e.getMessage()),
          "negative div-zero quotRemWord2# raises", "" + e.getMessage());
    } catch (Throwable e) {
      check(false, "negative div-zero quotRemWord2# raises", "" + e);
    }
    try {
      triple(qr2m, 5L, 0L, 5L);
      check(false, "negative high-overflow quotRemWord2# raises", "admitted");
    } catch (ArithmeticException e) {
      check("quotRemWord2#: high word >= divisor".equals(e.getMessage()),
          "negative high-overflow quotRemWord2# raises", "" + e.getMessage());
    } catch (Throwable e) {
      check(false, "negative high-overflow quotRemWord2# raises", "" + e);
    }
  }

  public static void main(String[] args) throws Throwable {
    arityLegs();
    execLegs();
    System.out.println(FAILURES.isEmpty() ? "ALL OK" : FAILURES.size() + " FAILURES");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
"""


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _java() -> str:
    """Resolve the pinned Temurin JDK (JAVA_HOME first, then PATH)."""
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found is not None:
        return found
    for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
        exe = cand / "bin" / "java"
        if exe.is_file():
            return str(exe)
    raise unittest.SkipTest("no java runtime available")


_HARNESS_OUT: dict[str, str] = {}


def _harness_out() -> str:
    """Build compiler, compile the probe strict, run it; cache stdout."""
    if "out" in _HARNESS_OUT:
        return _HARNESS_OUT["out"]
    java = _java()
    javac = str(Path(java).parent / "javac")
    build_root = ROOT / ".build"
    for mod in ("rts", "compiler"):
        if not (build_root / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
    # Rebuild through the repo fast path so the probe exercises the fix.
    proc = subprocess.run(
        [sys.executable, "scripts/jvm_module_build_fast.py", "compiler"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "jvm_module_build_fast.py compiler rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w187-word64-"))
    (tmp / "W187Word64QuotRemProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W187Word64QuotRemProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g", "-cp", cp + ":" + str(classes),
         "W187Word64QuotRemProbe"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe rc=%d stdout=%s stderr=%s"
            % (proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-4000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _HARNESS_OUT["out"] = out
    return out


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite a workload, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


class Word64Files(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (ARITH_FAMILY, WORD_FAMILY, QUOTREM2_FAMILY):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_arity_guards_present_and_total(self) -> None:
        """Every row is arity-guarded with its op-attributed refusal."""
        arith = ARITH_FAMILY.read_text(encoding="utf-8")
        for op in ("addWordC#", "subWordC#", "plusWord2#", "timesWord2#"):
            self.assertIn('checked("%s", 2, 2,' % op, arith,
                          "arity guard missing: " + op)
        self.assertIn("private static IllegalArgumentException refuseArity(",
                      arith)
        self.assertIn('"wordarithmetic " + op + " emitter physical slot arity',
                      arith)
        word = WORD_FAMILY.read_text(encoding="utf-8")
        for needle in ('put(out, "quotRemWord#", 2, 2,',
                       'put(out, "uncheckedShiftL#", 2, 1,',
                       'put(out, "uncheckedShiftRL#", 2, 1,',
                       'put(out, "plusWord#", 2, 1,',
                       'put(out, "popCnt#", 1, 1,',
                       'put(out, "pdep64#", 2, 1,',
                       'put(out, "pext64#", 2, 1,'):
            self.assertIn(needle, word, "arity guard missing: " + needle)
        self.assertIn("private static IllegalArgumentException refuseArity(",
                      word)
        self.assertIn('"word " + op + " emitter physical slot arity', word)
        qr2 = QUOTREM2_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("quotRemWord2#", 3, 2,', qr2)
        self.assertIn("private static IllegalArgumentException refuseArity(",
                      qr2)

    def test_unsigned_shape(self) -> None:
        """Unsigned lanes use unsigned intrinsics; no signed div/mul."""
        arith = ARITH_FAMILY.read_text(encoding="utf-8")
        for needle in ("unsignedMultiplyHigh", "compareUnsigned"):
            self.assertIn(needle, arith, "unsigned shape missing: " + needle)
        for needle in (".ldiv()", ".lrem()", ".lshr(", '"multiplyHigh"'):
            self.assertNotIn(needle, arith,
                             "signed lane in unsigned family: " + needle)
        word = WORD_FAMILY.read_text(encoding="utf-8")
        for needle in ("divideUnsigned", "remainderUnsigned", "unsignedCompare"):
            self.assertIn(needle, word, "unsigned shape missing: " + needle)
        for needle in (".ldiv()", ".lrem()", '"multiplyHigh"'):
            self.assertNotIn(needle, word,
                             "signed lane in unsigned family: " + needle)
        qr2 = QUOTREM2_FAMILY.read_text(encoding="utf-8")
        for needle in ("divideUnsigned", "compareUnsigned",
                       "quotRemWord2#: high word >= divisor"):
            self.assertIn(needle, qr2, "unsigned shape missing: " + needle)
        for needle in (".ldiv()", ".lrem()", '"multiplyHigh"'):
            self.assertNotIn(needle, qr2,
                             "signed lane in unsigned family: " + needle)

    def test_no_benchmark_special_casing(self) -> None:
        for path in (ARITH_FAMILY, WORD_FAMILY, QUOTREM2_FAMILY):
            code = _code_without_comments(path).lower()
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))


class Word64Regression(unittest.TestCase):
    def test_malformed_slots_refuse_with_arity(self) -> None:
        out = _harness_out()
        for marker in REGRESSION_MARKERS:
            self.assertIn("ok w187-word64: " + marker, out,
                          "regression leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)


class Word64Positive(unittest.TestCase):
    def test_valid_shapes_emit_and_run(self) -> None:
        out = _harness_out()
        for marker in POSITIVE_MARKERS:
            self.assertIn("ok w187-word64: " + marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)
        self.assertNotIn("FAIL ", out)


class Word64Negative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _harness_out()
        for marker in NEGATIVE_MARKERS:
            self.assertIn("ok w187-word64: " + marker, out,
                          "negative leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()


