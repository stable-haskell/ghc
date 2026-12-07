# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel float/double math slice (w186-06).

``NativeMathFamily`` served all 34 math lanes with a single-argument
``lane``/``lane2`` helper that refused malformed slot arrays naming the
``NativeMath`` facade method instead of the primop. For 33 lanes the two
differ only by the ``#`` suffix, but ``**##`` binds the ``powerDouble``
facade, so a malformed ``**##`` call (e.g. one arg slot instead of two)
refused as ``nativemath powerDouble emitter physical slot arity ...``,
misattributing the call site. The fix threads the primop name through
``lane``/``lane2`` so every refusal names the exact primop (``**##``),
while valid arities emit byte-identical code (one ``invokestatic`` edge).

* Regression: the exact failing-first reproducer - truncated/overwide
  slot arrays for ``**##`` (and every other lane) refuse with
  ``IllegalArgumentException`` naming the exact primop and the arity
  (before the fix the ``**##`` message named ``powerDouble``).
* Positive (+): valid slot shapes emit without refusal and verify; the
  math lanes emit exactly one ``NativeMath`` edge with the frozen
  ``(J)J``/``(JJ)J`` descriptor; float/double arithmetic, fused
  multiply-add (single rounding), comparisons
  (NaN false except ``ne``/``/=``), negation/``fabs`` (NaN payload and
  ``-0.0`` preserving), bit casts (identity), widening/narrowing
  conversions, truncating conversions and ``sqrt`` run bit-exact over
  ``-0.0``/subnormal/infinity/NaN edges; float lanes stay zero-extended
  and decode ``Word#`` lanes stay zero-extended; the repo emit/run legs
  for the touched rows stay green.
* Negative (-): corrupt slot shapes refuse fail-closed for every lane,
  and the unbound ``NativeMath`` seam refuses with ``REFUSED`` (no
  silent ``Math`` fallback).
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

FLOAT_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "FloatFamily.java")
DOUBLE_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                 / "compiler" / "DoubleFamily.java")
MATH_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
               / "compiler" / "NativeMathFamily.java")

# op -> (physical arg slots, physical result slots), per the Primops Spec
# shapes (State# is zero-width and elided from both arrays).
FLOAT_ROWS = {
    "plusFloat#": (2, 1),
    "minusFloat#": (2, 1),
    "timesFloat#": (2, 1),
    "divideFloat#": (2, 1),
    "fmaddFloat#": (3, 1),
    "fmsubFloat#": (3, 1),
    "fnmaddFloat#": (3, 1),
    "fnmsubFloat#": (3, 1),
    "eqFloat#": (2, 1),
    "neFloat#": (2, 1),
    "ltFloat#": (2, 1),
    "leFloat#": (2, 1),
    "gtFloat#": (2, 1),
    "geFloat#": (2, 1),
    "negateFloat#": (1, 1),
    "fabsFloat#": (1, 1),
    "castFloatToWord32#": (1, 1),
    "castWord32ToFloat#": (1, 1),
    "sqrtFloat#": (1, 1),
    "float2Int#": (1, 1),
    "float2Double#": (1, 1),
    "decodeFloat_Int#": (1, 2),
}

DOUBLE_ROWS = {
    "+##": (2, 1),
    "-##": (2, 1),
    "*##": (2, 1),
    "/##": (2, 1),
    "fmaddDouble#": (3, 1),
    "fmsubDouble#": (3, 1),
    "fnmaddDouble#": (3, 1),
    "fnmsubDouble#": (3, 1),
    "==##": (2, 1),
    "/=##": (2, 1),
    "<##": (2, 1),
    "<=##": (2, 1),
    ">##": (2, 1),
    ">=##": (2, 1),
    "negateDouble#": (1, 1),
    "double2Int#": (1, 1),
    "sqrtDouble#": (1, 1),
    "fabsDouble#": (1, 1),
    "castDoubleToWord64#": (1, 1),
    "castWord64ToDouble#": (1, 1),
    "double2Float#": (1, 1),
    "decodeDouble_2Int#": (1, 4),
    "decodeDouble_Int64#": (1, 2),
}

MATH_ROWS = {
    "expDouble#": (1, 1),
    "expm1Double#": (1, 1),
    "logDouble#": (1, 1),
    "log1pDouble#": (1, 1),
    "sinDouble#": (1, 1),
    "cosDouble#": (1, 1),
    "tanDouble#": (1, 1),
    "asinDouble#": (1, 1),
    "acosDouble#": (1, 1),
    "atanDouble#": (1, 1),
    "sinhDouble#": (1, 1),
    "coshDouble#": (1, 1),
    "tanhDouble#": (1, 1),
    "asinhDouble#": (1, 1),
    "acoshDouble#": (1, 1),
    "atanhDouble#": (1, 1),
    "**##": (2, 1),
    "expFloat#": (1, 1),
    "expm1Float#": (1, 1),
    "logFloat#": (1, 1),
    "log1pFloat#": (1, 1),
    "sinFloat#": (1, 1),
    "cosFloat#": (1, 1),
    "tanFloat#": (1, 1),
    "asinFloat#": (1, 1),
    "acosFloat#": (1, 1),
    "atanFloat#": (1, 1),
    "sinhFloat#": (1, 1),
    "coshFloat#": (1, 1),
    "tanhFloat#": (1, 1),
    "asinhFloat#": (1, 1),
    "acoshFloat#": (1, 1),
    "atanhFloat#": (1, 1),
    "powerFloat#": (2, 1),
}

# op -> NativeMath facade method (the frozen libm seam edge).
MATH_METHODS = {
    "expDouble#": "expDouble",
    "expm1Double#": "expm1Double",
    "logDouble#": "logDouble",
    "log1pDouble#": "log1pDouble",
    "sinDouble#": "sinDouble",
    "cosDouble#": "cosDouble",
    "tanDouble#": "tanDouble",
    "asinDouble#": "asinDouble",
    "acosDouble#": "acosDouble",
    "atanDouble#": "atanDouble",
    "sinhDouble#": "sinhDouble",
    "coshDouble#": "coshDouble",
    "tanhDouble#": "tanhDouble",
    "asinhDouble#": "asinhDouble",
    "acoshDouble#": "acoshDouble",
    "atanhDouble#": "atanhDouble",
    "**##": "powerDouble",
    "expFloat#": "expFloat",
    "expm1Float#": "expm1Float",
    "logFloat#": "logFloat",
    "log1pFloat#": "log1pFloat",
    "sinFloat#": "sinFloat",
    "cosFloat#": "cosFloat",
    "tanFloat#": "tanFloat",
    "asinFloat#": "asinFloat",
    "acosFloat#": "acosFloat",
    "atanFloat#": "atanFloat",
    "sinhFloat#": "sinhFloat",
    "coshFloat#": "coshFloat",
    "tanhFloat#": "tanhFloat",
    "asinhFloat#": "asinhFloat",
    "acoshFloat#": "acoshFloat",
    "atanhFloat#": "atanhFloat",
    "powerFloat#": "powerFloat",
}

ALL_ROWS: dict[str, tuple[str, int, int]] = {}
for _op, (_a, _r) in FLOAT_ROWS.items():
    ALL_ROWS[_op] = ("float", _a, _r)
for _op, (_a, _r) in DOUBLE_ROWS.items():
    ALL_ROWS[_op] = ("double", _a, _r)
for _op, (_a, _r) in MATH_ROWS.items():
    ALL_ROWS[_op] = ("nativemath", _a, _r)

HARNESS_JAVA = r"""
import ghcjvm.compiler.DoubleFamily;
import ghcjvm.compiler.FloatFamily;
import ghcjvm.compiler.NativeMathFamily;
import ghcjvm.compiler.Primops;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Instruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

public final class W186FloatMathProbe {
  static final List<String> FAILURES = new ArrayList<>();
  static final Map<String, MethodHandle> STUBS = new LinkedHashMap<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w186-float-math: " + name);
    } else {
      System.out.println("FAIL w186-float-math: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static Map<String, Primops.Emitter> emitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.putAll(new FloatFamily().emitters());
    out.putAll(new DoubleFamily().emitters());
    out.putAll(new NativeMathFamily().emitters());
    return out;
  }

  static int[] slots(int base, int n) {
    int[] s = new int[n];
    for (int i = 0; i < n; i++) {
      s[i] = base + i * 2;
    }
    return s;
  }

  static MethodHandle stub(String op, Primops.Emitter e, int nargs, int nres) throws Exception {
    String key = op + "/" + nargs + "/" + nres;
    if (STUBS.containsKey(key)) {
      return STUBS.get(key);
    }
    ClassDesc owner = ClassDesc.of("W186Stub" + Math.abs(key.hashCode()));
    ClassDesc word = ConstantDescs.CD_long;
    ClassDesc arr = word.arrayType();
    MethodTypeDesc type;
    if (nargs == 1) {
      type = MethodTypeDesc.of(arr, word);
    } else if (nargs == 2) {
      type = MethodTypeDesc.of(arr, word, word);
    } else {
      type = MethodTypeDesc.of(arr, word, word, word);
    }
    int[] argSlots = slots(9, nargs);
    int[] resSlots = slots(29, nres);
    byte[] bytes = ClassFile.of().build(owner, cl -> cl.withMethodBody("run", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, (CodeBuilder cb) -> {
          for (int i = 0; i < nargs; i++) {
            cb.lload(i * 2);
            cb.lstore(argSlots[i]);
          }
          e.emit(cb, argSlots.clone(), resSlots.clone());
          cb.bipush(nres);
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          for (int i = 0; i < nres; i++) {
            cb.dup();
            cb.bipush(i);
            cb.lload(resSlots[i]);
            cb.lastore();
          }
          cb.areturn();
        }));
    check(ClassFile.of().verify(bytes).isEmpty(), "positive emit verifies " + op, "verifier");
    Class<?>[] ptypes = new Class<?>[nargs];
    for (int i = 0; i < nargs; i++) {
      ptypes[i] = long.class;
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    MethodHandle h = lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(long[].class, ptypes));
    STUBS.put(key, h);
    return h;
  }

  static final long[] FEDGES = {0x00000000L, 0x80000000L, 0x3F800000L, 0xBF800000L,
      0x00000001L, 0x007FFFFFL, 0x00800000L, 0x7F7FFFFFL, 0x7F800000L, 0xFF800000L,
      0x7FC00000L, 0x7FC12345L, 0xFFC12345L, 0xFFFFFFFFL, 0x3DCCCCCDL, 0xC0400000L};
  static final long[] DEDGES = {0x0000000000000000L, 0x8000000000000000L,
      0x3FF0000000000000L, 0xBFF0000000000000L, 0x0000000000000001L, 0x000FFFFFFFFFFFFFL,
      0x0010000000000000L, 0x7FEFFFFFFFFFFFFFL, 0x7FF0000000000000L, 0xFFF0000000000000L,
      0x7FF8000000000000L, 0x7FF8123456789ABCL, 0xFFF8123456789ABCL, 0xFFFFFFFFFFFFFFFFL,
      0x3FB999999999999AL, 0xC014000000000000L};

  static long fbits(float f) {
    return Float.floatToRawIntBits(f) & 0xFFFFFFFFL;
  }

  static void floatArith(Map<String, Primops.Emitter> emitters) throws Throwable {
    String[] ops = {"plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#"};
    for (String op : ops) {
      MethodHandle h = stub(op, emitters.get(op), 2, 1);
      for (long x : FEDGES) {
        for (long y : FEDGES) {
          float fx = Float.intBitsToFloat((int) x);
          float fy = Float.intBitsToFloat((int) y);
          float want = switch (op) {
            case "plusFloat#" -> fx + fy;
            case "minusFloat#" -> fx - fy;
            case "timesFloat#" -> fx * fy;
            default -> fx / fy;
          };
          long got = ((long[]) h.invokeExact(x, y))[0];
          check((got & 0xFFFFFFFF00000000L) == 0, "positive float-lane-width zero-extends",
              op + " high bits set: " + Long.toHexString(got));
          boolean bothNaN = Float.isNaN(want) && Float.isNaN(Float.intBitsToFloat((int) got));
          check(bothNaN || got == fbits(want),
              "positive float-arith exact", op + " " + Long.toHexString(x)
              + " want=" + Long.toHexString(fbits(want)) + " got=" + Long.toHexString(got));
        }
      }
    }
    System.out.println("ok w186-float-math: positive float-arith exact");
  }

  static void doubleArith(Map<String, Primops.Emitter> emitters) throws Throwable {
    String[] ops = {"+##", "-##", "*##", "/##"};
    for (String op : ops) {
      MethodHandle h = stub(op, emitters.get(op), 2, 1);
      for (long x : DEDGES) {
        for (long y : DEDGES) {
          double dx = Double.longBitsToDouble(x);
          double dy = Double.longBitsToDouble(y);
          double want = switch (op) {
            case "+##" -> dx + dy;
            case "-##" -> dx - dy;
            case "*##" -> dx * dy;
            default -> dx / dy;
          };
          long got = ((long[]) h.invokeExact(x, y))[0];
          boolean bothNaN = Double.isNaN(want) && Double.isNaN(Double.longBitsToDouble(got));
          check(bothNaN || got == Double.doubleToRawLongBits(want),
              "positive double-arith exact", op + " " + Long.toHexString(x)
              + " want=" + Long.toHexString(Double.doubleToRawLongBits(want))
              + " got=" + Long.toHexString(got));
        }
      }
    }
    System.out.println("ok w186-float-math: positive double-arith exact");
  }

  static void compares(Map<String, Primops.Emitter> emitters) throws Throwable {
    String[] fops = {"eqFloat#", "neFloat#", "ltFloat#", "leFloat#", "gtFloat#", "geFloat#"};
    for (String op : fops) {
      MethodHandle h = stub(op, emitters.get(op), 2, 1);
      for (long x : FEDGES) {
        for (long y : FEDGES) {
          float fx = Float.intBitsToFloat((int) x);
          float fy = Float.intBitsToFloat((int) y);
          boolean want = switch (op) {
            case "eqFloat#" -> fx == fy;
            case "neFloat#" -> fx != fy;
            case "ltFloat#" -> fx < fy;
            case "leFloat#" -> fx <= fy;
            case "gtFloat#" -> fx > fy;
            default -> fx >= fy;
          };
          long got = ((long[]) h.invokeExact(x, y))[0];
          check(got == (want ? 1L : 0L),
              "positive float-compare nan-exact", op + " " + Long.toHexString(x));
        }
      }
    }
    System.out.println("ok w186-float-math: positive float-compare nan-exact");
    String[] dops = {"==##", "/=##", "<##", "<=##", ">##", ">=##"};
    for (String op : dops) {
      MethodHandle h = stub(op, emitters.get(op), 2, 1);
      for (long x : DEDGES) {
        for (long y : DEDGES) {
          double dx = Double.longBitsToDouble(x);
          double dy = Double.longBitsToDouble(y);
          boolean want = switch (op) {
            case "==##" -> dx == dy;
            case "/=##" -> dx != dy;
            case "<##" -> dx < dy;
            case "<=##" -> dx <= dy;
            case ">##" -> dx > dy;
            default -> dx >= dy;
          };
          long got = ((long[]) h.invokeExact(x, y))[0];
          check(got == (want ? 1L : 0L),
              "positive double-compare nan-exact", op + " " + Long.toHexString(x));
        }
      }
    }
    System.out.println("ok w186-float-math: positive double-compare nan-exact");
  }

  static void fmaEdges(Map<String, Primops.Emitter> emitters) throws Throwable {
    // (op, x, y, z, expected, nan): single-rounding fused expectations.
    record Fma(String op, long x, long y, long z, long want, boolean nan) {}
    List<Fma> probes = List.of(
        new Fma("fmaddFloat#", 0x40000000L, 0x40400000L, 0x40800000L, 0x41200000L, false),
        new Fma("fmaddFloat#", 0x3f800001L, 0x3f7ffffeL, 0xbf800000L, 0xa8800000L, false),
        new Fma("fmaddFloat#", 0x0L, 0x3f800000L, 0x80000000L, 0x0L, false),
        new Fma("fmaddFloat#", 0x80000000L, 0x3f800000L, 0x80000000L, 0x80000000L, false),
        new Fma("fmaddFloat#", 0x7fc12345L, 0x3f800000L, 0x0L, 0L, true),
        new Fma("fmsubFloat#", 0x40000000L, 0x40400000L, 0x40800000L, 0x40000000L, false),
        new Fma("fmsubFloat#", 0x3f800001L, 0x3f7ffffeL, 0x3f800000L, 0xa8800000L, false),
        new Fma("fmsubFloat#", 0x7fc12345L, 0x3f800000L, 0x80000000L, 0L, true),
        new Fma("fnmaddFloat#", 0x40000000L, 0x40400000L, 0x40800000L, 0xc0000000L, false),
        new Fma("fnmaddFloat#", 0x3f800001L, 0x3f7ffffeL, 0x3f800000L, 0x28800000L, false),
        new Fma("fnmsubFloat#", 0x40000000L, 0x40400000L, 0x40800000L, 0xc1200000L, false),
        new Fma("fnmsubFloat#", 0x3f800001L, 0x3f7ffffeL, 0xbf800000L, 0x28800000L, false),
        new Fma("fmaddDouble#", 0x4000000000000000L, 0x4008000000000000L,
            0x4010000000000000L, 0x4024000000000000L, false),
        new Fma("fmaddDouble#", 0x3ff0000000000001L, 0x3feffffffffffffeL,
            0xbff0000000000000L, 0xb970000000000000L, false),
        new Fma("fmaddDouble#", 0x0L, 0x3ff0000000000000L,
            0x8000000000000000L, 0x0L, false),
        new Fma("fmaddDouble#", 0x7ff8123456789abcL, 0x3ff0000000000000L, 0x0L, 0L, true),
        new Fma("fmsubDouble#", 0x4000000000000000L, 0x4008000000000000L,
            0x4010000000000000L, 0x4000000000000000L, false),
        new Fma("fmsubDouble#", 0x3ff0000000000001L, 0x3feffffffffffffeL,
            0x3ff0000000000000L, 0xb970000000000000L, false),
        new Fma("fnmaddDouble#", 0x4000000000000000L, 0x4008000000000000L,
            0x4010000000000000L, 0xc000000000000000L, false),
        new Fma("fnmaddDouble#", 0x3ff0000000000001L, 0x3feffffffffffffeL,
            0x3ff0000000000000L, 0x3970000000000000L, false),
        new Fma("fnmsubDouble#", 0x4000000000000000L, 0x4008000000000000L,
            0x4010000000000000L, 0xc024000000000000L, false),
        new Fma("fnmsubDouble#", 0x3ff0000000000001L, 0x3feffffffffffffeL,
            0xbff0000000000000L, 0x3970000000000000L, false));
    for (Fma p : probes) {
      long got = ((long[]) stub(p.op(), emitters.get(p.op()), 3, 1)
          .invokeExact(p.x(), p.y(), p.z()))[0];
      if (p.op().endsWith("Float#")) {
        check((got & 0xFFFFFFFF00000000L) == 0, "positive float-lane-width zero-extends",
            p.op() + " " + Long.toHexString(got));
      }
      if (p.nan()) {
        boolean isNaN = p.op().endsWith("Float#")
            ? Float.isNaN(Float.intBitsToFloat((int) got))
            : Double.isNaN(Double.longBitsToDouble(got));
        check(isNaN, "positive fma exact", p.op() + " expected NaN");
      } else {
        check(got == p.want(), "positive fma exact",
            p.op() + " want=" + Long.toHexString(p.want()) + " got=" + Long.toHexString(got));
      }
    }
    System.out.println("ok w186-float-math: positive fma exact");
  }

  static void negateFabsCasts(Map<String, Primops.Emitter> emitters) throws Throwable {
    for (long x : FEDGES) {
      long neg = ((long[]) stub("negateFloat#", emitters.get("negateFloat#"), 1, 1)
          .invokeExact(x))[0];
      check(neg == (x ^ 0x80000000L), "positive negate-fabs payload-exact",
          "negateFloat# " + Long.toHexString(x));
      long abs = ((long[]) stub("fabsFloat#", emitters.get("fabsFloat#"), 1, 1)
          .invokeExact(x))[0];
      check(abs == (x & 0x7FFFFFFFL), "positive negate-fabs payload-exact",
          "fabsFloat# " + Long.toHexString(x));
      check((neg & 0xFFFFFFFF00000000L) == 0 && (abs & 0xFFFFFFFF00000000L) == 0,
          "positive float-lane-width zero-extends", "neg/abs " + Long.toHexString(x));
      long to = ((long[]) stub("castFloatToWord32#", emitters.get("castFloatToWord32#"), 1, 1)
          .invokeExact(x))[0];
      long back = ((long[]) stub("castWord32ToFloat#", emitters.get("castWord32ToFloat#"), 1, 1)
          .invokeExact(x))[0];
      check(to == x && back == x, "positive casts identity",
          "float " + Long.toHexString(x));
    }
    System.out.println("ok w186-float-math: positive negate-fabs payload-exact");
    for (long x : DEDGES) {
      long neg = ((long[]) stub("negateDouble#", emitters.get("negateDouble#"), 1, 1)
          .invokeExact(x))[0];
      check(neg == (x ^ 0x8000000000000000L), "positive negate-fabs payload-exact",
          "negateDouble# " + Long.toHexString(x));
      long abs = ((long[]) stub("fabsDouble#", emitters.get("fabsDouble#"), 1, 1)
          .invokeExact(x))[0];
      check(abs == (x & 0x7FFFFFFFFFFFFFFFL), "positive negate-fabs payload-exact",
          "fabsDouble# " + Long.toHexString(x));
      long to = ((long[]) stub("castDoubleToWord64#", emitters.get("castDoubleToWord64#"), 1, 1)
          .invokeExact(x))[0];
      long back = ((long[]) stub("castWord64ToDouble#", emitters.get("castWord64ToDouble#"), 1, 1)
          .invokeExact(x))[0];
      check(to == x && back == x, "positive casts identity",
          "double " + Long.toHexString(x));
    }
    System.out.println("ok w186-float-math: positive casts identity");
  }

  static void conversions(Map<String, Primops.Emitter> emitters) throws Throwable {
    for (long x : FEDGES) {
      float fx = Float.intBitsToFloat((int) x);
      long got = ((long[]) stub("float2Double#", emitters.get("float2Double#"), 1, 1)
          .invokeExact(x))[0];
      if (Float.isNaN(fx)) {
        check(Double.isNaN(Double.longBitsToDouble(got)), "positive widening nan",
            Long.toHexString(x));
      } else {
        check(got == Double.doubleToRawLongBits((double) fx), "positive widening exact",
            Long.toHexString(x) + " got=" + Long.toHexString(got));
      }
      long i = ((long[]) stub("float2Int#", emitters.get("float2Int#"), 1, 1)
          .invokeExact(x))[0];
      check(i == (long) fx, "positive int-conv truncation", "float " + Long.toHexString(x));
    }
    System.out.println("ok w186-float-math: positive widening exact");
    for (long x : DEDGES) {
      double dx = Double.longBitsToDouble(x);
      long got = ((long[]) stub("double2Float#", emitters.get("double2Float#"), 1, 1)
          .invokeExact(x))[0];
      if (Double.isNaN(dx)) {
        check(Float.isNaN(Float.intBitsToFloat((int) got)), "positive narrowing nan",
            Long.toHexString(x));
      } else {
        check(got == fbits((float) dx), "positive narrowing exact",
            Long.toHexString(x) + " got=" + Long.toHexString(got));
      }
      check((got & 0xFFFFFFFF00000000L) == 0, "positive float-lane-width zero-extends",
          "double2Float# " + Long.toHexString(x));
      long i = ((long[]) stub("double2Int#", emitters.get("double2Int#"), 1, 1)
          .invokeExact(x))[0];
      check(i == (long) dx, "positive int-conv truncation", "double " + Long.toHexString(x));
    }
    System.out.println("ok w186-float-math: positive narrowing exact");
    System.out.println("ok w186-float-math: positive int-conv truncation");
  }

  static void sqrtEdges(Map<String, Primops.Emitter> emitters) throws Throwable {
    long negZeroF = ((long[]) stub("sqrtFloat#", emitters.get("sqrtFloat#"), 1, 1)
        .invokeExact(0x80000000L))[0];
    check(negZeroF == 0x80000000L, "positive sqrt signed-zero", Long.toHexString(negZeroF));
    long negZeroD = ((long[]) stub("sqrtDouble#", emitters.get("sqrtDouble#"), 1, 1)
        .invokeExact(0x8000000000000000L))[0];
    check(negZeroD == 0x8000000000000000L, "positive sqrt signed-zero",
        Long.toHexString(negZeroD));
    long nanF = ((long[]) stub("sqrtFloat#", emitters.get("sqrtFloat#"), 1, 1)
        .invokeExact(0xBF800000L))[0];
    check(Float.isNaN(Float.intBitsToFloat((int) nanF)), "positive sqrt negative-is-nan",
        Long.toHexString(nanF));
    long nanD = ((long[]) stub("sqrtDouble#", emitters.get("sqrtDouble#"), 1, 1)
        .invokeExact(0xBFF0000000000000L))[0];
    check(Double.isNaN(Double.longBitsToDouble(nanD)), "positive sqrt negative-is-nan",
        Long.toHexString(nanD));
    long oneF = ((long[]) stub("sqrtFloat#", emitters.get("sqrtFloat#"), 1, 1)
        .invokeExact(0x40800000L))[0];
    check(oneF == 0x40000000L, "positive sqrt exact", Long.toHexString(oneF));
    long oneD = ((long[]) stub("sqrtDouble#", emitters.get("sqrtDouble#"), 1, 1)
        .invokeExact(0x4010000000000000L))[0];
    check(oneD == 0x4000000000000000L, "positive sqrt exact", Long.toHexString(oneD));
  }

  static void decodeEdges(Map<String, Primops.Emitter> emitters) throws Throwable {
    long[] z2pos = (long[]) stub("decodeDouble_2Int#", emitters.get("decodeDouble_2Int#"), 1, 4)
        .invokeExact(0x0000000000000000L);
    long[] z2neg = (long[]) stub("decodeDouble_2Int#", emitters.get("decodeDouble_2Int#"), 1, 4)
        .invokeExact(0x8000000000000000L);
    check(java.util.Arrays.equals(z2pos, new long[]{1L, 0L, 0L, 0L}),
        "positive decode zero-sign", java.util.Arrays.toString(z2pos));
    check(java.util.Arrays.equals(z2neg, new long[]{-1L, 0L, 0L, 0L}),
        "positive decode zero-sign", java.util.Arrays.toString(z2neg));
    long[] z64neg = (long[]) stub("decodeDouble_Int64#", emitters.get("decodeDouble_Int64#"), 1, 2)
        .invokeExact(0x8000000000000000L);
    check(java.util.Arrays.equals(z64neg, new long[]{0L, 0L}),
        "positive decode zero-sign", java.util.Arrays.toString(z64neg));
    long[] zfneg = (long[]) stub("decodeFloat_Int#", emitters.get("decodeFloat_Int#"), 1, 2)
        .invokeExact(0x80000000L);
    check(java.util.Arrays.equals(zfneg, new long[]{0L, 0L}),
        "positive decode zero-sign", java.util.Arrays.toString(zfneg));
    long[] pay = (long[]) stub("decodeDouble_2Int#", emitters.get("decodeDouble_2Int#"), 1, 4)
        .invokeExact(0x7FF923456789ABCDL);
    check(java.util.Arrays.equals(pay, new long[]{1L, 1647429L, 1737075661L, 972L}),
        "positive decode payload", java.util.Arrays.toString(pay));
    check((pay[1] & 0xFFFFFFFF00000000L) == 0 && (pay[2] & 0xFFFFFFFF00000000L) == 0,
        "positive decode word-lanes-zero-extended", java.util.Arrays.toString(pay));
    long[] fpay = (long[]) stub("decodeFloat_Int#", emitters.get("decodeFloat_Int#"), 1, 2)
        .invokeExact(0xFFD23456L);
    check(java.util.Arrays.equals(fpay, new long[]{-13775958L, 105L}),
        "positive decode payload", java.util.Arrays.toString(fpay));
    long[] negMin = (long[]) stub("decodeDouble_Int64#", emitters.get("decodeDouble_Int64#"), 1, 2)
        .invokeExact(0x8000000000000001L);
    check(java.util.Arrays.equals(negMin, new long[]{-4503599627370496L, -1126L}),
        "positive decode payload", java.util.Arrays.toString(negMin));
  }

  static final Map<String, String> MATH_METHODS = Map.ofEntries(
      Map.entry("expDouble#", "expDouble"), Map.entry("expm1Double#", "expm1Double"),
      Map.entry("logDouble#", "logDouble"), Map.entry("log1pDouble#", "log1pDouble"),
      Map.entry("sinDouble#", "sinDouble"), Map.entry("cosDouble#", "cosDouble"),
      Map.entry("tanDouble#", "tanDouble"), Map.entry("asinDouble#", "asinDouble"),
      Map.entry("acosDouble#", "acosDouble"), Map.entry("atanDouble#", "atanDouble"),
      Map.entry("sinhDouble#", "sinhDouble"), Map.entry("coshDouble#", "coshDouble"),
      Map.entry("tanhDouble#", "tanhDouble"), Map.entry("asinhDouble#", "asinhDouble"),
      Map.entry("acoshDouble#", "acoshDouble"), Map.entry("atanhDouble#", "atanhDouble"),
      Map.entry("**##", "powerDouble"),
      Map.entry("expFloat#", "expFloat"), Map.entry("expm1Float#", "expm1Float"),
      Map.entry("logFloat#", "logFloat"), Map.entry("log1pFloat#", "log1pFloat"),
      Map.entry("sinFloat#", "sinFloat"), Map.entry("cosFloat#", "cosFloat"),
      Map.entry("tanFloat#", "tanFloat"), Map.entry("asinFloat#", "asinFloat"),
      Map.entry("acosFloat#", "acosFloat"), Map.entry("atanFloat#", "atanFloat"),
      Map.entry("sinhFloat#", "sinhFloat"), Map.entry("coshFloat#", "coshFloat"),
      Map.entry("tanhFloat#", "tanhFloat"), Map.entry("asinhFloat#", "asinhFloat"),
      Map.entry("acoshFloat#", "acoshFloat"), Map.entry("atanhFloat#", "atanhFloat"),
      Map.entry("powerFloat#", "powerFloat"));

  static void mathShapes(Map<String, Primops.Emitter> emitters) throws Exception {
    for (Map.Entry<String, String> row : MATH_METHODS.entrySet()) {
      String op = row.getKey();
      String facade = row.getValue();
      Primops.Spec spec = Primops.spec(op);
      check(spec != null, "positive math-shape registered " + op, "no spec");
      int nargs = spec == null ? 1 : spec.arity();
      int nres = spec == null ? 1 : spec.results();
      String wantDesc = nargs == 2 ? "(JJ)J" : "(J)J";
      ClassDesc owner = ClassDesc.of("W186Math" + Math.abs(op.hashCode()));
      int[] argSlots = slots(9, nargs);
      int[] resSlots = slots(29, nres);
      Primops.Emitter e = emitters.get(op);
      check(e != null, "positive math-shape registered " + op, "no emitter");
      ClassDesc word = ConstantDescs.CD_long;
      MethodTypeDesc type = nargs == 2
          ? MethodTypeDesc.of(ConstantDescs.CD_void, word, word)
          : MethodTypeDesc.of(ConstantDescs.CD_void, word);
      byte[] bytes = ClassFile.of().build(owner, cl -> cl.withMethodBody("run", type,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, (CodeBuilder cb) -> {
            // Seed every relocated slot from a parameter first: a void
            // descriptor leaves maxLocals at zero and any lload overflows.
            for (int i = 0; i < nargs; i++) {
              cb.lload(i * 2);
              cb.lstore(argSlots[i]);
            }
            e.emit(cb, argSlots.clone(), resSlots.clone());
            cb.return_();
          }));
      check(ClassFile.of().verify(bytes).isEmpty(), "positive emit verifies " + op, "verifier");
      int mathEdges = 0;
      int mathOwnerEdges = 0;
      boolean descriptorOk = false;
      boolean singleEdge = true;
      for (var element : ClassFile.of().parse(bytes).methods().stream()
          .flatMap(m -> m.code().stream())
          .flatMap(code -> code.elementStream())
          .toList()) {
        if (element instanceof InvokeInstruction invoke) {
          mathEdges++;
          if (invoke.method().owner().asInternalName().equals("ghcjvm/rts/NativeMath")) {
            mathOwnerEdges++;
            descriptorOk = invoke.method().name().stringValue().equals(facade)
                && invoke.method().type().stringValue().equals(wantDesc);
          } else {
            singleEdge = false;
          }
        }
      }
      check(mathEdges == 1 && mathOwnerEdges == 1 && descriptorOk && singleEdge,
          "positive math-shape single-edge " + op,
          "edges=" + mathEdges + " seam=" + mathOwnerEdges + " desc=" + wantDesc);
    }
    System.out.println("ok w186-float-math: positive math-shape single-edge");
  }

  static void arityRefusals(Map<String, Primops.Emitter> emitters, boolean regression) {
    for (Map.Entry<String, Primops.Emitter> row : emitters.entrySet()) {
      String op = row.getKey();
      Primops.Spec spec = Primops.spec(op);
      if (spec == null) {
        check(false, "registered " + op, "no spec");
        continue;
      }
      int wa = spec.arity();
      int wr = spec.results();
      int[][] bad = {{wa + 1, wr}, {wa - 1, wr}, {wa, wr + 1}, {wa, wr - 1}};
      for (int[] shape : bad) {
        if (shape[0] < 0 || shape[1] < 0 || (shape[0] == wa && shape[1] == wr)) {
          continue;
        }
        int[] aa = slots(100, shape[0]);
        int[] rr = slots(200, shape[1]);
        String verdict;
        try {
          ClassFile.of().build(ClassDesc.of("W186Arity" + Math.abs((op + shape[0] + shape[1]).hashCode())),
              cl -> cl.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_void),
                  ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, (CodeBuilder cb) -> {
                    row.getValue().emit(cb, aa, rr);
                    cb.return_();
                  }));
          verdict = "no-throw";
        } catch (IllegalArgumentException expected) {
          verdict = "IAE:" + expected.getMessage();
        } catch (Throwable t) {
          verdict = t.getClass().getName() + ":" + t.getMessage();
        }
        String leg = (regression ? "regression" : "negative") + " arity-refusal " + op
            + " (" + shape[0] + "," + shape[1] + ")";
        check(verdict.startsWith("IAE:") && verdict.contains("arity") && verdict.contains(op),
            leg, "saw " + verdict);
      }
    }
    System.out.println("ok w186-float-math: "
        + (regression ? "regression arity-refusal sweep" : "negative arity-refusal sweep"));
  }

  static void powerAttribution(Map<String, Primops.Emitter> emitters) {
    Primops.Emitter e = emitters.get("**##");
    String verdict;
    try {
      e.emit(null, new int[]{1}, new int[]{2});
      verdict = "no-throw";
    } catch (IllegalArgumentException expected) {
      verdict = "IAE:" + expected.getMessage();
    } catch (Throwable t) {
      verdict = t.getClass().getName() + ":" + t.getMessage();
    }
    check(verdict.contains("**##"), "regression power-op-names-primop",
        "saw " + verdict);
    check(!verdict.contains("powerDouble"), "regression power-op-hides-facade",
        "saw " + verdict);
  }

  static void pureProfileRefusal() {
    String verdict;
    try {
      ghcjvm.rts.NativeMath.expDouble(Double.doubleToRawLongBits(1.0));
      verdict = "no-throw";
    } catch (IllegalStateException expected) {
      verdict = "REFUSED:" + expected.getMessage();
    } catch (Throwable t) {
      verdict = t.getClass().getName() + ":" + t.getMessage();
    }
    check(verdict.startsWith("REFUSED:"), "negative pure-profile-refuses", "saw " + verdict);
  }

  public static void main(String[] args) throws Throwable {
    Map<String, Primops.Emitter> emitters = emitters();
    arityRefusals(emitters, true);
    powerAttribution(emitters);
    mathShapes(emitters);
    floatArith(emitters);
    doubleArith(emitters);
    compares(emitters);
    fmaEdges(emitters);
    negateFabsCasts(emitters);
    conversions(emitters);
    sqrtEdges(emitters);
    decodeEdges(emitters);
    arityRefusals(emitters, false);
    pureProfileRefusal();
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
    """Resolve the pinned Temurin JDK (JAVA_HOME first, then PATH, then Nix)."""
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


def _jdk_env() -> dict[str, str]:
    """Child env with the resolved JDK on PATH (javac + build script)."""
    env = _env()
    java = _java()
    jdk_bin = str(Path(java).parent)
    jdk_home = str(Path(java).parent.parent)
    env["PATH"] = jdk_bin + os.pathsep + env.get("PATH", "")
    env["JAVA_HOME"] = os.environ.get("JAVA_HOME", jdk_home)
    return env


_HARNESS_OUT: dict[str, str] = {}


def _harness_out() -> str:
    """Build compiler, compile the scratch probe, run it; cache stdout."""
    if "out" in _HARNESS_OUT:
        return _HARNESS_OUT["out"]
    env = _jdk_env()
    java = _java()
    build_root = ROOT / ".build"
    for mod in ("rts", "compiler"):
        if not (build_root / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    # Rebuild through the repo fast path so the probe exercises the fix.
    proc = subprocess.run(
        ["python3", "scripts/jvm_module_build_fast.py", "compiler"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "jvm_module_build_fast.py compiler rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w186-float-math-"))
    (tmp / "W186FloatMathProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W186FloatMathProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx2g",
         "-cp", cp + ":" + str(classes), "W186FloatMathProbe"],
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


def _run_check(cls: str) -> str:
    """Run one repo compiler check; the triad never weakens its assertions."""
    java = _java()
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test", "validator",
                            "compiler", "compiler-test"))
    for mod in ("rts", "compiler", "compiler-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp, cls],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stderr=%s"
            % (cls, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    return proc.stdout.decode("utf-8", "replace")


class FloatMathFamilyFiles(unittest.TestCase):
    def test_guards_present_and_total(self) -> None:
        """Every float/double/math row is arity-guarded with op attribution."""
        flo = FLOAT_FAMILY.read_text(encoding="utf-8")
        dbl = DOUBLE_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", flo)
        self.assertIn("checked(String op", flo)
        self.assertIn("refuseArity", dbl)
        self.assertIn("checked(String op", dbl)
        for op, (want_args, want_results) in FLOAT_ROWS.items():
            needle = 'checked("%s", %d, %d,' % (op, want_args, want_results)
            self.assertIn(needle, flo, "unguarded float row: " + op)
        for op, (want_args, want_results) in DOUBLE_ROWS.items():
            needle = 'checked("%s", %d, %d,' % (op, want_args, want_results)
            self.assertIn(needle, dbl, "unguarded double row: " + op)
        math = MATH_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", math)
        # Every math row threads the primop name (op) plus the facade:
        # lane("op#", "method") / lane2("op#", "method"), never lane("method").
        for op, (want_args, want_results) in MATH_ROWS.items():
            facade = MATH_METHODS[op]
            helper = "lane2" if want_args == 2 else "lane"
            needle = '%s("%s", "%s")' % (helper, op, facade)
            self.assertIn(needle, math, "misattributed math row: " + op)
        self.assertNotRegex(math, r'lane2?\("[^",]+"\)',
                            "facade-only lane call remains")


class FloatMathRegression(unittest.TestCase):
    def test_malformed_slots_refuse_naming_primop(self) -> None:
        """Regression: truncated/overwide slots fail closed naming the op."""
        out = _harness_out()
        for op in ALL_ROWS:
            self.assertIn("ok w186-float-math: regression arity-refusal %s"
                          % op, out,
                          "regression leg failed for " + op + ":\n"
                          + out[-3000:])
        # The exact failing-first shape: **## blamed powerDouble pre-fix.
        self.assertIn("ok w186-float-math: regression power-op-names-primop",
                      out)
        self.assertIn("ok w186-float-math: regression power-op-hides-facade",
                      out)
        self.assertIn("ALL OK", out)


class FloatMathPositive(unittest.TestCase):
    def test_valid_shapes_emit_and_run_exact(self) -> None:
        """Positive (+): valid arities emit; IEEE edges run bit-exact."""
        out = _harness_out()
        for op in ALL_ROWS:
            self.assertIn("ok w186-float-math: positive emit verifies %s"
                          % op, out,
                          "positive emit failed for " + op)
        for op in MATH_ROWS:
            self.assertIn("ok w186-float-math: positive math-shape single-edge %s"
                          % op, out,
                          "math shape failed for " + op)
        for leg in ("positive math-shape single-edge",
                    "positive float-arith exact",
                    "positive double-arith exact",
                    "positive float-compare nan-exact",
                    "positive double-compare nan-exact",
                    "positive fma exact",
                    "positive negate-fabs payload-exact",
                    "positive casts identity",
                    "positive widening exact",
                    "positive narrowing exact",
                    "positive int-conv truncation",
                    "positive sqrt signed-zero",
                    "positive sqrt negative-is-nan",
                    "positive sqrt exact",
                    "positive decode zero-sign",
                    "positive decode payload",
                    "positive float-lane-width zero-extends",
                    "positive decode word-lanes-zero-extended"):
            self.assertIn("ok w186-float-math: " + leg, out,
                          "positive leg missing: " + leg)
        # The repo emit/run legs for the touched rows stay green.
        fp = _run_check("ghcjvm.compiler.FpDecodeCheck")
        self.assertIn("fp-decode checks passed", fp)
        conv = _run_check("ghcjvm.compiler.FloatingConversionsCheck")
        self.assertIn("floating-conversions checks passed", conv)
        dconv = _run_check("ghcjvm.compiler.DoubleConvCheck")
        self.assertIn("double-conv checks passed", dconv)
        fma = _run_check("ghcjvm.compiler.FloatingPointOpsCheck")
        self.assertIn("floating-fma checks passed", fma)
        nfma = _run_check("ghcjvm.compiler.FloatingNegativeFmaCheck")
        self.assertIn("floating-negative-fma checks passed", nfma)


class FloatMathNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): corrupt slot shapes and the pure seam refuse."""
        out = _harness_out()
        for op in ALL_ROWS:
            self.assertIn("ok w186-float-math: negative arity-refusal %s"
                          % op, out,
                          "negative leg failed for " + op)
        self.assertIn("ok w186-float-math: negative pure-profile-refuses",
                      out)
        self.assertIn("ALL OK", out)

