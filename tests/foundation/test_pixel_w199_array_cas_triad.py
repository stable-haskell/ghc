# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel array/byte-array/CAS lowering slice (w199-04).

Defect. Three of the four array/CAS emitter families disagreed with the
hardened fail-closed contract. ``ArrayFamily``, ``ByteArrayFamily`` and
``SubwordAddrCasFamily`` indexed the physical slot arrays raw, so a null
builder or null slot array escaped as a bare ``NullPointerException``, a
truncated slot array surfaced as the JVM's own
``ArrayIndexOutOfBoundsException`` with no op attribution, surplus slots
were silently admitted, and a negative physical slot sailed through the
guard and emitted a corrupt classfile (or a verifier refusal far from the
offending primop). ``NarrowByteArrayCasFamily`` already carried the
null-hostile local guard (null builders refuse naming the op, null slot
arrays saw -1 so they cannot alias a valid zero-slot shape, negative
slots refuse via the cold slot arm). The (null, [], []) audit probe had
no pinned verdict anywhere in the four families.

Fix. The three raw families adopt the ``NarrowByteArrayCasFamily`` guard
shape verbatim (family-prefixed cold ``refuseBuilder``/``refuseSlot``
builders with ``.concat`` assembly, ``slotCount`` null-hostile sentinel,
``requireSlots`` scan, all wired in ``checked``): null builders, null
slot arrays, off-arity shapes and negative slots now refuse with an
op-naming ``IllegalArgumentException``, and the (null, [], []) audit
probe refuses closed (fail-closed parity with the ``ThreadFamily`` and
``CatchStmFamily`` null-builder gates). Valid arities delegate
unchanged, so valid emission is byte-identical; the subword width
masking, the narrow sign contracts, the ``emitExactInt`` narrowing and
the RTS range validation are untouched (``javac -Xlint:all -Werror``
stays clean).

Ships the ``+`` / ``-`` / regression triad below.

* Regression: null builders, null arg/result arrays (saw -1), the
  (null, [], []) audit probe, truncated/surplus arg/result arrays, and
  negative arg/result slots on all 37 covered rows refuse with an
  op-attributed ``IllegalArgumentException``; the refusal texts are
  pinned byte-identical to the pre-fix shape for valid arities.
* Positive (+): valid slot shapes emit and classfile-verify; valid edge
  programs run exactly through the emitted stubs -- array new/read/
  write roundtrips, CAS win/lose with the 0/1 status and old-value
  witness, same-array overlap memmove both directions, zero-length
  end-exact copies, Int# lane out-of-int narrowing, byte fills with
  low-8 truncation, narrow CAS truncation with canonical witnesses,
  subword CAS masking -- and the repo checks for the touched rows stay
  green.
* Negative (-): oversized and empty slot schedules refuse fail-closed
  naming the op and the bad shape; negative/past-end/overrun offsets
  and counts, count overflow, shrink-grow, and misaligned/out-of-span
  subword addresses fail closed through the emitted stubs with no
  mutation on CAS loss.
"""

from __future__ import annotations

import os
import re
import shutil
from collections.abc import Iterator
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

ARRAY_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "ArrayFamily.java")
BYTEARRAY_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                    / "compiler" / "ByteArrayFamily.java")
NARROW_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                 / "compiler" / "NarrowByteArrayCasFamily.java")
SUBWORD_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                  / "compiler" / "SubwordAddrCasFamily.java")

# op -> (physical arg slots, physical result slots, refusal probe).
# State# is zero-width and elided from both arrays.
ARRAY_ROWS = {
    "newArray#": (2, 1, "newArray#"),
    "newSmallArray#": (2, 1, "newSmallArray#"),
    "readArray#": (2, 1, "readArray#"),
    "writeArray#": (3, 0, "writeArray#"),
    "readSmallArray#": (2, 1, "readSmallArray#"),
    "writeSmallArray#": (3, 0, "writeSmallArray#"),
    "casArray#": (4, 2, "casArray#"),
    "casSmallArray#": (4, 2, "casSmallArray#"),
    "copyArray#": (5, 0, "copyArray#"),
    "copyMutableArray#": (5, 0, "copyMutableArray#"),
    "copySmallMutableArray#": (5, 0, "copySmallMutableArray#"),
    "sizeofArray#": (1, 1, "sizeofArray#"),
    "sizeofSmallMutableArray#": (1, 1, "sizeofSmallMutableArray#"),
    "shrinkSmallMutableArray#": (2, 0, "shrinkSmallMutableArray#"),
    "freezeArray#": (3, 1, "freezeArray#"),
    "cloneArray#": (3, 1, "cloneArray#"),
    "indexArray#": (2, 1, "indexArray#"),
    "unsafeFreezeArray#": (1, 1, "unsafeFreezeArray#"),
}

# The index/read/write/flag helpers pin their shared-shape entry names
# (ArrayFamily precedent: twins share one body instance per entry shape).
BYTEARRAY_ROWS = {
    "newByteArray#": (1, 1, "newByteArray#"),
    "newPinnedByteArray#": (1, 1, "newPinnedByteArray#"),
    "newAlignedPinnedByteArray#": (2, 1, "newAlignedPinnedByteArray#"),
    "copyByteArray#": (5, 0, "copy"),
    "copyMutableByteArray#": (5, 0, "copy"),
    "setByteArray#": (4, 0, "setByteArray#"),
    "indexWord8Array#": (2, 1, "index:indexWord8"),
    "readWord8Array#": (2, 1, "index:indexWord8"),
    "writeWord8Array#": (3, 0, "write:writeWord8"),
    "indexIntArray#": (2, 1, "index:indexInt"),
    "writeIntArray#": (3, 0, "write:writeInt"),
    "sizeofByteArray#": (1, 1, "flag:sizeof"),
    "shrinkMutableByteArray#": (2, 0, "shrinkMutableByteArray#"),
    "compareByteArrays#": (5, 1, "compareByteArrays#"),
    "resizeMutableByteArray#": (2, 1, "resizeMutableByteArray#"),
}

NARROW_ROWS = {
    "casInt8Array#": (4, 1, "casInt8Array#"),
    "casInt16Array#": (4, 1, "casInt16Array#"),
}

SUBWORD_ROWS = {
    "atomicCasWord8Addr#": (3, 1, "atomicCasWord8Addr#"),
    "atomicCasWord16Addr#": (3, 1, "atomicCasWord16Addr#"),
}

HARNESS_JAVA = r"""
import ghcjvm.compiler.ArrayFamily;
import ghcjvm.compiler.ByteArrayFamily;
import ghcjvm.compiler.NarrowByteArrayCasFamily;
import ghcjvm.compiler.Primops;
import ghcjvm.compiler.SubwordAddrCasFamily;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.HsArray;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;

public final class W199ArrayCasProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w199-array-cas: " + name);
    } else {
      System.out.println("FAIL w199-array-cas: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  record Row(String fam, String op, int args, int results, String probe) {}

  static final List<Row> ROWS = List.of(
      new Row("array", "newArray#", 2, 1, "newArray#"),
      new Row("array", "newSmallArray#", 2, 1, "newSmallArray#"),
      new Row("array", "readArray#", 2, 1, "readArray#"),
      new Row("array", "writeArray#", 3, 0, "writeArray#"),
      new Row("array", "readSmallArray#", 2, 1, "readSmallArray#"),
      new Row("array", "writeSmallArray#", 3, 0, "writeSmallArray#"),
      new Row("array", "casArray#", 4, 2, "casArray#"),
      new Row("array", "casSmallArray#", 4, 2, "casSmallArray#"),
      new Row("array", "copyArray#", 5, 0, "copyArray#"),
      new Row("array", "copyMutableArray#", 5, 0, "copyMutableArray#"),
      new Row("array", "copySmallMutableArray#", 5, 0, "copySmallMutableArray#"),
      new Row("array", "sizeofArray#", 1, 1, "sizeofArray#"),
      new Row("array", "sizeofSmallMutableArray#", 1, 1, "sizeofSmallMutableArray#"),
      new Row("array", "shrinkSmallMutableArray#", 2, 0, "shrinkSmallMutableArray#"),
      new Row("array", "freezeArray#", 3, 1, "freezeArray#"),
      new Row("array", "cloneArray#", 3, 1, "cloneArray#"),
      new Row("array", "indexArray#", 2, 1, "indexArray#"),
      new Row("array", "unsafeFreezeArray#", 1, 1, "unsafeFreezeArray#"),
      new Row("bytearray", "newByteArray#", 1, 1, "newByteArray#"),
      new Row("bytearray", "newPinnedByteArray#", 1, 1, "newPinnedByteArray#"),
      new Row("bytearray", "newAlignedPinnedByteArray#", 2, 1, "newAlignedPinnedByteArray#"),
      new Row("bytearray", "copyByteArray#", 5, 0, "copy"),
      new Row("bytearray", "copyMutableByteArray#", 5, 0, "copy"),
      new Row("bytearray", "setByteArray#", 4, 0, "setByteArray#"),
      new Row("bytearray", "indexWord8Array#", 2, 1, "index:indexWord8"),
      new Row("bytearray", "readWord8Array#", 2, 1, "index:indexWord8"),
      new Row("bytearray", "writeWord8Array#", 3, 0, "write:writeWord8"),
      new Row("bytearray", "indexIntArray#", 2, 1, "index:indexInt"),
      new Row("bytearray", "writeIntArray#", 3, 0, "write:writeInt"),
      new Row("bytearray", "sizeofByteArray#", 1, 1, "flag:sizeof"),
      new Row("bytearray", "shrinkMutableByteArray#", 2, 0, "shrinkMutableByteArray#"),
      new Row("bytearray", "compareByteArrays#", 5, 1, "compareByteArrays#"),
      new Row("bytearray", "resizeMutableByteArray#", 2, 1, "resizeMutableByteArray#"),
      new Row("narrow", "casInt8Array#", 4, 1, "casInt8Array#"),
      new Row("narrow", "casInt16Array#", 4, 1, "casInt16Array#"),
      new Row("subword", "atomicCasWord8Addr#", 3, 1, "atomicCasWord8Addr#"),
      new Row("subword", "atomicCasWord16Addr#", 3, 1, "atomicCasWord16Addr#"));

  static Primops.Emitter emitterOf(Row row) {
    Primops.Emitter e = switch (row.fam()) {
      case "array" -> new ArrayFamily().emitters().get(row.op());
      case "bytearray" -> new ByteArrayFamily().emitters().get(row.op());
      case "narrow" -> new NarrowByteArrayCasFamily().emitters().get(row.op());
      case "subword" -> new SubwordAddrCasFamily().emitters().get(row.op());
      default -> null;
    };
    if (e == null) {
      throw new IllegalStateException("missing emitter: " + row.op());
    }
    return e;
  }

  static int[] slots(int n) {
    int[] s = new int[n];
    for (int i = 0; i < n; i++) {
      s[i] = i;
    }
    return s;
  }

  static String tryEmit(Primops.Emitter e, int[] args, int[] results, boolean nullCb) {
    try {
      if (nullCb) {
        e.emit(null, args, results);
        return "emitted";
      }
      final int[] useArgs = args;
      final int[] useResults = results;
      ClassDesc cd = ClassDesc.of("w199.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody(
          "p", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, useArgs, useResults);
            cb.return_();
          }));
      return "emitted";
    } catch (IllegalArgumentException expected) {
      return "IAE:" + expected.getMessage();
    } catch (Throwable t) {
      String msg = t.getMessage();
      return t.getClass().getName() + ":" + (msg == null ? "<null>" : msg);
    }
  }

  static void regressionNullBuilder(Row row) {
    Primops.Emitter e = emitterOf(row);
    String verdict = tryEmit(e, slots(row.args()), slots(row.results()), true);
    check(verdict.startsWith("IAE:") && verdict.contains(row.probe())
        && verdict.contains("null CodeBuilder"),
        "regression null-builder " + row.op(), "saw " + verdict);
  }

  static void regressionNullArrays(Row row) {
    Primops.Emitter e = emitterOf(row);
    String verdictA = tryEmit(e, null, slots(row.results()), false);
    check(verdictA.startsWith("IAE:") && verdictA.contains(row.probe())
        && verdictA.contains("arity") && verdictA.contains("(-1,"),
        "regression null-args " + row.op(), "saw " + verdictA);
    String verdictR = tryEmit(e, slots(row.args()), null, false);
    check(verdictR.startsWith("IAE:") && verdictR.contains(row.probe())
        && verdictR.contains("arity") && verdictR.contains(",-1)"),
        "regression null-results " + row.op(), "saw " + verdictR);
  }

  static void regressionAuditProbe(Row row) {
    // The (null, [], []) audit probe refuses closed with op attribution
    // (fail-closed parity with the ThreadFamily/CatchStmFamily gates):
    // never a raw NullPointerException, never silent emission.
    Primops.Emitter e = emitterOf(row);
    String verdict = tryEmit(e, new int[0], new int[0], true);
    check(verdict.startsWith("IAE:") && verdict.contains(row.probe()),
        "regression audit-probe " + row.op(), "saw " + verdict);
  }

  static void regressionArity(Row row) {
    Primops.Emitter e = emitterOf(row);
    String truncated = tryEmit(e, slots(row.args() - 1), slots(row.results()), false);
    check(truncated.startsWith("IAE:") && truncated.contains("arity")
        && truncated.contains(row.probe()),
        "regression truncated-refusal " + row.op(), "saw " + truncated);
    String wide = tryEmit(e, slots(row.args() + 1), slots(row.results()), false);
    String tall = tryEmit(e, slots(row.args()), slots(row.results() + 1), false);
    check(wide.startsWith("IAE:") && wide.contains(row.probe())
        && tall.startsWith("IAE:") && tall.contains(row.probe()),
        "regression surplus-refusal " + row.op(),
        "saw (" + wide + ") / (" + tall + ")");
    if (row.results() >= 1) {
      String shortRes = tryEmit(e, slots(row.args()), slots(row.results() - 1), false);
      check(shortRes.startsWith("IAE:") && shortRes.contains(row.probe()),
          "regression truncated-result-refusal " + row.op(), "saw " + shortRes);
    }
  }

  static void regressionNegSlot(Row row) {
    Primops.Emitter e = emitterOf(row);
    int[] args = slots(row.args());
    int[] results = slots(row.results());
    args[0] = -1;
    String verdict = tryEmit(e, args, results, false);
    check(verdict.startsWith("IAE:") && verdict.contains("bad physical slot")
        && verdict.contains(row.probe()),
        "regression negative-slot " + row.op(), "saw " + verdict);
    int[] argsR = slots(row.args());
    int[] resultsR = slots(row.results());
    if (resultsR.length > 0) {
      resultsR[0] = -7;
    } else {
      argsR[argsR.length - 1] = -7;
    }
    String verdictR = tryEmit(e, argsR, resultsR, false);
    check(verdictR.startsWith("IAE:") && verdictR.contains("bad physical slot")
        && verdictR.contains(row.probe()),
        "regression negative-result-slot " + row.op(), "saw " + verdictR);
  }

  static void positiveEmit(Row row) {
    String verdict = tryEmit(emitterOf(row), slots(row.args()),
        slots(row.results()), false);
    check("emitted".equals(verdict), "positive emit " + row.op(), "saw " + verdict);
  }

  static void negativeShapes(Row row) {
    Primops.Emitter e = emitterOf(row);
    String over = tryEmit(e, slots(row.args() + 2), slots(row.results()), false);
    check(over.startsWith("IAE:") && over.contains(row.probe()),
        "negative oversized-args " + row.op(), "saw " + over);
    String overR = tryEmit(e, slots(row.args()), slots(row.results() + 2), false);
    check(overR.startsWith("IAE:") && overR.contains(row.probe()),
        "negative oversized-results " + row.op(), "saw " + overR);
    String empty = tryEmit(e, new int[0], new int[0], false);
    check(empty.startsWith("IAE:") && empty.contains(row.probe()),
        "negative empty-slots " + row.op(), "saw " + empty);
  }

  static byte[] verified(String name, ClassDesc owner, MethodTypeDesc type,
      EmitterSpec spec) throws Throwable {
    Primops.Emitter e = spec.emitter();
    byte[] bytes = ClassFile.of().build(owner, clb -> clb.withMethodBody(
        "op", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> spec.fill(cb, e)));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed " + name);
    }
    return bytes;
  }

  interface EmitterSpec {
    Primops.Emitter emitter();
    void fill(java.lang.classfile.CodeBuilder cb, Primops.Emitter e);
  }

  static MethodHandle link(byte[] bytes, String name, MethodType type) throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op", type);
  }

  interface ThrowingRunnable {
    void run() throws Throwable;
  }

  static void expectRefusedT(ThrowingRunnable r, String name) {
    try {
      r.run();
      check(false, name, "no refusal");
    } catch (IndexOutOfBoundsException | ArithmeticException
        | IllegalArgumentException | IllegalStateException
        | NegativeArraySizeException ex) {
      check(true, name, "");
    } catch (Throwable t) {
      check(false, name, "wrong exception: " + t);
    }
  }

  static MethodHandle arrayNewStub() throws Throwable {
    byte[] bytes = verified("newArray#", ClassDesc.of("W199ArrayNew"),
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_Object),
        new EmitterSpec() {
          public Primops.Emitter emitter() {
            return new ArrayFamily().emitters().get("newArray#");
          }
          public void fill(java.lang.classfile.CodeBuilder cb, Primops.Emitter e) {
            e.emit(cb, new int[] {0, 2}, new int[] {3});
            cb.aload(3);
            cb.areturn();
          }
        });
    return link(bytes, "op",
        MethodType.methodType(Object.class, long.class, Object.class));
  }

  static MethodHandle arrayWriteStub(String op) throws Throwable {
    byte[] bytes = verified(op, ClassDesc.of("W199ArrayWrite"),
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_Object),
        new EmitterSpec() {
          public Primops.Emitter emitter() {
            return new ArrayFamily().emitters().get(op);
          }
          public void fill(java.lang.classfile.CodeBuilder cb, Primops.Emitter e) {
            e.emit(cb, new int[] {0, 1, 3}, new int[] {});
            cb.return_();
          }
        });
    return link(bytes, "op",
        MethodType.methodType(void.class, Object.class, long.class, Object.class));
  }

  static MethodHandle arrayReadStub(String op) throws Throwable {
    byte[] bytes = verified(op, ClassDesc.of("W199ArrayRead"),
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_long),
        new EmitterSpec() {
          public Primops.Emitter emitter() {
            return new ArrayFamily().emitters().get(op);
          }
          public void fill(java.lang.classfile.CodeBuilder cb, Primops.Emitter e) {
            e.emit(cb, new int[] {0, 1}, new int[] {3});
            cb.aload(3);
            cb.areturn();
          }
        });
    return link(bytes, "op",
        MethodType.methodType(Object.class, Object.class, long.class));
  }

  static MethodHandle arrayCasStub(String op) throws Throwable {
    byte[] bytes = verified(op, ClassDesc.of("W199ArrayCas"),
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ClassDesc.ofDescriptor("[Ljava/lang/Object;"),
            ClassDesc.ofDescriptor("[J")),
        new EmitterSpec() {
          public Primops.Emitter emitter() {
            return new ArrayFamily().emitters().get(op);
          }
          public void fill(java.lang.classfile.CodeBuilder cb, Primops.Emitter e) {
            // Scratch result slots sit past every parameter slot (the long[]
            // and Object[] boxes live at 6-7 and 5): the emitter's witness
            // stores must not clobber the box references. The witness pair
            // is then copied back into the caller-visible boxes.
            e.emit(cb, new int[] {0, 1, 3, 4}, new int[] {8, 10});
            cb.aload(5);
            cb.iconst_0();
            cb.aload(10);
            cb.aastore();
            cb.aload(6);
            cb.iconst_0();
            cb.lload(8);
            cb.lastore();
            cb.return_();
          }
        });
    return link(bytes, "op",
        MethodType.methodType(void.class, Object.class, long.class, Object.class,
            Object.class, Object[].class, long[].class));
  }

  static MethodHandle arrayCopyStub(String op) throws Throwable {
    byte[] bytes = verified(op, ClassDesc.of("W199ArrayCopy"),
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        new EmitterSpec() {
          public Primops.Emitter emitter() {
            return new ArrayFamily().emitters().get(op);
          }
          public void fill(java.lang.classfile.CodeBuilder cb, Primops.Emitter e) {
            e.emit(cb, new int[] {0, 1, 3, 4, 6}, new int[] {});
            cb.return_();
          }
        });
    return link(bytes, "op",
        MethodType.methodType(void.class, Object.class, long.class,
            Object.class, long.class, long.class));
  }

  static MethodHandle arraySizeofStub() throws Throwable {
    byte[] bytes = verified("sizeofArray#", ClassDesc.of("W199ArraySizeof"),
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        new EmitterSpec() {
          public Primops.Emitter emitter() {
            return new ArrayFamily().emitters().get("sizeofArray#");
          }
          public void fill(java.lang.classfile.CodeBuilder cb, Primops.Emitter e) {
            e.emit(cb, new int[] {0}, new int[] {1});
            cb.lload(1);
            cb.lreturn();
          }
        });
    return link(bytes, "op",
        MethodType.methodType(long.class, Object.class));
  }

  static MethodHandle arrayShrinkStub() throws Throwable {
    byte[] bytes = verified("shrinkSmallMutableArray#", ClassDesc.of("W199ArrayShrink"),
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_long),
        new EmitterSpec() {
          public Primops.Emitter emitter() {
            return new ArrayFamily().emitters().get("shrinkSmallMutableArray#");
          }
          public void fill(java.lang.classfile.CodeBuilder cb, Primops.Emitter e) {
            e.emit(cb, new int[] {0, 1}, new int[] {});
            cb.return_();
          }
        });
    return link(bytes, "op",
        MethodType.methodType(void.class, Object.class, long.class));
  }

  static MethodHandle byteCopyStub(String op) throws Throwable {
    byte[] bytes = verified(op, ClassDesc.of("W199ByteCopy"),
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        new EmitterSpec() {
          public Primops.Emitter emitter() {
            return new ByteArrayFamily().emitters().get(op);
          }
          public void fill(java.lang.classfile.CodeBuilder cb, Primops.Emitter e) {
            e.emit(cb, new int[] {0, 1, 3, 4, 6}, new int[] {});
            cb.return_();
          }
        });
    return link(bytes, "op",
        MethodType.methodType(void.class, Object.class, long.class,
            Object.class, long.class, long.class));
  }

  static MethodHandle byteSetStub() throws Throwable {
    byte[] bytes = verified("setByteArray#", ClassDesc.of("W199ByteSet"),
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long),
        new EmitterSpec() {
          public Primops.Emitter emitter() {
            return new ByteArrayFamily().emitters().get("setByteArray#");
          }
          public void fill(java.lang.classfile.CodeBuilder cb, Primops.Emitter e) {
            e.emit(cb, new int[] {0, 1, 3, 5}, new int[] {});
            cb.return_();
          }
        });
    return link(bytes, "op",
        MethodType.methodType(void.class, Object.class, long.class, long.class, long.class));
  }

  static MethodHandle byteIndexStub(String op) throws Throwable {
    byte[] bytes = verified(op, ClassDesc.of("W199ByteIndex"),
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
            ConstantDescs.CD_long),
        new EmitterSpec() {
          public Primops.Emitter emitter() {
            return new ByteArrayFamily().emitters().get(op);
          }
          public void fill(java.lang.classfile.CodeBuilder cb, Primops.Emitter e) {
            e.emit(cb, new int[] {0, 1}, new int[] {3});
            cb.lload(3);
            cb.lreturn();
          }
        });
    return link(bytes, "op",
        MethodType.methodType(long.class, Object.class, long.class));
  }

  static MethodHandle byteWriteStub(String op) throws Throwable {
    byte[] bytes = verified(op, ClassDesc.of("W199ByteWrite"),
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_long),
        new EmitterSpec() {
          public Primops.Emitter emitter() {
            return new ByteArrayFamily().emitters().get(op);
          }
          public void fill(java.lang.classfile.CodeBuilder cb, Primops.Emitter e) {
            e.emit(cb, new int[] {0, 1, 3}, new int[] {});
            cb.return_();
          }
        });
    return link(bytes, "op",
        MethodType.methodType(void.class, Object.class, long.class, long.class));
  }

  static MethodHandle byteSizeofStub() throws Throwable {
    byte[] bytes = verified("sizeofByteArray#", ClassDesc.of("W199ByteSizeof"),
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        new EmitterSpec() {
          public Primops.Emitter emitter() {
            return new ByteArrayFamily().emitters().get("sizeofByteArray#");
          }
          public void fill(java.lang.classfile.CodeBuilder cb, Primops.Emitter e) {
            e.emit(cb, new int[] {0}, new int[] {1});
            cb.lload(1);
            cb.lreturn();
          }
        });
    return link(bytes, "op",
        MethodType.methodType(long.class, Object.class));
  }

  static MethodHandle byteResizeStub() throws Throwable {
    byte[] bytes = verified("resizeMutableByteArray#", ClassDesc.of("W199ByteResize"),
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_long),
        new EmitterSpec() {
          public Primops.Emitter emitter() {
            return new ByteArrayFamily().emitters().get("resizeMutableByteArray#");
          }
          public void fill(java.lang.classfile.CodeBuilder cb, Primops.Emitter e) {
            e.emit(cb, new int[] {0, 1}, new int[] {3});
            cb.aload(3);
            cb.areturn();
          }
        });
    return link(bytes, "op",
        MethodType.methodType(Object.class, Object.class, long.class));
  }

  static MethodHandle byteCompareStub() throws Throwable {
    byte[] bytes = verified("compareByteArrays#", ClassDesc.of("W199ByteCompare"),
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        new EmitterSpec() {
          public Primops.Emitter emitter() {
            return new ByteArrayFamily().emitters().get("compareByteArrays#");
          }
          public void fill(java.lang.classfile.CodeBuilder cb, Primops.Emitter e) {
            e.emit(cb, new int[] {0, 1, 3, 4, 6}, new int[] {8});
            cb.lload(8);
            cb.lreturn();
          }
        });
    return link(bytes, "op",
        MethodType.methodType(long.class, Object.class, long.class,
            Object.class, long.class, long.class));
  }

  static MethodHandle narrowStub(String op, String method) throws Throwable {
    Primops.Emitter e = new NarrowByteArrayCasFamily().emitters().get(op);
    ClassDesc owner = ClassDesc.of("W199NarrowStub" + method);
    MethodTypeDesc type = MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
        ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(owner, cb -> cb.withMethodBody("op", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
          code.aload(0); code.astore(7);
          code.lload(1); code.lstore(8);
          code.lload(3); code.lstore(10);
          code.lload(5); code.lstore(12);
          code.aconst_null(); code.astore(0);
          code.lconst_0(); code.lstore(1);
          code.ldc(0xDEADBEEFCAFEL); code.lstore(3);
          code.ldc(0xFEEDFACE1234L); code.lstore(5);
          e.emit(code, new int[] {7, 8, 10, 12}, new int[] {14});
          code.lload(14); code.lreturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed: " + op);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, Object.class, long.class, long.class, long.class));
  }

  static MethodHandle subwordStub(String op, String method) throws Throwable {
    Primops.Emitter e = new SubwordAddrCasFamily().emitters().get(op);
    ClassDesc owner = ClassDesc.of("W199SubwordStub" + method);
    MethodTypeDesc type = MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
        ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(owner, cb -> cb.withMethodBody("op", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
          code.aload(0); code.astore(6);
          code.lload(1); code.lstore(8);
          code.lload(3); code.lstore(10);
          code.aconst_null(); code.astore(0);
          code.lconst_0(); code.lstore(1);
          code.ldc(0xDEADBEEFCAFEL); code.lstore(3);
          code.aconst_null(); code.astore(5);
          e.emit(code, new int[] {6, 8, 10}, new int[] {12});
          code.lload(12); code.lreturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed: " + op);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, Object.class, long.class, long.class));
  }

  // Exact-typed call-site helpers: each pins its signature-polymorphic
  // invokeExact to the stub handle type (w189 precedent).
  static Object arrayNewAt(MethodHandle mh, long n, Object init) throws Throwable {
    return (Object) mh.invokeExact(n, init);
  }

  static void arrayWriteAt(MethodHandle mh, Object arr, long ix, Object v) throws Throwable {
    mh.invokeExact(arr, ix, v);
  }

  static Object arrayReadAt(MethodHandle mh, Object arr, long ix) throws Throwable {
    return (Object) mh.invokeExact(arr, ix);
  }

  static void arrayCasAt(MethodHandle mh, Object arr, long ix, Object expect,
      Object update, Object[] box, long[] status) throws Throwable {
    mh.invokeExact(arr, ix, expect, update, box, status);
  }

  static void arrayCopyAt(MethodHandle mh, Object src, long so, Object dst,
      long doff, long n) throws Throwable {
    mh.invokeExact(src, so, dst, doff, n);
  }

  static long arraySizeofAt(MethodHandle mh, Object arr) throws Throwable {
    return (long) mh.invokeExact(arr);
  }

  static void arrayShrinkAt(MethodHandle mh, Object arr, long n) throws Throwable {
    mh.invokeExact(arr, n);
  }

  static void byteCopyAt(MethodHandle mh, Object src, long so, Object dst,
      long doff, long n) throws Throwable {
    mh.invokeExact(src, so, dst, doff, n);
  }

  static void byteSetAt(MethodHandle mh, Object ba, long off, long len, long v)
      throws Throwable {
    mh.invokeExact(ba, off, len, v);
  }

  static long byteIndexAt(MethodHandle mh, Object ba, long ix) throws Throwable {
    return (long) mh.invokeExact(ba, ix);
  }

  static void byteWriteAt(MethodHandle mh, Object ba, long ix, long v) throws Throwable {
    mh.invokeExact(ba, ix, v);
  }

  static long byteSizeofAt(MethodHandle mh, Object ba) throws Throwable {
    return (long) mh.invokeExact(ba);
  }

  static Object byteResizeAt(MethodHandle mh, Object ba, long n) throws Throwable {
    return (Object) mh.invokeExact(ba, n);
  }

  static long byteCompareAt(MethodHandle mh, Object a, long aOff, Object b,
      long bOff, long n) throws Throwable {
    return (long) mh.invokeExact(a, aOff, b, bOff, n);
  }

  static long narrowAt(MethodHandle mh, Object carrier, long ix, long expect,
      long update) throws Throwable {
    return (long) mh.invokeExact(carrier, ix, expect, update);
  }

  static long subwordAt(MethodHandle mh, Object addr, long expect, long update)
      throws Throwable {
    return (long) mh.invokeExact(addr, expect, update);
  }

  static void arrayLegs() throws Throwable {
    MethodHandle nw = arrayNewStub();
    MethodHandle wr = arrayWriteStub("writeArray#");
    MethodHandle rd = arrayReadStub("readArray#");
    MethodHandle cs = arrayCasStub("casArray#");
    MethodHandle cp = arrayCopyStub("copyArray#");
    MethodHandle sz = arraySizeofStub();
    MethodHandle sh = arrayShrinkStub();
    Object arr = arrayNewAt(nw, 4L, "i");
    check("i".equals(arrayReadAt(rd, arr, 0L))
        && "i".equals(arrayReadAt(rd, arr, 3L)),
        "positive array new-filled read", "");
    arrayWriteAt(wr, arr, 1L, "w");
    check("w".equals(arrayReadAt(rd, arr, 1L))
        && "i".equals(arrayReadAt(rd, arr, 2L)),
        "positive array write-read roundtrip", "");
    check(arraySizeofAt(sz, arr) == 4L, "positive array sizeof", "");
    Object[] box = new Object[1];
    long[] status = new long[1];
    arrayCasAt(cs, arr, 1L, "w", "v", box, status);
    check(status[0] == 0L && "v".equals(box[0])
        && "v".equals(arrayReadAt(rd, arr, 1L)),
        "positive array cas win", "status=" + status[0] + " box=" + box[0]);
    arrayCasAt(cs, arr, 1L, "w", "z", box, status);
    check(status[0] == 1L && "v".equals(box[0])
        && "v".equals(arrayReadAt(rd, arr, 1L)),
        "positive array cas lose", "status=" + status[0] + " box=" + box[0]);
    HsArray src = HsArray.newFilled(6, "s");
    for (int i = 0; i < 6; i++) {
      src.write(i, "s" + i);
    }
    HsArray fz = src.unsafeFreeze();
    HsArray dst = HsArray.newFilled(6, "d");
    for (int i = 0; i < 6; i++) {
      dst.write(i, "d" + i);
    }
    arrayCopyAt(cp, fz, 0L, dst, 1L, 5L);
    check("s0".equals(arrayReadAt(rd, dst, 1L))
        && "s4".equals(arrayReadAt(rd, dst, 5L)),
        "positive array frozen-alias forward memmove", "");
    check(fz.isFrozen(), "positive array src stays frozen", "");
    arrayCopyAt(cp, fz, 1L, dst, 0L, 5L);
    check("s1".equals(arrayReadAt(rd, dst, 0L))
        && "s5".equals(arrayReadAt(rd, dst, 4L)),
        "positive array frozen-alias reverse memmove", "");
    HsArray zc = HsArray.newFilled(3, "z");
    arrayCopyAt(cp, zc, 3L, zc, 3L, 0L);
    check(true, "positive array zero-len end-exact", "");
    Object small = arrayNewAt(nw, 2L, "k");
    MethodHandle smallWr = arrayWriteStub("writeSmallArray#");
    MethodHandle smallRd = arrayReadStub("readSmallArray#");
    arrayWriteAt(smallWr, small, 0L, "k0");
    check("k0".equals(arrayReadAt(smallRd, small, 0L)),
        "positive smallarray write-read", "");
    MethodHandle smallCs = arrayCasStub("casSmallArray#");
    Object[] sbox = new Object[1];
    long[] sstatus = new long[1];
    arrayCasAt(smallCs, small, 0L, "k0", "k1", sbox, sstatus);
    check(sstatus[0] == 0L && "k1".equals(sbox[0]),
        "positive smallarray cas win", "");
    Object shArr = arrayNewAt(nw, 4L, "q");
    arrayShrinkAt(sh, shArr, 2L);
    check(arraySizeofAt(sz, shArr) == 2L, "positive array shrink-then-size", "");
  }

  static void arrayWidthLeg() throws Throwable {
    // The Int# lanes narrow via Math.toIntExact: an out-of-int count
    // faults instead of silently truncating (width guard).
    MethodHandle nw = arrayNewStub();
    try {
      arrayNewAt(nw, 1L << 33, "x");
      check(false, "positive array count overflow refuses", "no refusal");
    } catch (ArithmeticException expected) {
      check(true, "positive array count overflow refuses", "");
    }
  }

  static void byteLegs() throws Throwable {
    MethodHandle cp = byteCopyStub("copyMutableByteArray#");
    MethodHandle st = byteSetStub();
    MethodHandle ix = byteIndexStub("indexWord8Array#");
    MethodHandle wr = byteWriteStub("writeWord8Array#");
    MethodHandle sz = byteSizeofStub();
    MethodHandle rs = byteResizeStub();
    MethodHandle cmp = byteCompareStub();
    ByteArray b = ByteArrayOps.newByteArray(8);
    byteWriteAt(wr, b, 0L, 42L);
    check(byteIndexAt(ix, b, 0L) == 42L, "positive byte write-read roundtrip", "");
    check(byteSizeofAt(sz, b) == 8L, "positive byte sizeof", "");
    byteSetAt(st, b, 0L, 8L, 7L);
    boolean filled = true;
    for (long i = 0; i < 8; i++) {
      filled &= byteIndexAt(ix, b, i) == 7L;
    }
    check(filled, "positive byte set fill", "");
    byteSetAt(st, b, 2L, 1L, 0x1FFL);
    check(byteIndexAt(ix, b, 2L) == 0xFFL, "positive byte set low-8 truncation", "");
    ByteArray fwd = ByteArrayOps.newByteArray(8);
    for (long i = 0; i < 8; i++) {
      byteWriteAt(wr, fwd, i, i);
    }
    byteCopyAt(cp, fwd, 0L, fwd, 1L, 7L);
    boolean memmove = true;
    for (long i = 0; i < 7; i++) {
      memmove &= byteIndexAt(ix, fwd, i + 1) == i;
    }
    check(memmove, "positive byte same-buffer forward memmove", "");
    ByteArray rev = ByteArrayOps.newByteArray(8);
    for (long i = 0; i < 8; i++) {
      byteWriteAt(wr, rev, i, i);
    }
    byteCopyAt(cp, rev, 1L, rev, 0L, 7L);
    boolean memmoveR = true;
    for (long i = 0; i < 7; i++) {
      memmoveR &= byteIndexAt(ix, rev, i) == i + 1;
    }
    check(memmoveR, "positive byte same-buffer reverse memmove", "");
    ByteArray z = ByteArrayOps.newByteArray(8);
    byteCopyAt(cp, z, 8L, z, 8L, 0L);
    check(true, "positive byte zero-len end-exact", "");
    ByteArray grown = (ByteArray) byteResizeAt(rs, z, 16L);
    check(byteSizeofAt(sz, grown) == 16L, "positive byte resize-then-size", "");
    ByteArray a1 = ByteArrayOps.newByteArray(8);
    ByteArray a2 = ByteArrayOps.newByteArray(8);
    byteSetAt(st, a1, 0L, 8L, 3L);
    byteSetAt(st, a2, 0L, 8L, 3L);
    check(byteCompareAt(cmp, a1, 0L, a2, 0L, 8L) == 0L,
        "positive byte compare equal", "");
    byteSetAt(st, a2, 7L, 1L, 4L);
    check(byteCompareAt(cmp, a1, 0L, a2, 0L, 8L) != 0L,
        "positive byte compare unequal", "");
  }

  static void narrowLegs() throws Throwable {
    MethodHandle cas8 = narrowStub("casInt8Array#", "casInt8");
    MethodHandle cas16 = narrowStub("casInt16Array#", "casInt16");
    ByteArray array = ByteArrayOps.newByteArray(8);
    array.writeInt8(1, (byte) 0xAA);
    check(narrowAt(cas8, array, 1L, 0xAAL, 0x55L) == (byte) 0xAA
        && array.readInt8(1) == (byte) 0x55,
        "positive narrow8 cas win", "");
    check(narrowAt(cas8, array, 1L, 0xAAL, 0xFFL) == (byte) 0x55
        && array.readInt8(1) == (byte) 0x55,
        "positive narrow8 cas loss witness", "");
    array.writeInt8(2, (byte) 0x80);
    check(narrowAt(cas8, array, 2L, 0x1_80L, 0x1_FFL) == (byte) 0x80
        && array.readInt8(2) == (byte) 0xFF,
        "positive narrow8 truncation witness", "");
    array.writeInt16(4, (short) 0xAAAA);
    check(narrowAt(cas16, array, 2L, 0xAAAAL, 0x5555L) == (short) 0xAAAA
        && array.readInt16(4) == (short) 0x5555,
        "positive narrow16 cas win", "");
    check(narrowAt(cas16, array, 2L, 0xAAAAL, 0x1234L) == (short) 0x5555
        && array.readInt16(4) == (short) 0x5555,
        "positive narrow16 cas loss witness", "");
  }

  static void subwordLegs() throws Throwable {
    MethodHandle cas8 = subwordStub("atomicCasWord8Addr#", "casWord8");
    MethodHandle cas16 = subwordStub("atomicCasWord16Addr#", "casWord16");
    try (NativeSegment segment = new NativeSegment(8)) {
      segment.setByte(1, (byte) 0xAA);
      Object one = segment.addr(1);
      check(subwordAt(cas8, one, 0xAAL, 0x55L) == 0xAAL
          && segment.getByte(1) == (byte) 0x55,
          "positive subword8 cas win", "");
      check(subwordAt(cas8, one, 0xAAL, 0xFFL) == 0x55L
          && segment.getByte(1) == (byte) 0x55,
          "positive subword8 cas loss witness", "");
      segment.setByte(2, (byte) 0x80);
      Object two = segment.addr(2);
      check(subwordAt(cas8, two, 0x1_80L, 0x1_FFL) == 0x80L
          && segment.getByte(2) == (byte) 0xFF,
          "positive subword8 mask truncation", "");
      segment.setShort(4, (short) 0xAAAA);
      Object four = segment.addr(4);
      check(subwordAt(cas16, four, 0xAAAAL, 0x5555L) == 0xAAAAL
          && segment.getShort(4) == (short) 0x5555,
          "positive subword16 cas win", "");
      check(subwordAt(cas16, four, 0x1_AAAAL, 0x1234L) == 0x5555L
          && segment.getShort(4) == (short) 0x5555,
          "positive subword16 masked loss witness", "");
    }
  }

  static void negativeStubLegs() throws Throwable {
    MethodHandle rd = arrayReadStub("readArray#");
    MethodHandle cp = arrayCopyStub("copyMutableArray#");
    MethodHandle nw = arrayNewStub();
    MethodHandle sh = arrayShrinkStub();
    Object arr = arrayNewAt(nw, 4L, "n");
    expectRefusedT(() -> arrayReadAt(rd, arr, -1L),
        "negative array read negative-index refuses");
    expectRefusedT(() -> arrayReadAt(rd, arr, 4L),
        "negative array read past-end refuses");
    // A null runtime carrier faults at the first dereference: emission-time
    // nulls refuse in the guards above, while a null carrier value can only
    // fail closed here (deterministic, no silent value, no mutation).
    try {
      arrayReadAt(rd, null, 0L);
      check(false, "negative array read null-carrier refuses", "no refusal");
    } catch (NullPointerException expected) {
      check(true, "negative array read null-carrier refuses", "");
    } catch (Throwable t) {
      check(false, "negative array read null-carrier refuses", "saw " + t);
    }
    HsArray dst = HsArray.newFilled(4, "d");
    expectRefusedT(() -> arrayCopyAt(cp, arr, 3L, dst, 0L, 2L),
        "negative array copy src overrun refuses");
    expectRefusedT(() -> arrayCopyAt(cp, arr, 0L, dst, 3L, 2L),
        "negative array copy dst overrun refuses");
    expectRefusedT(() -> arrayCopyAt(cp, arr, 0L, dst, 0L, -1L),
        "negative array copy negative-count refuses");
    expectRefusedT(() -> arrayCopyAt(cp, arr, 0L, dst, 0L, 1L << 33),
        "negative array copy count-overflow refuses");
    expectRefusedT(() -> arrayShrinkAt(sh, arr, 9L),
        "negative array shrink-grow refuses");
    expectRefusedT(() -> arrayNewAt(nw, -2L, "x"),
        "negative array new negative-size refuses");
    MethodHandle bcp = byteCopyStub("copyByteArray#");
    MethodHandle bst = byteSetStub();
    MethodHandle bix = byteIndexStub("indexWord8Array#");
    ByteArray heap = ByteArrayOps.newByteArray(8);
    expectRefusedT(() -> byteIndexAt(bix, heap, -1L),
        "negative byte index negative refuses");
    expectRefusedT(() -> byteIndexAt(bix, heap, 8L),
        "negative byte index past-end refuses");
    expectRefusedT(() -> byteCopyAt(bcp, heap, 0L, heap, 0L, -1L),
        "negative byte copy negative-count refuses");
    expectRefusedT(() -> byteCopyAt(bcp, heap, 6L, heap, 0L, 3L),
        "negative byte copy overrun refuses");
    expectRefusedT(() -> byteSetAt(bst, heap, 7L, 2L, 1L),
        "negative byte set overrun refuses");
    expectRefusedT(() -> byteSetAt(bst, heap, 0L, 1L << 33, 1L),
        "negative byte set length-overflow refuses");
    MethodHandle cas8 = narrowStub("casInt8Array#", "casInt8");
    expectRefusedT(() -> narrowAt(cas8, heap, -1L, 0L, 1L),
        "negative narrow8 oob-index refuses");
    expectRefusedT(() -> narrowAt(cas8, heap, Long.MAX_VALUE, 0L, 1L),
        "negative narrow8 huge-index refuses");
    long cellBefore = heap.readInt8(0);
    check(cellBefore == 0, "negative oob no mutation", "cell=" + cellBefore);
    MethodHandle sw8 = subwordStub("atomicCasWord8Addr#", "casWord8");
    MethodHandle sw16 = subwordStub("atomicCasWord16Addr#", "casWord16");
    try (NativeSegment segment = new NativeSegment(8)) {
      Addr odd = segment.addr(1);
      expectRefusedT(() -> subwordAt(sw16, odd, 0L, 1L),
          "negative subword16 misaligned refuses");
      Addr pastEnd = segment.addr(8);
      expectRefusedT(() -> subwordAt(sw8, pastEnd, 0L, 1L),
          "negative subword8 out-of-span refuses");
    }
  }

  public static void main(String[] args) throws Throwable {
    for (Row row : ROWS) {
      regressionNullBuilder(row);
    }
    for (Row row : ROWS) {
      regressionNullArrays(row);
    }
    for (Row row : ROWS) {
      regressionAuditProbe(row);
    }
    for (Row row : ROWS) {
      regressionArity(row);
    }
    for (Row row : ROWS) {
      regressionNegSlot(row);
    }
    for (Row row : ROWS) {
      positiveEmit(row);
    }
    for (Row row : ROWS) {
      negativeShapes(row);
    }
    arrayLegs();
    arrayWidthLeg();
    byteLegs();
    narrowLegs();
    subwordLegs();
    negativeStubLegs();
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


def _works(java: Path) -> bool:
    """Probe that a candidate java actually runs (rejects OS stubs)."""
    try:
        proc = subprocess.run(
            [str(java), "-version"], stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=60, check=False)
    except OSError:
        return False
    if proc.returncode != 0:
        return False
    return "version" in proc.stderr.decode("utf-8", "replace").lower()


def _java() -> str:
    """Resolve a working pinned Temurin JDK (JAVA_HOME first, then PATH)."""
    cands: list[Path] = []
    home = os.environ.get("JAVA_HOME", "")
    if home:
        cands.append(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found is not None:
        cands.append(Path(found))
    try:
        cands += sorted((p / "bin" / "java")
                        for p in Path("/nix/store").glob("*-temurin-bin-*")
                        if (p / "bin" / "java").is_file())
    except OSError:
        pass
    for cand in cands:
        if cand.is_file() and _works(cand):
            return str(cand)
    raise unittest.SkipTest("no working java runtime available")


_HARNESS_OUT: dict[str, str] = {}


def _harness_out() -> str:
    """Build compiler, compile the scratch probe, run it; cache stdout."""
    if "out" in _HARNESS_OUT:
        return _HARNESS_OUT["out"]
    java = _java()
    build_root = ROOT / ".build"
    for mod in ("rts", "compiler"):
        if not (build_root / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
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
    tmp = Path(tempfile.mkdtemp(prefix="w199-array-cas-"))
    (tmp / "W199ArrayCasProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W199ArrayCasProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "-Xverify:all", "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp + ":" + str(classes), "W199ArrayCasProbe"],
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


def _run_check(cls: str, *argv: str) -> str:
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
        [java, "-Xverify:all", "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp, cls, *argv],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stderr=%s"
            % (cls, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    return proc.stdout.decode("utf-8", "replace")


def _refuse_builder_block(text: str) -> Iterator[str]:
    """Extract a refuse builder body (checked helpers stay lean)."""
    for name in ("refuseArity", "refuseBuilder", "refuseSlot"):
        match = re.search(r"private static IllegalArgumentException " + name
                          + r"\(.*?\{.*?\n  \}", text, re.DOTALL)
        if match is None:
            raise AssertionError(name + " builder missing")
        yield match.group(0)


class ArrayCasFamilyFiles(unittest.TestCase):
    def test_guards_present_and_total(self) -> None:
        """Every array/bytearray/CAS row is null/arity/slot-guarded."""
        for path in (ARRAY_FAMILY, BYTEARRAY_FAMILY,
                     NARROW_FAMILY, SUBWORD_FAMILY):
            text = path.read_text(encoding="utf-8")
            for needle in ("slotCount", "refuseBuilder", "refuseSlot",
                           "requireSlots", 'checked(String op'):
                self.assertIn(needle, text,
                              "%s missing in %s" % (needle, path.name))
        array = ARRAY_FAMILY.read_text(encoding="utf-8")
        for op in ARRAY_ROWS:
            self.assertIn('"%s"' % op, array, "lost row: " + op)
        bytearray = BYTEARRAY_FAMILY.read_text(encoding="utf-8")
        for op in BYTEARRAY_ROWS:
            self.assertIn('"%s"' % op, bytearray, "lost row: " + op)
        for path, rows in ((NARROW_FAMILY, NARROW_ROWS),
                           (SUBWORD_FAMILY, SUBWORD_ROWS)):
            text = path.read_text(encoding="utf-8")
            for op in rows:
                self.assertIn('"%s"' % op, text, "lost row: " + op)
        for path in (ARRAY_FAMILY, BYTEARRAY_FAMILY,
                     NARROW_FAMILY, SUBWORD_FAMILY):
            text = path.read_text(encoding="utf-8")
            self.assertIn("codegenOwned", text)
            self.assertIn("NO_CODEGEN_OWNED", text)

    def test_cold_builder_concat_shape(self) -> None:
        """Cold builders assemble with .concat, never + (zero invokedynamic)."""
        for path in (ARRAY_FAMILY, BYTEARRAY_FAMILY,
                     NARROW_FAMILY, SUBWORD_FAMILY):
            text = path.read_text(encoding="utf-8")
            for block in _refuse_builder_block(text):
                self.assertNotIn(" + ", block.split("return ", 1)[1],
                                 "string-plus in cold builder: %s" % path.name)

    def test_exact_refusal_text(self) -> None:
        """Refusal texts keep the pinned attribution shape (byte-identical)."""
        array = ARRAY_FAMILY.read_text(encoding="utf-8")
        self.assertIn('"array ".concat(op).concat(" emitter physical slot arity: saw (")',
                      array)
        self.assertIn('"array ".concat(op).concat(" emitter null CodeBuilder")',
                      array)
        self.assertIn('"array ".concat(op).concat(" emitter bad physical slot: saw ")',
                      array)
        bytearray = BYTEARRAY_FAMILY.read_text(encoding="utf-8")
        self.assertIn('"bytearray ".concat(op).concat(" emitter physical slot arity: saw (")',
                      bytearray)
        narrow = NARROW_FAMILY.read_text(encoding="utf-8")
        self.assertIn('"narrowbacas ".concat(op).concat(" emitter physical slot arity: saw (")',
                      narrow)
        subword = SUBWORD_FAMILY.read_text(encoding="utf-8")
        self.assertIn('"subwordaddrcas ".concat(op).concat(" emitter physical slot arity: saw (")',
                      subword)
        self.assertIn('"subwordaddrcas ".concat(op).concat(" emitter null CodeBuilder")',
                      subword)


class ArrayCasRegression(unittest.TestCase):
    def test_malformed_slots_refuse_with_attribution(self) -> None:
        """Regression: null/arity/slot/probe schedules refuse naming the op."""
        out = _harness_out()
        rows = dict(ARRAY_ROWS, **BYTEARRAY_ROWS,
                    **NARROW_ROWS, **SUBWORD_ROWS)
        for op in rows:
            for leg in ("regression null-builder ",
                        "regression null-args ",
                        "regression null-results ",
                        "regression audit-probe ",
                        "regression truncated-refusal ",
                        "regression surplus-refusal ",
                        "regression negative-slot ",
                        "regression negative-result-slot "):
                self.assertIn("ok w199-array-cas: " + leg + op, out,
                              leg.strip() + " leg failed for %s:\n%s"
                              % (op, out[-3000:]))
            if rows[op][1] >= 1:
                self.assertIn(
                    "ok w199-array-cas: regression truncated-result-refusal %s"
                    % op, out,
                    "regression truncated-result leg failed for %s:\n%s"
                    % (op, out[-3000:]))
        self.assertIn("ALL OK", out)


class ArrayCasPositive(unittest.TestCase):
    def test_valid_shapes_emit_and_run(self) -> None:
        """Positive (+): valid arities emit; valid edge programs run exactly."""
        out = _harness_out()
        for op in list(ARRAY_ROWS) + list(BYTEARRAY_ROWS) \
                + list(NARROW_ROWS) + list(SUBWORD_ROWS):
            self.assertIn("ok w199-array-cas: positive emit " + op, out,
                          "positive emit failed for " + op)
        for leg in ("positive array new-filled read",
                    "positive array write-read roundtrip",
                    "positive array sizeof",
                    "positive array cas win",
                    "positive array cas lose",
                    "positive array frozen-alias forward memmove",
                    "positive array src stays frozen",
                    "positive array frozen-alias reverse memmove",
                    "positive array zero-len end-exact",
                    "positive smallarray write-read",
                    "positive smallarray cas win",
                    "positive array shrink-then-size",
                    "positive array count overflow refuses",
                    "positive byte write-read roundtrip",
                    "positive byte sizeof",
                    "positive byte set fill",
                    "positive byte set low-8 truncation",
                    "positive byte same-buffer forward memmove",
                    "positive byte same-buffer reverse memmove",
                    "positive byte zero-len end-exact",
                    "positive byte resize-then-size",
                    "positive byte compare equal",
                    "positive byte compare unequal",
                    "positive narrow8 cas win",
                    "positive narrow8 cas loss witness",
                    "positive narrow8 truncation witness",
                    "positive narrow16 cas win",
                    "positive narrow16 cas loss witness",
                    "positive subword8 cas win",
                    "positive subword8 cas loss witness",
                    "positive subword8 mask truncation",
                    "positive subword16 cas win",
                    "positive subword16 masked loss witness"):
            self.assertIn("ok w199-array-cas: " + leg, out,
                          "positive leg missing: " + leg)
        # The repo emit/verify/run checks for the touched rows stay green.
        size = _run_check("ghcjvm.compiler.ArraySizeCheck")
        self.assertIn("PASS cases=", size)
        view = _run_check("ghcjvm.compiler.ArrayViewCheck")
        self.assertIn("PASS cases=", view)
        narrow = _run_check("ghcjvm.compiler.NarrowByteArrayCasFamilyCheck",
                            "family")
        self.assertIn("ok narrowbacas classfile shape for two rows", narrow)
        narrow_rt = _run_check("ghcjvm.compiler.NarrowByteArrayCasFamilyCheck",
                               "runtime")
        self.assertIn("ok narrowbacas runtime", narrow_rt)
        subword = _run_check("ghcjvm.compiler.SubwordAddrCasFamilyCheck",
                             "family")
        self.assertIn("ok subwordaddrcas classfile shape for two rows", subword)
        subword_rt = _run_check("ghcjvm.compiler.SubwordAddrCasFamilyCheck",
                                "runtime")
        self.assertIn("ok subwordaddrcas runtime native CAS witnesses",
                      subword_rt)


class ArrayCasNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): corrupt schedules refuse fail-closed."""
        out = _harness_out()
        rows = dict(ARRAY_ROWS, **BYTEARRAY_ROWS,
                    **NARROW_ROWS, **SUBWORD_ROWS)
        for op in rows:
            for leg in ("negative oversized-args ",
                        "negative oversized-results ",
                        "negative empty-slots "):
                self.assertIn("ok w199-array-cas: " + leg + op, out,
                              "negative leg missing: " + leg + op)
        for leg in ("negative array read negative-index refuses",
                    "negative array read past-end refuses",
                    "negative array read null-carrier refuses",
                    "negative array copy src overrun refuses",
                    "negative array copy dst overrun refuses",
                    "negative array copy negative-count refuses",
                    "negative array copy count-overflow refuses",
                    "negative array shrink-grow refuses",
                    "negative array new negative-size refuses",
                    "negative byte index negative refuses",
                    "negative byte index past-end refuses",
                    "negative byte copy negative-count refuses",
                    "negative byte copy overrun refuses",
                    "negative byte set overrun refuses",
                    "negative byte set length-overflow refuses",
                    "negative narrow8 oob-index refuses",
                    "negative narrow8 huge-index refuses",
                    "negative oob no mutation",
                    "negative subword16 misaligned refuses",
                    "negative subword8 out-of-span refuses"):
            self.assertIn("ok w199-array-cas: " + leg, out,
                          "negative leg missing: " + leg)


if __name__ == "__main__":
    unittest.main()

