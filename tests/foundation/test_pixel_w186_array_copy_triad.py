# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel array-copy slice (w186-03).

Defect: ``ByteArrayFamily`` and ``ByteArrayPointerFamily`` guarded every
freeze/thaw/clone/copy row with a ``checked()`` arity guard, but assembled
the cold refusal with ``+`` string concatenation (an ``invokedynamic`` in
the checked helper), against the ``.concat(...)`` house style of the
``ArrayFamily``/``BulkFamily`` precedent. The array/``ByteArray``
freeze/thaw/clone/copy overlap contract (same-array memmove, the
``NonOverlapping`` disjoint-spans promise) and the ``Addr``-pointer
pinned-carrier contract (frozen-only index views, mutable-only
read/write lanes, heap/foreign refusal) had no slice-level triad pinning
them fail-closed through the emitted paths.

Fix: both ``refuseArity`` builders use ``.concat`` chains (zero
``invokedynamic`` in hot paths or checked helpers; byte-identical
messages); the copy triples keep their pinned single-instance sharing.
Ships the ``+`` / ``-`` / regression triad below.

* Regression: truncated and surplus slot arrays for all 29
  freeze/thaw/clone/copy rows refuse with an attributed
  ``IllegalArgumentException`` naming the arity (the primop name; the
  shared ``copy`` entry for the bytearray copy triple, per the pinned
  instance-sharing shape; the ``self:freeze``/``self:thaw`` entries for
  the bytearray unsafe rows).
* Positive (+): valid slot shapes emit without refusal; valid edge
  programs run exactly — full copies land through the emitted stubs,
  zero-length copies at end-exact offsets are silent no-ops,
  same-array overlaps keep memmove semantics, ``cloneSlice`` at
  end-exact offset yields the empty array, freeze/thaw views carry the
  frozen flag and stay independent, zero pointer cells load null, and
  ``compareByteArrays#`` orders bytes unsigned.
* Negative (-): corrupt schedules refuse fail-closed — negative/past-end
  offsets and counts on every copy/clone/compare/set path, cross-profile
  (mutable/frozen) and unpinned (heap/foreign) carriers on every pointer
  row, unaligned ``Word8As`` offsets, and partial-cell spans.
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

ARRAY_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "ArrayFamily.java")
BYTEARRAY_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                    / "compiler" / "ByteArrayFamily.java")
POINTER_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                  / "compiler" / "ByteArrayPointerFamily.java")

# op -> (physical arg slots, physical result slots), per the Primops Spec
# shapes (State# is zero-width and elided from both arrays).
ARRAY_ROWS = {
    "freezeArray#": (3, 1),
    "freezeSmallArray#": (3, 1),
    "cloneArray#": (3, 1),
    "cloneSmallArray#": (3, 1),
    "cloneMutableArray#": (3, 1),
    "cloneSmallMutableArray#": (3, 1),
    "thawArray#": (3, 1),
    "thawSmallArray#": (3, 1),
    "unsafeFreezeArray#": (1, 1),
    "unsafeFreezeSmallArray#": (1, 1),
    "unsafeThawArray#": (1, 1),
    "unsafeThawSmallArray#": (1, 1),
    "copyArray#": (5, 0),
    "copySmallArray#": (5, 0),
    "copyMutableArray#": (5, 0),
    "copySmallMutableArray#": (5, 0),
}

# op -> (physical arg slots, physical result slots, refusal attribution).
# The copy triple shares one checked emitter instance (pinned by the
# PerfCodegen*B3Check regression-share-copy-triple legs), so its refusal
# names the shared ``copy`` entry; the unsafe rows name their entries.
BYTEARRAY_ROWS = {
    "copyByteArray#": (5, 0, "copy"),
    "copyMutableByteArray#": (5, 0, "copy"),
    "copyMutableByteArrayNonOverlapping#": (5, 0, "copy"),
    "compareByteArrays#": (5, 1, "compareByteArrays#"),
    "setByteArray#": (4, 0, "setByteArray#"),
    "unsafeFreezeByteArray#": (1, 1, "self:freeze"),
    "unsafeThawByteArray#": (1, 1, "self:thaw"),
}

POINTER_ROWS = {
    "indexAddrArray#": (2, 1),
    "readAddrArray#": (2, 1),
    "indexWord8ArrayAsAddr#": (2, 1),
    "readWord8ArrayAsAddr#": (2, 1),
    "writeAddrArray#": (3, 0),
    "writeWord8ArrayAsAddr#": (3, 0),
}

HARNESS_JAVA = r"""
import ghcjvm.compiler.ArrayFamily;
import ghcjvm.compiler.ByteArrayFamily;
import ghcjvm.compiler.ByteArrayPointerFamily;
import ghcjvm.compiler.Primops;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.HsArray;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;

public final class W186ArrayCopyProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w186-array-copy: " + name);
    } else {
      System.out.println("FAIL w186-array-copy: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  record Row(String op, int fam, int args, int results, String attribution) {}

  static final List<Row> ROWS = List.of(
      new Row("freezeArray#", 0, 3, 1, "freezeArray#"),
      new Row("freezeSmallArray#", 0, 3, 1, "freezeSmallArray#"),
      new Row("cloneArray#", 0, 3, 1, "cloneArray#"),
      new Row("cloneSmallArray#", 0, 3, 1, "cloneSmallArray#"),
      new Row("cloneMutableArray#", 0, 3, 1, "cloneMutableArray#"),
      new Row("cloneSmallMutableArray#", 0, 3, 1, "cloneSmallMutableArray#"),
      new Row("thawArray#", 0, 3, 1, "thawArray#"),
      new Row("thawSmallArray#", 0, 3, 1, "thawSmallArray#"),
      new Row("unsafeFreezeArray#", 0, 1, 1, "unsafeFreezeArray#"),
      new Row("unsafeFreezeSmallArray#", 0, 1, 1, "unsafeFreezeSmallArray#"),
      new Row("unsafeThawArray#", 0, 1, 1, "unsafeThawArray#"),
      new Row("unsafeThawSmallArray#", 0, 1, 1, "unsafeThawSmallArray#"),
      new Row("copyArray#", 0, 5, 0, "copyArray#"),
      new Row("copySmallArray#", 0, 5, 0, "copySmallArray#"),
      new Row("copyMutableArray#", 0, 5, 0, "copyMutableArray#"),
      new Row("copySmallMutableArray#", 0, 5, 0, "copySmallMutableArray#"),
      new Row("copyByteArray#", 1, 5, 0, "copy"),
      new Row("copyMutableByteArray#", 1, 5, 0, "copy"),
      new Row("copyMutableByteArrayNonOverlapping#", 1, 5, 0, "copy"),
      new Row("compareByteArrays#", 1, 5, 1, "compareByteArrays#"),
      new Row("setByteArray#", 1, 4, 0, "setByteArray#"),
      new Row("unsafeFreezeByteArray#", 1, 1, 1, "self:freeze"),
      new Row("unsafeThawByteArray#", 1, 1, 1, "self:thaw"),
      new Row("indexAddrArray#", 2, 2, 1, "indexAddrArray#"),
      new Row("readAddrArray#", 2, 2, 1, "readAddrArray#"),
      new Row("indexWord8ArrayAsAddr#", 2, 2, 1, "indexWord8ArrayAsAddr#"),
      new Row("readWord8ArrayAsAddr#", 2, 2, 1, "readWord8ArrayAsAddr#"),
      new Row("writeAddrArray#", 2, 3, 0, "writeAddrArray#"),
      new Row("writeWord8ArrayAsAddr#", 2, 3, 0, "writeWord8ArrayAsAddr#"));

  static Primops.Emitter emitterOf(Row row) {
    Primops.Emitter e;
    if (row.fam() == 0) {
      e = new ArrayFamily().emitters().get(row.op());
    } else if (row.fam() == 1) {
      e = new ByteArrayFamily().emitters().get(row.op());
    } else {
      e = new ByteArrayPointerFamily().emitters().get(row.op());
    }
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

  static String emitWith(Row row, int args, int results) {
    try {
      ClassDesc cd = ClassDesc.of("w186.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      Primops.Emitter e = emitterOf(row);
      ClassFile.of().build(cd, clb -> clb.withMethodBody(
          "p", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, slots(args), slots(results));
            cb.return_();
          }));
      return "emitted";
    } catch (IllegalArgumentException expected) {
      return "IAE:" + expected.getMessage();
    } catch (Throwable t) {
      return t.getClass().getName() + ":" + t.getMessage();
    }
  }

  static void regressionArity(Row row) {
    String truncated = emitWith(row, row.args() - 1, row.results());
    boolean okTrunc = truncated.startsWith("IAE:") && truncated.contains("arity")
        && truncated.contains(row.attribution());
    check(okTrunc, "regression truncated-refusal " + row.op(), "saw " + truncated);
    String wide = emitWith(row, row.args() + 1, row.results());
    String tall = emitWith(row, row.args(), row.results() + 1);
    boolean okSurplus = wide.startsWith("IAE:") && wide.contains(row.attribution())
        && tall.startsWith("IAE:") && tall.contains(row.attribution());
    check(okSurplus, "regression surplus-refusal " + row.op(),
        "saw (" + wide + ") / (" + tall + ")");
  }

  static void positiveEmit(Row row) {
    String verdict = emitWith(row, row.args(), row.results());
    check("emitted".equals(verdict), "positive emit " + row.op(), "saw " + verdict);
  }

  interface ThrowingRunnable {
    void run() throws Throwable;
  }

  static void expectRefused(Runnable r, String name) {
    try {
      r.run();
      check(false, name, "no refusal");
    } catch (IndexOutOfBoundsException | ArithmeticException
        | IllegalArgumentException ex) {
      check(true, name, "");
    } catch (Throwable t) {
      check(false, name, "wrong exception: " + t);
    }
  }

  static void expectRefusedT(ThrowingRunnable r, String name) {
    try {
      r.run();
      check(false, name, "no refusal");
    } catch (IndexOutOfBoundsException | ArithmeticException
        | IllegalArgumentException | IllegalStateException ex) {
      check(true, name, "");
    } catch (Throwable t) {
      check(false, name, "wrong exception: " + t);
    }
  }

  static MethodHandle emitArrayCopy(String op) throws Throwable {
    Primops.Emitter e = new ArrayFamily().emitters().get(op);
    ClassDesc cd = ClassDesc.of("W186ArrayCopyStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
        ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
        ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          e.emit(cb, new int[] {0, 1, 3, 4, 6}, new int[] {});
          cb.return_();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed: " + op);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(void.class, Object.class, long.class,
            Object.class, long.class, long.class));
  }

  static MethodHandle emitArrayView(String op) throws Throwable {
    Primops.Emitter e = new ArrayFamily().emitters().get(op);
    ClassDesc cd = ClassDesc.of("W186ArrayViewStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
        ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          e.emit(cb, new int[] {0, 1, 3}, new int[] {5});
          cb.aload(5);
          cb.areturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed: " + op);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(Object.class, Object.class, long.class, long.class));
  }

  static MethodHandle emitArrayRef(String op) throws Throwable {
    Primops.Emitter e = new ArrayFamily().emitters().get(op);
    ClassDesc cd = ClassDesc.of("W186ArrayRefStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          e.emit(cb, new int[] {0}, new int[] {1});
          cb.aload(1);
          cb.areturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed: " + op);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(Object.class, Object.class));
  }

  static HsArray distinct(int n, String prefix) {
    HsArray a = HsArray.newFilled(n, prefix + "-0");
    for (int i = 0; i < n; i++) {
      a.write(i, prefix + "-" + i);
    }
    return a;
  }

  static void arrayCopyLegs() throws Throwable {
    MethodHandle copy = emitArrayCopy("copyArray#");
    MethodHandle copyMut = emitArrayCopy("copyMutableArray#");
    HsArray frozen = distinct(5, "s").freezeCopy();
    HsArray dest = distinct(5, "d");
    copy.invokeExact((Object) frozen, 0L, (Object) dest, 0L, 5L);
    boolean lands = true;
    for (int i = 0; i < 5; i++) {
      lands &= ("s-" + i).equals(dest.read(i));
    }
    check(lands, "positive arraycopy full lands", "");
    check(frozen.isFrozen(), "positive arraycopy src stays frozen", "");
    copy.invokeExact((Object) frozen, 5L, (Object) dest, 5L, 0L);
    check(true, "positive arraycopy zero-len end-exact", "");
    HsArray m = distinct(5, "m");
    copyMut.invokeExact((Object) m, 0L, (Object) m, 1L, 4L);
    check("m-0".equals(m.read(1)) && "m-3".equals(m.read(4)),
        "positive arraycopy same-array overlap memmove", m.read(1) + "/" + m.read(4));
    HsArray m2 = distinct(5, "n");
    copyMut.invokeExact((Object) m2, 1L, (Object) m2, 0L, 4L);
    check("n-1".equals(m2.read(0)) && "n-4".equals(m2.read(3)),
        "positive arraycopy same-array overlap reverse", m2.read(0) + "/" + m2.read(3));
  }

  static void arrayViewLegs() throws Throwable {
    HsArray src = distinct(8, "v").freezeCopy();
    MethodHandle clone = emitArrayView("cloneArray#");
    HsArray empty = (HsArray) ((Object) clone.invokeExact((Object) src, 8L, 0L));
    check(empty.length() == 0, "positive clone end-exact empty", "len=" + empty.length());
    HsArray got = (HsArray) ((Object) clone.invokeExact((Object) src, 2L, 3L));
    check(got.length() == 3 && got.isFrozen()
        && "v-2".equals(got.read(0)) && "v-4".equals(got.read(2)),
        "positive clone frozen contents", "");
    MethodHandle freeze = emitArrayView("freezeArray#");
    HsArray mut = distinct(8, "f");
    HsArray fr = (HsArray) ((Object) freeze.invokeExact((Object) mut, 2L, 3L));
    check(fr.isFrozen() && fr.length() == 3
        && "f-2".equals(fr.read(0)) && "f-4".equals(fr.read(2)),
        "positive freeze slice frozen contents", "");
    MethodHandle thaw = emitArrayView("thawArray#");
    HsArray th = (HsArray) ((Object) thaw.invokeExact((Object) src, 1L, 4L));
    check(!th.isFrozen() && th.length() == 4 && "v-1".equals(th.read(0)),
        "positive thaw slice mutable contents", "");
    th.write(0, "changed");
    check("v-1".equals(src.read(1)), "positive thaw independence", "");
    MethodHandle cloneMut = emitArrayView("cloneMutableArray#");
    HsArray cm = (HsArray) ((Object) cloneMut.invokeExact((Object) mut, 0L, 8L));
    check(!cm.isFrozen() && "f-7".equals(cm.read(7)),
        "positive clonemutable contents", "");
    cm.write(7, "changed");
    check("f-7".equals(mut.read(7)), "positive clonemutable independence", "");
    MethodHandle ufreeze = emitArrayRef("unsafeFreezeArray#");
    MethodHandle uthaw = emitArrayRef("unsafeThawArray#");
    HsArray live = distinct(3, "u");
    HsArray fz = (HsArray) ((Object) ufreeze.invokeExact((Object) live));
    check(fz.isFrozen() && "u-2".equals(fz.read(2)),
        "positive unsafefreeze flags frozen", "");
    HsArray th2 = (HsArray) ((Object) uthaw.invokeExact((Object) fz));
    check(!th2.isFrozen() && th2 == fz, "positive unsafethaw alias mutable", "");
  }

  static MethodHandle emitByteCopy(String op) throws Throwable {
    Primops.Emitter e = new ByteArrayFamily().emitters().get(op);
    ClassDesc cd = ClassDesc.of("W186ByteCopyStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
        ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
        ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          e.emit(cb, new int[] {0, 1, 3, 4, 6}, new int[] {});
          cb.return_();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed: " + op);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(void.class, Object.class, long.class,
            Object.class, long.class, long.class));
  }

  static MethodHandle emitByteCompare() throws Throwable {
    Primops.Emitter e = new ByteArrayFamily().emitters().get("compareByteArrays#");
    ClassDesc cd = ClassDesc.of("W186ByteCompareStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
        ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
        ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          e.emit(cb, new int[] {0, 1, 3, 4, 6}, new int[] {8});
          cb.lload(8);
          cb.lreturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed: compareByteArrays#");
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, Object.class, long.class,
            Object.class, long.class, long.class));
  }

  static MethodHandle emitByteSet() throws Throwable {
    Primops.Emitter e = new ByteArrayFamily().emitters().get("setByteArray#");
    ClassDesc cd = ClassDesc.of("W186ByteSetStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
        ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          e.emit(cb, new int[] {0, 1, 3, 5}, new int[] {});
          cb.return_();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed: setByteArray#");
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(void.class, Object.class, long.class, long.class, long.class));
  }

  static MethodHandle emitByteRef(String op) throws Throwable {
    Primops.Emitter e = new ByteArrayFamily().emitters().get(op);
    ClassDesc cd = ClassDesc.of("W186ByteRefStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          e.emit(cb, new int[] {0}, new int[] {1});
          cb.aload(1);
          cb.areturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed: " + op);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(Object.class, Object.class));
  }

  static void byteCopyLegs() throws Throwable {
    MethodHandle copy = emitByteCopy("copyByteArray#");
    MethodHandle copyNo = emitByteCopy("copyMutableByteArrayNonOverlapping#");
    ByteArray src = ByteArrayOps.newByteArray(8);
    ByteArray dst = ByteArrayOps.newByteArray(8);
    ByteArrayOps.set(src, 0, 8, 0xAB);
    copy.invokeExact((Object) src, 0L, (Object) dst, 0L, 8L);
    check(ByteArrayOps.compare(src, 0, dst, 0, 8) == 0,
        "positive bytecopy full lands", "");
    copy.invokeExact((Object) src, 8L, (Object) dst, 8L, 0L);
    check(true, "positive bytecopy zero-len end-exact", "");
    ByteArray d2 = ByteArrayOps.newByteArray(8);
    copy.invokeExact((Object) src, 0L, (Object) d2, 2L, 6L);
    check(ByteArrayOps.compare(src, 0, d2, 2, 6) == 0,
        "positive bytecopy overlap window", "");
    ByteArray d3 = ByteArrayOps.newByteArray(8);
    ByteArrayOps.set(d3, 0, 8, 0);
    copyNo.invokeExact((Object) src, 1L, (Object) d3, 2L, 4L);
    check(ByteArrayOps.compare(src, 1, d3, 2, 4) == 0,
        "positive nonoverlapping row copies", "");
    MethodHandle cmp = emitByteCompare();
    long eq = (long) cmp.invokeExact((Object) src, 0L, (Object) src, 0L, 8L);
    check(eq == 0, "positive compare self equal", "got " + eq);
    long zero = (long) cmp.invokeExact((Object) src, 8L, (Object) src, 8L, 0L);
    check(zero == 0, "positive compare zero-len end-exact", "got " + zero);
    ByteArray hi = ByteArrayOps.newByteArray(4);
    ByteArray lo = ByteArrayOps.newByteArray(4);
    ByteArrayOps.set(hi, 0, 4, 0xFF);
    ByteArrayOps.set(lo, 0, 4, 0x01);
    long order = (long) cmp.invokeExact((Object) hi, 0L, (Object) lo, 0L, 4L);
    check(order > 0, "positive compare unsigned order", "got " + order);
    MethodHandle set = emitByteSet();
    ByteArray f = ByteArrayOps.newByteArray(8);
    ByteArray want = ByteArrayOps.newByteArray(8);
    ByteArrayOps.set(f, 0, 8, 0);
    ByteArrayOps.set(want, 0, 8, 0);
    ByteArrayOps.set(want, 2, 3, 7);
    set.invokeExact((Object) f, 2L, 3L, 7L);
    check(ByteArrayOps.compare(f, 0, want, 0, 8) == 0,
        "positive set fills range", "");
    set.invokeExact((Object) f, 8L, 0L, 9L);
    check(ByteArrayOps.compare(f, 0, want, 0, 8) == 0,
        "positive set zero-len end-exact", "");
  }

  static MethodHandle emitPtrRead(String op) throws Throwable {
    Primops.Emitter e = new ByteArrayPointerFamily().emitters().get(op);
    ClassDesc cd = ClassDesc.of("W186PtrReadStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
        ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          e.emit(cb, new int[] {0, 1}, new int[] {3});
          cb.aload(3);
          cb.areturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed: " + op);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(Object.class, Object.class, long.class));
  }

  static MethodHandle emitPtrWrite(String op) throws Throwable {
    Primops.Emitter e = new ByteArrayPointerFamily().emitters().get(op);
    ClassDesc cd = ClassDesc.of("W186PtrWriteStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
        ConstantDescs.CD_long, ConstantDescs.CD_Object);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          e.emit(cb, new int[] {0, 1, 3}, new int[] {});
          cb.return_();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed: " + op);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(void.class, Object.class, long.class, Object.class));
  }

  static Addr readAddr(MethodHandle mh, Object carrier, long off) throws Throwable {
    return (Addr) ((Object) mh.invokeExact(carrier, off));
  }

  static void writeAddr(MethodHandle mh, Object carrier, long off, Addr v) throws Throwable {
    mh.invokeExact(carrier, off, (Object) v);
  }

  static void pointerLegs() throws Throwable {
    MethodHandle indexAddr = emitPtrRead("indexAddrArray#");
    MethodHandle readAddrMH = emitPtrRead("readAddrArray#");
    MethodHandle indexWord8 = emitPtrRead("indexWord8ArrayAsAddr#");
    MethodHandle readWord8 = emitPtrRead("readWord8ArrayAsAddr#");
    MethodHandle writeAddrMH = emitPtrWrite("writeAddrArray#");
    MethodHandle writeWord8 = emitPtrWrite("writeWord8ArrayAsAddr#");
    ByteArray mutable = new ByteArray(32, true);
    ByteArray frozen = new ByteArray(32, true).freeze();
    check(readAddr(readAddrMH, mutable, 0).eq(Addr.nullAddr()),
        "positive read zero null", "");
    check(readAddr(readWord8, mutable, 8).eq(Addr.nullAddr()),
        "positive readword8 zero null", "");
    check(readAddr(indexAddr, frozen, 0).eq(Addr.nullAddr()),
        "positive index zero null", "");
    check(readAddr(indexWord8, frozen, 8).eq(Addr.nullAddr()),
        "positive indexword8 zero null", "");
    expectRefusedT(() -> readAddr(indexAddr, mutable, 0),
        "negative index refuses mutable");
    expectRefusedT(() -> readAddr(indexWord8, mutable, 8),
        "negative indexword8 refuses mutable");
    expectRefusedT(() -> readAddr(readAddrMH, frozen, 0),
        "negative read refuses frozen");
    expectRefusedT(() -> readAddr(readWord8, frozen, 8),
        "negative readword8 refuses frozen");
    expectRefusedT(() -> writeAddr(writeAddrMH, frozen, 0, Addr.nullAddr()),
        "negative write refuses frozen");
    expectRefusedT(() -> writeAddr(writeWord8, frozen, 8, Addr.nullAddr()),
        "negative writeword8 refuses frozen");
    ByteArray heapMut = new ByteArray(16);
    ByteArray heapFrozen = new ByteArray(16).freeze();
    expectRefusedT(() -> readAddr(indexAddr, heapFrozen, 0),
        "negative index refuses heap");
    expectRefusedT(() -> readAddr(readAddrMH, heapMut, 0),
        "negative read refuses heap");
    expectRefusedT(() -> writeAddr(writeAddrMH, heapMut, 0, Addr.nullAddr()),
        "negative write refuses heap");
    expectRefusedT(() -> readAddr(indexAddr, "nope", 0),
        "negative index refuses foreign");
    expectRefusedT(() -> readAddr(readAddrMH, "nope", 0),
        "negative read refuses foreign");
    expectRefusedT(() -> readAddr(indexWord8, "nope", 8),
        "negative indexword8 refuses foreign");
    expectRefusedT(() -> readAddr(readWord8, "nope", 8),
        "negative readword8 refuses foreign");
    expectRefusedT(() -> writeAddr(writeAddrMH, "nope", 0, Addr.nullAddr()),
        "negative write refuses foreign");
    expectRefusedT(() -> writeAddr(writeWord8, "nope", 8, Addr.nullAddr()),
        "negative writeword8 refuses foreign");
    expectRefusedT(() -> readAddr(readWord8, mutable, 1),
        "negative readword8 unaligned");
    expectRefusedT(() -> readAddr(indexWord8, frozen, 1),
        "negative indexword8 unaligned");
    expectRefusedT(() -> readAddr(readAddrMH, mutable, 4),
        "negative read past-end");
    expectRefusedT(() -> readAddr(indexAddr, frozen, 4),
        "negative index past-end");
    expectRefusedT(() -> readAddr(readWord8, mutable, 32),
        "negative readword8 past-end");
    expectRefusedT(() -> readAddr(readAddrMH, mutable, -1),
        "negative read negative");
    ByteArray narrow = new ByteArray(12, true);
    expectRefusedT(() -> readAddr(readAddrMH, narrow, 1),
        "negative read partial cell");
    expectRefusedT(() -> writeAddr(writeAddrMH, mutable, 4, Addr.nullAddr()),
        "negative write past-end");
    writeAddr(writeAddrMH, mutable, 1, Addr.nullAddr());
    check(readAddr(readAddrMH, mutable, 1).eq(Addr.nullAddr()),
        "positive writeread null roundtrip", "");
    writeAddr(writeWord8, mutable, 16, Addr.nullAddr());
    check(readAddr(readWord8, mutable, 16).eq(Addr.nullAddr()),
        "positive writeword8read null roundtrip", "");
    MethodHandle bfreeze = emitByteRef("unsafeFreezeByteArray#");
    MethodHandle bthaw = emitByteRef("unsafeThawByteArray#");
    ByteArray pm = new ByteArray(16, true);
    Object frz = (Object) bfreeze.invokeExact((Object) pm);
    expectRefusedT(() -> readAddr(readAddrMH, frz, 0),
        "negative frozen bytearray refuses read");
    check(readAddr(indexAddr, frz, 0).eq(Addr.nullAddr()),
        "positive frozen bytearray index null", "");
    Object th = (Object) bthaw.invokeExact(frz);
    check(readAddr(readAddrMH, th, 0).eq(Addr.nullAddr()),
        "positive thawed bytearray read null", "");
  }

  static void negativeLegs() {
    HsArray src = distinct(5, "s").freezeCopy();
    HsArray dst = distinct(5, "d");
    expectRefused(() -> src.copyTo(dst, -1, 0, 1), "negative arraycopy src negative");
    expectRefused(() -> src.copyTo(dst, 0, -1, 1), "negative arraycopy dst negative");
    expectRefused(() -> src.copyTo(dst, 0, 0, -1), "negative arraycopy negative count");
    expectRefused(() -> src.copyTo(dst, 3, 0, 3), "negative arraycopy src overrun");
    expectRefused(() -> src.copyTo(dst, 0, 3, 3), "negative arraycopy dst overrun");
    expectRefused(() -> src.copyTo(dst, 6, 0, 0),
        "negative arraycopy src past-end zero-len");
    expectRefused(() -> src.copyTo(dst, 0, 6, 0),
        "negative arraycopy dst past-end zero-len");
    expectRefused(() -> src.cloneSlice(6, 0), "negative clone past-end");
    expectRefused(() -> src.cloneSlice(0, -1), "negative clone negative count");
    expectRefused(() -> src.cloneSlice(4, 2), "negative clone overrun");
    expectRefused(() -> src.freezeSlice(4, 2), "negative freeze overrun");
    expectRefused(() -> src.freezeSlice(-1, 1), "negative freeze negative");
    ByteArray a = ByteArrayOps.newByteArray(8);
    ByteArray b = ByteArrayOps.newByteArray(8);
    expectRefused(() -> ByteArrayOps.copy(a, -1, b, 0, 1),
        "negative bytecopy src negative");
    expectRefused(() -> ByteArrayOps.copy(a, 0, b, 0, -1),
        "negative bytecopy negative count");
    expectRefused(() -> ByteArrayOps.copy(a, 5, b, 0, 4), "negative bytecopy overrun");
    expectRefused(() -> ByteArrayOps.copy(a, 9, b, 0, 0),
        "negative bytecopy past-end zero-len");
    expectRefused(() -> ByteArrayOps.compare(a, 9, b, 0, 0),
        "negative compare past-end zero-len");
    expectRefused(() -> ByteArrayOps.compare(a, 0, b, 0, -1),
        "negative compare negative count");
    expectRefused(() -> ByteArrayOps.set(a, 9, 0, 7), "negative set past-end zero-len");
    expectRefused(() -> ByteArrayOps.set(a, 7, 2, 7), "negative set overrun");
    expectRefused(() -> ByteArrayOps.set(a, 0, -1, 7), "negative set negative len");
  }

  public static void main(String[] args) throws Throwable {
    for (Row row : ROWS) {
      regressionArity(row);
    }
    for (Row row : ROWS) {
      positiveEmit(row);
    }
    arrayCopyLegs();
    arrayViewLegs();
    byteCopyLegs();
    pointerLegs();
    negativeLegs();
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
    # Nix-store fallback (same layout the repo pins via nix develop).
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
    tmp = Path(tempfile.mkdtemp(prefix="w186-array-copy-"))
    (tmp / "W186ArrayCopyProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W186ArrayCopyProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp + ":" + str(classes), "W186ArrayCopyProbe"],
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
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp, cls, *argv],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stderr=%s"
            % (cls, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    return proc.stdout.decode("utf-8", "replace")


def _refuse_builder_block(text: str) -> str:
    """Extract the refuseArity builder body (checked helpers stay lean)."""
    match = re.search(r"private static IllegalArgumentException refuseArity"
                      r"\(.*?\{.*?\n  \}", text, re.DOTALL)
    if match is None:
        raise AssertionError("refuseArity builder missing")
    return match.group(0)


class ArrayCopyFamilyFiles(unittest.TestCase):
    def test_guards_present_and_total(self) -> None:
        """Every freeze/thaw/clone/copy row is arity-guarded."""
        family = ARRAY_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", family)
        self.assertIn("checked(String op", family)
        for op, (want_args, want_results) in ARRAY_ROWS.items():
            needle = 'checked("%s", %d, %d,' % (op, want_args, want_results)
            self.assertIn(needle, family, "unguarded row: " + op)
        sib = BYTEARRAY_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", sib)
        self.assertIn("checked(String op", sib)
        for op, (want_args, want_results, _) in BYTEARRAY_ROWS.items():
            if op in ("copyByteArray#", "copyMutableByteArray#",
                      "copyMutableByteArrayNonOverlapping#",
                      "unsafeFreezeByteArray#", "unsafeThawByteArray#"):
                continue
            needle = 'checked("%s", %d, %d,' % (op, want_args, want_results)
            self.assertIn(needle, sib, "unguarded row: " + op)
        # The unsafe rows share one (1, 1) carrier-preserving shape each.
        self.assertIn('checked("self:" + method, 1, 1,', sib)
        self.assertIn('out.put("unsafeFreezeByteArray#", baSelf("freeze"));', sib)
        self.assertIn('out.put("unsafeThawByteArray#", baSelf("thaw"));', sib)
        # The copy triple shares one checked instance (pinned shape).
        for op in ("copyByteArray#", "copyMutableByteArray#",
                   "copyMutableByteArrayNonOverlapping#"):
            self.assertIn('out.put("%s", copy);' % op, sib,
                          "copy triple de-shared: " + op)
        ptr = POINTER_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", ptr)
        self.assertIn("checked(String op", ptr)
        for op, (want_args, want_results) in POINTER_ROWS.items():
            self.assertIn('"%s"' % op, ptr, "lost row: " + op)
        self.assertIn("checked(name, 2, 1, readEmitter(entry))", ptr)
        self.assertIn("checked(name, 3, 0, writeEmitter(entry))", ptr)

    def test_cold_builder_concat_shape(self) -> None:
        """Cold builders assemble with .concat, never + (zero invokedynamic)."""
        for path in (BYTEARRAY_FAMILY, POINTER_FAMILY):
            block = _refuse_builder_block(path.read_text(encoding="utf-8"))
            self.assertIn("refuseArity", block)
            self.assertNotIn(" + ", block.split("return ", 1)[1],
                             "string-plus in cold builder: %s" % path.name)


class ArrayCopyRegression(unittest.TestCase):
    def test_malformed_slots_refuse_with_arity(self) -> None:
        """Regression: truncated/surplus slots refuse naming arity."""
        out = _harness_out()
        for op in list(ARRAY_ROWS) + list(BYTEARRAY_ROWS) + list(POINTER_ROWS):
            self.assertIn("ok w186-array-copy: regression truncated-refusal %s"
                          % op, out,
                          "regression truncated leg failed for " + op + ":\n"
                          + out[-3000:])
            self.assertIn("ok w186-array-copy: regression surplus-refusal %s"
                          % op, out,
                          "regression surplus leg failed for " + op + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)


class ArrayCopyPositive(unittest.TestCase):
    def test_valid_shapes_emit_and_run(self) -> None:
        """Positive (+): valid arities emit; valid edge programs run exactly."""
        out = _harness_out()
        for op in list(ARRAY_ROWS) + list(BYTEARRAY_ROWS) + list(POINTER_ROWS):
            self.assertIn("ok w186-array-copy: positive emit %s" % op, out,
                          "positive emit failed for " + op)
        for leg in ("positive arraycopy full lands",
                    "positive arraycopy src stays frozen",
                    "positive arraycopy zero-len end-exact",
                    "positive arraycopy same-array overlap memmove",
                    "positive arraycopy same-array overlap reverse",
                    "positive clone end-exact empty",
                    "positive clone frozen contents",
                    "positive freeze slice frozen contents",
                    "positive thaw slice mutable contents",
                    "positive thaw independence",
                    "positive clonemutable contents",
                    "positive clonemutable independence",
                    "positive unsafefreeze flags frozen",
                    "positive unsafethaw alias mutable",
                    "positive bytecopy full lands",
                    "positive bytecopy zero-len end-exact",
                    "positive bytecopy overlap window",
                    "positive nonoverlapping row copies",
                    "positive compare self equal",
                    "positive compare zero-len end-exact",
                    "positive compare unsigned order",
                    "positive set fills range",
                    "positive set zero-len end-exact",
                    "positive read zero null",
                    "positive readword8 zero null",
                    "positive index zero null",
                    "positive indexword8 zero null",
                    "positive writeread null roundtrip",
                    "positive writeword8read null roundtrip",
                    "positive frozen bytearray index null",
                    "positive thawed bytearray read null"):
            self.assertIn("ok w186-array-copy: " + leg, out,
                          "positive leg missing: " + leg)
        # The repo emit/run legs for the touched rows stay green.
        size = _run_check("ghcjvm.compiler.ArraySizeCheck")
        self.assertIn("PASS cases=316", size)
        view = _run_check("ghcjvm.compiler.ArrayViewCheck")
        self.assertIn("PASS cases=32", view)
        ptr = _run_check("ghcjvm.compiler.ByteArrayPointerEmitCheck", "family")
        self.assertIn("ok family-6-emitters", ptr)
        self.assertIn("bytearraypointer-emit-checks ", ptr)


class ArrayCopyNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): corrupt schedules refuse fail-closed."""
        out = _harness_out()
        for leg in ("negative arraycopy src negative",
                    "negative arraycopy dst negative",
                    "negative arraycopy negative count",
                    "negative arraycopy src overrun",
                    "negative arraycopy dst overrun",
                    "negative arraycopy src past-end zero-len",
                    "negative arraycopy dst past-end zero-len",
                    "negative clone past-end",
                    "negative clone negative count",
                    "negative clone overrun",
                    "negative freeze overrun",
                    "negative freeze negative",
                    "negative bytecopy src negative",
                    "negative bytecopy negative count",
                    "negative bytecopy overrun",
                    "negative bytecopy past-end zero-len",
                    "negative compare past-end zero-len",
                    "negative compare negative count",
                    "negative set past-end zero-len",
                    "negative set overrun",
                    "negative set negative len",
                    "negative index refuses mutable",
                    "negative indexword8 refuses mutable",
                    "negative read refuses frozen",
                    "negative readword8 refuses frozen",
                    "negative write refuses frozen",
                    "negative writeword8 refuses frozen",
                    "negative index refuses heap",
                    "negative read refuses heap",
                    "negative write refuses heap",
                    "negative index refuses foreign",
                    "negative read refuses foreign",
                    "negative indexword8 refuses foreign",
                    "negative readword8 refuses foreign",
                    "negative write refuses foreign",
                    "negative writeword8 refuses foreign",
                    "negative readword8 unaligned",
                    "negative indexword8 unaligned",
                    "negative read past-end",
                    "negative index past-end",
                    "negative readword8 past-end",
                    "negative read negative",
                    "negative read partial cell",
                    "negative write past-end",
                    "negative frozen bytearray refuses read"):
            self.assertIn("ok w186-array-copy: " + leg, out,
                          "negative leg missing: " + leg)


if __name__ == "__main__":
    unittest.main()

