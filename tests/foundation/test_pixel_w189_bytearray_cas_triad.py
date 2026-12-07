# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel ByteArray atomic CAS / pinned-contents slice (w189-03).

Defect. The three ``ByteArray`` emitter families disagreed on their
fail-closed contracts. ``MutableByteArrayContentsFamily`` indexed the
physical slot arrays raw, so a truncated slot array surfaced as the JVM's
own ``ArrayIndexOutOfBoundsException: Index 0 out of bounds for length 0``
with no op attribution (observed pre-fix via a scratch probe against the
built compiler classes) while surplus slots were silently admitted. Its
sibling ``ByteArrayContentsFamily`` already wrapped
``byteArrayContents#`` in ``checked(op, 1, 1)`` and every
``ByteArrayAtomicFamily`` ``*IntArray#`` row (the ``MutableByteArray#``
element-indexed CAS/atomic lanes GHC spells ``casIntArray#``,
``atomicReadIntArray#``, ``atomicWriteIntArray#``,
``fetchAdd/Sub/And/Or/XorIntArray#``, ``casInt32Array#``,
``casInt64Array#`` -- the pinned GHC 9.14 toolchain has no
``*ByteArray*#`` primop spellings; ``ghc -fno-code`` rejects
``atomicReadByteArrayInt#`` and suggests ``atomicReadIntArray#``, and the
installed ``base``/``array``/``ghc-prim`` interfaces contain none of the
``casByteArray``/``atomicReadByteArray``/``atomicWriteByteArray``/
``fetchAddByteArray`` names) carried its ``(2, 1)``/``(3, 0)``/``(4,
1)``/``(3, 1)`` guards, but both families' cold ``refuseArity`` builders
assembled the message with ``+`` string concatenation (an
``invokedynamic`` in the checked helper), against the ``.concat(...)``
house style of the ``ArrayFamily``/``BulkFamily`` precedent adopted by the
w187/w188 pixel slices.

Fix. ``mutableByteArrayContents#`` is wrapped in ``checked(op, 1, 1)``
backed by one outlined cold ``refuseArity`` builder (``.concat``
assembly, zero ``invokedynamic``; the ``mutablecontents`` attribution
prefix mirrors the sibling ``bytecontents`` shape) -- truncated and
surplus slots now refuse with an attributed
``IllegalArgumentException`` naming the arity, and valid arities emit
byte-identical bodies (the guard is emission-time only). Both existing
cold builders move to the same ``.concat`` shape with byte-identical
messages, locked below by exact-message legs. The ten atomic lanes keep
their exact single-``invokestatic`` RTS targets (word/32/64 CAS with the
sign-extended witness, volatile read/write, return-old fetch*) and the
two contents lanes keep their exact ``ByteArrayOps`` targets, whose
frozen/pinned/mutable/carrier validation the RTS owns unchanged.

Ships the ``+`` / ``-`` / regression triad below.

* Regression: truncated and surplus slot arrays for all 12 rows refuse
  with an attributed ``IllegalArgumentException`` naming the arity, and
  the three refusal messages are byte-identical to the pre-fix text.
* Positive (+): valid slot shapes emit without refusal; valid edge
  programs run exactly -- word read/write roundtrips, CAS win/lose with
  the old-word witness, operand-order wins, fetch return-old with wrap
  and bitwise identities, Int32/Int64 CAS with sign-extended witnesses on
  heap and pinned arrays, plus pinned-contents storage aliasing in both
  directions with canonical shared storage, and frozen-pinned contents
  reads matching the frozen bytes.
* Negative (-): corrupt schedules refuse fail-closed -- null/foreign
  carriers, negative and past-end indices, and frozen arrays on the
  mutating atomic lanes (reads on frozen refuse too), and unpinned,
  frozen, mutable-mismatch, null, and foreign carriers on both contents
  lanes, all through the actually emitted stubs.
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

ATOMIC_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                 / "compiler" / "ByteArrayAtomicFamily.java")
CONTENTS_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                   / "compiler" / "ByteArrayContentsFamily.java")
MUTABLE_CONTENTS_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                            / "compiler" / "MutableByteArrayContentsFamily.java")

# op -> (physical arg slots, physical result slots, refusal attribution).
ATOMIC_ROWS = {
    "atomicReadIntArray#": (2, 1, "bytearrayatomic"),
    "atomicWriteIntArray#": (3, 0, "bytearrayatomic"),
    "casIntArray#": (4, 1, "bytearrayatomic"),
    "casInt32Array#": (4, 1, "bytearrayatomic"),
    "casInt64Array#": (4, 1, "bytearrayatomic"),
    "fetchAddIntArray#": (3, 1, "bytearrayatomic"),
    "fetchSubIntArray#": (3, 1, "bytearrayatomic"),
    "fetchAndIntArray#": (3, 1, "bytearrayatomic"),
    "fetchOrIntArray#": (3, 1, "bytearrayatomic"),
    "fetchXorIntArray#": (3, 1, "bytearrayatomic"),
}

CONTENTS_ROWS = {
    "byteArrayContents#": (1, 1, "bytecontents byteArrayContents#"),
    "mutableByteArrayContents#": (1, 1, "mutablecontents mutableByteArrayContents#"),
}

HARNESS_JAVA = """
import ghcjvm.compiler.ByteArrayAtomicFamily;
import ghcjvm.compiler.ByteArrayContentsFamily;
import ghcjvm.compiler.MutableByteArrayContentsFamily;
import ghcjvm.compiler.Primops;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;

public final class W189ByteArrayCasProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w189-bytearray-cas: " + name);
    } else {
      System.out.println("FAIL w189-bytearray-cas: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  record Row(String op, int fam, int args, int results, String attribution) {}

  static final List<Row> ROWS = List.of(
      new Row("atomicReadIntArray#", 0, 2, 1, "bytearrayatomic"),
      new Row("atomicWriteIntArray#", 0, 3, 0, "bytearrayatomic"),
      new Row("casIntArray#", 0, 4, 1, "bytearrayatomic"),
      new Row("casInt32Array#", 0, 4, 1, "bytearrayatomic"),
      new Row("casInt64Array#", 0, 4, 1, "bytearrayatomic"),
      new Row("fetchAddIntArray#", 0, 3, 1, "bytearrayatomic"),
      new Row("fetchSubIntArray#", 0, 3, 1, "bytearrayatomic"),
      new Row("fetchAndIntArray#", 0, 3, 1, "bytearrayatomic"),
      new Row("fetchOrIntArray#", 0, 3, 1, "bytearrayatomic"),
      new Row("fetchXorIntArray#", 0, 3, 1, "bytearrayatomic"),
      new Row("byteArrayContents#", 1, 1, 1, "bytecontents byteArrayContents#"),
      new Row("mutableByteArrayContents#", 2, 1, 1,
          "mutablecontents mutableByteArrayContents#"));

  static Primops.Emitter emitterOf(Row row) {
    Primops.Emitter e;
    if (row.fam() == 0) {
      e = new ByteArrayAtomicFamily().emitters().get(row.op());
    } else if (row.fam() == 1) {
      e = new ByteArrayContentsFamily().emitters().get(row.op());
    } else {
      e = new MutableByteArrayContentsFamily().emitters().get(row.op());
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
      ClassDesc cd = ClassDesc.of("w189.Stub");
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
    if (row.results() >= 1) {
      String shortRes = emitWith(row, row.args(), row.results() - 1);
      boolean okShort = shortRes.startsWith("IAE:") && shortRes.contains(row.attribution());
      check(okShort, "regression truncated-result-refusal " + row.op(), "saw " + shortRes);
    }
  }

  static void positiveEmit(Row row) {
    String verdict = emitWith(row, row.args(), row.results());
    check("emitted".equals(verdict), "positive emit " + row.op(), "saw " + verdict);
  }

  static void exactMessages() {
    // The .concat migration must keep refusal text byte-identical.
    String cas = emitWith(new Row("casIntArray#", 0, 4, 1, "bytearrayatomic"), 3, 1);
    check("IAE:bytearrayatomic casIntArray# emitter physical slot arity: saw (3,1), want (4,1)"
        .equals(cas), "regression exact-message atomic", "saw " + cas);
    String imm = emitWith(
        new Row("byteArrayContents#", 1, 1, 1, "bytecontents byteArrayContents#"), 0, 1);
    check("IAE:bytecontents byteArrayContents# emitter physical slot arity: saw (0,1), want (1,1)"
        .equals(imm), "regression exact-message immutable-contents", "saw " + imm);
    String mut = emitWith(
        new Row("mutableByteArrayContents#", 2, 1, 1,
            "mutablecontents mutableByteArrayContents#"),
        2, 1);
    check(("IAE:mutablecontents mutableByteArrayContents# emitter physical slot arity: "
        + "saw (2,1), want (1,1)").equals(mut),
        "regression exact-message mutable-contents", "saw " + mut);
  }

  static MethodHandle linkAtomic(String op, int values, boolean returnsLong) throws Throwable {
    Primops.Emitter e = new ByteArrayAtomicFamily().emitters().get(op);
    if (e == null) {
      throw new IllegalStateException("missing emitter: " + op);
    }
    ClassDesc[] params = new ClassDesc[values + 1];
    params[0] = ConstantDescs.CD_Object;
    for (int i = 1; i < params.length; i++) {
      params[i] = ConstantDescs.CD_long;
    }
    MethodTypeDesc stubType = MethodTypeDesc.of(
        returnsLong ? ConstantDescs.CD_long : ConstantDescs.CD_void, params);
    int[] argSlots = new int[values + 1];
    argSlots[0] = 0;
    for (int i = 1; i < argSlots.length; i++) {
      argSlots[i] = 2 * i - 1;
    }
    int[] resSlots = returnsLong ? new int[] {1} : new int[0];
    byte[] bytes = ClassFile.of().build(ClassDesc.of("W189AtomicStub"),
        clb -> clb.withMethodBody("op", stubType,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              e.emit(cb, argSlots, resSlots);
              if (returnsLong) {
                cb.lload(1);
                cb.lreturn();
              } else {
                cb.return_();
              }
            }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed " + op);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    Class<?>[] runtimeParams = new Class<?>[values + 1];
    runtimeParams[0] = Object.class;
    for (int i = 1; i < runtimeParams.length; i++) {
      runtimeParams[i] = long.class;
    }
    MethodType runtimeType = MethodType.methodType(
        returnsLong ? long.class : void.class, runtimeParams);
    return lookup.findStatic(lookup.lookupClass(), "op", runtimeType);
  }

  static MethodHandle linkContents(Row row) throws Throwable {
    Primops.Emitter e = emitterOf(row);
    ClassDesc cdAddr = ClassDesc.of("ghcjvm.rts.Addr");
    MethodTypeDesc stubType = MethodTypeDesc.of(cdAddr, ConstantDescs.CD_Object);
    byte[] bytes = ClassFile.of().build(ClassDesc.of("W189ContentsStub"),
        clb -> clb.withMethodBody("op", stubType,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              e.emit(cb, new int[] {0}, new int[] {1});
              cb.aload(1);
              cb.areturn();
            }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed " + row.op());
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(Addr.class, Object.class));
  }

  interface ThrowingRunnable {
    void run() throws Throwable;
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

  static void atomicLegs() throws Throwable {
    MethodHandle rd = linkAtomic("atomicReadIntArray#", 1, true);
    MethodHandle wr = linkAtomic("atomicWriteIntArray#", 2, false);
    MethodHandle cs = linkAtomic("casIntArray#", 3, true);
    MethodHandle cs32 = linkAtomic("casInt32Array#", 3, true);
    MethodHandle cs64 = linkAtomic("casInt64Array#", 3, true);
    MethodHandle add = linkAtomic("fetchAddIntArray#", 2, true);
    MethodHandle sub = linkAtomic("fetchSubIntArray#", 2, true);
    MethodHandle and = linkAtomic("fetchAndIntArray#", 2, true);
    MethodHandle or = linkAtomic("fetchOrIntArray#", 2, true);
    MethodHandle xor = linkAtomic("fetchXorIntArray#", 2, true);
    for (boolean pinned : List.of(false, true)) {
      String tag = "pinned=" + pinned;
      ByteArray array = pinned
          ? ByteArrayOps.newPinnedByteArray(24)
          : ByteArrayOps.newByteArray(24);
      Object carrier = (Object) array;
      long[] vectors = {0L, 1L, -1L, 42L, Long.MAX_VALUE, Long.MIN_VALUE,
          0x0102030405060708L, 0x8000000000000000L};
      for (long v : vectors) {
        wr.invokeExact(carrier, 0L, v);
        check((long) rd.invokeExact(carrier, 0L) == v,
            "positive word rw-roundtrip-" + Long.toHexString(v) + " " + tag, "");
      }
      wr.invokeExact(carrier, 1L, 0x1112131415161718L);
      check((long) rd.invokeExact(carrier, 1L) == 0x1112131415161718L,
          "positive word lane-independence " + tag, "");
      wr.invokeExact(carrier, 0L, 41L);
      check((long) cs.invokeExact(carrier, 0L, 41L, 17L) == 41L,
          "positive word cas-win-witness " + tag, "");
      check((long) rd.invokeExact(carrier, 0L) == 17L,
          "positive word cas-win-value " + tag, "");
      check((long) cs.invokeExact(carrier, 0L, 99L, 18L) == 17L,
          "positive word cas-lose-witness " + tag, "");
      check((long) rd.invokeExact(carrier, 0L) == 17L,
          "positive word cas-lose-value " + tag, "");
      check((long) cs.invokeExact(carrier, 0L, 18L, 17L) == 17L
          && (long) rd.invokeExact(carrier, 0L) == 17L,
          "positive word cas-order-loses " + tag, "");
      check((long) cs.invokeExact(carrier, 0L, 17L, 18L) == 17L
          && (long) rd.invokeExact(carrier, 0L) == 18L,
          "positive word cas-order-wins " + tag, "");
      wr.invokeExact(carrier, 0L, 10L);
      check((long) add.invokeExact(carrier, 0L, 5L) == 10L,
          "positive word add-old " + tag, "");
      check((long) rd.invokeExact(carrier, 0L) == 15L,
          "positive word add-new " + tag, "");
      check((long) sub.invokeExact(carrier, 0L, 5L) == 15L,
          "positive word sub-old " + tag, "");
      check((long) rd.invokeExact(carrier, 0L) == 10L,
          "positive word sub-new " + tag, "");
      wr.invokeExact(carrier, 0L, Long.MAX_VALUE);
      check((long) add.invokeExact(carrier, 0L, 1L) == Long.MAX_VALUE,
          "positive word add-wrap-old " + tag, "");
      check((long) rd.invokeExact(carrier, 0L) == Long.MIN_VALUE,
          "positive word add-wrap-new " + tag, "");
      wr.invokeExact(carrier, 0L, 0xFF00FF00FF00FF00L);
      check((long) and.invokeExact(carrier, 0L, 0x0F0F0F0F0F0F0F0FL) == 0xFF00FF00FF00FF00L,
          "positive word and-old " + tag, "");
      check((long) rd.invokeExact(carrier, 0L) == 0x0F000F000F000F00L,
          "positive word and-new " + tag, "");
      wr.invokeExact(carrier, 0L, 0xFF00FF00FF00FF00L);
      check((long) or.invokeExact(carrier, 0L, 0x0F0F0F0F0F0F0F0FL) == 0xFF00FF00FF00FF00L
          && (long) rd.invokeExact(carrier, 0L) == 0xFF0FFF0FFF0FFF0FL,
          "positive word or-not-and " + tag, "");
      wr.invokeExact(carrier, 0L, 0xFF00FF00FF00FF00L);
      check((long) xor.invokeExact(carrier, 0L, 0x0F0F0F0F0F0F0F0FL) == 0xFF00FF00FF00FF00L
          && (long) rd.invokeExact(carrier, 0L) == 0xF00FF00FF00FF00FL,
          "positive word xor-not-or " + tag, "");
      wr.invokeExact(carrier, 0L, 0x123456789ABCDEF0L);
      check((long) xor.invokeExact(carrier, 0L, 0x123456789ABCDEF0L) == 0x123456789ABCDEF0L
          && (long) rd.invokeExact(carrier, 0L) == 0L,
          "positive word xor-self " + tag, "");
      check((long) cs32.invokeExact(carrier, 1L, 0L, (long) Integer.MIN_VALUE) == 0L,
          "positive int32 cas-witness " + tag, "");
      check((long) cs32.invokeExact(carrier, 1L, (long) Integer.MIN_VALUE, 0L)
          == (long) Integer.MIN_VALUE
          && array.readInt32(4) == 0,
          "positive int32 signed-witness-value " + tag, "");
      check((long) cs64.invokeExact(carrier, 2L, 0L, Long.MIN_VALUE) == 0L
          && array.readInt64(16) == Long.MIN_VALUE,
          "positive int64 cas-witness-value " + tag, "");
    }
  }

  static void contentsLegs() throws Throwable {
    MethodHandle mutStub = linkContents(
        new Row("mutableByteArrayContents#", 2, 1, 1, "mutablecontents"));
    MethodHandle immStub = linkContents(
        new Row("byteArrayContents#", 1, 1, 1, "bytecontents"));
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(16);
    pinned.writeInt64(0, 0x0102030405060708L);
    Addr c = (Addr) mutStub.invokeExact((Object) pinned);
    check(c != null && c.profile() == Addr.Profile.NATIVE,
        "positive mutable-contents-native", "got " + c);
    check(c.readInt64Off(0) == 0x0102030405060708L,
        "positive mutable-contents-alias-read", "");
    c.writeInt64Off(1, 0x1112131415161718L);
    check(pinned.readInt64(8) == 0x1112131415161718L,
        "positive mutable-contents-alias-write", "");
    Addr c2 = (Addr) mutStub.invokeExact((Object) pinned);
    c.writeInt64Off(0, 0x0A0B0C0D0E0F1011L);
    check(c2.readInt64Off(0) == 0x0A0B0C0D0E0F1011L,
        "positive mutable-contents-canonical", "");
    ByteArray pre = ByteArrayOps.newPinnedByteArray(16);
    pre.writeInt64(0, 0x0F1E2D3C4B5A6978L);
    ByteArray frozen = ByteArrayOps.freeze(pre);
    Addr d = (Addr) immStub.invokeExact((Object) frozen);
    check(d != null && d.profile() == Addr.Profile.NATIVE,
        "positive immutable-contents-native", "got " + d);
    check(d.readInt64Off(0) == 0x0F1E2D3C4B5A6978L,
        "positive immutable-contents-frozen-read", "");
  }

  // Exact-typed call-site helpers: each pins its signature-polymorphic
  // invokeExact to the stub handle type, so void-context lambdas cannot
  // drift to WrongMethodTypeException (w187 precedent).
  static long aread(MethodHandle mh, Object carrier, long idx) throws Throwable {
    return (long) mh.invokeExact(carrier, idx);
  }

  static void awrite(MethodHandle mh, Object carrier, long idx, long v) throws Throwable {
    mh.invokeExact(carrier, idx, v);
  }

  static long acas(MethodHandle mh, Object carrier, long idx, long expect, long update)
      throws Throwable {
    return (long) mh.invokeExact(carrier, idx, expect, update);
  }

  static long armw(MethodHandle mh, Object carrier, long idx, long v) throws Throwable {
    return (long) mh.invokeExact(carrier, idx, v);
  }

  static Addr contentsAt(MethodHandle mh, Object carrier) throws Throwable {
    return (Addr) mh.invokeExact(carrier);
  }

  static void negativeLegs() throws Throwable {
    MethodHandle rd = linkAtomic("atomicReadIntArray#", 1, true);
    MethodHandle wr = linkAtomic("atomicWriteIntArray#", 2, false);
    MethodHandle cs = linkAtomic("casIntArray#", 3, true);
    MethodHandle add = linkAtomic("fetchAddIntArray#", 2, true);
    MethodHandle mutStub = linkContents(
        new Row("mutableByteArrayContents#", 2, 1, 1, "mutablecontents"));
    MethodHandle immStub = linkContents(
        new Row("byteArrayContents#", 1, 1, 1, "bytecontents"));
    ByteArray heap = ByteArrayOps.newByteArray(24);
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(24);
    ByteArray frozenPinned = ByteArrayOps.freeze(ByteArrayOps.newPinnedByteArray(24));
    ByteArray frozenHeap = ByteArrayOps.freeze(ByteArrayOps.newByteArray(24));
    expectRefusedT(() -> aread(rd, null, 0L),
        "negative atomic-null-carrier refuses");
    expectRefusedT(() -> awrite(wr, new Object(), 0L, 1L),
        "negative atomic-foreign-carrier refuses");
    expectRefusedT(() -> aread(rd, heap, -1L),
        "negative atomic-negative-index refuses");
    expectRefusedT(() -> awrite(wr, heap, 3L, 1L),
        "negative atomic-past-end refuses");
    expectRefusedT(() -> awrite(wr, frozenPinned, 0L, 1L),
        "negative atomic-frozen-write refuses");
    expectRefusedT(() -> acas(cs, frozenPinned, 0L, 0L, 1L),
        "negative atomic-frozen-cas refuses");
    expectRefusedT(() -> armw(add, frozenPinned, 0L, 1L),
        "negative atomic-frozen-fetch refuses");
    expectRefusedT(() -> aread(rd, frozenPinned, 0L),
        "negative atomic-frozen-read refuses");
    expectRefusedT(() -> contentsAt(mutStub, heap),
        "negative mutable-contents-unpinned refuses");
    expectRefusedT(() -> contentsAt(mutStub, frozenPinned),
        "negative mutable-contents-frozen refuses");
    expectRefusedT(() -> contentsAt(immStub, frozenHeap),
        "negative immutable-contents-unpinned refuses");
    expectRefusedT(() -> contentsAt(immStub, pinned),
        "negative immutable-contents-mutable refuses");
    expectRefusedT(() -> contentsAt(mutStub, null),
        "negative mutable-contents-null refuses");
    expectRefusedT(() -> contentsAt(immStub, new Object()),
        "negative immutable-contents-foreign refuses");
  }

  public static void main(String[] args) throws Throwable {
    for (Row row : ROWS) {
      regressionArity(row);
    }
    exactMessages();
    for (Row row : ROWS) {
      positiveEmit(row);
    }
    atomicLegs();
    contentsLegs();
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
    tmp = Path(tempfile.mkdtemp(prefix="w189-bytearray-cas-"))
    (tmp / "W189ByteArrayCasProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W189ByteArrayCasProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp + ":" + str(classes), "W189ByteArrayCasProbe"],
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


class ByteArrayCasFamilyFiles(unittest.TestCase):
    def test_guards_present_and_total(self) -> None:
        """Every ByteArray atomic/contents row is arity-guarded."""
        atomic = ATOMIC_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", atomic)
        self.assertIn("checked(String op", atomic)
        self.assertIn('checked("atomicReadIntArray#", 2, 1,', atomic)
        self.assertIn('checked("atomicWriteIntArray#", 3, 0,', atomic)
        for op in ATOMIC_ROWS:
            self.assertIn('"%s"' % op, atomic, "lost row: " + op)
        self.assertIn('"casInt32Array#"', atomic)
        self.assertIn('"casInt64Array#"', atomic)
        self.assertIn("checked(name, 4, 1,", atomic)
        self.assertIn("checked(name, 3, 1,", atomic)
        contents = CONTENTS_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", contents)
        self.assertIn("checked(String op", contents)
        self.assertIn('checked("byteArrayContents#", 1, 1,', contents)
        mutable = MUTABLE_CONTENTS_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", mutable)
        self.assertIn("checked(String op", mutable)
        self.assertIn('checked("mutableByteArrayContents#", 1, 1,', mutable)

    def test_cold_builder_concat_shape(self) -> None:
        """Cold builders assemble with .concat, never + (zero invokedynamic)."""
        for path in (ATOMIC_FAMILY, CONTENTS_FAMILY, MUTABLE_CONTENTS_FAMILY):
            block = _refuse_builder_block(path.read_text(encoding="utf-8"))
            self.assertIn("refuseArity", block)
            self.assertNotIn(" + ", block.split("return ", 1)[1],
                             "string-plus in cold builder: %s" % path.name)


class ByteArrayCasRegression(unittest.TestCase):
    def test_malformed_slots_refuse_with_arity(self) -> None:
        """Regression: truncated/surplus slots refuse naming the arity."""
        out = _harness_out()
        for op in (list(ATOMIC_ROWS) + list(CONTENTS_ROWS)):
            self.assertIn("ok w189-bytearray-cas: regression truncated-refusal %s"
                          % op, out,
                          "regression truncated leg failed for %s:\n%s"
                          % (op, out[-3000:]))
            self.assertIn("ok w189-bytearray-cas: regression surplus-refusal %s"
                          % op, out,
                          "regression surplus leg failed for %s:\n%s"
                          % (op, out[-3000:]))
            want_results = dict(ATOMIC_ROWS, **CONTENTS_ROWS)[op][1]
            if want_results >= 1:
                self.assertIn(
                    "ok w189-bytearray-cas: regression truncated-result-refusal %s"
                    % op, out,
                    "regression truncated-result leg failed for %s:\n%s"
                    % (op, out[-3000:]))
        for leg in ("regression exact-message atomic",
                    "regression exact-message immutable-contents",
                    "regression exact-message mutable-contents"):
            self.assertIn("ok w189-bytearray-cas: " + leg, out,
                          "exact-message leg missing: " + leg)
        self.assertIn("ALL OK", out)


class ByteArrayCasPositive(unittest.TestCase):
    def test_valid_shapes_emit_and_run(self) -> None:
        """Positive (+): valid arities emit; valid edge programs run exactly."""
        out = _harness_out()
        for op in (list(ATOMIC_ROWS) + list(CONTENTS_ROWS)):
            self.assertIn("ok w189-bytearray-cas: positive emit %s" % op, out,
                          "positive emit failed for " + op)
        for leg in ("positive word rw-roundtrip-",
                    "positive word lane-independence",
                    "positive word cas-win-witness",
                    "positive word cas-win-value",
                    "positive word cas-lose-witness",
                    "positive word cas-lose-value",
                    "positive word cas-order-loses",
                    "positive word cas-order-wins",
                    "positive word add-old",
                    "positive word add-new",
                    "positive word sub-old",
                    "positive word sub-new",
                    "positive word add-wrap-old",
                    "positive word add-wrap-new",
                    "positive word and-old",
                    "positive word and-new",
                    "positive word or-not-and",
                    "positive word xor-not-or",
                    "positive word xor-self",
                    "positive int32 cas-witness",
                    "positive int32 signed-witness-value",
                    "positive int64 cas-witness-value",
                    "positive mutable-contents-native",
                    "positive mutable-contents-alias-read",
                    "positive mutable-contents-alias-write",
                    "positive mutable-contents-canonical",
                    "positive immutable-contents-native",
                    "positive immutable-contents-frozen-read"):
            self.assertIn("ok w189-bytearray-cas: " + leg, out,
                          "positive leg missing: " + leg)
        # The repo emit/run checks for the touched rows stay green.
        fam = _run_check("ghcjvm.compiler.ByteArrayAtomicEmitCheck", "family")
        self.assertIn("ok bytearray atomic classfile shape for ten rows", fam)
        rt = _run_check("ghcjvm.compiler.ByteArrayAtomicEmitCheck", "runtime")
        self.assertIn("ok runtime heap/pinned atomic witnesses pinned=", rt)


class ByteArrayCasNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): corrupt schedules refuse fail-closed."""
        out = _harness_out()
        for leg in ("negative atomic-null-carrier refuses",
                    "negative atomic-foreign-carrier refuses",
                    "negative atomic-negative-index refuses",
                    "negative atomic-past-end refuses",
                    "negative atomic-frozen-write refuses",
                    "negative atomic-frozen-cas refuses",
                    "negative atomic-frozen-fetch refuses",
                    "negative atomic-frozen-read refuses",
                    "negative mutable-contents-unpinned refuses",
                    "negative mutable-contents-frozen refuses",
                    "negative immutable-contents-unpinned refuses",
                    "negative immutable-contents-mutable refuses",
                    "negative mutable-contents-null refuses",
                    "negative immutable-contents-foreign refuses"):
            self.assertIn("ok w189-bytearray-cas: " + leg, out,
                          "negative leg missing: " + leg)


if __name__ == "__main__":
    unittest.main()

