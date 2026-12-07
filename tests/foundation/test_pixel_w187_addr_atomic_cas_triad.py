# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel Addr# atomic RMW / subword CAS slice (w187-03).

Defect: the three ``Addr#`` atomic emitter families disagreed on their
fail-closed contracts. ``AddrPointerAtomicFamily`` indexed the physical
slot arrays raw, so a truncated slot array surfaced as the JVM's own
``ArrayIndexOutOfBoundsException`` with no op attribution (observed
pre-fix) and surplus slots were silently admitted. ``SubwordAddrCasFamily``
carried the 64-bit long lanes for the logical ``WORD8``/``WORD16`` CAS
operands and witness straight into ``SubwordAddrCasOps`` with no width
guard, so stray high bits could leak into the comparison, the store, and
the returned prior word instead of the zero-extended return-old witness
the ``WORD8``/``WORD16`` contract requires. Both cold ``refuseArity``
builders (plus ``OffAddrAtomicFamily``'s) assembled the message with ``+``
string concatenation (an ``invokedynamic`` in the checked helper), against
the ``.concat(...)`` house style of the ``ArrayFamily``/``BulkFamily``
precedent.

Fix: every pointer-atomic row is wrapped in ``checked(op, wantArgs,
wantResults)`` backed by one outlined cold ``refuseArity`` builder
(``.concat`` assembly, zero ``invokedynamic``; byte-identical messages) --
``(2, 1)`` for ``atomicExchangeAddrAddr#``, ``(3, 1)`` for
``atomicCasAddrAddr#``. Every subword CAS row keeps its ``(3, 1)`` guard
and additionally truncates both long-lane inputs to the row mask
(``0xFF``/``0xFFFF``) before the call and masks the returned prior word
again, so the witness slot carries the zero-extended old value
(return-old, never sign-extended). ``OffAddrAtomicFamily`` keeps its nine
word-sized guards (return-old ``casWord``/``exchangeWord``/``fetch*`` with
expect-then-update operand order) and moves to the same ``.concat``
shape. Valid arities emit byte-identical bodies (guards are emission-time
checks; masks are no-ops for in-range lanes).

Ships the ``+`` / ``-`` / regression triad below.

* Regression: truncated and surplus slot arrays for all 13 rows refuse
  with an attributed ``IllegalArgumentException`` naming the arity (the
  primop name for the pointer/subword lanes; the shared ``read``/``write``/
  ``cas``/``rmw`` entries for the word lanes).
* Positive (+): valid slot shapes emit without refusal; valid edge
  programs run exactly -- word read/write roundtrips, CAS win/lose with
  the old-word witness, operand-order wins, exchange/fetch return-old
  with wrap and bitwise identities, subword win/lose with truncation and
  zero-extended witnesses, pointer exchange chains and CAS wins.
* Negative (-): corrupt schedules refuse fail-closed -- unaligned lanes,
  short spans, past-end tokens, and pure/static/closed owners on all 9
  word lanes; pure/static/closed bases on the subword lanes; and
  unregistered/stale pointer words, null base/value/expected cells, and
  closed owners on the pointer lanes.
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

OFFADDR_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                  / "compiler" / "OffAddrAtomicFamily.java")
SUBWORD_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                  / "compiler" / "SubwordAddrCasFamily.java")
ADDRPTR_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                  / "compiler" / "AddrPointerAtomicFamily.java")

# op -> (physical arg slots, physical result slots, refusal attribution).
OFFADDR_ROWS = {
    "atomicReadWordAddr#": (1, 1, "read:atomic"),
    "atomicWriteWordAddr#": (2, 0, "write:atomic"),
    "atomicCasWordAddr#": (3, 1, "cas:atomic"),
    "atomicExchangeWordAddr#": (2, 1, "rmw:exchangeWord"),
    "fetchAddWordAddr#": (2, 1, "rmw:fetchAddWord"),
    "fetchSubWordAddr#": (2, 1, "rmw:fetchSubWord"),
    "fetchAndWordAddr#": (2, 1, "rmw:fetchAndWord"),
    "fetchOrWordAddr#": (2, 1, "rmw:fetchOrWord"),
    "fetchXorWordAddr#": (2, 1, "rmw:fetchXorWord"),
}

SUBWORD_ROWS = {
    "atomicCasWord8Addr#": (3, 1, "atomicCasWord8Addr#"),
    "atomicCasWord16Addr#": (3, 1, "atomicCasWord16Addr#"),
}

ADDRPTR_ROWS = {
    "atomicExchangeAddrAddr#": (2, 1, "atomicExchangeAddrAddr#"),
    "atomicCasAddrAddr#": (3, 1, "atomicCasAddrAddr#"),
}

HARNESS_JAVA = r"""
import ghcjvm.compiler.AddrPointerAtomicFamily;
import ghcjvm.compiler.OffAddrAtomicFamily;
import ghcjvm.compiler.Primops;
import ghcjvm.compiler.SubwordAddrCasFamily;
import ghcjvm.rts.Addr;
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
import java.util.Map;

public final class W187AddrAtomicCasProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w187-addr-atomic-cas: " + name);
    } else {
      System.out.println("FAIL w187-addr-atomic-cas: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  record Row(String op, int fam, int args, int results, String attribution) {}

  static final List<Row> ROWS = List.of(
      new Row("atomicReadWordAddr#", 0, 1, 1, "read:atomic"),
      new Row("atomicWriteWordAddr#", 0, 2, 0, "write:atomic"),
      new Row("atomicCasWordAddr#", 0, 3, 1, "cas:atomic"),
      new Row("atomicExchangeWordAddr#", 0, 2, 1, "rmw:exchangeWord"),
      new Row("fetchAddWordAddr#", 0, 2, 1, "rmw:fetchAddWord"),
      new Row("fetchSubWordAddr#", 0, 2, 1, "rmw:fetchSubWord"),
      new Row("fetchAndWordAddr#", 0, 2, 1, "rmw:fetchAndWord"),
      new Row("fetchOrWordAddr#", 0, 2, 1, "rmw:fetchOrWord"),
      new Row("fetchXorWordAddr#", 0, 2, 1, "rmw:fetchXorWord"),
      new Row("atomicCasWord8Addr#", 1, 3, 1, "atomicCasWord8Addr#"),
      new Row("atomicCasWord16Addr#", 1, 3, 1, "atomicCasWord16Addr#"),
      new Row("atomicExchangeAddrAddr#", 2, 2, 1, "atomicExchangeAddrAddr#"),
      new Row("atomicCasAddrAddr#", 2, 3, 1, "atomicCasAddrAddr#"));

  static Primops.Emitter emitterOf(Row row) {
    Primops.Emitter e;
    if (row.fam() == 0) {
      e = new OffAddrAtomicFamily().emitters().get(row.op());
    } else if (row.fam() == 1) {
      e = new SubwordAddrCasFamily().emitters().get(row.op());
    } else {
      e = new AddrPointerAtomicFamily().emitters().get(row.op());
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
      ClassDesc cd = ClassDesc.of("w187.Stub");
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

  static void expectCasRefused(MethodHandle cas, Object base, String name) {
    // Block body with a long local pins the signature-polymorphic call
    // site to (Object, long, long)long; a bare expression lambda would
    // leave the return unconstrained and die with WrongMethodTypeException.
    expectRefusedT(() -> {
      long witness = (long) cas.invokeExact(base, 0L, 1L);
    }, name);
  }

  static MethodHandle emitWordRead(String tag, String op) throws Throwable {
    Primops.Emitter e = new OffAddrAtomicFamily().emitters().get(op);
    ClassDesc cls = ClassDesc.of("W187WordReadStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("rd", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(4);
          cb.aconst_null();
          cb.astore(0);
          cb.ldc(0xDEADBEEFCAFEL);
          cb.lstore(10);
          e.emit(cb, new int[] {4}, new int[] {10});
          cb.lload(10);
          cb.lreturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed " + tag);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "rd",
        MethodType.methodType(long.class, Object.class));
  }

  static MethodHandle emitWordWrite(String tag) throws Throwable {
    Primops.Emitter e = new OffAddrAtomicFamily().emitters().get("atomicWriteWordAddr#");
    ClassDesc cls = ClassDesc.of("W187WordWriteStub" + tag);
    MethodTypeDesc type =
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("wr", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(7);
          cb.lload(1);
          cb.lstore(9);
          cb.aconst_null();
          cb.astore(0);
          cb.lconst_0();
          cb.lstore(1);
          e.emit(cb, new int[] {7, 9}, new int[0]);
          cb.return_();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed " + tag);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "wr",
        MethodType.methodType(void.class, Object.class, long.class));
  }

  static MethodHandle emitWordRmw(String tag, String op) throws Throwable {
    Primops.Emitter e = new OffAddrAtomicFamily().emitters().get(op);
    ClassDesc cls = ClassDesc.of("W187WordRmwStub" + tag);
    MethodTypeDesc type =
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("rmw", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(4);
          cb.lload(1);
          cb.lstore(6);
          cb.aconst_null();
          cb.astore(0);
          cb.ldc(-777L);
          cb.lstore(1);
          cb.ldc(0x123456789ABCDEF0L);
          cb.lstore(10);
          e.emit(cb, new int[] {4, 6}, new int[] {10});
          cb.lload(10);
          cb.lreturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed " + tag);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "rmw",
        MethodType.methodType(long.class, Object.class, long.class));
  }

  static MethodHandle emitWordCas(String tag) throws Throwable {
    Primops.Emitter e = new OffAddrAtomicFamily().emitters().get("atomicCasWordAddr#");
    ClassDesc cls = ClassDesc.of("W187WordCasStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
        ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("cas", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(6);
          cb.lload(1);
          cb.lstore(8);
          cb.lload(3);
          cb.lstore(11);
          cb.aconst_null();
          cb.astore(0);
          cb.lconst_0();
          cb.lstore(1);
          cb.lconst_0();
          cb.lstore(3);
          cb.ldc(0x0BADF00DDEADL);
          cb.lstore(14);
          e.emit(cb, new int[] {6, 8, 11}, new int[] {14});
          cb.lload(14);
          cb.lreturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed " + tag);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "cas",
        MethodType.methodType(long.class, Object.class, long.class, long.class));
  }

  static long wread(MethodHandle mh, Object addr) throws Throwable {
    return (long) mh.invokeExact(addr);
  }

  static void wwrite(MethodHandle mh, Object addr, long v) throws Throwable {
    mh.invokeExact(addr, v);
  }

  static long wrmw(MethodHandle mh, Object addr, long v) throws Throwable {
    return (long) mh.invokeExact(addr, v);
  }

  static long wcas(MethodHandle mh, Object addr, long expect, long update) throws Throwable {
    return (long) mh.invokeExact(addr, expect, update);
  }

  static void wordLegs() throws Throwable {
    MethodHandle rd = emitWordRead("R", "atomicReadWordAddr#");
    MethodHandle wr = emitWordWrite("W");
    MethodHandle cs = emitWordCas("C");
    MethodHandle xg = emitWordRmw("X", "atomicExchangeWordAddr#");
    MethodHandle add = emitWordRmw("A", "fetchAddWordAddr#");
    MethodHandle sub = emitWordRmw("S", "fetchSubWordAddr#");
    MethodHandle and = emitWordRmw("N", "fetchAndWordAddr#");
    MethodHandle or = emitWordRmw("O", "fetchOrWordAddr#");
    MethodHandle xor = emitWordRmw("E", "fetchXorWordAddr#");
    try (NativeSegment seg = new NativeSegment(16)) {
      Object base = seg.addr(0);
      long[] vectors = {0L, 1L, -1L, 42L, Long.MAX_VALUE, Long.MIN_VALUE,
        0x0102030405060708L, 0x8000000000000000L};
      for (long v : vectors) {
        wwrite(wr, base, v);
        check(wread(rd, base) == v,
            "positive word rw-roundtrip-" + Long.toHexString(v), "got " + wread(rd, base));
      }
      wwrite(wr, base, 0x0102030405060708L);
      wwrite(wr, seg.addr(8), 0x1112131415161718L);
      check(wread(rd, seg.addr(8)) == 0x1112131415161718L,
          "positive word lane-independence", "");
      wwrite(wr, base, 41L);
      check(wcas(cs, base, 41L, 17L) == 41L, "positive word cas-win-witness", "");
      check(wread(rd, base) == 17L, "positive word cas-win-value", "");
      check(wcas(cs, base, 99L, 18L) == 17L, "positive word cas-lose-witness", "");
      check(wread(rd, base) == 17L, "positive word cas-lose-value", "");
      check(wcas(cs, base, 18L, 17L) == 17L && wread(rd, base) == 17L,
          "positive word cas-order-loses", "");
      check(wcas(cs, base, 17L, 18L) == 17L && wread(rd, base) == 18L,
          "positive word cas-order-wins", "");
      wwrite(wr, base, 5L);
      check(wrmw(xg, base, 9L) == 5L, "positive word xchg-old", "");
      check(wread(rd, base) == 9L, "positive word xchg-new", "");
      check(wrmw(xg, base, -1L) == 9L && wread(rd, base) == -1L,
          "positive word xchg-chain", "");
      wwrite(wr, base, 10L);
      check(wrmw(add, base, 5L) == 10L, "positive word add-old", "");
      check(wread(rd, base) == 15L, "positive word add-new", "");
      check(wrmw(sub, base, 5L) == 15L, "positive word sub-old", "");
      check(wread(rd, base) == 10L, "positive word sub-new", "");
      wwrite(wr, base, Long.MAX_VALUE);
      check(wrmw(add, base, 1L) == Long.MAX_VALUE, "positive word add-wrap-old", "");
      check(wread(rd, base) == Long.MIN_VALUE, "positive word add-wrap-new", "");
      wwrite(wr, base, 0xFF00FF00FF00FF00L);
      check(wrmw(and, base, 0x0F0F0F0F0F0F0F0FL) == 0xFF00FF00FF00FF00L,
          "positive word and-old", "");
      check(wread(rd, base) == 0x0F000F000F000F00L, "positive word and-new", "");
      wwrite(wr, base, 0xFF00FF00FF00FF00L);
      check(wrmw(or, base, 0x0F0F0F0F0F0F0F0FL) == 0xFF00FF00FF00FF00L
          && wread(rd, base) == 0xFF0FFF0FFF0FFF0FL,
          "positive word or-not-and", "");
      wwrite(wr, base, 0xFF00FF00FF00FF00L);
      check(wrmw(xor, base, 0x0F0F0F0F0F0F0F0FL) == 0xFF00FF00FF00FF00L
          && wread(rd, base) == 0xF00FF00FF00FF00FL,
          "positive word xor-not-or", "");
      wwrite(wr, base, 0x123456789ABCDEF0L);
      check(wrmw(xor, base, 0x123456789ABCDEF0L) == 0x123456789ABCDEF0L
          && wread(rd, base) == 0L, "positive word xor-self", "");
    }
  }

  static MethodHandle emitSubwordCas(String tag, String op) throws Throwable {
    Primops.Emitter e = new SubwordAddrCasFamily().emitters().get(op);
    ClassDesc cls = ClassDesc.of("W187SubwordStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
        ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("cas", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(6);
          cb.lload(1);
          cb.lstore(8);
          cb.lload(3);
          cb.lstore(10);
          cb.aconst_null();
          cb.astore(0);
          cb.lconst_0();
          cb.lstore(1);
          cb.ldc(0xDEADBEEFCAFEL);
          cb.lstore(3);
          e.emit(cb, new int[] {6, 8, 10}, new int[] {12});
          cb.lload(12);
          cb.lreturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed " + tag);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "cas",
        MethodType.methodType(long.class, Object.class, long.class, long.class));
  }

  static void subwordLegs() throws Throwable {
    MethodHandle cas8 = emitSubwordCas("B8", "atomicCasWord8Addr#");
    MethodHandle cas16 = emitSubwordCas("B16", "atomicCasWord16Addr#");
    try (NativeSegment segment = new NativeSegment(8)) {
      segment.setByte(1, (byte) 0xAA);
      Object one = segment.addr(1);
      check((long) cas8.invokeExact(one, 0xAAL, 0x55L) == 0xAAL
          && segment.getByte(1) == (byte) 0x55,
          "positive subword8 win", "");
      check((long) cas8.invokeExact(one, 0xAAL, 0xFFL) == 0x55L
          && segment.getByte(1) == (byte) 0x55,
          "positive subword8 loss-witness-old", "");
      segment.setByte(2, (byte) 0x80);
      Object two = segment.addr(2);
      check((long) cas8.invokeExact(two, 0x1_80L, 0x1_FFL) == 0x80L
          && segment.getByte(2) == (byte) 0xFF,
          "positive subword8 truncation-witness", "");
      segment.setShort(4, (short) 0xAAAA);
      Object four = segment.addr(4);
      check((long) cas16.invokeExact(four, 0xAAAAL, 0x5555L) == 0xAAAAL
          && segment.getShort(4) == (short) 0x5555,
          "positive subword16 win", "");
      check((long) cas16.invokeExact(four, 0xAAAAL, 0x1234L) == 0x5555L
          && segment.getShort(4) == (short) 0x5555,
          "positive subword16 loss-witness-old", "");
      segment.setShort(6, (short) 0x8000);
      Object six = segment.addr(6);
      check((long) cas16.invokeExact(six, 0x1_8000L, 0x1_FFFFL) == 0x8000L
          && segment.getShort(6) == (short) 0xFFFF,
          "positive subword16 truncation-witness", "");
    }
  }

  static MethodHandle emitPtrXchg(String tag) throws Throwable {
    Primops.Emitter e = new AddrPointerAtomicFamily().emitters().get("atomicExchangeAddrAddr#");
    ClassDesc cls = ClassDesc.of("W187PtrXchgStub" + tag);
    MethodTypeDesc type =
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_Object);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("xchg", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(4);
          cb.aload(1);
          cb.astore(5);
          cb.aconst_null();
          cb.astore(0);
          cb.aconst_null();
          cb.astore(1);
          cb.aconst_null();
          cb.astore(7);
          e.emit(cb, new int[] {4, 5}, new int[] {7});
          cb.aload(7);
          cb.areturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed " + tag);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "xchg",
        MethodType.methodType(Object.class, Object.class, Object.class));
  }

  static MethodHandle emitPtrCas(String tag) throws Throwable {
    Primops.Emitter e = new AddrPointerAtomicFamily().emitters().get("atomicCasAddrAddr#");
    ClassDesc cls = ClassDesc.of("W187PtrCasStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
        ConstantDescs.CD_Object, ConstantDescs.CD_Object);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("cas", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(6);
          cb.aload(1);
          cb.astore(8);
          cb.aload(2);
          cb.astore(11);
          cb.aconst_null();
          cb.astore(0);
          cb.aconst_null();
          cb.astore(1);
          cb.aconst_null();
          cb.astore(2);
          cb.aconst_null();
          cb.astore(14);
          e.emit(cb, new int[] {6, 8, 11}, new int[] {14});
          cb.aload(14);
          cb.areturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed " + tag);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "cas",
        MethodType.methodType(Object.class, Object.class, Object.class, Object.class));
  }

  static Addr pxchg(MethodHandle mh, Object base, Object v) throws Throwable {
    return (Addr) ((Object) mh.invokeExact(base, v));
  }

  static Addr pcas(MethodHandle mh, Object base, Object expect, Object update) throws Throwable {
    return (Addr) ((Object) mh.invokeExact(base, expect, update));
  }

  static boolean isNullAddr(Addr a) {
    return a.profile() == Addr.Profile.PURE && a.token == 0;
  }

  static void pointerLegs() throws Throwable {
    MethodHandle xg = emitPtrXchg("X");
    MethodHandle cs = emitPtrCas("C");
    try (NativeSegment seg = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Object base = seg.addr(0);
      Addr prior = pxchg(xg, base, t1.addr(0));
      check(isNullAddr(prior), "positive pointer xchg-zero-prior-null", "");
      check(seg.getLong(0) == t1.baseAddress(), "positive pointer xchg-zero-cell-now-update", "");
    }
    try (NativeSegment seg = new NativeSegment(8)) {
      Object base = seg.addr(0);
      check(isNullAddr(pxchg(xg, base, Addr.nullAddr())) && seg.getLong(0) == 0L,
          "positive pointer xchg-null-roundtrip", "");
    }
    try (NativeSegment seg = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8);
        NativeSegment t2 = new NativeSegment(8)) {
      Object base = seg.addr(0);
      pxchg(xg, base, t1.addr(0));
      Addr prior = pxchg(xg, base, t2.addr(0));
      check(prior.profile() == Addr.Profile.NATIVE && prior.token == 0 && prior.owner == t1,
          "positive pointer xchg-chain-prior-t1", "");
      check(seg.getLong(0) == t2.baseAddress(), "positive pointer xchg-chain-cell-now-t2", "");
    }
    try (NativeSegment seg = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Object base = seg.addr(0);
      Addr win = pcas(cs, base, Addr.nullAddr(), t1.addr(0));
      check(isNullAddr(win), "positive pointer cas-win-witness-null", "");
      check(seg.getLong(0) == t1.baseAddress(), "positive pointer cas-win-cell-now-update", "");
    }
    try (NativeSegment seg = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Object base = seg.addr(0);
      Addr lose = pcas(cs, base, t1.addr(0), Addr.nullAddr());
      check(isNullAddr(lose) && seg.getLong(0) == 0L,
          "positive pointer cas-order-loses", "");
      Addr win = pcas(cs, base, Addr.nullAddr(), t1.addr(0));
      check(isNullAddr(win) && seg.getLong(0) == t1.baseAddress(),
          "positive pointer cas-order-wins", "");
    }
    try (NativeSegment seg = new NativeSegment(8)) {
      Object base = seg.addr(0);
      Addr lose = pcas(cs, base, Addr.pure(5), Addr.nullAddr());
      check(isNullAddr(lose) && seg.getLong(0) == 0L,
          "positive pointer cas-pure-expect-loses", "");
    }
  }

  interface WordLane {
    long run(Object addr) throws Throwable;
  }

  static void negativeLegs() throws Throwable {
    MethodHandle rd = emitWordRead("RN", "atomicReadWordAddr#");
    MethodHandle wr = emitWordWrite("WN");
    MethodHandle cs = emitWordCas("CN");
    MethodHandle xg = emitWordRmw("XN", "atomicExchangeWordAddr#");
    MethodHandle add = emitWordRmw("AN", "fetchAddWordAddr#");
    MethodHandle sub = emitWordRmw("SN", "fetchSubWordAddr#");
    MethodHandle and = emitWordRmw("DN", "fetchAndWordAddr#");
    MethodHandle or = emitWordRmw("ON", "fetchOrWordAddr#");
    MethodHandle xor = emitWordRmw("EN", "fetchXorWordAddr#");
    Map<String, WordLane> lanes = Map.of(
        "atomicReadWordAddr#", addr -> wread(rd, addr),
        "atomicWriteWordAddr#", addr -> { wwrite(wr, addr, 1L); return 0L; },
        "atomicCasWordAddr#", addr -> wcas(cs, addr, 0L, 1L),
        "atomicExchangeWordAddr#", addr -> wrmw(xg, addr, 1L),
        "fetchAddWordAddr#", addr -> wrmw(add, addr, 1L),
        "fetchSubWordAddr#", addr -> wrmw(sub, addr, 1L),
        "fetchAndWordAddr#", addr -> wrmw(and, addr, 1L),
        "fetchOrWordAddr#", addr -> wrmw(or, addr, 1L),
        "fetchXorWordAddr#", addr -> wrmw(xor, addr, 1L));
    try (NativeSegment seg = new NativeSegment(16)) {
      for (long token = 1; token < 8; token++) {
        Object unaligned = seg.addr(token);
        for (Map.Entry<String, WordLane> entry : lanes.entrySet()) {
          Object lane = unaligned;
          expectRefusedT(() -> entry.getValue().run(lane),
              "negative unaligned-token-" + token + "-x9 refuses");
        }
      }
      check(true, "negative unaligned-tokens-1-7-x9", "");
      Object shortSpan = seg.addr(12);
      for (Map.Entry<String, WordLane> entry : lanes.entrySet()) {
        Object lane = shortSpan;
        expectRefusedT(() -> entry.getValue().run(lane),
            "negative short-span-x9 refuses");
      }
      check(true, "negative short-span-token-12-x9", "");
      Object pastEnd = seg.addr(16);
      for (Map.Entry<String, WordLane> entry : lanes.entrySet()) {
        Object lane = pastEnd;
        expectRefusedT(() -> entry.getValue().run(lane),
            "negative past-end-x9 refuses");
      }
      check(true, "negative past-end-token-16-x9", "");
      Object pure = Addr.pure(0L);
      for (Map.Entry<String, WordLane> entry : lanes.entrySet()) {
        Object lane = pure;
        expectRefusedT(() -> entry.getValue().run(lane), "negative pure-x9 refuses");
      }
      check(true, "negative pure-owner-x9", "");
      Object statik = Addr.staticBytes(new byte[8]);
      for (Map.Entry<String, WordLane> entry : lanes.entrySet()) {
        Object lane = statik;
        expectRefusedT(() -> entry.getValue().run(lane), "negative static-x9 refuses");
      }
      check(true, "negative static-owner-x9", "");
    }
    NativeSegment doomed = new NativeSegment(8);
    Object doomedAddr = doomed.addr(0);
    doomed.close();
    for (Map.Entry<String, WordLane> entry : lanes.entrySet()) {
      Object lane = doomedAddr;
      expectRefusedT(() -> entry.getValue().run(lane), "negative closed-x9 refuses");
    }
    check(true, "negative closed-owner-x9", "");
    MethodHandle cas8 = emitSubwordCas("B8N", "atomicCasWord8Addr#");
    MethodHandle cas16 = emitSubwordCas("B16N", "atomicCasWord16Addr#");
    Object pureBase = Addr.pure(0L);
    Object staticBase = Addr.staticBytes(new byte[8]);
    expectCasRefused(cas8, pureBase, "negative subword8 pure-base refuses");
    expectCasRefused(cas16, pureBase, "negative subword16 pure-base refuses");
    expectCasRefused(cas8, staticBase, "negative subword8 static-base refuses");
    expectCasRefused(cas16, staticBase, "negative subword16 static-base refuses");
    NativeSegment shut = new NativeSegment(8);
    Object shutAddr = shut.addr(0);
    shut.close();
    expectCasRefused(cas8, shutAddr, "negative subword8 closed-base refuses");
    expectCasRefused(cas16, shutAddr, "negative subword16 closed-base refuses");
    MethodHandle pxg = emitPtrXchg("XN");
    MethodHandle pcs = emitPtrCas("CN");
    try (NativeSegment seg = new NativeSegment(16);
        NativeSegment t1 = new NativeSegment(8)) {
      Object good = t1.addr(0);
      Object base = seg.addr(0);
      seg.setLong(0, 0x0102030405060708L);
      expectRefusedT(() -> pxchg(pxg, base, good),
          "negative pointer xchg-unregistered refuses");
      seg.setLong(0, 0x0102030405060708L);
      expectRefusedT(() -> pcas(pcs, base, Addr.nullAddr(), good),
          "negative pointer cas-unregistered refuses");
      check(seg.getLong(0) == 0x0102030405060708L,
          "negative pointer cas-loss-no-store", "");
      seg.setLong(0, 0L);
      expectRefusedT(() -> pxchg(pxg, Addr.pure(0), good),
          "negative pointer pure-base refuses");
      expectRefusedT(() -> pxchg(pxg, Addr.staticBytes(new byte[8]), good),
          "negative pointer static-base refuses");
      expectRefusedT(() -> pxchg(pxg, seg.addr(1), good),
          "negative pointer unaligned refuses");
      expectRefusedT(() -> pxchg(pxg, seg.addr(16), good),
          "negative pointer out-of-span refuses");
      expectRefusedT(() -> pxchg(pxg, base, null),
          "negative pointer null-value refuses");
      expectRefusedT(() -> pxchg(pxg, null, good),
          "negative pointer null-base refuses");
      expectRefusedT(() -> pcas(pcs, base, null, good),
          "negative pointer null-expected refuses");
      expectRefusedT(() -> pxchg(pxg, base, Addr.staticBytes(new byte[8])),
          "negative pointer static-value refuses");
    }
    NativeSegment gone = new NativeSegment(8);
    Object goneAddr = gone.addr(0);
    gone.close();
    try (NativeSegment t1 = new NativeSegment(8)) {
      expectRefusedT(() -> pxchg(pxg, goneAddr, t1.addr(0)),
          "negative pointer closed-base refuses");
    }
  }

  public static void main(String[] args) throws Throwable {
    for (Row row : ROWS) {
      regressionArity(row);
    }
    for (Row row : ROWS) {
      positiveEmit(row);
    }
    wordLegs();
    subwordLegs();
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
    tmp = Path(tempfile.mkdtemp(prefix="w187-addr-atomic-cas-"))
    (tmp / "W187AddrAtomicCasProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W187AddrAtomicCasProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp + ":" + str(classes), "W187AddrAtomicCasProbe"],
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


class AddrAtomicCasFamilyFiles(unittest.TestCase):
    def test_guards_present_and_total(self) -> None:
        """Every atomic Addr# row is arity-guarded, with pinned widths."""
        off = OFFADDR_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", off)
        self.assertIn("checked(String op", off)
        for op, (want_args, want_results, attr) in OFFADDR_ROWS.items():
            if attr.startswith("rmw:"):
                continue
            self.assertIn('checked("%s", %d, %d,' % (attr, want_args, want_results),
                          off, "unguarded row: " + op)
        self.assertIn('checked("rmw:" + method, 2, 1,', off)
        sub = SUBWORD_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", sub)
        self.assertIn("checked(String op", sub)
        self.assertIn("checked(row.primop(), 3, 1,", sub)
        self.assertIn("0xFFL", sub)
        self.assertIn("0xFFFFL", sub)
        ptr = ADDRPTR_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", ptr)
        self.assertIn("checked(String op", ptr)
        self.assertIn("checked(PRIMOPS[i], OPERANDS[i], RESULTS[i],", ptr)
        for op in ADDRPTR_ROWS:
            self.assertIn('"%s"' % op, ptr, "lost row: " + op)

    def test_cold_builder_concat_shape(self) -> None:
        """Cold builders assemble with .concat, never + (zero invokedynamic)."""
        for path in (OFFADDR_FAMILY, SUBWORD_FAMILY, ADDRPTR_FAMILY):
            block = _refuse_builder_block(path.read_text(encoding="utf-8"))
            self.assertIn("refuseArity", block)
            self.assertNotIn(" + ", block.split("return ", 1)[1],
                             "string-plus in cold builder: %s" % path.name)

    def test_width_masks_zero_extend(self) -> None:
        """Subword CAS truncates both inputs and zero-extends the witness."""
        sub = SUBWORD_FAMILY.read_text(encoding="utf-8")
        self.assertEqual(sub.count("cb.ldc(mask);"), 3,
                         "mask must guard expect, update, and witness")
        self.assertEqual(sub.count("cb.land();"), 3,
                         "mask must apply via land on all three lanes")
        self.assertIn("cb.lstore(results[0]);", sub)


class AddrAtomicCasRegression(unittest.TestCase):
    def test_malformed_slots_refuse_with_arity(self) -> None:
        """Regression: truncated/surplus slots refuse naming the arity."""
        out = _harness_out()
        for op in (list(OFFADDR_ROWS) + list(SUBWORD_ROWS)
                   + list(ADDRPTR_ROWS)):
            self.assertIn("ok w187-addr-atomic-cas: regression truncated-refusal %s"
                          % op, out,
                          "regression truncated leg failed for " + op + ":\n"
                          + out[-3000:])
            self.assertIn("ok w187-addr-atomic-cas: regression surplus-refusal %s"
                          % op, out,
                          "regression surplus leg failed for " + op + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)


class AddrAtomicCasPositive(unittest.TestCase):
    def test_valid_shapes_emit_and_run(self) -> None:
        """Positive (+): valid arities emit; valid edge programs run exactly."""
        out = _harness_out()
        for op in (list(OFFADDR_ROWS) + list(SUBWORD_ROWS)
                   + list(ADDRPTR_ROWS)):
            self.assertIn("ok w187-addr-atomic-cas: positive emit %s" % op, out,
                          "positive emit failed for " + op)
        for leg in ("positive word rw-roundtrip-",
                    "positive word lane-independence",
                    "positive word cas-win-witness",
                    "positive word cas-win-value",
                    "positive word cas-lose-witness",
                    "positive word cas-lose-value",
                    "positive word cas-order-loses",
                    "positive word cas-order-wins",
                    "positive word xchg-old",
                    "positive word xchg-new",
                    "positive word xchg-chain",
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
                    "positive subword8 win",
                    "positive subword8 loss-witness-old",
                    "positive subword8 truncation-witness",
                    "positive subword16 win",
                    "positive subword16 loss-witness-old",
                    "positive subword16 truncation-witness",
                    "positive pointer xchg-zero-prior-null",
                    "positive pointer xchg-zero-cell-now-update",
                    "positive pointer xchg-null-roundtrip",
                    "positive pointer xchg-chain-prior-t1",
                    "positive pointer xchg-chain-cell-now-t2",
                    "positive pointer cas-win-witness-null",
                    "positive pointer cas-win-cell-now-update",
                    "positive pointer cas-order-loses",
                    "positive pointer cas-order-wins",
                    "positive pointer cas-pure-expect-loses"):
            self.assertIn("ok w187-addr-atomic-cas: " + leg, out,
                          "positive leg missing: " + leg)
        # The repo emit/run checks for the touched rows stay green.
        off = _run_check("ghcjvm.compiler.OffAddrAtomicCheck", "family")
        self.assertIn("offaddratomic-checks ", off)
        sub = _run_check("ghcjvm.compiler.SubwordAddrCasFamilyCheck", "family")
        self.assertIn("ok subwordaddrcas classfile shape for two rows", sub)
        sub_rt = _run_check(
            "ghcjvm.compiler.SubwordAddrCasFamilyCheck", "runtime")
        self.assertIn("ok subwordaddrcas runtime native CAS witnesses", sub_rt)
        ptr = _run_check("ghcjvm.compiler.AddrPointerAtomicCheck", "family")
        self.assertIn("addrpointeratomic-checks ", ptr)


class AddrAtomicCasNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): corrupt schedules refuse fail-closed."""
        out = _harness_out()
        for leg in ("negative unaligned-tokens-1-7-x9",
                    "negative short-span-token-12-x9",
                    "negative past-end-token-16-x9",
                    "negative pure-owner-x9",
                    "negative static-owner-x9",
                    "negative closed-owner-x9",
                    "negative subword8 pure-base refuses",
                    "negative subword16 pure-base refuses",
                    "negative subword8 static-base refuses",
                    "negative subword16 static-base refuses",
                    "negative subword8 closed-base refuses",
                    "negative subword16 closed-base refuses",
                    "negative pointer xchg-unregistered refuses",
                    "negative pointer cas-unregistered refuses",
                    "negative pointer cas-loss-no-store",
                    "negative pointer pure-base refuses",
                    "negative pointer static-base refuses",
                    "negative pointer unaligned refuses",
                    "negative pointer out-of-span refuses",
                    "negative pointer null-value refuses",
                    "negative pointer null-base refuses",
                    "negative pointer null-expected refuses",
                    "negative pointer static-value refuses",
                    "negative pointer closed-base refuses"):
            self.assertIn("ok w187-addr-atomic-cas: " + leg, out,
                          "negative leg missing: " + leg)


if __name__ == "__main__":
    unittest.main()


