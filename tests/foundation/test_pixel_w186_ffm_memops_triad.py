# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w186-02 FFM memops slice.

Owned scope: ``jvm/compiler/src/ghcjvm/compiler/ForeignPtrIntrinsic.java``,
``jvm/compiler/src/ghcjvm/compiler/WriteWord8Family.java``,
``jvm/compiler/src/ghcjvm/compiler/ReadWord8Family.java`` plus this file.

The pixel ``ffi`` and ``libraries`` suites cross these three emitters
constantly (``ForeignPtr`` finalizer installs; subword ``Addr#`` byte
loads/stores used for FFM marshalling). This triad pins their fail-closed
contract on three dimensions:

* slot-arity mismatch: both word8 families wrap every row in a ``checked``
  guard backed by one outlined cold ``refuseArity`` builder, so a
  malformed physical slot array refuses with an op-naming
  ``IllegalArgumentException`` (previously the JVM's own
  ``ArrayIndexOutOfBoundsException`` with no attribution); the
  ``ForeignPtrIntrinsic`` fast path misses silently (``false``: the
  library body runs) on unknown names, free variables, wrong formal
  counts, wrong result shapes, unlifted lanes, and missing/foreign
  constructors, units, or modules.
* width/sign overflow: the ``Word8`` value contract is exact end to end --
  the read emitter zero-extends (``& 0xFF``) so the sign bit (``0x80``)
  reads back as ``128``, never ``-128``; the write emitter truncates to
  the low 8 bits (``l2i``/``i2b``), so every value lands in ``0..255``.
  Offset overflow and out-of-span accesses refuse via the shared
  ``Addr`` span checks (``IndexOutOfBoundsException``), never wrapping.
* non-``Addr#`` base operands: both emitters open with a
  ``checkcast Addr`` so a non-carrier base refuses with
  ``ClassCastException`` out of the emitted code itself; pure, null, and
  static-write profiles refuse inside ``Addr`` (static regions stay
  readable).

``ForeignPtr`` decline-before-commit is pinned too: an exotic
``MallocPtr`` key, thunk contents, or a ``CFinalizers``-mixed list
declines with ``FALLBACK`` (registers untouched, finalizer cell
uncommitted, thunk unforced) and runs the reference body, which raises
the exact refusal -- never a commit-then-fault.

* Regression: truncated/empty/wrong-result slot arrays refuse with the
  op-naming arity error; malformed ``ForeignPtr`` shapes miss without
  emitting; the wrapper keeps its ``RETURN``-discriminating branch.
* Positive (+): valid slot shapes emit and verify; the full 10-lane
  edge-value round-trip lands exactly; static bytes read; the worker and
  wrappers install end to end (``RETURN``, weak claimed, ``()`` staged).
* Negative (-): non-``Addr#`` bases, pure/null profiles, static writes,
  overflowing/past-end/negative offsets, exotic keys, thunks, and
  ``CFinalizers`` mixing all refuse deterministically with no commit.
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

WRITE_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "WriteWord8Family.java")
READ_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
               / "compiler" / "ReadWord8Family.java")
FP_INTRINSIC = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "ForeignPtrIntrinsic.java")

# Markers printed by the single W186FfmMemopsProbe run below.
REGRESSION_MARKERS = (
    "regression arity-refusal writeWord8OffAddr# (2,0)",
    "regression arity-refusal readWord8OffAddr# (2,0)",
    "regression arity-refusal writeWord8OffAddr# (0,0)",
    "regression arity-refusal readWord8OffAddr# (0,0)",
    "regression arity-refusal writeWord8OffAddr# (4,0)",
    "regression arity-refusal readWord8OffAddr# (4,0)",
    "regression arity-refusal writeWord8OffAddr# (3,1)",
    "regression arity-refusal readWord8OffAddr# (3,1)",
    "regression arity-refusal writeWord8OffAddr# (1,1)",
    "regression arity-refusal readWord8OffAddr# (1,1)",
    "regression fp-emit-probeWorker",
    "regression fp-emit-probeWrapper",
    "regression fp-emit-negUnknown",
    "regression fp-emit-negArity",
    "regression fp-emit-negLane",
    "regression fp-emit-negWorkerResult",
    "regression fp-emit-negWrapperVoid",
    "regression fp-wrapper-fallback-branch",
    "regression fp-wrapper-return-branch",
)

POSITIVE_MARKERS = (
    "positive emitter write registered",
    "positive emitter read registered",
    "positive emit write valid",
    "positive emit read valid",
    "positive emitted class parses",
    "positive width-sign round-trip",
    "positive sign-bit zero-extends",
    "positive static read served",
    "positive fp-emit-call probeWorker",
    "positive fp-emit-call probeWrapper",
    "positive fp-cons-registered",
    "positive fp-statics-registered",
    "positive fp-worker-return",
    "positive fp-worker-weak",
    "positive fp-wrapper-return",
    "positive fp-wrapper-unit",
)

NEGATIVE_MARKERS = (
    "negative non-Addr write refused",
    "negative non-Addr read refused",
    "negative pure write refused",
    "negative pure read refused",
    "negative static write refused",
    "negative null read refused",
    "negative read offset 9223372036854775807 refused",
    "negative write offset 9223372036854775807 refused",
    "negative read offset 64 refused",
    "negative write offset 64 refused",
    "negative read offset -1 refused",
    "negative write offset -1 refused",
    "negative fp-emit-silent negUnknown",
    "negative fp-emit-silent negArity",
    "negative fp-emit-silent negLane",
    "negative fp-emit-silent negWorkerResult",
    "negative fp-emit-silent negWrapperVoid",
    "negative fp-emit-noCFin",
    "negative fp-emit-badUnit",
    "negative fp-emit-badModule",
    "negative fp-exotic-decline",
    "negative fp-exotic-untouched",
    "negative fp-exotic-uncommitted",
    "negative fp-thunk-decline",
    "negative fp-thunk-untouched",
    "negative fp-thunk-unforced",
    "negative fp-cfinalizers-decline",
    "negative fp-cfinalizers-untouched",
    "negative fp-cfinalizers-uncommitted",
)

FORBIDDEN_TOKENS = (
    "ffi-downcall",
    "foreignptr-finalize",
    "safe-downcall",
    "unsafe-downcall",
    "w186",
    "memops",
)

HARNESS_JAVA = r"""import ghcjvm.compiler.Admission;
import ghcjvm.compiler.ForeignPtrIntrinsic;
import ghcjvm.compiler.Jstg;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Primops;
import ghcjvm.compiler.ReadWord8Family;
import ghcjvm.compiler.WriteWord8Family;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.MutVar;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.Weak;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

public final class W186FfmMemopsProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w186-ffm-memops: " + name);
    } else {
      System.out.println("FAIL w186-ffm-memops: " + name + " :: " + detail);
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

  // ---------------------------------------------------------- memops arity

  static String tryEmit(Primops.Emitter e, int na, int nr) {
    try {
      ClassDesc cd = ClassDesc.of("w186.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody("p", mt,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, slots(na), slots(nr));
            cb.return_();
          }));
      return "emitted";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  static void arityLegs() {
    Primops.Emitter w = new WriteWord8Family().emitters().get("writeWord8OffAddr#");
    Primops.Emitter r = new ReadWord8Family().emitters().get("readWord8OffAddr#");
    check(w != null, "positive emitter write registered", "missing writeWord8OffAddr#");
    check(r != null, "positive emitter read registered", "missing readWord8OffAddr#");
    check("emitted".equals(tryEmit(w, 3, 0)), "positive emit write valid", tryEmit(w, 3, 0));
    check("emitted".equals(tryEmit(r, 2, 1)), "positive emit read valid", tryEmit(r, 2, 1));
    int[][] shapes = {{2, 0}, {0, 0}, {4, 0}, {3, 1}, {1, 1}};
    for (int[] sh : shapes) {
      String vw = tryEmit(w, sh[0], sh[1]);
      check(vw.startsWith("java.lang.IllegalArgumentException:")
          && vw.contains("writeWord8OffAddr#") && vw.contains("arity"),
          "regression arity-refusal writeWord8OffAddr# (" + sh[0] + "," + sh[1] + ")",
          "saw " + vw);
      String vr = tryEmit(r, sh[0], sh[1]);
      boolean readValid = sh[0] == 2 && sh[1] == 1;
      if (readValid) {
        check("emitted".equals(vr), "positive emit read shape (" + sh[0] + "," + sh[1] + ")",
            "saw " + vr);
      } else {
        check(vr.startsWith("java.lang.IllegalArgumentException:")
            && vr.contains("readWord8OffAddr#") && vr.contains("arity"),
            "regression arity-refusal readWord8OffAddr# (" + sh[0] + "," + sh[1] + ")",
            "saw " + vr);
      }
    }
  }

  // ---------------------------------------------------------- memops exec

  static byte[] memBytes() {
    Primops.Emitter w = new WriteWord8Family().emitters().get("writeWord8OffAddr#");
    Primops.Emitter r = new ReadWord8Family().emitters().get("readWord8OffAddr#");
    ClassDesc cd = ClassDesc.of("w186.Mem");
    return ClassFile.of().build(cd, clb -> {
      clb.withMethodBody("wstore",
          MethodTypeDesc.of(ConstantDescs.CD_void, ClassDesc.of("java.lang.Object"),
              ConstantDescs.CD_long, ConstantDescs.CD_long),
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
            w.emit(cb, new int[] {0, 1, 3}, new int[0]);
            cb.return_();
          });
      clb.withMethodBody("rload",
          MethodTypeDesc.of(ConstantDescs.CD_long, ClassDesc.of("java.lang.Object"),
              ConstantDescs.CD_long),
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
            r.emit(cb, new int[] {0, 1}, new int[] {3});
            cb.lload(3);
            cb.lreturn();
          });
    });
  }

  static final class MemLoader extends ClassLoader {
    MemLoader() {
      super(W186FfmMemopsProbe.class.getClassLoader());
    }

    Class<?> define(String name, byte[] bytes) {
      return defineClass(name, bytes, 0, bytes.length);
    }
  }

  static void execLegs() throws Throwable {
    byte[] bytes = memBytes();
    ClassFile.of().parse(bytes);
    check(true, "positive emitted class parses", "");
    Class<?> cls = new MemLoader().define("w186.Mem", bytes);
    var wstore = cls.getMethod("wstore", Object.class, long.class, long.class);
    var rload = cls.getMethod("rload", Object.class, long.class);
    long[] vals = {0x00L, 0x01L, 0x7FL, 0x80L, 0xFFL, 0x1FFL, -1L, 0x100L,
        Long.MAX_VALUE, Long.MIN_VALUE};
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr base = Addr.nativeAddr(seg, 0);
      for (int i = 0; i < vals.length; i++) {
        wstore.invoke(null, base, (long) i, vals[i]);
      }
      boolean round = true;
      for (int i = 0; i < vals.length; i++) {
        long got = (long) rload.invoke(null, base, (long) i);
        long want = vals[i] & 0xFFL;
        if (got != want || got < 0 || got > 255) {
          round = false;
          check(false, "positive width-sign lane " + i, "wrote " + vals[i] + " got " + got);
        }
      }
      if (round) {
        check(true, "positive width-sign round-trip", "");
      }
      long hi = (long) rload.invoke(null, base, 3L);
      check(hi == 128L, "positive sign-bit zero-extends", "0x80 read as " + hi);
      // Non-Addr# bases refuse out of the emitter's own checkcast.
      try {
        wstore.invoke(null, "not-an-addr", 0L, 1L);
        check(false, "negative non-Addr write refused", "admitted");
      } catch (java.lang.reflect.InvocationTargetException e) {
        check(e.getCause() instanceof ClassCastException, "negative non-Addr write refused",
            "" + e.getCause());
      }
      try {
        rload.invoke(null, "not-an-addr", 0L);
        check(false, "negative non-Addr read refused", "admitted");
      } catch (java.lang.reflect.InvocationTargetException e) {
        check(e.getCause() instanceof ClassCastException, "negative non-Addr read refused",
            "" + e.getCause());
      }
      // Profile refusals through the emitted paths.
      Addr pure = Addr.pure(0x1000L);
      try {
        wstore.invoke(null, pure, 0L, 1L);
        check(false, "negative pure write refused", "admitted");
      } catch (java.lang.reflect.InvocationTargetException e) {
        check(e.getCause() instanceof IllegalStateException, "negative pure write refused",
            "" + e.getCause());
      }
      try {
        rload.invoke(null, pure, 0L);
        check(false, "negative pure read refused", "admitted");
      } catch (java.lang.reflect.InvocationTargetException e) {
        check(e.getCause() instanceof IllegalStateException, "negative pure read refused",
            "" + e.getCause());
      }
      Addr st = Addr.staticBytes(new byte[] {(byte) 0xAB, 0x07});
      long s0 = (long) rload.invoke(null, st, 0L);
      long s1 = (long) rload.invoke(null, st, 1L);
      check(s0 == 0xABL && s1 == 0x07L, "positive static read served", s0 + "/" + s1);
      try {
        wstore.invoke(null, st, 0L, 1L);
        check(false, "negative static write refused", "admitted");
      } catch (java.lang.reflect.InvocationTargetException e) {
        check(e.getCause() instanceof IllegalStateException, "negative static write refused",
            "" + e.getCause());
      }
      try {
        rload.invoke(null, Addr.nullAddr(), 0L);
        check(false, "negative null read refused", "admitted");
      } catch (java.lang.reflect.InvocationTargetException e) {
        check(e.getCause() instanceof IllegalStateException, "negative null read refused",
            "" + e.getCause());
      }
      // Offset overflow / span faults fail closed through the emitted paths.
      for (long off : new long[] {Long.MAX_VALUE, 64L, -1L}) {
        try {
          rload.invoke(null, base, off);
          check(false, "negative read offset " + off + " refused", "admitted");
        } catch (java.lang.reflect.InvocationTargetException e) {
          check(e.getCause() instanceof IndexOutOfBoundsException,
              "negative read offset " + off + " refused", "" + e.getCause());
        }
        try {
          wstore.invoke(null, base, off, 1L);
          check(false, "negative write offset " + off + " refused", "admitted");
        } catch (java.lang.reflect.InvocationTargetException e) {
          check(e.getCause() instanceof IndexOutOfBoundsException,
              "negative write offset " + off + " refused", "" + e.getCause());
        }
      }
    }
  }

  // ---------------------------------------------------------- ForeignPtr

  static final String UNIT = "ghc-internal";
  static final String MODULE = "GHC.Internal.ForeignPtr";
  static final String TYPES_MODULE = "GHC.Internal.Types";
  static final String TUPLE_MODULE = "GHC.Internal.Tuple";

  static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  static final ClassDesc CD_INFO_ARR = CD_INFO.arrayType();
  static final ClassDesc CD_OBJECT_ARR = ConstantDescs.CD_Object.arrayType();
  static final int FALLBACK_RET = 12345;

  static String ctorKey(String module, String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "constructor");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "d");
    id.put("unit", UNIT);
    return Json.render(id);
  }

  static Ident ctorIdent(String module, String name) {
    return new Ident(ctorKey(module, name), "constructor", UNIT, MODULE, "d", name, null, -1);
  }

  static Ident fnIdent(String name) {
    return new Ident("fw-fn-" + name, "value", UNIT, MODULE, "v", name, null, 0);
  }

  static Ident localIdent(String name, int ord) {
    return new Ident("fw-" + name, "value", null, null, "v", name, null, ord);
  }

  static void putCtor(Map<String, Jstg.Constructor> ctors, String module, String name,
      List<Rep> fieldReps) {
    ctors.put(ctorKey(module, name),
        new Jstg.Constructor(ctorIdent(module, name), ctorIdent(module, name + "#ty"), 1,
            fieldReps.size(), fieldReps, null));
  }

  static Doc foreignPtrDoc(String unit, String module, boolean withoutCFin) {
    Map<String, Jstg.Constructor> ctors = new LinkedHashMap<>();
    putCtor(ctors, MODULE, "PlainForeignPtr", List.of(Rep.UNLIFTED));
    putCtor(ctors, MODULE, "MallocPtr", List.of(Rep.UNLIFTED, Rep.UNLIFTED));
    putCtor(ctors, MODULE, "HaskellFinalizers", List.of(Rep.LIFTED));
    putCtor(ctors, MODULE, "NoFinalizers", List.of());
    if (!withoutCFin) {
      putCtor(ctors, MODULE, "CFinalizers", List.of(Rep.LIFTED));
    }
    putCtor(ctors, MODULE, "ForeignPtr", List.of(Rep.LIFTED));
    putCtor(ctors, TYPES_MODULE, ":", List.of(Rep.LIFTED, Rep.LIFTED));
    putCtor(ctors, TYPES_MODULE, "[]", List.of());
    putCtor(ctors, TUPLE_MODULE, "()", List.of());
    return new Doc(unit, module, List.of(), List.of(), ctors, Map.of(), Map.of(),
        new Interface("0", Map.of()));
  }

  static Closure closure(List<List<Rep>> argRepLists, List<Rep> typeReps, List<Ident> free) {
    List<Binder> formals = new ArrayList<>();
    for (int i = 0; i < argRepLists.size(); i++) {
      formals.add(new Binder(localIdent("a" + i, i), argRepLists.get(i), false));
    }
    Lit lit = new Lit("number", "word", "0", null, null, null, null, null);
    return new Closure("reentrant", "none", free, formals, new LitE(lit), typeReps, false);
  }

  record Probe(String method, String jstg, Closure closure, boolean expect) {}

  static List<Probe> probes() {
    List<List<Rep>> lifted2 = List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED));
    List<Probe> out = new ArrayList<>();
    out.add(new Probe("probeWorker", "$waddForeignPtrConcFinalizer",
        closure(lifted2, List.of(), List.of()), true));
    out.add(new Probe("probeWrapper", "addForeignPtrConcFinalizer",
        closure(lifted2, List.of(Rep.LIFTED), List.of()), true));
    out.add(new Probe("negUnknown", "addForeignPtrFinalizer",
        closure(lifted2, List.of(Rep.LIFTED), List.of()), false));
    out.add(new Probe("negArity", "addForeignPtrConcFinalizer",
        closure(List.of(List.of(Rep.LIFTED)), List.of(Rep.LIFTED), List.of()), false));
    out.add(new Probe("negLane", "addForeignPtrConcFinalizer",
        closure(List.of(List.of(Rep.WORD), List.of(Rep.LIFTED)), List.of(Rep.LIFTED),
            List.of()),
        false));
    out.add(new Probe("negWorkerResult", "$waddForeignPtrConcFinalizer",
        closure(lifted2, List.of(Rep.LIFTED), List.of()), false));
    out.add(new Probe("negWrapperVoid", "addForeignPtrConcFinalizer",
        closure(lifted2, List.of(), List.of()), false));
    return out;
  }

  static final class Ctx {
    Constructor<?> codegenCtor;
    Constructor<?> methodCtor;
    Method bindM;
    Object none;
    Field consF;
    Field staticsF;
    Field classNameF;
    Method emitM;
  }

  static Ctx ctx() throws Throwable {
    Ctx c = new Ctx();
    Class<?> codegenC = Class.forName("ghcjvm.compiler.Codegen");
    Class<?> methodC = Class.forName("ghcjvm.compiler.Codegen$Method");
    Class<?> localFunctionsC = Class.forName("ghcjvm.compiler.LocalFunctions");
    c.codegenCtor = codegenC.getDeclaredConstructor(Admission.class, Doc.class, Map.class);
    c.codegenCtor.setAccessible(true);
    c.methodCtor = methodC.getDeclaredConstructor(codegenC, CodeBuilder.class, Map.class,
        Map.class, localFunctionsC);
    c.methodCtor.setAccessible(true);
    c.bindM = methodC.getDeclaredMethod("bind", Binder.class);
    c.bindM.setAccessible(true);
    Field noneF = localFunctionsC.getDeclaredField("NONE");
    noneF.setAccessible(true);
    c.none = noneF.get(null);
    c.consF = codegenC.getDeclaredField("cons");
    c.consF.setAccessible(true);
    c.staticsF = codegenC.getDeclaredField("statics");
    c.staticsF.setAccessible(true);
    c.classNameF = codegenC.getDeclaredField("className");
    c.classNameF.setAccessible(true);
    c.emitM = ForeignPtrIntrinsic.class.getMethod("emitFastPathIfApplicable", codegenC,
        Ident.class, Closure.class, methodC);
    return c;
  }

  static Object newCodegen(Doc doc, Ctx c) {
    try {
      return c.codegenCtor.newInstance(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("newCodegen", e);
    }
  }

  static boolean emitOne(Object cg, Ident fn, Closure cl, Object m, Ctx c) {
    try {
      return (Boolean) c.emitM.invoke(null, cg, fn, cl, m);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("emit " + fn.name(), e);
    }
  }

  record Built(Object cg, String internalName, byte[] bytes, Map<String, Boolean> outcomes) {}

  static Built buildFp(Doc doc, List<Probe> ps, Ctx c) {
    Object cg = newCodegen(doc, c);
    String internalName;
    try {
      internalName = (String) c.classNameF.get(cg);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("className", e);
    }
    ClassDesc thisClass = ClassDesc.ofInternalName(internalName);
    MethodTypeDesc probeDesc = MethodTypeDesc.of(ConstantDescs.CD_int, CD_FIBER,
        ConstantDescs.CD_Object, ConstantDescs.CD_Object);
    Map<String, Boolean> outcomes = new LinkedHashMap<>();
    byte[] bytes = ClassFile.of().build(thisClass, clb -> {
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withField("cons", CD_INFO_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      clb.withField("statics", CD_OBJECT_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      clb.withMethodBody("<init>",
          MethodTypeDesc.of(ConstantDescs.CD_void, CD_INFO_ARR, CD_OBJECT_ARR),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.invokespecial(ConstantDescs.CD_Object, "<init>",
                MethodTypeDesc.of(ConstantDescs.CD_void));
            cb.aload(0);
            cb.aload(1);
            cb.putfield(thisClass, "cons", CD_INFO_ARR);
            cb.aload(0);
            cb.aload(2);
            cb.putfield(thisClass, "statics", CD_OBJECT_ARR);
            cb.return_();
          });
      for (Probe p : ps) {
        clb.withMethodBody(p.method(), probeDesc, ClassFile.ACC_PUBLIC, cb -> {
          Object m;
          try {
            m = c.methodCtor.newInstance(cg, cb, Map.of(), Map.of(), c.none);
            for (Binder formal : p.closure().args()) {
              c.bindM.invoke(m, formal);
            }
          } catch (ReflectiveOperationException e) {
            throw new AssertionError("method " + p.method(), e);
          }
          outcomes.put(p.method(), emitOne(cg, fnIdent(p.jstg()), p.closure(), m, c));
          cb.ldc(FALLBACK_RET);
          cb.ireturn();
        });
      }
    });
    return new Built(cg, internalName, bytes, outcomes);
  }

  static void fpEmitLegs() throws Throwable {
    Ctx c = ctx();
    List<Probe> ps = probes();
    Built full = buildFp(foreignPtrDoc(UNIT, MODULE, false), ps, c);
    for (Probe p : ps) {
      Boolean got = full.outcomes().get(p.method());
      check(got != null && got == p.expect(), "regression fp-emit-" + p.method(),
          "got=" + got + " want=" + p.expect());
    }
    ClassModel cm = ClassFile.of().parse(full.bytes());
    for (String m : List.of("probeWorker", "probeWrapper")) {
      check(countInvokes(cm, m) == 1, "positive fp-emit-call " + m,
          "invokes=" + countInvokes(cm, m));
    }
    for (String m : List.of("negUnknown", "negArity", "negLane", "negWorkerResult",
        "negWrapperVoid")) {
      check(countInvokes(cm, m) == 0, "negative fp-emit-silent " + m,
          "invokes=" + countInvokes(cm, m));
    }
    check(countBranch(cm, "probeWrapper", Opcode.IF_ICMPEQ) == 1,
        "regression fp-wrapper-fallback-branch", "");
    check(countBranch(cm, "probeWrapper", Opcode.IF_ICMPNE) == 1,
        "regression fp-wrapper-return-branch", "wrapper must discriminate RETURN");
    fpExecLegs(full, c);
    // Doc variants refuse cleanly (each gets its own class build).
    List<List<Rep>> lifted2 = List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED));
    Built noCFin = buildFp(foreignPtrDoc(UNIT, MODULE, true),
        List.of(new Probe("negNoCFin", "addForeignPtrConcFinalizer",
            closure(lifted2, List.of(Rep.LIFTED), List.of()), false)),
        c);
    check(Boolean.FALSE.equals(noCFin.outcomes().get("negNoCFin")), "negative fp-emit-noCFin",
        "fired without CFinalizers");
    Built badUnit = buildFp(foreignPtrDoc("base", MODULE, false),
        List.of(new Probe("negUnit", "addForeignPtrConcFinalizer",
            closure(lifted2, List.of(Rep.LIFTED), List.of()), false)),
        c);
    check(Boolean.FALSE.equals(badUnit.outcomes().get("negUnit")), "negative fp-emit-badUnit",
        "fired for foreign unit");
    Built badModule = buildFp(foreignPtrDoc(UNIT, "GHC.Internal.ForeignPtr/Inner", false),
        List.of(new Probe("negModule", "addForeignPtrConcFinalizer",
            closure(lifted2, List.of(Rep.LIFTED), List.of()), false)),
        c);
    check(Boolean.FALSE.equals(badModule.outcomes().get("negModule")),
        "negative fp-emit-badModule", "fired for foreign module");
  }

  static long countInvokes(ClassModel cm, String methodName) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(methodName) || m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv && inv.opcode() == Opcode.INVOKESTATIC
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/ForeignPtrOps")
            && inv.method().name().stringValue().equals("addConcFinalizer")) {
          n++;
        }
      }
    }
    return n;
  }

  static long countBranch(ClassModel cm, String methodName, Opcode op) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(methodName) || m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof BranchInstruction br && br.opcode() == op) {
          n++;
        }
      }
    }
    return n;
  }

  static final class DefLoader extends ClassLoader {
    DefLoader() {
      super(W186FfmMemopsProbe.class.getClassLoader());
    }

    Class<?> define(String binaryName, byte[] bytes) {
      return super.defineClass(binaryName, bytes, 0, bytes.length);
    }
  }

  static final class ConstBody extends Code {
    final Info self;

    ConstBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("const-thunk entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  static Thunk freshThunk() {
    return new Thunk(new ConstBody("w186-thunk").self);
  }

  static Fiber freshFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  @SuppressWarnings("unchecked")
  static void fpExecLegs(Built full, Ctx c) throws Throwable {
    Object cg = full.cg();
    String internalName = full.internalName();
    byte[] bytes = full.bytes();
    Map<String, Integer> cons = (Map<String, Integer>) c.consF.get(cg);
    Map<String, Integer> statics = (Map<String, Integer>) c.staticsF.get(cg);
    check(cons.size() == 9, "positive fp-cons-registered", "" + cons.keySet());
    check(statics.size() == 3, "positive fp-statics-registered", "" + statics.keySet());
    Info plainInfo = Info.constructor("w186.PlainForeignPtr", 3, new byte[] {Abi.REP_REF});
    Info mallocInfo = Info.constructor("w186.MallocPtr", 4, new byte[] {Abi.REP_REF, Abi.REP_REF});
    Info haskInfo = Info.constructor("w186.HaskellFinalizers", 5, new byte[] {Abi.REP_REF});
    Info nofinInfo = Info.constructor("w186.NoFinalizers", 6, new byte[0]);
    Info cfinInfo = Info.constructor("w186.CFinalizers", 7, new byte[] {Abi.REP_REF});
    Info fpInfo = Info.constructor("w186.ForeignPtr", 1, new byte[] {Abi.REP_REF});
    Info consInfo = Info.constructor("w186.:", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
    Info nilInfo = Info.constructor("w186.[]", 1, new byte[0]);
    Info unitInfo = Info.constructor("w186.()", 1, new byte[0]);
    Info finInfo = Info.constructor("w186.fin", 9, new byte[0]);
    Con nilCon = new Con.C0(nilInfo);
    Con nofinCon = new Con.C0(nofinInfo);
    Con unitCon = new Con.C0(unitInfo);
    Con fin = new Con.C0(finInfo);
    Map<String, Info> consByKey = Map.of(ctorKey(MODULE, "PlainForeignPtr"), plainInfo,
        ctorKey(MODULE, "MallocPtr"), mallocInfo,
        ctorKey(MODULE, "HaskellFinalizers"), haskInfo,
        ctorKey(MODULE, "NoFinalizers"), nofinInfo,
        ctorKey(MODULE, "CFinalizers"), cfinInfo, ctorKey(MODULE, "ForeignPtr"), fpInfo,
        ctorKey(TYPES_MODULE, ":"), consInfo, ctorKey(TYPES_MODULE, "[]"), nilInfo,
        ctorKey(TUPLE_MODULE, "()"), unitInfo);
    Map<String, Con> staticsByKey = Map.of(ctorKey(TYPES_MODULE, "[]"), nilCon,
        ctorKey(TUPLE_MODULE, "()"), unitCon, ctorKey(MODULE, "NoFinalizers"), nofinCon);
    Info[] consArr = new Info[cons.size()];
    for (Map.Entry<String, Integer> e : cons.entrySet()) {
      consArr[e.getValue()] = consByKey.get(e.getKey());
    }
    Object[] staticsArr = new Object[statics.size()];
    for (Map.Entry<String, Integer> e : statics.entrySet()) {
      staticsArr[e.getValue()] = staticsByKey.get(e.getKey());
    }
    try {
      Class<?> cls = new DefLoader().define(internalName.replace('/', '.'), bytes);
      Constructor<?> ctor = cls.getDeclaredConstructor(Info[].class, Object[].class);
      Object inst = ctor.newInstance((Object) consArr, (Object) staticsArr);
      Fiber f0 = freshFiber();
      Con plain = new Con.R1(plainInfo, new MutVar(nofinCon));
      Object workerRet = cls.getMethod("probeWorker", Fiber.class, Object.class, Object.class)
          .invoke(inst, f0, plain, fin);
      check(Integer.valueOf(Abi.RETURN).equals(workerRet), "positive fp-worker-return",
          "" + workerRet);
      check(f0.r[0] instanceof Weak, "positive fp-worker-weak", "" + f0.r[0]);
      Fiber f1 = freshFiber();
      Con plain1 = new Con.R1(plainInfo, new MutVar(nofinCon));
      Object wrapperRet = cls.getMethod("probeWrapper", Fiber.class, Object.class, Object.class)
          .invoke(inst, f1, plain1, fin);
      check(Integer.valueOf(Abi.RETURN).equals(wrapperRet), "positive fp-wrapper-return",
          "" + wrapperRet);
      check(f1.r[0] == unitCon, "positive fp-wrapper-unit", "" + f1.r[0]);
      // Fail-closed decline: an exotic MallocPtr key commits nothing and runs
      // the body with registers untouched (falls through to the marker,
      // sentinel preserved, cell still the empty list: no CAS happened).
      Fiber f2 = freshFiber();
      MutVar mvExotic = new MutVar(nofinCon);
      Con mallocBad = new Con.R2(mallocInfo, mvExotic, "non-heap-key");
      f2.r[0] = "sentinel";
      Object declineRet = cls
          .getMethod("probeWrapper", Fiber.class, Object.class, Object.class)
          .invoke(inst, f2, mallocBad, fin);
      check(Integer.valueOf(FALLBACK_RET).equals(declineRet), "negative fp-exotic-decline",
          "got=" + declineRet);
      check("sentinel".equals(f2.r[0]), "negative fp-exotic-untouched", "" + f2.r[0]);
      check(mvExotic.read() == nofinCon, "negative fp-exotic-uncommitted",
          "" + mvExotic.read());
      // Thunk contents decline without forcing.
      Thunk stuck = freshThunk();
      Fiber f4 = freshFiber();
      f4.r[0] = "sentinel";
      Object fb = cls.getMethod("probeWrapper", Fiber.class, Object.class, Object.class)
          .invoke(inst, f4, stuck, fin);
      check(Integer.valueOf(FALLBACK_RET).equals(fb), "negative fp-thunk-decline", "" + fb);
      check("sentinel".equals(f4.r[0]), "negative fp-thunk-untouched", "" + f4.r[0]);
      check(stuck.stateAcquire() == Thunk.UNEVALUATED, "negative fp-thunk-unforced", "");
      // CFinalizers mixing declines: the worker raises the exact refusal.
      Fiber f5 = freshFiber();
      Con cfinList = new Con.R1(cfinInfo, nilCon);
      MutVar mvCfin = new MutVar(cfinList);
      Con plainCfin = new Con.R1(plainInfo, mvCfin);
      f5.r[0] = "sentinel";
      Object cfinRet = cls
          .getMethod("probeWrapper", Fiber.class, Object.class, Object.class)
          .invoke(inst, f5, plainCfin, fin);
      check(Integer.valueOf(FALLBACK_RET).equals(cfinRet), "negative fp-cfinalizers-decline",
          "got=" + cfinRet);
      check("sentinel".equals(f5.r[0]), "negative fp-cfinalizers-untouched", "" + f5.r[0]);
      check(mvCfin.read() == cfinList, "negative fp-cfinalizers-uncommitted",
          "" + mvCfin.read());
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("execute", e);
    }
  }

  public static void main(String[] args) throws Throwable {
    arityLegs();
    execLegs();
    fpEmitLegs();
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
    # Nix-store fallback (same layout the repo pins via nix develop).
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
    tmp = Path(tempfile.mkdtemp(prefix="w186-ffm-memops-"))
    (tmp / "W186FfmMemopsProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W186FfmMemopsProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g", "-cp", cp + ":" + str(classes), "W186FfmMemopsProbe"],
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


class FfmMemopsFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (WRITE_FAMILY, READ_FAMILY, FP_INTRINSIC):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_arity_guards_present_and_total(self) -> None:
        """Every row is arity-guarded with its op-attributed refusal."""
        write = WRITE_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked(spec.op(), 3, 0,', write)
        self.assertIn('new Word8WriteSpec("writeWord8OffAddr#", "writeInt8Off",',
                      write)
        self.assertIn("private static IllegalArgumentException refuseArity(",
                      write)
        read = READ_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("readWord8OffAddr#", 2, 1,', read)
        self.assertIn("private static IllegalArgumentException refuseArity(",
                      read)
        fp = FP_INTRINSIC.read_text(encoding="utf-8")
        for needle in ("live.size() != 2",
                       "isLiftedFormal(",
                       "ForeignPtrOps.FALLBACK",
                       "Abi.RETURN",
                       "cb.if_icmpne(direct)",
                       "addConcFinalizer",
                       "return false"):
            self.assertIn(needle, fp, "gate missing in ForeignPtrIntrinsic: "
                          + needle)

    def test_width_sign_shape(self) -> None:
        """Zero-extending read, truncating write, Addr-typed base."""
        write = WRITE_FAMILY.read_text(encoding="utf-8")
        for needle in ("cb.checkcast(CD_ADDR);",
                       '"writeInt8Off"',
                       "cb.l2i();",
                       "cb.i2b();"):
            self.assertIn(needle, write, "write shape missing: " + needle)
        read = READ_FAMILY.read_text(encoding="utf-8")
        for needle in ("cb.checkcast(CD_ADDR);",
                       '"readInt8Off"',
                       "cb.sipush(0xFF);",
                       "cb.iand();",
                       "cb.i2l();"):
            self.assertIn(needle, read, "read shape missing: " + needle)

    def test_no_benchmark_special_casing(self) -> None:
        for path in (WRITE_FAMILY, READ_FAMILY, FP_INTRINSIC):
            code = _code_without_comments(path).lower()
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))


class FfmMemopsRegression(unittest.TestCase):
    def test_malformed_slots_refuse_with_arity(self) -> None:
        out = _harness_out()
        for marker in REGRESSION_MARKERS:
            self.assertIn("ok w186-ffm-memops: " + marker, out,
                          "regression leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)


class FfmMemopsPositive(unittest.TestCase):
    def test_valid_shapes_emit_and_run(self) -> None:
        out = _harness_out()
        for marker in POSITIVE_MARKERS:
            self.assertIn("ok w186-ffm-memops: " + marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)
        self.assertNotIn("FAIL ", out)


class FfmMemopsNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _harness_out()
        for marker in NEGATIVE_MARKERS:
            self.assertIn("ok w186-ffm-memops: " + marker, out,
                          "negative leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()
