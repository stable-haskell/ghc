# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w189-02 pixel.

Owned scope: ``jvm/compiler/src/ghcjvm/compiler/AllocationCounterFamily.java``,
``jvm/compiler/src/ghcjvm/compiler/CcsFamily.java``,
``jvm/compiler/src/ghcjvm/compiler/WhereFromFamily.java`` plus this file.

Defect: the ``rts``/``prof`` allocation-counter setters
(``setThreadAllocationCounter#`` / ``setOtherThreadAllocationCounter#`` — the
thread-scoped carriers of the ``setAllocationCounter#`` family; the
``getAllocationCounter#`` getters stay integrator-owned foreign prims over
``AllocationCounterOps.readCurrent``/``readOther`` and are out of scope),
the CCS null-token emitters (``getCurrentCCS#`` / ``getCCSOf#``) and
transparent apply (``clearCCS#``), and ``whereFrom#`` admitted malformed
sites silently:

* both counter setters never validated the declared result: a site
  declaring a non-void (``INT``), empty, or paired result lowered past
  every guard and silently dropped it (both rows are ``VOID``-only).
* both CCS null-token emitters indexed their physical slot arrays
  directly: a short result array surfaced as the JVM's own unattributed
  ``ArrayIndexOutOfBoundsException``, while a short argument array
  emitted silently (the dummy slot is never read).
* ``clearCCS#`` never validated the ``State#`` position: any second
  argument admitted, its state silently ignored by the transparent apply.
* ``whereFrom#`` never validated the declared result (a ``VOID``-only,
  ``ADDR``, or paired result silently reinterpreted the ``w[0]``
  hit/miss flag) nor the ``State#`` token position (any third argument
  admitted).

Fix: fail-closed guards behind outlined cold builders, mirroring the
pinned sibling disciplines — the ``closureSize#`` result gate
(``HeapClosureFamily``), the word-emitter slot guard (w187), and the
allocation-counter trailing-token check:

* ``AllocationCounterFamily.checkVoidResults`` refuses every non
  ``[VOID]`` declared result with ``"<op> expects a void-only result"``.
* ``CcsFamily.checked`` wraps both null-token emitters behind the
  ``(1, 1)`` physical-slot guard refusing with ``"ccs <op> emitter
  physical slot arity: saw (a,r), want (1,1)"``; ``emitClearCCS``
  validates the trailing token, refusing with ``"clearCCS# expects a
  State# token"``.
* ``WhereFromFamily.checkWhereFromResults`` requires exactly one
  non-void ``INT`` result (accepting both the pinned ``(VOID, INT)``
  and the single-``INT`` shape), refusing with ``"whereFrom# expects
  one Int# result"``; the trailing token refuses with
  ``"whereFrom# expects a State# token argument"``.

Valid shapes emit byte-identical code (the guards sit before any
emission; the pinned ``AllocationCounterFamilyCheck``,
``WhereFromEmitCheck``, and ``CcsClearCheck``/``CcsCheck`` batteries
still pass unchanged and run as the end-to-end positive leg below).

* Regression: the exact pre-fix shapes refuse here — non-void/empty/
  paired setter results, all five malformed ``(a, r)`` slot shapes per
  CCS emitter (``AIOOBE``/silent pre-fix), the ignored ``clearCCS#``
  state position, and the ``whereFrom#`` result/token positions.
* Positive (+): valid shapes lower past the guards, both emitters emit
  and execute to the null token without reading the dummy,
  ``clearCCS#`` stays result-poly (``LIFTED``/``WORD``/``ADDR``/
  ``UNLIFTED`` admit), and the pre-existing family/exec batteries
  pass end to end.
* Negative (-): wrong arities, wrong lanes (ref-lane value,
  word-lane holder/action/closure/out), non-token trailing states, and
  void/empty/paired results all refuse deterministically.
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

ALLOC_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "AllocationCounterFamily.java")
CCS_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
              / "compiler" / "CcsFamily.java")
WHERE_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "WhereFromFamily.java")

_ALLOC_SELF = "setThreadAllocationCounter#"
_ALLOC_OTHER = "setOtherThreadAllocationCounter#"
_CCS_OPS = ("getCurrentCCS#", "getCCSOf#")
_BAD_SLOTS = ("(0,0)", "(1,0)", "(0,1)", "(2,1)", "(1,2)")

REGRESSION_MARKERS = (
    "regression ccs-emitter-registered getCurrentCCS#",
    "regression ccs-emitter-registered getCCSOf#",
) + tuple(
    "regression alloc-self-%s-result-refused" % shape
    for shape in ("int", "empty", "pair")
) + tuple(
    "regression alloc-other-%s-result-refused" % shape
    for shape in ("int", "empty", "pair")
) + tuple(
    "regression ccs-%s-slots-%s-refused" % (op, shape)
    for op in _CCS_OPS
    for shape in _BAD_SLOTS
) + (
    "regression clearccs-state-token-refused",
    "regression wherefrom-result-void-refused",
    "regression wherefrom-result-addr-refused",
    "regression wherefrom-result-pair-refused",
    "regression wherefrom-state-token-refused",
)

POSITIVE_MARKERS = (
    "positive alloc-self-value-only-admits",
    "positive alloc-self-token-admits",
    "positive alloc-other-admits",
    "positive alloc-other-token-admits",
    "positive alloc-emitter-refuses-plain " + _ALLOC_SELF,
    "positive alloc-emitter-refuses-plain " + _ALLOC_OTHER,
) + tuple(
    "positive ccs-%s-emits" % op for op in _CCS_OPS
) + tuple(
    "positive ccs-%s-null-token" % op for op in _CCS_OPS
) + tuple(
    "positive clearccs-%s-admits" % rep
    for rep in ("lifted", "word", "addr", "unlifted")
) + (
    "positive wherefrom-int-admits",
    "positive wherefrom-void-int-admits",
    "positive wherefrom-emitter-refuses-plain",
)

NEGATIVE_MARKERS = (
    "negative alloc-self-arity-zero",
    "negative alloc-self-arity-tokenless-extra",
    "negative alloc-other-arity-one",
    "negative alloc-self-value-ref-lane",
    "negative alloc-other-holder-word-lane",
    "negative clearccs-arity-one",
    "negative clearccs-arity-three",
    "negative clearccs-result-empty",
    "negative clearccs-result-void",
    "negative clearccs-result-pair",
    "negative clearccs-action-word-lane",
    "negative wherefrom-arity-two",
    "negative wherefrom-arity-four",
    "negative wherefrom-closure-word-lane",
    "negative wherefrom-out-word-lane",
)

FORBIDDEN_TOKENS = (
    "benchmark",
    "nofib",
    "special-case",
)

HARNESS_JAVA = r"""package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Addr;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

/** w189-02 triad probe: arity and state-token guards across the three families. */
public final class W189AllocCcsProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String marker, String detail) {
    if (cond) {
      System.out.println("ok w189-alloc-ccs: " + marker);
    } else {
      System.out.println("FAIL w189-alloc-ccs: " + marker + " :: " + detail);
      FAILURES.add(marker);
    }
  }

  static Ident ident(String name, int ordinal) {
    return new Ident(name, "value", null, null, "var", name, null, ordinal);
  }

  static final Ident VALUE = ident("value", 0);
  static final Ident HOLDER = ident("holder", 1);
  static final Ident TOKEN = ident("state", 2);
  static final Ident EXTRA = ident("extra", 3);
  static final Ident ACTION = ident("action", 4);
  static final Ident CLOSURE = ident("closure", 5);
  static final Ident OUT = ident("out", 6);

  static final AllocationCounterFamily ALLOC = new AllocationCounterFamily();
  static final CcsFamily CCS = new CcsFamily();
  static final WhereFromFamily WHERE = new WhereFromFamily();
  static final Handler ALLOC_SELF = ALLOC.handlers().get("setThreadAllocationCounter#");
  static final Handler ALLOC_OTHER = ALLOC.handlers().get("setOtherThreadAllocationCounter#");
  static final Handler CLEAR = CCS.handlers().get("clearCCS#");
  static final Handler WHEREFROM = WHERE.handlers().get("whereFrom#");

  static Codegen codegen(String module) throws Admission.Inconsistent {
    Doc doc = new Doc("w189-test", module, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    java.lang.reflect.Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  static Codegen.Method allocMethod(Codegen cg, boolean valueWord, boolean holderRef,
      boolean tokenZeroWidth) {
    Codegen.Method m = cg.new Method(null, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(VALUE.key(), new Codegen.Local(4, !valueWord));
    m.locals.put(HOLDER.key(), new Codegen.Local(6, holderRef));
    if (tokenZeroWidth) {
      m.zeroWidth.add(TOKEN.key());
    }
    m.next = 8;
    return m;
  }

  static Codegen.Method ccsMethod(Codegen cg, boolean actionRef, boolean tokenZeroWidth) {
    Codegen.Method m = cg.new Method(null, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(ACTION.key(), new Codegen.Local(4, actionRef));
    if (tokenZeroWidth) {
      m.zeroWidth.add(TOKEN.key());
    }
    m.next = 8;
    return m;
  }

  static Codegen.Method whereMethod(Codegen cg, boolean closureRef, boolean outRef,
      boolean tokenZeroWidth) {
    Codegen.Method m = cg.new Method(null, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(CLOSURE.key(), new Codegen.Local(2, closureRef));
    m.locals.put(OUT.key(), new Codegen.Local(3, outRef));
    if (tokenZeroWidth) {
      m.zeroWidth.add(TOKEN.key());
    }
    m.next = 8;
    return m;
  }

  static OpE op(String name, List<Arg> args, List<Rep> results) {
    return new OpE(new Op("primop", name, null, null, null, null, null), args, results, null);
  }

  static String lower(Handler h, OpE op, Codegen.Method m, CodegenCtx ctx) {
    try {
      h.lower(op, new Codegen.Tail(), m, ctx);
      return "admitted";
    } catch (Codegen.Failure f) {
      return "failure: " + f.getMessage();
    } catch (NullPointerException | IllegalArgumentException pastGuards) {
      return "past-guards";
    }
  }

  static boolean refused(String outcome, String needle) {
    return outcome.startsWith("failure: ") && outcome.contains(needle);
  }

  static boolean admitted(String outcome) {
    return outcome.equals("past-guards") || outcome.equals("admitted");
  }

  static void allocLegs() throws Exception {
    Codegen cg = codegen("AllocGuards");
    CodegenCtx ctx = context(cg);
    String self = "setThreadAllocationCounter#";
    String other = "setOtherThreadAllocationCounter#";
    check(refused(lower(ALLOC_SELF, op(self, List.of(new VarArg(VALUE)), List.of(Rep.INT)),
        allocMethod(cg, true, true, false), ctx), "void-only result"),
        "regression alloc-self-int-result-refused",
        "int result admitted");
    check(refused(lower(ALLOC_SELF, op(self, List.of(new VarArg(VALUE)), List.of()),
        allocMethod(cg, true, true, false), ctx), "void-only result"),
        "regression alloc-self-empty-result-refused",
        "empty results admitted");
    check(refused(lower(ALLOC_SELF, op(self, List.of(new VarArg(VALUE)),
        List.of(Rep.VOID, Rep.VOID)), allocMethod(cg, true, true, false), ctx),
        "void-only result"),
        "regression alloc-self-pair-result-refused",
        "paired results admitted");
    check(refused(lower(ALLOC_OTHER,
        op(other, List.of(new VarArg(VALUE), new VarArg(HOLDER)), List.of(Rep.INT)),
        allocMethod(cg, true, true, false), ctx), "void-only result"),
        "regression alloc-other-int-result-refused",
        "int result admitted");
    check(refused(lower(ALLOC_OTHER,
        op(other, List.of(new VarArg(VALUE), new VarArg(HOLDER)), List.of()),
        allocMethod(cg, true, true, false), ctx), "void-only result"),
        "regression alloc-other-empty-result-refused",
        "empty results admitted");
    check(refused(lower(ALLOC_OTHER,
        op(other, List.of(new VarArg(VALUE), new VarArg(HOLDER)),
            List.of(Rep.VOID, Rep.VOID)),
        allocMethod(cg, true, true, false), ctx), "void-only result"),
        "regression alloc-other-pair-result-refused",
        "paired results admitted");
    check(admitted(lower(ALLOC_SELF, op(self, List.of(new VarArg(VALUE)), List.of(Rep.VOID)),
        allocMethod(cg, true, true, false), ctx)),
        "positive alloc-self-value-only-admits", "value-only refused");
    check(admitted(lower(ALLOC_SELF,
        op(self, List.of(new VarArg(VALUE), new VarArg(TOKEN)), List.of(Rep.VOID)),
        allocMethod(cg, true, true, true), ctx)),
        "positive alloc-self-token-admits", "token shape refused");
    check(admitted(lower(ALLOC_OTHER,
        op(other, List.of(new VarArg(VALUE), new VarArg(HOLDER)), List.of(Rep.VOID)),
        allocMethod(cg, true, true, false), ctx)),
        "positive alloc-other-admits", "holder shape refused");
    check(admitted(lower(ALLOC_OTHER,
        op(other, List.of(new VarArg(VALUE), new VarArg(HOLDER), new VarArg(TOKEN)),
            List.of(Rep.VOID)),
        allocMethod(cg, true, true, true), ctx)),
        "positive alloc-other-token-admits", "token shape refused");
    for (String name : List.of(self, other)) {
      try {
        ALLOC.emitters().get(name).emit(null, new int[] {4}, new int[0]);
        check(false, "positive alloc-emitter-refuses-plain " + name, "plain emitter accepted");
      } catch (IllegalStateException expected) {
        check(expected.getMessage().contains("must be emitted by Codegen"),
            "positive alloc-emitter-refuses-plain " + name, "wrong refusal");
      }
    }
    check(refused(lower(ALLOC_SELF, op(self, List.of(), List.of(Rep.VOID)),
        allocMethod(cg, true, true, false), ctx), "one argument"),
        "negative alloc-self-arity-zero", "empty args admitted");
    check(refused(lower(ALLOC_SELF,
        op(self, List.of(new VarArg(VALUE), new VarArg(EXTRA)), List.of(Rep.VOID)),
        allocMethod(cg, true, true, false), ctx), "one argument"),
        "negative alloc-self-arity-tokenless-extra", "non-token second arg admitted");
    check(refused(lower(ALLOC_OTHER, op(other, List.of(new VarArg(VALUE)), List.of(Rep.VOID)),
        allocMethod(cg, true, true, false), ctx), "two arguments"),
        "negative alloc-other-arity-one", "short args admitted");
    check(refused(lower(ALLOC_SELF, op(self, List.of(new VarArg(VALUE)), List.of(Rep.VOID)),
        allocMethod(cg, false, true, false), ctx), "word local"),
        "negative alloc-self-value-ref-lane", "ref-lane value admitted");
    check(refused(lower(ALLOC_OTHER,
        op(other, List.of(new VarArg(VALUE), new VarArg(HOLDER)), List.of(Rep.VOID)),
        allocMethod(cg, true, false, false), ctx), "reference local"),
        "negative alloc-other-holder-word-lane", "word-lane holder admitted");
  }

  static String tryEmit(Primops.Emitter e, int na, int nr) {
    try {
      ClassDesc cd = ClassDesc.of("w189.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody("p", mt,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          (Consumer<CodeBuilder>) cb -> {
            int[] a = new int[na];
            int[] r = new int[nr];
            for (int i = 0; i < na; i++) {
              a[i] = i;
            }
            for (int i = 0; i < nr; i++) {
              r[i] = i;
            }
            e.emit(cb, a, r);
            cb.return_();
          }));
      return "emitted";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");

  static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(W189AllocCcsProbe.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  static String execNullToken(String name) {
    try {
      Primops.Emitter e = CCS.emitters().get(name);
      byte[] bytes = ClassFile.of().build(ClassDesc.of("w189.CcsStub"), clb ->
          clb.withMethodBody("run",
              MethodTypeDesc.of(CD_ADDR, ConstantDescs.CD_Object),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
              (Consumer<CodeBuilder>) cb -> {
                e.emit(cb, new int[] {0}, new int[] {1});
                cb.aload(1);
                cb.areturn();
              }));
      List<String> errors = ClassFile.of().verify(bytes).stream().map(Object::toString).toList();
      if (!errors.isEmpty()) {
        return "unverifiable: " + errors;
      }
      Class<?> stub = new ProbeLoader().define(bytes);
      Method run = stub.getMethod("run", Object.class);
      Object token = run.invoke(null, new Object());
      if (token instanceof Addr a && Addr.nullAddr().eq(a)) {
        return "null-token";
      }
      return "wrong-token: " + token;
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  static void ccsEmitterLegs() {
    for (String name : List.of("getCurrentCCS#", "getCCSOf#")) {
      Primops.Emitter e = CCS.emitters().get(name);
      check(e != null, "regression ccs-emitter-registered " + name, "missing emitter");
      int[][] bad = {{0, 0}, {1, 0}, {0, 1}, {2, 1}, {1, 2}};
      for (int[] shape : bad) {
        String got = tryEmit(e, shape[0], shape[1]);
        check(got.startsWith("java.lang.IllegalArgumentException:")
            && got.contains(name) && got.contains("arity"),
            "regression ccs-" + name + "-slots-(" + shape[0] + "," + shape[1] + ")-refused",
            "saw " + got);
      }
      check("emitted".equals(tryEmit(e, 1, 1)),
          "positive ccs-" + name + "-emits", "valid slots refused");
      check("null-token".equals(execNullToken(name)),
          "positive ccs-" + name + "-null-token", "exec saw " + execNullToken(name));
    }
  }

  static void clearCcsLegs() throws Exception {
    Codegen cg = codegen("ClearGuards");
    CodegenCtx ctx = context(cg);
    String shape = "two arguments and one non-void result";
    check(refused(lower(CLEAR,
        op("clearCCS#", List.of(new VarArg(ACTION), new VarArg(EXTRA)), List.of(Rep.LIFTED)),
        ccsMethod(cg, true, false), ctx), "State# token"),
        "regression clearccs-state-token-refused",
        "non-token state admitted");
    for (Rep r : List.of(Rep.LIFTED, Rep.WORD, Rep.ADDR, Rep.UNLIFTED)) {
      check(admitted(lower(CLEAR,
          op("clearCCS#", List.of(new VarArg(ACTION), new VarArg(TOKEN)), List.of(r)),
          ccsMethod(cg, true, true), ctx)),
          "positive clearccs-" + r + "-admits", r + " result refused");
    }
    check(refused(lower(CLEAR,
        op("clearCCS#", List.of(new VarArg(ACTION)), List.of(Rep.LIFTED)),
        ccsMethod(cg, true, true), ctx), shape),
        "negative clearccs-arity-one", "short args admitted");
    check(refused(lower(CLEAR,
        op("clearCCS#",
            List.of(new VarArg(ACTION), new VarArg(TOKEN), new VarArg(ACTION)),
            List.of(Rep.LIFTED)),
        ccsMethod(cg, true, true), ctx), shape),
        "negative clearccs-arity-three", "long args admitted");
    check(refused(lower(CLEAR,
        op("clearCCS#", List.of(new VarArg(ACTION), new VarArg(TOKEN)), List.of()),
        ccsMethod(cg, true, true), ctx), shape),
        "negative clearccs-result-empty", "empty results admitted");
    check(refused(lower(CLEAR,
        op("clearCCS#", List.of(new VarArg(ACTION), new VarArg(TOKEN)), List.of(Rep.VOID)),
        ccsMethod(cg, true, true), ctx), shape),
        "negative clearccs-result-void", "void result admitted");
    check(refused(lower(CLEAR,
        op("clearCCS#", List.of(new VarArg(ACTION), new VarArg(TOKEN)),
            List.of(Rep.LIFTED, Rep.LIFTED)),
        ccsMethod(cg, true, true), ctx), shape),
        "negative clearccs-result-pair", "paired results admitted");
    check(refused(lower(CLEAR,
        op("clearCCS#", List.of(new VarArg(ACTION), new VarArg(TOKEN)), List.of(Rep.LIFTED)),
        ccsMethod(cg, false, true), ctx), "reference-lane action local"),
        "negative clearccs-action-word-lane", "word-lane action admitted");
  }

  static void whereFromLegs() throws Exception {
    Codegen cg = codegen("WhereGuards");
    CodegenCtx ctx = context(cg);
    List<Arg> good = List.of(new VarArg(CLOSURE), new VarArg(OUT), new VarArg(TOKEN));
    check(refused(lower(WHEREFROM, op("whereFrom#", good, List.of(Rep.VOID)),
        whereMethod(cg, true, true, true), ctx), "one Int# result"),
        "regression wherefrom-result-void-refused",
        "void-only results admitted");
    check(refused(lower(WHEREFROM, op("whereFrom#", good, List.of(Rep.ADDR)),
        whereMethod(cg, true, true, true), ctx), "one Int# result"),
        "regression wherefrom-result-addr-refused",
        "addr result admitted");
    check(refused(lower(WHEREFROM, op("whereFrom#", good, List.of(Rep.INT, Rep.INT)),
        whereMethod(cg, true, true, true), ctx), "one Int# result"),
        "regression wherefrom-result-pair-refused",
        "paired results admitted");
    check(refused(lower(WHEREFROM,
        op("whereFrom#", List.of(new VarArg(CLOSURE), new VarArg(OUT), new VarArg(EXTRA)),
            List.of(Rep.INT)),
        whereMethod(cg, true, true, false), ctx), "State# token"),
        "regression wherefrom-state-token-refused",
        "non-token state admitted");
    check(admitted(lower(WHEREFROM, op("whereFrom#", good, List.of(Rep.INT)),
        whereMethod(cg, true, true, true), ctx)),
        "positive wherefrom-int-admits", "single-int refused");
    check(admitted(lower(WHEREFROM, op("whereFrom#", good, List.of(Rep.VOID, Rep.INT)),
        whereMethod(cg, true, true, true), ctx)),
        "positive wherefrom-void-int-admits", "pinned shape refused");
    try {
      WHERE.emitters().get("whereFrom#").emit(null, new int[0], new int[0]);
      check(false, "positive wherefrom-emitter-refuses-plain", "plain emitter accepted");
    } catch (IllegalStateException expected) {
      check(expected.getMessage().contains("must be emitted by Codegen"),
          "positive wherefrom-emitter-refuses-plain", "wrong refusal");
    }
    check(refused(lower(WHEREFROM,
        op("whereFrom#", good.subList(0, 2), List.of(Rep.INT)),
        whereMethod(cg, true, true, true), ctx), "value, an out buffer, and State#"),
        "negative wherefrom-arity-two", "short args admitted");
    check(refused(lower(WHEREFROM,
        op("whereFrom#",
            List.of(new VarArg(CLOSURE), new VarArg(OUT), new VarArg(TOKEN), new VarArg(EXTRA)),
            List.of(Rep.INT)),
        whereMethod(cg, true, true, true), ctx), "value, an out buffer, and State#"),
        "negative wherefrom-arity-four", "long args admitted");
    check(refused(lower(WHEREFROM, op("whereFrom#", good, List.of(Rep.INT)),
        whereMethod(cg, false, true, true), ctx), "reference local"),
        "negative wherefrom-closure-word-lane", "word-lane closure admitted");
    check(refused(lower(WHEREFROM, op("whereFrom#", good, List.of(Rep.INT)),
        whereMethod(cg, true, false, true), ctx), "reference local"),
        "negative wherefrom-out-word-lane", "word-lane out buffer admitted");
  }

  public static void main(String[] args) throws Exception {
    allocLegs();
    ccsEmitterLegs();
    clearCcsLegs();
    whereFromLegs();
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
    tmp = Path(tempfile.mkdtemp(prefix="w189-alloc-ccs-"))
    (tmp / "W189AllocCcsProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W189AllocCcsProbe.java")],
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
         "ghcjvm.compiler.W189AllocCcsProbe"],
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


def _run_check(main: str, args: list[str], needle: str) -> None:
    java = _java()
    build_root = ROOT / ".build"
    for mod in ("rts", "compiler", "compiler-test"):
        if not (build_root / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    cp = ":".join(str(build_root / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g", "-cp", cp, main] + args,
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    out = proc.stdout.decode("utf-8", "replace")
    err = proc.stderr.decode("utf-8", "replace")
    assert proc.returncode == 0, \
        "%s rc=%d stdout=%s stderr=%s" % (main, proc.returncode,
                                         out[-4000:], err[-2000:])
    assert needle in out, \
        "%s pass line missing: %s%s" % (main, needle, out[-2000:])


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite a workload, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


class AllocCcsFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (ALLOC_FAMILY, CCS_FAMILY, WHERE_FAMILY):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_guards_present_and_total(self) -> None:
        alloc = ALLOC_FAMILY.read_text(encoding="utf-8")
        self.assertIn("private static void checkVoidResults(", alloc)
        self.assertEqual(alloc.count("expects a void-only result"), 1)
        self.assertIn("checkVoidResults(op, SET_CURRENT);", alloc)
        self.assertIn("checkVoidResults(op, SET_OTHER);", alloc)
        ccs = CCS_FAMILY.read_text(encoding="utf-8")
        self.assertIn("private static Primops.Emitter checked(", ccs)
        self.assertEqual(
            ccs.count("emitter physical slot arity"), 1,
            "slot-arity refusal must live in one cold builder")
        self.assertIn('checked("getCurrentCCS#", EMIT_NULL_ADDR)', ccs)
        self.assertIn('checked("getCCSOf#", EMIT_NULL_ADDR)', ccs)
        self.assertIn("private static Codegen.Failure failClearCcsState(", ccs)
        self.assertEqual(ccs.count("clearCCS# expects a State# token"), 1)
        self.assertIn("trailingStateToken(op.args().get(1), m)", ccs)
        where = WHERE_FAMILY.read_text(encoding="utf-8")
        self.assertIn("private static void checkWhereFromResults(", where)
        self.assertEqual(where.count("whereFrom# expects one Int# result"), 1)
        self.assertEqual(
            where.count("whereFrom# expects a State# token argument"), 1)
        self.assertIn("checkWhereFromResults(op);", where)
        self.assertIn("trailingStateToken(args, 2, m)", where)
        self.assertIn("failWhereFromArity()", where)

    def test_no_special_casing(self) -> None:
        for path in (ALLOC_FAMILY, CCS_FAMILY, WHERE_FAMILY):
            code = _code_without_comments(path).lower()
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))


class AllocCcsRegression(unittest.TestCase):
    def test_previously_admitted_shapes_refuse(self) -> None:
        out = _harness_out()
        for marker in REGRESSION_MARKERS:
            self.assertIn("ok w189-alloc-ccs: " + marker, out,
                          "regression leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)


class AllocCcsPositive(unittest.TestCase):
    def test_valid_shapes_emit_and_run(self) -> None:
        out = _harness_out()
        for marker in POSITIVE_MARKERS:
            self.assertIn("ok w189-alloc-ccs: " + marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)
        self.assertNotIn("FAIL ", out)


class AllocCcsNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _harness_out()
        for marker in NEGATIVE_MARKERS:
            self.assertIn("ok w189-alloc-ccs: " + marker, out,
                          "negative leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)
        self.assertNotIn("FAIL ", out)


class AllocCcsExistingBatteries(unittest.TestCase):
    def test_allocation_counter_family_check(self) -> None:
        _run_check("ghcjvm.compiler.AllocationCounterFamilyCheck", [],
                   "allocationcounter-emit-checks")

    def test_where_from_emit_check(self) -> None:
        _run_check("ghcjvm.compiler.WhereFromEmitCheck", [],
                   "WhereFromEmitCheck:")

    def test_ccs_clear_check(self) -> None:
        _run_check("ghcjvm.compiler.CcsClearCheck", ["family"],
                   "ccsclear-checks")

    def test_ccs_check(self) -> None:
        _run_check("ghcjvm.compiler.CcsCheck", [], "CcsCheck:")


if __name__ == "__main__":
    unittest.main()


