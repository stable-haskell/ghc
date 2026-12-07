# SPDX-License-Identifier: Apache-2.0
"""Pixel W202 heap/BCO emitter guard triad.

Audits the four heap/closure/BCO compiler primop families
(``BcoFamily``, ``HeapAddrFamily``, ``HeapClosureFamily``,
``ApStackValFamily``): every Codegen-owned refusing emitter must fail
closed on a null builder/slot array, an off-arity slot array, and a
negative or past-limit (``> 0xFFFF``, JVMS ``max_locals`` is ``u2``)
slot value with an op-attributed ``IllegalArgumentException`` while the
exact audit-probe shape ``(null, [], [])`` keeps the owner
``IllegalStateException`` (``CatchStmFamily``/``ThreadFamily`` probe
discipline); every Codegen handler must fail closed on a null ``OpE``,
null arg list, null arg element, null lane value, or null result-rep
list with a naming ``Codegen.Failure`` (never a raw
``NullPointerException``), on a wrong arity with the op-attributed
arity refusal, on a wrong result representation with the op-attributed
tag refusal, and on a negative local slot with the op-attributed slot
refusal (never a raw classfile error or ``VerifyError`` at load).
Valid handler shapes still emit byte-identical bodies targeting the
pinned RTS entries.

Pre-fix defects (all in owned guard paths):

* ``HeapAddrFamily``/``HeapClosureFamily`` handlers guarded arity and
  (for the result kinds) tags only: a null ``OpE``, null arg list, null
  arg element, or null result-rep list escaped as the raw
  ``NullPointerException``, and a negative slot was silently emitted
  into the classfile far from the offending primop site.
* ``ApStackValFamily`` folded null elements into the arity refusal but
  a null ``OpE`` escaped as the raw ``NullPointerException``, a
  negative slot was silently emitted, and any result representation
  was silently admitted (the ``w[0]``/``r[0]`` bits reinterpreted).
* ``BcoFamily`` handlers already carried the null/arity/slot gate
  (w186 precedent) but admitted any result representation; all four
  families' plain emitters threw the bare owner refusal for every
  malformed shape, so misuse carried no op-attributed diagnostic.

Fix (owned paths only): the ``checked(op, wantArgs, wantResults)``
wrapper plus ``checkSlots`` value gate (precedence probe, null, arity,
slot values, emit) with the CatchStmFamily audit-probe passthrough on
all six refusing emitters — physical shapes are the live Spec arities
minus the zero-width ``State#`` lane — and null/negative-slot/tag
gates on the four handler lanes (``BcoFamily`` keeps its exact arity
and lane behavior and only gains the result tag gate). Valid shapes
emit byte-identical bodies.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (guard calls excised, still
  compiling) fails its source predicate, and the pre-fix overlays go
  red at runtime (null carriers escape raw, negative slots escape as
  raw classfile failures, wrong tags get silently emitted, emitter
  misuse reports the bare owner message) while the fixed tree is
  green. Arity and lane legs stay green on every replay (they
  pre-existed); the probe-parity leg stays green on every replay
  (exact-shape probe never reaches the excised gates).
* positive (+): every refusing emitter (6 rows) answers its exact
  shape and the ``(null, [], [])`` audit probe with the owner refusal,
  and every handler lowers its valid shape to a verifying class whose
  single emitted call targets the audited RTS entry with the frozen
  descriptor.
* negative (-): off-arity shapes, null builders/slots, negative and
  past-limit slots (``65536``, ``Integer.MAX_VALUE``/``MIN_VALUE``),
  null ``OpE``/arg lists/elements/rep lists, wrong result tags, and
  negative local slots all refuse with the op-attributed text,
  deterministically, with no emission.

Portability: the probe is pure Java compiled with
``javac -Xlint:all -Werror`` and run on the build JVM. No Haskell
compilation and no OpenSSL linkage is involved, so there is no
``-optl-lcrypto`` concern on either macOS or Linux; classpaths use
``os.pathsep`` so the harness runs under ``nix develop --offline``
on both platforms.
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

BCO_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/BcoFamily.java"
HEAPADDR_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/HeapAddrFamily.java"
HEAPCLOSURE_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/HeapClosureFamily.java"
APSTACK_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/ApStackValFamily.java"

# (family, op, emitterArgs, emitterResults, owner, method, descriptor).
# Handler arities, valid lanes, and tag expectations live in the probe.
ROWS: tuple[tuple[str, str, int, int, str, str, str], ...] = (
    ("bco", "newBCO#", 5, 1, "ghcjvm/rts/BcoOps", "newBCO",
     "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;"
     "Ljava/lang/Object;JLjava/lang/Object;)I"),
    ("bco", "mkApUpd0#", 1, 1, "ghcjvm/rts/BcoOps", "mkApUpd0",
     "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"),
    ("heapaddr", "anyToAddr#", 1, 1, "ghcjvm/rts/HeapAddrOps", "anyToAddr",
     "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"),
    ("heapaddr", "addrToAny#", 1, 1, "ghcjvm/rts/HeapAddrOps", "addrToAny",
     "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"),
    ("heapclosure", "closureSize#", 1, 1, "ghcjvm/rts/HeapClosureOps",
     "closureSize", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"),
    ("apstackval", "getApStackVal#", 2, 2, "ghcjvm/rts/ApStackValOps", "get",
     "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"),
)

# Emitter off-arity shapes per physical shape.
BAD_SHAPES = {
    (5, 1): ((0, 0), (5, 0), (4, 1), (6, 1), (5, 2)),
    (1, 1): ((0, 0), (1, 0), (0, 1), (2, 1), (1, 2)),
    (2, 2): ((0, 0), (2, 0), (1, 2), (3, 2), (2, 3)),
}

PROBE_MAIN = "ghcjvm.compiler.W202HeapBcoProbe"

HARNESS_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

public final class W202HeapBcoProbe {
  private W202HeapBcoProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private interface Leg {
    void run() throws Exception;
  }

  private static String iaeOf(Leg r) {
    try {
      r.run();
      return "no-throw";
    } catch (IllegalArgumentException expected) {
      return "IAE:" + expected.getMessage();
    } catch (Throwable t) {
      String msg = t.getMessage();
      return t.getClass().getName() + ":" + (msg == null ? "<null>" : msg);
    }
  }

  private static String iseOf(Leg r) {
    try {
      r.run();
      return "no-throw";
    } catch (IllegalStateException expected) {
      return "ISE:" + expected.getMessage();
    } catch (Throwable t) {
      String msg = t.getMessage();
      return t.getClass().getName() + ":" + (msg == null ? "<null>" : msg);
    }
  }

  private static String failureOf(Leg r) {
    try {
      r.run();
      return "no-throw";
    } catch (Codegen.Failure expected) {
      return "Failure:" + expected.getMessage();
    } catch (Throwable t) {
      String msg = t.getMessage();
      return t.getClass().getName() + ":" + (msg == null ? "<null>" : msg);
    }
  }

  private record Row(String family, String op, int eArgs, int eResults,
      String owner, String method, String desc) {}

  private static final List<Row> ROWS = List.of(
      new Row("bco", "newBCO#", 5, 1, "ghcjvm/rts/BcoOps", "newBCO",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;"
          + "Ljava/lang/Object;JLjava/lang/Object;)I"),
      new Row("bco", "mkApUpd0#", 1, 1, "ghcjvm/rts/BcoOps", "mkApUpd0",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"),
      new Row("heapaddr", "anyToAddr#", 1, 1, "ghcjvm/rts/HeapAddrOps",
          "anyToAddr", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"),
      new Row("heapaddr", "addrToAny#", 1, 1, "ghcjvm/rts/HeapAddrOps",
          "addrToAny", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"),
      new Row("heapclosure", "closureSize#", 1, 1,
          "ghcjvm/rts/HeapClosureOps", "closureSize",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"),
      new Row("apstackval", "getApStackVal#", 2, 2,
          "ghcjvm/rts/ApStackValOps", "get",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"));

  private static Primops.Emitter emitter(Row row) {
    Primops.Emitter e = switch (row.family()) {
      case "bco" -> new BcoFamily().emitters().get(row.op());
      case "heapaddr" -> new HeapAddrFamily().emitters().get(row.op());
      case "heapclosure" -> new HeapClosureFamily().emitters().get(row.op());
      default -> new ApStackValFamily().emitters().get(row.op());
    };
    if (e == null) {
      throw new AssertionError("missing emitter " + row.op());
    }
    return e;
  }

  private static Handler handler(Row row) {
    Handler h = switch (row.family()) {
      case "bco" -> new BcoFamily().handlers().get(row.op());
      case "heapaddr" -> new HeapAddrFamily().handlers().get(row.op());
      case "heapclosure" -> new HeapClosureFamily().handlers().get(row.op());
      default -> new ApStackValFamily().handlers().get(row.op());
    };
    if (h == null) {
      throw new AssertionError("missing handler " + row.op());
    }
    return h;
  }

  private static int[] slots(int n, int fill) {
    int[] s = new int[n];
    for (int i = 0; i < n; i++) {
      s[i] = fill + i;
    }
    return s;
  }

  private static String tryBuild(Primops.Emitter e, int[] a, int[] r) {
    try {
      ClassDesc cd = ClassDesc.of("w202.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody("p", mt,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, a, r);
            cb.return_();
          }));
      return "emitted";
    } catch (Throwable t) {
      String msg = t.getMessage();
      return t.getClass().getName() + ": " + (msg == null ? "<null>" : msg);
    }
  }

  private static String tryDirect(
      Primops.Emitter e, CodeBuilder cb, int[] a, int[] r) {
    try {
      e.emit(cb, a, r);
      return "emitted";
    } catch (Throwable t) {
      String msg = t.getMessage();
      return t.getClass().getName() + ": " + (msg == null ? "<null>" : msg);
    }
  }

  private static void expectRefusal(
      String leg, String result, String mark, String kind) {
    check(leg, result.startsWith("java.lang.IllegalArgumentException:")
        && result.contains(mark) && result.contains(kind), result);
  }

  private static void expectOwner(String leg, String result, String mark) {
    // tryBuild/tryDirect report the raw class name, never the iseOf wrap.
    check(leg, result.startsWith("java.lang.IllegalStateException:")
        && result.contains(mark)
        && result.contains("must be emitted by Codegen"), result);
  }

  private static void ownedLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w202-" + row.family() + "-owned-" + stemOf(row.op());
    expectOwner(stem + "-exact",
        tryBuild(e, slots(row.eArgs(), 0), slots(row.eResults(), 40)),
        row.op());
  }

  private static void probeLeg(Row row) {
    // Audit-probe parity (CatchStmFamily/ThreadFamily discipline): the
    // (null, [], []) probe passes through to the owner refusal, never an
    // attributed diagnostic and never a silent admit.
    expectOwner("w202-" + row.family() + "-probe-" + stemOf(row.op()),
        tryDirect(emitter(row), null, new int[0], new int[0]), row.op());
  }

  private static void emitterNullLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w202-" + row.family() + "-emitnull-" + stemOf(row.op()) + "-";
    expectRefusal(stem + "cb",
        tryDirect(e, null, slots(row.eArgs(), 0), slots(row.eResults(), 40)),
        row.op(), "null carrier or slots");
    expectRefusal(stem + "a",
        tryDirect(e, null, null, slots(row.eResults(), 40)),
        row.op(), "null carrier or slots");
    expectRefusal(stem + "r",
        tryDirect(e, null, slots(row.eArgs(), 0), null),
        row.op(), "null carrier or slots");
  }

  private static void emitterArityLegs(Row row) {
    Primops.Emitter e = emitter(row);
    int[][] shapes = switch (row.eArgs() * 10 + row.eResults()) {
      case 51 -> new int[][] {{0, 0}, {5, 0}, {4, 1}, {6, 1}, {5, 2}};
      case 22 -> new int[][] {{0, 0}, {2, 0}, {1, 2}, {3, 2}, {2, 3}};
      default -> new int[][] {{0, 0}, {1, 0}, {0, 1}, {2, 1}, {1, 2}};
    };
    for (int[] shape : shapes) {
      int[] a = slots(shape[0], 0);
      int[] r = slots(shape[1], 40);
      expectRefusal("w202-" + row.family() + "-arity-" + stemOf(row.op())
          + "-" + shape[0] + "x" + shape[1], tryBuild(e, a, r),
          row.op(), "physical slot arity");
    }
  }

  private static int[] withSlot(int[] base, int index, int slot) {
    int[] out = base.clone();
    out[index] = slot;
    return out;
  }

  private static void emitterSlotLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w202-" + row.family() + "-emitslot-" + stemOf(row.op()) + "-";
    int[] a = slots(row.eArgs(), 0);
    int[] r = slots(row.eResults(), 40);
    expectRefusal(stem + "neg0", tryBuild(e, withSlot(a, 0, -1), r),
        row.op(), "slot index out of bounds");
    expectRefusal(stem + "min0",
        tryBuild(e, withSlot(a, 0, Integer.MIN_VALUE), r),
        row.op(), "slot index out of bounds");
    expectRefusal(stem + "bigN", tryBuild(e, withSlot(a, a.length - 1, 65536), r),
        row.op(), "slot index out of bounds");
    expectRefusal(stem + "maxN",
        tryBuild(e, withSlot(a, a.length - 1, Integer.MAX_VALUE), r),
        row.op(), "slot index out of bounds");
    expectRefusal(stem + "negR", tryBuild(e, a, withSlot(r, 0, -1)),
        row.op(), "slot index out of bounds");
  }

  private static String stemOf(String op) {
    return op.replace("#", "h");
  }

  // --- Handler scaffolding (w189 mutvar-tag shape). ---

  private static Ident ident(int i) {
    String name = "w202t" + i;
    return new Ident(name, "value", null, null, "var", name, null, i);
  }

  private static VarArg var(int i) {
    return new VarArg(ident(i));
  }

  private static Op prim(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static List<Arg> goodArgs(String op) {
    return switch (op) {
      case "newBCO#" -> new ArrayList<>(List.of(var(0), var(1), var(2),
          var(3), var(4), var(5)));
      case "getApStackVal#" -> new ArrayList<>(List.of(var(0), var(1)));
      case "anyToAddr#" -> new ArrayList<>(List.of(var(0), var(1)));
      default -> new ArrayList<>(List.of(var(0)));
    };
  }

  private static List<Rep> goodResults(String op) {
    return switch (op) {
      case "newBCO#" -> List.of(Rep.VOID, Rep.LIFTED);
      case "mkApUpd0#" -> List.of(Rep.LIFTED);
      case "anyToAddr#" -> List.of(Rep.VOID, Rep.ADDR);
      case "addrToAny#" -> List.of(Rep.BOXED);
      case "closureSize#" -> List.of(Rep.INT);
      default -> List.of(Rep.INT, Rep.LIFTED);
    };
  }

  private static OpE opE(String op, List<Arg> args, List<Rep> results) {
    return new OpE(prim(op), args, results, null);
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("w202-test", name, List.of(), List.of(), Map.of(),
        Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  /** Null-carrier method: refusal legs throw before touching the builder. */
  private static Codegen.Method nullMethod(Codegen cg) {
    Codegen.Method m = cg.new Method(null, Map.of(), Map.of(), LocalFunctions.NONE);
    m.next = 64;
    return m;
  }

  private static void bindRef(Codegen.Method m, int argIdx, int slot) {
    m.locals.put(ident(argIdx).key(), new Codegen.Local(slot, true));
  }

  private static void bindWord(Codegen.Method m, int argIdx, int slot) {
    m.locals.put(ident(argIdx).key(), new Codegen.Local(slot, false));
  }

  /** Valid-lane bindings: ref and word locals for every resolved lane. */
  private static void bindValid(Codegen.Method m, String op) {
    switch (op) {
      // Word lanes occupy two JVM slots, so the trailing ref lane sits at
      // 22, clear of the long at 20/21.
      case "newBCO#" -> {
        bindRef(m, 0, 16);
        bindRef(m, 1, 17);
        bindRef(m, 2, 18);
        bindWord(m, 3, 20);
        bindRef(m, 4, 22);
      }
      case "getApStackVal#" -> {
        bindRef(m, 0, 16);
        bindWord(m, 1, 17);
      }
      default -> bindRef(m, 0, 16);
    }
  }

  private static String arityMark(String op) {
    return switch (op) {
      case "newBCO#" -> "expects instrs, literals, ptrs, arity, bitmap and State#";
      case "anyToAddr#" -> "expects two arguments (value and State#)";
      case "getApStackVal#" -> "expects two arguments";
      default -> "expects one argument";
    };
  }

  private static String resultMark(String op) {
    return switch (op) {
      case "newBCO#", "mkApUpd0#" -> "expects one LIFTED result";
      case "anyToAddr#" -> "expects one Addr# result";
      case "addrToAny#" -> "expects one boxed (LIFTED/UNLIFTED/BOXED) result";
      case "closureSize#" -> "expects one Int# result";
      default -> "expects INT then LIFTED results";
    };
  }

  private static void expectFailure(String leg, String verdict, String mark) {
    check(leg, verdict.startsWith("Failure:") && verdict.contains(mark), verdict);
  }

  private static void expectFailure2(String leg, String verdict, String markA, String markB) {
    check(leg, verdict.startsWith("Failure:")
        && verdict.contains(markA) && verdict.contains(markB), verdict);
  }

  private static void handlerNullLegs(Row row) {
    String stem = "w202-" + row.family() + "-null-" + stemOf(row.op()) + "-";
    String mark = "has a null operand";
    try {
      Codegen cg = codegen(row.op());
      Handler h = handler(row);
      CodegenCtx ctx = context(cg);
      expectFailure(stem + "op",
          failureOf(() -> h.lower(null, new Codegen.Tail(), nullMethod(cg), ctx)),
          row.op() + " " + mark);
      if (row.family().equals("apstackval")) {
        // The live row folds a null arg list or a null lane into the arity
        // refusal (family contract); both still fail closed naming the op.
        expectFailure2(stem + "args",
            failureOf(() -> h.lower(opE(row.op(), null, goodResults(row.op())),
                new Codegen.Tail(), nullMethod(cg), ctx)),
            row.op(), "expects two arguments");
        List<Arg> oneNull = goodArgs(row.op());
        oneNull.set(0, null);
        expectFailure2(stem + "elem",
            failureOf(() -> h.lower(opE(row.op(), oneNull, goodResults(row.op())),
                new Codegen.Tail(), nullMethod(cg), ctx)),
            row.op(), "expects two arguments");
      } else {
        expectFailure(stem + "args",
            failureOf(() -> h.lower(opE(row.op(), null, goodResults(row.op())),
                new Codegen.Tail(), nullMethod(cg), ctx)),
            row.op() + " " + mark);
        List<Arg> oneNull = goodArgs(row.op());
        oneNull.set(0, null);
        // Lane roles infix the op ("addrToAny# address ..."), so pin the
        // op and the refusal separately.
        expectFailure2(stem + "elem",
            failureOf(() -> h.lower(opE(row.op(), oneNull, goodResults(row.op())),
                new Codegen.Tail(), nullMethod(cg), ctx)),
            row.op(), mark);
      }
      List<Rep> nullReps = null;
      expectFailure(stem + "reps",
          failureOf(() -> h.lower(opE(row.op(), goodArgs(row.op()), nullReps),
              new Codegen.Tail(), nullMethod(cg), ctx)),
          resultMark(row.op()));
    } catch (Exception t) {
      check(stem + "scaffold", false, "scaffold threw " + t);
    }
  }

  private static void handlerArityLegs(Row row) {
    String stem = "w202-" + row.family() + "-arity-" + stemOf(row.op()) + "-";
    try {
      Codegen cg = codegen(row.op());
      Handler h = handler(row);
      CodegenCtx ctx = context(cg);
      List<Arg> good = goodArgs(row.op());
      List<Arg> shortArgs = new ArrayList<>(good.subList(0, good.size() - 1));
      expectFailure(stem + "short",
          failureOf(() -> h.lower(opE(row.op(), shortArgs, goodResults(row.op())),
              new Codegen.Tail(), nullMethod(cg), ctx)),
          arityMark(row.op()));
      List<Arg> longArgs = new ArrayList<>(good);
      longArgs.add(var(90));
      expectFailure(stem + "long",
          failureOf(() -> h.lower(opE(row.op(), longArgs, goodResults(row.op())),
              new Codegen.Tail(), nullMethod(cg), ctx)),
          arityMark(row.op()));
    } catch (Exception t) {
      check(stem + "scaffold", false, "scaffold threw " + t);
    }
  }

  private static List<Rep> wrongResults(String op) {
    return switch (op) {
      case "newBCO#" -> List.of(Rep.VOID, Rep.INT);
      case "mkApUpd0#" -> List.of(Rep.INT);
      case "anyToAddr#" -> List.of(Rep.VOID, Rep.LIFTED);
      case "addrToAny#" -> List.of(Rep.INT);
      case "closureSize#" -> List.of(Rep.LIFTED);
      default -> List.of(Rep.INT);
    };
  }

  private static void handlerResultLegs(Row row) {
    String stem = "w202-" + row.family() + "-tag-" + stemOf(row.op());
    try {
      Codegen cg = codegen(row.op());
      Handler h = handler(row);
      CodegenCtx ctx = context(cg);
      expectFailure(stem,
          failureOf(() -> h.lower(
              opE(row.op(), goodArgs(row.op()), wrongResults(row.op())),
              new Codegen.Tail(), nullMethod(cg), ctx)),
          resultMark(row.op()));
    } catch (Exception t) {
      check(stem + "-scaffold", false, "scaffold threw " + t);
    }
  }

  private static void handlerSlotLegs(Row row) {
    String stem = "w202-" + row.family() + "-slot-" + stemOf(row.op()) + "-";
    String mark = "has a negative local slot";
    try {
      Codegen cg = codegen(row.op());
      Handler h = handler(row);
      CodegenCtx ctx = context(cg);
      Codegen.Method negRef = nullMethod(cg);
      bindValid(negRef, row.op());
      negRef.locals.put(ident(0).key(), new Codegen.Local(-1, true));
      expectFailure2(stem + "negref",
          failureOf(() -> h.lower(
              opE(row.op(), goodArgs(row.op()), goodResults(row.op())),
              new Codegen.Tail(), negRef, ctx)),
          row.op(), mark);
      if (row.op().equals("newBCO#") || row.op().equals("getApStackVal#")) {
        int wordIdx = row.op().equals("newBCO#") ? 3 : 1;
        Codegen.Method negWord = nullMethod(cg);
        bindValid(negWord, row.op());
        negWord.locals.put(ident(wordIdx).key(), new Codegen.Local(-1, false));
        expectFailure2(stem + "negword",
            failureOf(() -> h.lower(
                opE(row.op(), goodArgs(row.op()), goodResults(row.op())),
                new Codegen.Tail(), negWord, ctx)),
            row.op(), mark);
      }
    } catch (Exception t) {
      check(stem + "scaffold", false, "scaffold threw " + t);
    }
  }

  private static void handlerLaneLegs(Row row) {
    String stem = "w202-" + row.family() + "-lane-" + stemOf(row.op()) + "-";
    try {
      Codegen cg = codegen(row.op());
      Handler h = handler(row);
      CodegenCtx ctx = context(cg);
      Codegen.Method wordAsRef = nullMethod(cg);
      bindValid(wordAsRef, row.op());
      wordAsRef.locals.put(ident(0).key(), new Codegen.Local(16, false));
      expectFailure(stem + "wordasref",
          failureOf(() -> h.lower(
              opE(row.op(), goodArgs(row.op()), goodResults(row.op())),
              new Codegen.Tail(), wordAsRef, ctx)),
          "expects a reference local");
      if (row.op().equals("newBCO#") || row.op().equals("getApStackVal#")) {
        int wordIdx = row.op().equals("newBCO#") ? 3 : 1;
        Codegen.Method refAsWord = nullMethod(cg);
        bindValid(refAsWord, row.op());
        refAsWord.locals.put(ident(wordIdx).key(), new Codegen.Local(19, true));
        expectFailure(stem + "refasword",
            failureOf(() -> h.lower(
                opE(row.op(), goodArgs(row.op()), goodResults(row.op())),
                new Codegen.Tail(), refAsWord, ctx)),
            "expects a word local");
      }
    } catch (Exception t) {
      check(stem + "scaffold", false, "scaffold threw " + t);
    }
  }

  /** Bound (argIndex, slot, ref?) triples in slot order for the bridge. */
  private static List<int[]> bridgeSlots(String op) {
    return switch (op) {
      // Word lanes occupy two JVM slots: the long lives at 20/21 and the
      // trailing ref lane at 22.
      case "newBCO#" -> List.of(new int[] {0, 16, 1}, new int[] {1, 17, 1},
          new int[] {2, 18, 1}, new int[] {3, 20, 0}, new int[] {4, 22, 1});
      case "getApStackVal#" -> List.of(new int[] {0, 16, 1}, new int[] {1, 17, 0});
      default -> List.of(new int[] {0, 16, 1});
    };
  }

  private static String validEmission(Row row) {
    try {
      List<int[]> triples = bridgeSlots(row.op());
      List<ClassDesc> params = new ArrayList<>();
      params.add(ClassDesc.of("ghcjvm.rts.Fiber"));
      for (int[] t : triples) {
        params.add(t[2] == 1 ? ConstantDescs.CD_Object : ConstantDescs.CD_long);
      }
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_int,
          params.toArray(new ClassDesc[0]));
      byte[] bytes = ClassFile.of().build(ClassDesc.of("w202.Valid"), clb ->
        clb.withMethodBody("run" + stemOf(row.op()), mt, ClassFile.ACC_PUBLIC, cb -> {
          try {
            Codegen cg = codegen(row.op());
            CodegenCtx ctx = context(cg);
            Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
            int param = 2;
            for (int[] t : triples) {
              if (t[2] == 1) {
                cb.aload(param);
                cb.astore(t[1]);
                m.locals.put(ident(t[0]).key(), new Codegen.Local(t[1], true));
                param += 1;
              } else {
                cb.lload(param);
                cb.lstore(t[1]);
                m.locals.put(ident(t[0]).key(), new Codegen.Local(t[1], false));
                param += 2;
              }
            }
            m.next = 64;
            handler(row).lower(opE(row.op(), goodArgs(row.op()),
                goodResults(row.op())), new Codegen.Tail(), m, ctx);
          } catch (Codegen.Failure f) {
            throw new RuntimeException("Failure:" + f.getMessage(), f);
          } catch (RuntimeException t) {
            throw t;
          } catch (Exception t) {
            throw new RuntimeException("Scaffold:" + t, t);
          }
        }));
      var errors = ClassFile.of().verify(bytes);
      List<InvokeInstruction> calls = ClassFile.of().parse(bytes).methods().stream()
          .flatMap(m -> m.code().stream()).flatMap(c -> c.elementStream())
          .filter(InvokeInstruction.class::isInstance)
          .map(InvokeInstruction.class::cast)
          .filter(i -> i.method().owner().asInternalName().equals(row.owner()))
          .filter(i -> i.method().name().stringValue().equals(row.method()))
          .toList();
      boolean targeted = calls.size() == 1
          && calls.get(0).opcode() == Opcode.INVOKESTATIC
          && calls.get(0).method().type().stringValue().equals(row.desc());
      if (!errors.isEmpty()) {
        return "verify-errors:" + errors;
      }
      if (!targeted) {
        return "untargeted:calls=" + calls.size();
      }
      return "emitted";
    } catch (Throwable t) {
      Throwable cause = t;
      while (cause != null) {
        String msg = cause.getMessage();
        if (msg != null && msg.startsWith("Failure:")) {
          return msg;
        }
        cause = cause.getCause();
      }
      String msg = t.getMessage();
      return t.getClass().getName() + ":" + (msg == null ? "<null>" : msg);
    }
  }

  private static void validLegs(Row row) {
    String stem = "w202-" + row.family() + "-valid-" + stemOf(row.op());
    check(stem, validEmission(row).equals("emitted"), validEmission(row));
  }

  public static void main(String[] args) {
    for (Row row : ROWS) {
      ownedLegs(row);
      probeLeg(row);
      emitterNullLegs(row);
      emitterArityLegs(row);
      emitterSlotLegs(row);
      validLegs(row);
      handlerNullLegs(row);
      handlerArityLegs(row);
      handlerResultLegs(row);
      handlerSlotLegs(row);
      handlerLaneLegs(row);
    }
    check("w202-rows-registered", ROWS.size() == 6, "rows=" + ROWS.size());
    if (failures != 0) {
      System.out.println("w202-heap-bco-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w202-heap-bco-driver PASS");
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


def _build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        candidate = Path(raw)
        return candidate if candidate.is_absolute() else ROOT / candidate
    return ROOT / ".build"


BUILD_ROOT = _build_root()

_GREEN_OUT: dict[str, str] = {}


def _green_out() -> str:
    """Rebuild the compiler fast path, compile the probe strict, run it."""
    if "out" in _GREEN_OUT:
        return _GREEN_OUT["out"]
    java = _java()
    javac = str(Path(java).parent / "javac")
    for mod in ("rts", "compiler"):
        if not (BUILD_ROOT / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
    proc = subprocess.run(
        [sys.executable, "scripts/jvm_module_build_fast.py", "compiler"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "jvm_module_build_fast.py compiler rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w202-heap-bco-"))
    (tmp / "W202HeapBcoProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W202HeapBcoProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    _GREEN_OUT["classes"] = str(classes)
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g", "-cp", cp + os.pathsep + str(classes), PROBE_MAIN],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe rc=%d stdout=%s stderr=%s"
            % (proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-4000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _GREEN_OUT["out"] = out
    return out


def _overlay_out(source: str, filename: str) -> subprocess.CompletedProcess:
    """Compile one family overlay against built classes; run probe on it."""
    java = _java()
    javac = str(Path(java).parent / "javac")
    env = _env()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    tmp = Path(tempfile.mkdtemp(prefix="w202-heap-bco-red-"))
    overlay_src = tmp / filename
    overlay_src.write_text(source, encoding="utf-8")
    overlay_classes = tmp / "overlay"
    overlay_classes.mkdir()
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror", "-d", str(overlay_classes),
         "-cp", cp, str(overlay_src)],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "overlay javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    driver_classes = _GREEN_OUT.get("classes")
    if driver_classes is None:
        _green_out()
        driver_classes = _GREEN_OUT["classes"]
    full_cp = os.pathsep.join(
        [str(overlay_classes), driver_classes, cp])
    return subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED",
         "-Xmx1g", "-cp", full_cp, PROBE_MAIN],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)


def _stem(op: str) -> str:
    return op.replace("#", "h")


def _markers_for(family: str, op: str, eargs: int, eresults: int,
                 word_lane: bool) -> tuple[list[str], list[str]]:
    """(valid markers, adverse markers) in probe emission order."""
    stem = _stem(op)
    valid = [
        "ok w202-%s-owned-%s-exact" % (family, stem),
        "ok w202-%s-probe-%s" % (family, stem),
        "ok w202-%s-valid-%s" % (family, stem),
    ]
    adverse = [
        "ok w202-%s-emitnull-%s-%s" % (family, stem, lane)
        for lane in ("cb", "a", "r")
    ]
    adverse.extend(
        "ok w202-%s-arity-%s-%dx%d" % (family, stem, na, nr)
        for na, nr in BAD_SHAPES[(eargs, eresults)])
    adverse.extend(
        "ok w202-%s-emitslot-%s-%s" % (family, stem, attack)
        for attack in ("neg0", "min0", "bigN", "maxN", "negR"))
    adverse.extend(
        "ok w202-%s-null-%s-%s" % (family, stem, lane)
        for lane in ("op", "args", "elem", "reps"))
    adverse.extend(
        "ok w202-%s-arity-%s-%s" % (family, stem, lane)
        for lane in ("short", "long"))
    adverse.append("ok w202-%s-tag-%s" % (family, stem))
    adverse.append("ok w202-%s-slot-%s-negref" % (family, stem))
    adverse.append("ok w202-%s-lane-%s-wordasref" % (family, stem))
    if word_lane:
        adverse.append("ok w202-%s-slot-%s-negword" % (family, stem))
        adverse.append("ok w202-%s-lane-%s-refasword" % (family, stem))
    return valid, adverse


def _all_markers() -> tuple[list[str], list[str]]:
    valid: list[str] = ["ok w202-rows-registered"]
    adverse: list[str] = []
    for family, op, eargs, eresults, _owner, _method, _desc in ROWS:
        word_lane = op in ("newBCO#", "getApStackVal#")
        v, a = _markers_for(family, op, eargs, eresults, word_lane)
        valid.extend(v)
        adverse.extend(a)
    return valid, adverse


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


class HeapBcoFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (BCO_FAMILY, HEAPADDR_FAMILY, HEAPCLOSURE_FAMILY,
                     APSTACK_FAMILY):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_guards_present_and_total(self) -> None:
        needles = {
            BCO_FAMILY: (
                "private static IllegalArgumentException refuseBcoArity(",
                "private static IllegalArgumentException refuseBcoNullSlots(",
                "private static IllegalArgumentException refuseBcoSlot(",
                "private static void checkBcoSlots(String op, int[] a, int[] r)",
                "private static Primops.Emitter checked(",
                "MAX_LOCAL",
                '"bco "',
                "private static Codegen.Failure failBcoResult(",
                "private static void checkBcoResults(OpE op, String name)",
                "private static Codegen.Failure failBcoSlot(",
                "checkBcoResults(op, name);",
            ),
            HEAPADDR_FAMILY: (
                "private static IllegalArgumentException refuseHeapAddrArity(",
                "private static IllegalArgumentException refuseHeapAddrNullSlots(",
                "private static IllegalArgumentException refuseHeapAddrSlot(",
                "private static void checkHeapAddrSlots(String op, int[] a, int[] r)",
                "private static Primops.Emitter checked(",
                "MAX_LOCAL",
                '"heapaddr "',
                "private static Codegen.Failure failHeapAddrNull(",
                "private static Codegen.Failure failHeapAddrSlot(",
                "checkedSlot(v.local().slot(), name + \" \" + role)",
            ),
            HEAPCLOSURE_FAMILY: (
                "private static IllegalArgumentException refuseHeapClosureArity(",
                "private static IllegalArgumentException refuseHeapClosureNullSlots(",
                "private static IllegalArgumentException refuseHeapClosureSlot(",
                "private static void checkHeapClosureSlots(String op, int[] a, int[] r)",
                "private static Primops.Emitter checked(",
                "MAX_LOCAL",
                '"heapclosure "',
                "private static Codegen.Failure failClosureNull(",
                "private static Codegen.Failure failClosureSlot(",
                "private static void checkClosureSizeResults(OpE op)",
            ),
            APSTACK_FAMILY: (
                "private static IllegalArgumentException refuseApStackArity(",
                "private static IllegalArgumentException refuseApStackNullSlots(",
                "private static IllegalArgumentException refuseApStackSlot(",
                "private static void checkApStackSlots(String op, int[] a, int[] r)",
                "private static Primops.Emitter checked(",
                "MAX_LOCAL",
                '"apstackval "',
                "private static Codegen.Failure failApStackNull(",
                "private static Codegen.Failure failApStackSlot(",
                "private static Codegen.Failure failApStackResult(",
                "private static void checkGetApStackValResults(OpE op)",
            ),
        }
        for path, wants in needles.items():
            text = path.read_text(encoding="utf-8")
            for needle in wants:
                self.assertIn(needle, text,
                              "%s missing %r" % (path.name, needle))

    def test_registrations_checked(self) -> None:
        bco = BCO_FAMILY.read_text(encoding="utf-8")
        self.assertIn("checked(op, wantArgs, 1,", bco,
                      "bco rows unwrapped")
        heapaddr = HEAPADDR_FAMILY.read_text(encoding="utf-8")
        self.assertIn("checked(op, 1, 1,", heapaddr,
                      "heapaddr rows unwrapped")
        heapclosure = HEAPCLOSURE_FAMILY.read_text(encoding="utf-8")
        self.assertIn("checked(op, 1, 1,", heapclosure,
                      "heapclosure row unwrapped")
        apstack = APSTACK_FAMILY.read_text(encoding="utf-8")
        self.assertIn("checked(op, 2, 2,", apstack,
                      "apstackval row unwrapped")

    def test_no_subword_width_selector(self) -> None:
        # Every lane in these four families is a reference, word, or
        # address lane; no sub-word width selector exists, so no width
        # guard applies. Pin that no width-dependent branch can hide in
        # the emission paths ("zero-width"/"full-width" prose is fine).
        for path in (BCO_FAMILY, HEAPADDR_FAMILY, HEAPCLOSURE_FAMILY,
                     APSTACK_FAMILY):
            code = _code_without_comments(path).lower()
            for token in ("width selector", "widthselector", "word8",
                          "word16", "word32", "word64", "int8", "int16",
                          "int32", "int64"):
                self.assertNotIn(token, code,
                                 "%s grew a width selector" % path.name)

    def test_no_benchmark_special_casing(self) -> None:
        for path in (BCO_FAMILY, HEAPADDR_FAMILY, HEAPCLOSURE_FAMILY,
                     APSTACK_FAMILY):
            code = _code_without_comments(path).lower()
            for token in ("w202", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))


# Exact fixed spans excised for the pre-fix replays. Each replay must
# still compile; only the fail-closed behavior is removed.
FIXED_BCO_RESULTS = "    checkBcoResults(op, name);\n"

FIXED_BCO_EMIT = (
    "      final int wantArgs = \"mkApUpd0#\".equals(op) ? 1 : 5;\n"
    "      out.put(op, checked(op, wantArgs, 1, (cb, a, r) -> {\n"
    "        throw new IllegalStateException("
    "\"bco \" + op + \" must be emitted by Codegen\");\n"
    "      }));\n"
)
UNFIXED_BCO_EMIT = (
    "      out.put(op, (cb, a, r) -> {\n"
    "        throw new IllegalStateException("
    "\"bco \" + op + \" must be emitted by Codegen\");\n"
    "      });\n"
)

FIXED_HEAPADDR_OP_NULL = (
    "    if (op == null) {\n"
    "      throw failHeapAddrNull(\"%s\");\n"
    "    }\n"
)
FIXED_HEAPADDR_ARGS_NULL = (
    "    List<Arg> args = op.args();\n"
    "    if (args == null) {\n"
    "      throw failHeapAddrNull(name);\n"
    "    }\n"
)
UNFIXED_HEAPADDR_ARGS_NULL = "    List<Arg> args = op.args();\n"
FIXED_HEAPADDR_REFARG_NULL = (
    "    Arg a = args.get(i);\n"
    "    if (a == null) {\n"
    "      throw failHeapAddrNull(name + \" \" + role);\n"
    "    }\n"
    "    Codegen.Val v = ctx.argVal(a, m);\n"
    "    if (v == null) {\n"
    "      throw failHeapAddrNull(name + \" \" + role);\n"
    "    }\n"
)
UNFIXED_HEAPADDR_REFARG_NULL = "    Codegen.Val v = ctx.argVal(args.get(i), m);\n"
FIXED_HEAPADDR_SLOT = (
    "    return checkedSlot(v.local().slot(), name + \" \" + role);\n"
)
UNFIXED_HEAPADDR_SLOT = "    return v.local().slot();\n"
FIXED_HEAPADDR_REPS_NULL = (
    "    if (reps == null) {\n"
    "      return null;\n"
    "    }\n"
)
FIXED_HEAPADDR_EMIT = (
    "      out.put(op, checked(op, 1, 1, (cb, a, r) -> "
    "refuseHeapAddrCodegen(op)));\n"
)
UNFIXED_HEAPADDR_EMIT = (
    "      out.put(op, (cb, a, r) -> refuseHeapAddrCodegen(op));\n"
)

FIXED_CLOSURE_OP_NULL = (
    "    if (op == null || op.args() == null) {\n"
    "      throw failClosureNull(name);\n"
    "    }\n"
)
FIXED_CLOSURE_REPS_GUARD_OPEN = (
    "    if (reps != null) {\n"
    "      for (int i = 0, len = reps.size(); i < len; i++) {\n"
    "        Rep r = reps.get(i);\n"
    "        if (r == null || r.isVoid()) {\n"
    "          continue;\n"
    "        }\n"
    "        found = r;\n"
    "        count++;\n"
    "      }\n"
    "    }\n"
)
UNFIXED_CLOSURE_REPS_GUARD_OPEN = (
    "    for (int i = 0, len = reps.size(); i < len; i++) {\n"
    "      Rep r = reps.get(i);\n"
    "      if (r == null || r.isVoid()) {\n"
    "        continue;\n"
    "      }\n"
    "      found = r;\n"
    "      count++;\n"
    "    }\n"
)
FIXED_CLOSURE_REFARG_NULL = (
    "    Arg a = args.get(i);\n"
    "    if (a == null) {\n"
    "      throw failClosureNull(what);\n"
    "    }\n"
    "    Codegen.Val v = ctx.argVal(a, m);\n"
    "    if (v == null) {\n"
    "      throw failClosureNull(what);\n"
    "    }\n"
)
UNFIXED_CLOSURE_REFARG_NULL = "    Codegen.Val v = ctx.argVal(args.get(i), m);\n"
FIXED_CLOSURE_SLOT = "    return checkedSlot(v.local().slot(), what);\n"
UNFIXED_CLOSURE_SLOT = "    return v.local().slot();\n"
FIXED_CLOSURE_EMIT = (
    "      out.put(op, checked(op, 1, 1, (cb, a, r) -> {\n"
    "        throw new IllegalStateException("
    "\"heapclosure \" + op + \" must be emitted by Codegen\");\n"
    "      }));\n"
)
UNFIXED_CLOSURE_EMIT = (
    "      out.put(op, (cb, a, r) -> {\n"
    "        throw new IllegalStateException("
    "\"heapclosure \" + op + \" must be emitted by Codegen\");\n"
    "      });\n"
)

FIXED_APSTACK_OP_NULL = (
    "    if (op == null) {\n"
    "      throw failApStackNull(name);\n"
    "    }\n"
)
FIXED_APSTACK_REFARG_NULL = (
    "    Arg a = args.get(i);\n"
    "    if (a == null) {\n"
    "      throw failApStackNull(what);\n"
    "    }\n"
    "    Codegen.Val v = ctx.argVal(a, m);\n"
    "    if (v == null) {\n"
    "      throw failApStackNull(what);\n"
    "    }\n"
)
UNFIXED_APSTACK_REFARG_NULL = "    Codegen.Val v = ctx.argVal(args.get(i), m);\n"
FIXED_APSTACK_REF_SLOT = (
    "    if (!v.ref() || v.local() == null) {\n"
    "      throw failApStackRef(what);\n"
    "    }\n"
    "    return checkedSlot(v.local().slot(), what);\n"
)
UNFIXED_APSTACK_REF_SLOT = (
    "    if (!v.ref() || v.local() == null) {\n"
    "      throw failApStackRef(what);\n"
    "    }\n"
    "    return v.local().slot();\n"
)
FIXED_APSTACK_WORD_SLOT = (
    "      if (v.ref()) {\n"
    "        throw failApStackWord(what);\n"
    "      }\n"
    "      return checkedSlot(v.local().slot(), what);\n"
)
UNFIXED_APSTACK_WORD_SLOT = (
    "      if (v.ref()) {\n"
    "        throw failApStackWord(what);\n"
    "      }\n"
    "      return v.local().slot();\n"
)
FIXED_APSTACK_RESULTS_CALL = "    checkGetApStackValResults(op);\n"
FIXED_APSTACK_EMIT = (
    "      out.put(op, checked(op, 2, 2, (cb, a, r) -> {\n"
    "        throw new IllegalStateException("
    "\"apstackval \" + op + \" must be emitted by Codegen\");\n"
    "      }));\n"
)
UNFIXED_APSTACK_EMIT = (
    "      out.put(op, (cb, a, r) -> {\n"
    "        throw new IllegalStateException("
    "\"apstackval \" + op + \" must be emitted by Codegen\");\n"
    "      });\n"
)


def _replace_all(source: str, name: str, old: str, new: str,
                 count: int) -> str:
    found = source.count(old)
    if found != count:
        raise AssertionError(
            "%s span found %d times, want %d" % (name, found, count))
    return source.replace(old, new)


def _pre_fix_bco(source: str) -> str:
    replay = _replace_all(source, "bco results gate", FIXED_BCO_RESULTS,
                          "", 2)
    replay = _replace_all(replay, "bco emitter gate", FIXED_BCO_EMIT,
                          UNFIXED_BCO_EMIT, 1)
    return replay


def _pre_fix_heapaddr(source: str) -> str:
    replay = _replace_all(
        source, "heapaddr op null",
        FIXED_HEAPADDR_OP_NULL % "anyToAddr#", "", 1)
    replay = _replace_all(
        replay, "heapaddr op null",
        FIXED_HEAPADDR_OP_NULL % "addrToAny#", "", 1)
    replay = _replace_all(replay, "heapaddr args null",
                          FIXED_HEAPADDR_ARGS_NULL,
                          UNFIXED_HEAPADDR_ARGS_NULL, 1)
    replay = _replace_all(replay, "heapaddr refarg null",
                          FIXED_HEAPADDR_REFARG_NULL,
                          UNFIXED_HEAPADDR_REFARG_NULL, 1)
    replay = _replace_all(replay, "heapaddr slot",
                          FIXED_HEAPADDR_SLOT, UNFIXED_HEAPADDR_SLOT, 1)
    replay = _replace_all(replay, "heapaddr reps null",
                          FIXED_HEAPADDR_REPS_NULL, "", 1)
    replay = _replace_all(replay, "heapaddr emitter gate",
                          FIXED_HEAPADDR_EMIT, UNFIXED_HEAPADDR_EMIT, 1)
    return replay


def _pre_fix_closure(source: str) -> str:
    replay = _replace_all(source, "closure op null", FIXED_CLOSURE_OP_NULL,
                          "", 1)
    replay = _replace_all(replay, "closure reps guard",
                          FIXED_CLOSURE_REPS_GUARD_OPEN,
                          UNFIXED_CLOSURE_REPS_GUARD_OPEN, 1)
    replay = _replace_all(replay, "closure refarg null",
                          FIXED_CLOSURE_REFARG_NULL,
                          UNFIXED_CLOSURE_REFARG_NULL, 1)
    replay = _replace_all(replay, "closure slot",
                          FIXED_CLOSURE_SLOT, UNFIXED_CLOSURE_SLOT, 1)
    replay = _replace_all(replay, "closure emitter gate",
                          FIXED_CLOSURE_EMIT, UNFIXED_CLOSURE_EMIT, 1)
    return replay


def _pre_fix_apstack(source: str) -> str:
    replay = _replace_all(source, "apstack op null", FIXED_APSTACK_OP_NULL,
                          "", 1)
    replay = _replace_all(replay, "apstack refarg null",
                          FIXED_APSTACK_REFARG_NULL,
                          UNFIXED_APSTACK_REFARG_NULL, 2)
    replay = _replace_all(replay, "apstack ref slot",
                          FIXED_APSTACK_REF_SLOT,
                          UNFIXED_APSTACK_REF_SLOT, 1)
    replay = _replace_all(replay, "apstack word slot",
                          FIXED_APSTACK_WORD_SLOT,
                          UNFIXED_APSTACK_WORD_SLOT, 1)
    replay = _replace_all(replay, "apstack results gate",
                          FIXED_APSTACK_RESULTS_CALL, "", 1)
    replay = _replace_all(replay, "apstack emitter gate",
                          FIXED_APSTACK_EMIT, UNFIXED_APSTACK_EMIT, 1)
    return replay


def _fix_predicates() -> tuple[tuple[Path, tuple[str, ...]], ...]:
    return (
        (BCO_FAMILY, (
            "checkBcoResults(op, name);",
            "checked(op, wantArgs, 1,",
            "final int wantArgs = \"mkApUpd0#\".equals(op) ? 1 : 5;",
        )),
        (HEAPADDR_FAMILY, (
            'throw failHeapAddrNull("anyToAddr#");',
            'throw failHeapAddrNull("addrToAny#");',
            "throw failHeapAddrNull(name);",
            "checkedSlot(v.local().slot(), name + \" \" + role)",
            "if (reps == null) {",
            "checked(op, 1, 1,",
        )),
        (HEAPCLOSURE_FAMILY, (
            "throw failClosureNull(name);",
            "if (reps != null) {",
            "throw failClosureNull(what);",
            "checkedSlot(v.local().slot(), what)",
            "checked(op, 1, 1,",
        )),
        (APSTACK_FAMILY, (
            "throw failApStackNull(name);",
            "checkGetApStackValResults(op);",
            "checkedSlot(v.local().slot(), what)",
            "checked(op, 2, 2,",
        )),
    )


# (source path, overlay filename, synthesis, red NOT-OK legs,
#  legs that stay green on the replay).
REPLAYS = (
    (BCO_FAMILY, "BcoFamily.java", _pre_fix_bco, (
        "NOT OK w202-bco-tag-newBCOh",
        "NOT OK w202-bco-tag-mkApUpd0h",
        "NOT OK w202-bco-emitnull-newBCOh-cb",
        "NOT OK w202-bco-emitslot-newBCOh-neg0",
        "NOT OK w202-bco-arity-mkApUpd0h-2x1",
    ), (
        "ok w202-bco-probe-newBCOh",
        "ok w202-bco-owned-mkApUpd0h-exact",
        "ok w202-bco-null-newBCOh-op",
        "ok w202-bco-arity-newBCOh-short",
        "ok w202-bco-slot-newBCOh-negref",
        "ok w202-bco-valid-mkApUpd0h",
    )),
    (HEAPADDR_FAMILY, "HeapAddrFamily.java", _pre_fix_heapaddr, (
        "NOT OK w202-heapaddr-null-anyToAddrh-op",
        "NOT OK w202-heapaddr-null-anyToAddrh-args",
        "NOT OK w202-heapaddr-null-anyToAddrh-elem",
        "NOT OK w202-heapaddr-null-anyToAddrh-reps",
        "NOT OK w202-heapaddr-slot-anyToAddrh-negref",
        "NOT OK w202-heapaddr-emitnull-addrToAnyh-a",
        "NOT OK w202-heapaddr-emitslot-addrToAnyh-neg0",
    ), (
        "ok w202-heapaddr-probe-anyToAddrh",
        "ok w202-heapaddr-owned-addrToAnyh-exact",
        "ok w202-heapaddr-arity-anyToAddrh-short",
        "ok w202-heapaddr-lane-anyToAddrh-wordasref",
        "ok w202-heapaddr-tag-anyToAddrh",
        "ok w202-heapaddr-valid-addrToAnyh",
    )),
    (HEAPCLOSURE_FAMILY, "HeapClosureFamily.java", _pre_fix_closure, (
        "NOT OK w202-heapclosure-null-closureSizeh-op",
        "NOT OK w202-heapclosure-null-closureSizeh-elem",
        "NOT OK w202-heapclosure-null-closureSizeh-reps",
        "NOT OK w202-heapclosure-slot-closureSizeh-negref",
        "NOT OK w202-heapclosure-emitnull-closureSizeh-cb",
        "NOT OK w202-heapclosure-emitslot-closureSizeh-negR",
    ), (
        "ok w202-heapclosure-probe-closureSizeh",
        "ok w202-heapclosure-owned-closureSizeh-exact",
        "ok w202-heapclosure-arity-closureSizeh-short",
        "ok w202-heapclosure-tag-closureSizeh",
        "ok w202-heapclosure-lane-closureSizeh-wordasref",
        "ok w202-heapclosure-valid-closureSizeh",
    )),
    (APSTACK_FAMILY, "ApStackValFamily.java", _pre_fix_apstack, (
        "NOT OK w202-apstackval-null-getApStackValh-op",
        "NOT OK w202-apstackval-tag-getApStackValh",
        "NOT OK w202-apstackval-null-getApStackValh-reps",
        "NOT OK w202-apstackval-slot-getApStackValh-negref",
        "NOT OK w202-apstackval-slot-getApStackValh-negword",
        "NOT OK w202-apstackval-emitslot-getApStackValh-bigN",
    ), (
        "ok w202-apstackval-probe-getApStackValh",
        "ok w202-apstackval-owned-getApStackValh-exact",
        "ok w202-apstackval-arity-getApStackValh-short",
        "ok w202-apstackval-lane-getApStackValh-wordasref",
        "ok w202-apstackval-valid-getApStackValh",
    )),
)


class HeapBcoRegression(unittest.TestCase):
    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        for path, needles in _fix_predicates():
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                for needle in needles:
                    self.assertIn(needle, source,
                                  "predicate must pass on fixed %s: %r"
                                  % (path.name, needle))
        synth_by_path = {r[0]: r[2] for r in REPLAYS}
        for path, needles in _fix_predicates():
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                replay = synth_by_path[path](source)
                for needle in needles:
                    self.assertNotIn(needle, replay,
                                     "predicate must fail on pre-fix %s: %r"
                                     % (path.name, needle))

    def test_red_overlays_fail_then_green(self) -> None:
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        out = _green_out()
        self.assertIn("w202-heap-bco-driver PASS", out)
        for path, filename, synth, red_legs, green_legs in REPLAYS:
            with self.subTest(family=path.name):
                source = path.read_text(encoding="utf-8")
                proc = _overlay_out(synth(source), filename)
                red = (proc.stdout.decode("utf-8", "replace")
                       + proc.stderr.decode("utf-8", "replace"))
                self.assertNotEqual(
                    proc.returncode, 0,
                    "pre-fix %s overlay must fail:\n%s" % (filename, red))
                for leg in red_legs:
                    self.assertIn(leg, red,
                                  "pre-fix leg not red: %s\n%s" % (leg, red))
                for leg in green_legs:
                    self.assertIn(leg, red,
                                  "pre-existing guard regressed: %s\n%s"
                                  % (leg, red))


class HeapBcoPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        valid, _adverse = _all_markers()
        for marker in valid:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w202-heap-bco-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


class HeapBcoNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        _valid, adverse = _all_markers()
        for marker in adverse:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w202-heap-bco-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()

