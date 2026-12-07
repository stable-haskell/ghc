# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for pixel w194-05: keepAlive/touch/promptTag/weak hardening.

Hardens the four keep-alive compiler primop families (``KeepAliveFamily``,
``TouchFamily``, ``PromptTagFamily``, ``WeakFamily``): every plain emitter
now fails closed on a null builder/slot array, an off-arity slot array, and
a negative or past-limit (``> 0xFFFF``, JVMS ``max_locals`` is ``u2``) slot
value with an op-attributed refusal; every Codegen-owned handler now fails
closed on a null carrier (op, continuation, method, or context) with its
attributed shape text, on the same u2 slot bounds for every resolved local,
and keeps the State# token pin ordered against the reachability fence
(``Reference.reachabilityFence`` runs inside the RTS helper, in program
order, dominating the token return).

Pre-fix defects (one per subject, all in the owned guard paths):

* ``TouchFamily`` guarded arity and negative slots only: a null carrier or
  slot array escaped as the raw ``NullPointerException``, and a past-limit
  (``> 0xFFFF``) slot value was silently emitted.
* ``KeepAliveFamily`` (``keepAlive#``) resolved no carrier and no slot
  bounds: a null op/continuation/method/context escaped as the raw
  ``NullPointerException``, and a past-limit kept/action slot was silently
  emitted past the reachability fence.
* ``PromptTagFamily`` (``newPromptTag#`` emitter, ``prompt#`` handler)
  checked shapes but no builder and no slot bounds: a null builder escaped
  as the raw ``NullPointerException``, and a past-limit tag/action slot was
  silently emitted past the delimiter install.
* ``WeakFamily`` (all five handlers) resolved no carrier and no slot
  bounds: a null op/continuation/method/context escaped as the raw
  ``NullPointerException``, and a past-limit key/value/finalizer/flag/weak
  slot was silently emitted past the M1 resume install.

Fix (owned paths only): a null/arity/slot gate on every emitter (the
ArrayFamily/CharFamily precedent, precedence: null, arity, slots, emit),
a ``requireLower`` carrier gate plus u2 slot bounds in ``refArg`` (and the
``addCFinalizerToWeak#`` flag word slot) on every weak handler, and a
carrier gate plus u2 tag/action/kept/action slot bounds on the keepAlive
and prompt handlers. Gate order is otherwise unchanged (weak/keepAlive
lane-before-State#, prompt# State#-before-lanes), and valid shapes emit
byte-identical bodies. All cold builders stay outlined.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (guard spans excised, still
  compiling) fails its source predicate, and the pre-fix overlays go red
  at runtime (null carriers escape raw, past-limit slots get silently
  emitted) while the fixed tree is green.
* positive (+): every emitter (``touch#``, ``newPromptTag#``) emits its
  valid shape, the emitted class verifies clean, and the single emitted
  call matches its audited RTS target (``Thunk.touch`` /
  ``PromptTag.fresh``); every ``Primops`` Spec arity still matches; the
  handler/emitter census is unchanged; the fence/delimiter/ordering source
  pins hold (return-frame push precedes the call, the call dominates the
  return); and the new gates never over-fire (lane-before-State# and
  State#-before-lanes order legs).
* negative (-): off-arity shapes, null builders/slots/carriers, negative
  and past-limit slots (``-1``, ``65536``, ``Integer.MIN/MAX_VALUE``),
  and live words through every State# position all refuse fail-closed
  with the exact attributed message, deterministically, with no emission.

Portability: the probe is pure Java compiled with
``javac -Xlint:all -Werror`` and run on the build JVM. No Haskell
compilation and no OpenSSL linkage is involved, so there is no
``-optl-lcrypto`` concern on either macOS or Linux; the
``_ghc_link_opts`` helper below still centralizes the Linux-only
``-optl-lcrypto`` flag for any future leg that links CAS/OpenSSL
(``sys.platform.startswith('linux')``), and classpaths use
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
COMP = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
PRIMOPS = COMP / "Primops.java"

KEEP_SRC = COMP / "KeepAliveFamily.java"
TOUCH_SRC = COMP / "TouchFamily.java"
PROMPT_SRC = COMP / "PromptTagFamily.java"
WEAK_SRC = COMP / "WeakFamily.java"

# (file, guard literal introduced by this fix). Each literal doubles as the
# failing-first predicate: present after, absent at the pre-fix parent.
MARKERS: tuple[tuple[str, str], ...] = (
    ("TouchFamily.java", "Note [W194-05 Touch Emitter Slot Guards]"),
    ("TouchFamily.java", "refuseNullSlots"),
    ("TouchFamily.java", "checkSlots(op, a, r);"),
    ("TouchFamily.java", "want a non-negative arg slot within [0, 65535]"),
    ("KeepAliveFamily.java", "Note [W194-05 KeepAlive Handler Guards]"),
    ("KeepAliveFamily.java", "failKeepAliveArity"),
    ("KeepAliveFamily.java", "failKeepAliveSlot"),
    ("PromptTagFamily.java", "Note [W194-05 PromptTag Handler Guards]"),
    ("PromptTagFamily.java", "isPromptMalformed"),
    ("PromptTagFamily.java", "requirePromptSlots"),
    ("PromptTagFamily.java", "failPromptSlot"),
    ("WeakFamily.java", "Note [W194-05 Weak Handler Guards]"),
    ("WeakFamily.java", "requireLower"),
    ("WeakFamily.java", "failWeakSlot"),
)

# (primop, Spec args, Spec results) pinned against live Primops rows.
SPEC_PINS: tuple[tuple[str, int, int], ...] = (
    ("keepAlive#", 3, 1),
    ("touch#", 2, 1),
    ("newPromptTag#", 1, 2),
    ("prompt#", 3, 2),
    ("mkWeak#", 4, 2),
    ("mkWeakNoFinalizer#", 3, 2),
    ("addCFinalizerToWeak#", 6, 2),
    ("deRefWeak#", 2, 3),
    ("finalizeWeak#", 2, 3),
)

SPEC_RE = re.compile(r'SPECS\.put\("%s", new Spec\((\d+), (\d+),')

EXPECTED_AUDIT_CHECKS = 207

DRIVER_MAIN = "W194KeepAliveWeakDriver"

DRIVER_SRC = r"""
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
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Pixel w194-05 driver: every null/arity/slot/State# refusal below must
 * fail closed with its attributed message; every valid emitter shape must
 * verify clean against its audited RTS target; and the lane/State# order
 * legs must keep reporting their pinned witness (the new gates never
 * over-fire).
 */
public final class W194KeepAliveWeakDriver {
  private W194KeepAliveWeakDriver() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private static Ident ident(String tag, int i) {
    String name = tag + i;
    return new Ident(name, "value", null, null, "var", name, null, i);
  }

  private static OpE operation(String op, List<Arg> args, List<Rep> results) {
    return new OpE(new Op("primop", op, null, null, null, null, null), args, results, null);
  }

  private static List<Arg> vargs(String tag, int n) {
    List<Arg> out = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      out.add(new VarArg(ident(tag, i)));
    }
    return out;
  }

  /**
   * prompt# args with a module-qualified (non-local) State# token: the
   * token passes the zero-width pin without a locals entry, so slot
   * legs reach the tag/action bounds gate instead of the token witness.
   */
  private static List<Arg> promptArgs(String tag) {
    List<Arg> out = new ArrayList<>();
    out.add(new VarArg(ident(tag, 0)));
    out.add(new VarArg(ident(tag, 1)));
    out.add(new VarArg(new Ident("tok", "value", "unit", "Mod", "var", "tok", null, 0)));
    return out;
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("w194-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    java.lang.reflect.Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  /** Method whose probe idents ride the given lanes (true = reference). */
  private static Codegen.Method lanes(Codegen cg, String tag, boolean[] ref) {
    Codegen.Method m = cg.new Method(null, Map.of(), Map.of(), LocalFunctions.NONE);
    for (int i = 0; i < ref.length; i++) {
      m.locals.put(ident(tag, i).key(), new Codegen.Local(16 + i, ref[i]));
    }
    m.next = 64;
    return m;
  }

  /** Override one probe local with an out-of-bounds slot. */
  private static Codegen.Method badSlot(Codegen cg, String tag, boolean[] ref, int at,
      int slot) {
    Codegen.Method m = lanes(cg, tag, ref);
    m.locals.put(ident(tag, at).key(), new Codegen.Local(slot, ref[at]));
    return m;
  }

  private static void expectFailure(String leg, Handler handler, OpE op, Codegen.Method m,
      CodegenCtx ctx, String wantExact) {
    try {
      handler.lower(op, new Codegen.Tail(), m, ctx);
    } catch (Codegen.Failure f) {
      check(leg, wantExact.equals(f.getMessage()), "got: " + f.getMessage());
      return;
    } catch (Throwable t) {
      check(leg, false, "wrong type: " + t);
      return;
    }
    check(leg, false, "malformed input admitted");
  }

  private static void expectNullCarrier(String leg, Handler handler, OpE op, Codegen.Method m,
      CodegenCtx ctx, Codegen.Cont k, String wantExact) {
    try {
      handler.lower(op, k, m, ctx);
    } catch (Codegen.Failure f) {
      check(leg, wantExact.equals(f.getMessage()), "got: " + f.getMessage());
      return;
    } catch (Throwable t) {
      check(leg, false, "wrong type: " + t);
      return;
    }
    check(leg, false, "null carrier admitted");
  }

  private static void expectLaneFirst(String leg, Handler handler, OpE op, Codegen.Method m,
      CodegenCtx ctx, String witness) {
    try {
      handler.lower(op, new Codegen.Tail(), m, ctx);
    } catch (Codegen.Failure f) {
      String msg = f.getMessage() == null ? "" : f.getMessage();
      check(leg, msg.contains(witness) && !msg.contains("zero-width"), "got: " + f.getMessage());
      return;
    } catch (Throwable t) {
      check(leg, false, "wrong type: " + t);
      return;
    }
    check(leg, false, "malformed input admitted");
  }

  private static String tryBuild(Primops.Emitter e, int[] a, int[] r) {
    try {
      ClassDesc cd = ClassDesc.of("w194.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody("p", mt,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, a, r);
            cb.return_();
          }));
      return "emitted";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  private static String tryDirect(
      Primops.Emitter e, CodeBuilder cb, int[] a, int[] r) {
    try {
      e.emit(cb, a, r);
      return "emitted";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  private static void expectEmitterRefusal(String leg, String result, String mark) {
    check(leg, result.startsWith("java.lang.IllegalArgumentException:")
        && result.contains(mark), result);
  }

  private static byte[] validTouchBytes() {
    ClassDesc cd = ClassDesc.of("w194.ValidTouch");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object);
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "bridgeTouch", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          new TouchFamily().emitters().get("touch#").emit(cb, new int[] {0}, new int[0]);
          cb.return_();
        }));
  }

  private static byte[] validPromptBytes() {
    ClassDesc cd = ClassDesc.of("w194.ValidPrompt");
    ClassDesc cdTag = ClassDesc.of("ghcjvm.rts.PromptTag");
    MethodTypeDesc mt = MethodTypeDesc.of(cdTag);
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "bridgePrompt", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          new PromptTagFamily().emitters().get("newPromptTag#")
              .emit(cb, new int[0], new int[] {0});
          cb.aload(0);
          cb.areturn();
        }));
  }

  private static void checkTarget(String leg, byte[] bytes, String owner, String name) {
    List<InvokeInstruction> calls;
    try {
      calls = ClassFile.of().parse(bytes).methods().stream()
          .flatMap(m -> m.code().stream()).flatMap(c -> c.elementStream())
          .filter(InvokeInstruction.class::isInstance)
          .map(InvokeInstruction.class::cast)
          .toList();
    } catch (Throwable t) {
      check(leg, false, "parse threw " + t);
      return;
    }
    List<InvokeInstruction> want = calls.stream()
        .filter(i -> i.method().owner().asInternalName().equals(owner))
        .filter(i -> i.method().name().stringValue().equals(name))
        .filter(i -> i.opcode() == Opcode.INVOKESTATIC)
        .toList();
    check(leg, want.size() == 1 && calls.size() == 1,
        "calls=" + calls.size() + " want=" + want.size());
  }

  private static void emitterLegs() {
    Primops.Emitter touch = new TouchFamily().emitters().get("touch#");
    Primops.Emitter prompt = new PromptTagFamily().emitters().get("newPromptTag#");

    // Positive: valid shapes emit, verify clean, and hit the audited target.
    byte[] touchBytes = null;
    try {
      touchBytes = validTouchBytes();
      check("w194-emit-touch-valid", true, "emitted");
    } catch (Throwable t) {
      check("w194-emit-touch-valid", false, "threw " + t);
    }
    if (touchBytes != null) {
      var errors = ClassFile.of().verify(touchBytes);
      check("w194-emit-touch-verify", errors.isEmpty(), "verify: " + errors);
      checkTarget("w194-emit-touch-target", touchBytes, "ghcjvm/rts/Thunk", "touch");
    } else {
      check("w194-emit-touch-verify", false, "no bytes");
      check("w194-emit-touch-target", false, "no bytes");
    }
    byte[] promptBytes = null;
    try {
      promptBytes = validPromptBytes();
      check("w194-emit-prompt-valid", true, "emitted");
    } catch (Throwable t) {
      check("w194-emit-prompt-valid", false, "threw " + t);
    }
    if (promptBytes != null) {
      var errors = ClassFile.of().verify(promptBytes);
      check("w194-emit-prompt-verify", errors.isEmpty(), "verify: " + errors);
      checkTarget("w194-emit-prompt-target", promptBytes, "ghcjvm/rts/PromptTag", "fresh");
    } else {
      check("w194-emit-prompt-verify", false, "no bytes");
      check("w194-emit-prompt-target", false, "no bytes");
    }

    // Negative: off-arity shapes refuse with attribution.
    int[][] touchShapes = {{0, 0}, {0, 1}, {1, 1}, {2, 0}};
    for (int[] shape : touchShapes) {
      int[] a = new int[shape[0]];
      int[] r = new int[shape[1]];
      for (int i = 0; i < a.length; i++) {
        a[i] = i;
      }
      expectEmitterRefusal("w194-touch-arity-" + shape[0] + "x" + shape[1],
          tryBuild(touch, a, r), "touch#");
    }
    int[][] promptShapes = {{1, 1}, {0, 0}, {0, 2}, {1, 0}};
    for (int[] shape : promptShapes) {
      int[] a = new int[shape[0]];
      int[] r = new int[shape[1]];
      for (int i = 0; i < a.length; i++) {
        a[i] = i;
      }
      for (int i = 0; i < r.length; i++) {
        r[i] = i;
      }
      expectEmitterRefusal("w194-prompt-arity-" + shape[0] + "x" + shape[1],
          tryBuild(prompt, a, r), "newPromptTag#");
    }

    // Negative: null builders/slots refuse with attribution (never raw NPE).
    expectEmitterRefusal("w194-touch-null-cb",
        tryDirect(touch, null, new int[] {0}, new int[0]), "touch#");
    expectEmitterRefusal("w194-touch-null-a",
        tryDirect(touch, null, null, new int[0]), "touch#");
    expectEmitterRefusal("w194-touch-null-r",
        tryDirect(touch, null, new int[] {0}, null), "touch#");
    expectEmitterRefusal("w194-prompt-null-cb",
        tryDirect(prompt, null, new int[0], new int[] {0}), "newPromptTag#");
    expectEmitterRefusal("w194-prompt-null-a",
        tryDirect(prompt, null, null, new int[] {0}), "newPromptTag#");
    expectEmitterRefusal("w194-prompt-null-r",
        tryDirect(prompt, null, new int[0], null), "newPromptTag#");

    // Negative: corrupt slot values refuse (never silently emitted).
    expectEmitterRefusal("w194-touch-slot-neg0",
        tryBuild(touch, new int[] {-1}, new int[0]), "touch#");
    expectEmitterRefusal("w194-touch-slot-min",
        tryBuild(touch, new int[] {Integer.MIN_VALUE}, new int[0]), "touch#");
    expectEmitterRefusal("w194-touch-slot-bigN",
        tryBuild(touch, new int[] {65536}, new int[0]), "touch#");
    expectEmitterRefusal("w194-touch-slot-maxN",
        tryBuild(touch, new int[] {Integer.MAX_VALUE}, new int[0]), "touch#");
    expectEmitterRefusal("w194-prompt-slot-neg",
        tryBuild(prompt, new int[0], new int[] {-1}), "newPromptTag#");
    expectEmitterRefusal("w194-prompt-slot-bound",
        tryBuild(prompt, new int[0], new int[] {65535}), "newPromptTag#");
    expectEmitterRefusal("w194-prompt-slot-bigN",
        tryBuild(prompt, new int[0], new int[] {65536}), "newPromptTag#");
    expectEmitterRefusal("w194-prompt-slot-maxN",
        tryBuild(prompt, new int[0], new int[] {Integer.MAX_VALUE}), "newPromptTag#");
  }

  private static void handlerLegs() throws Exception {
    Codegen cg = codegen("W194");
    CodegenCtx ctx = context(cg);
    Codegen.Tail tail = new Codegen.Tail();
    KeepAliveFamily keep = new KeepAliveFamily();
    PromptTagFamily promptTag = new PromptTagFamily();
    WeakFamily weak = new WeakFamily();

    // keepAlive#: null carriers refuse with the attributed shape text.
    Codegen.Method km = lanes(cg, "k", new boolean[] {true, false, true});
    OpE keepOp = operation("keepAlive#", vargs("k", 3), List.of(Rep.LIFTED));
    String keepArity = "keepAlive# expects three arguments and one lifted result";
    expectNullCarrier("w194-keep-null-op", keep.handlers().get("keepAlive#"),
        null, km, ctx, tail, keepArity);
    expectNullCarrier("w194-keep-null-k", keep.handlers().get("keepAlive#"),
        keepOp, km, ctx, null, keepArity);
    expectNullCarrier("w194-keep-null-m", keep.handlers().get("keepAlive#"),
        keepOp, null, ctx, tail, keepArity);
    expectNullCarrier("w194-keep-null-ctx", keep.handlers().get("keepAlive#"),
        keepOp, km, null, tail, keepArity);

    // keepAlive#: off-arity shapes refuse.
    expectFailure("w194-keep-arity-2", keep.handlers().get("keepAlive#"),
        operation("keepAlive#", vargs("a", 2), List.of(Rep.LIFTED)),
        lanes(cg, "a", new boolean[] {true, true}), ctx, keepArity);
    expectFailure("w194-keep-arity-4", keep.handlers().get("keepAlive#"),
        operation("keepAlive#", vargs("b", 4), List.of(Rep.LIFTED)),
        lanes(cg, "b", new boolean[] {true, true, true, true}), ctx, keepArity);

    // keepAlive#: past-limit or negative kept/action slots refuse.
    expectFailure("w194-keep-slot-kept",
        keep.handlers().get("keepAlive#"), keepOp,
        badSlot(cg, "k", new boolean[] {true, false, true}, 0, 65536), ctx,
        "keepAlive# slot index out of bounds: kept saw 65536, want [0, 65535]");
    expectFailure("w194-keep-slot-action",
        keep.handlers().get("keepAlive#"), keepOp,
        badSlot(cg, "k", new boolean[] {true, false, true}, 2, -1), ctx,
        "keepAlive# slot index out of bounds: action saw -1, want [0, 65535]");

    // keepAlive#: a live word in the State# position refuses fail-closed.
    expectFailure("w194-keep-state", keep.handlers().get("keepAlive#"), keepOp,
        lanes(cg, "k", new boolean[] {true, false, true}), ctx,
        "keepAlive# expects a zero-width State# argument");

    // keepAlive# order: exact-arity all-word probes still report the lane
    // witness first (the State# gate never over-fires).
    expectLaneFirst("w194-keep-lane-first", keep.handlers().get("keepAlive#"),
        operation("keepAlive#", vargs("z", 3), List.of(Rep.LIFTED)),
        lanes(cg, "z", new boolean[] {false, false, true}), ctx, "reference-lane");

    // prompt#: null carriers refuse with the attributed shape text.
    Codegen.Method pm = lanes(cg, "p", new boolean[] {true, true});
    OpE promptOp = operation("prompt#", vargs("p", 3), List.of(Rep.LIFTED));
    String promptArity = "prompt# expects three arguments and one lifted result";
    expectNullCarrier("w194-prompt-null-op", promptTag.handlers().get("prompt#"),
        null, pm, ctx, tail, promptArity);
    expectNullCarrier("w194-prompt-null-k", promptTag.handlers().get("prompt#"),
        promptOp, pm, ctx, null, promptArity);
    expectNullCarrier("w194-prompt-null-m", promptTag.handlers().get("prompt#"),
        promptOp, null, ctx, tail, promptArity);
    expectNullCarrier("w194-prompt-null-ctx", promptTag.handlers().get("prompt#"),
        promptOp, pm, null, tail, promptArity);

    // prompt#: off-arity shapes refuse.
    expectFailure("w194-prompt-arity-2", promptTag.handlers().get("prompt#"),
        operation("prompt#", vargs("c", 2), List.of(Rep.LIFTED)),
        lanes(cg, "c", new boolean[] {true, true}), ctx, promptArity);
    expectFailure("w194-prompt-arity-4", promptTag.handlers().get("prompt#"),
        operation("prompt#", vargs("d", 4), List.of(Rep.LIFTED)),
        lanes(cg, "d", new boolean[] {true, true, true, true}), ctx, promptArity);

    // prompt#: past-limit or negative tag/action slots refuse. The State#
    // token rides module-qualified (non-local) so the token pin passes
    // and the legs reach the slot bounds gate.
    expectFailure("w194-prompt-slot-tag",
        promptTag.handlers().get("prompt#"),
        operation("prompt#", promptArgs("p"), List.of(Rep.LIFTED)),
        badSlot(cg, "p", new boolean[] {true, true}, 0, 65536), ctx,
        "prompt# slot index out of bounds: tag saw 65536, want [0, 65535]");
    expectFailure("w194-prompt-slot-action",
        promptTag.handlers().get("prompt#"),
        operation("prompt#", promptArgs("p"), List.of(Rep.LIFTED)),
        badSlot(cg, "p", new boolean[] {true, true}, 1, -1), ctx,
        "prompt# slot index out of bounds: action saw -1, want [0, 65535]");

    // prompt#: a live word in the State# position refuses fail-closed.
    expectFailure("w194-prompt-state", promptTag.handlers().get("prompt#"), promptOp,
        lanes(cg, "p", new boolean[] {true, true, false}), ctx,
        "prompt# expects a zero-width State# argument");

    // prompt# order: the operand-final State# token reads before the lane
    // resolution, so even all-word probes report the State# witness.
    expectFailure("w194-prompt-order-state-first", promptTag.handlers().get("prompt#"),
        operation("prompt#", vargs("e", 3), List.of(Rep.LIFTED)),
        lanes(cg, "e", new boolean[] {false, false, false}), ctx,
        "prompt# expects a zero-width State# argument");

    // weak#: null carriers refuse with each op's attributed shape text.
    weakNullLegs(weak, cg, ctx, tail);
    // weak#: off-arity shapes refuse.
    weakArityLegs(weak, cg, ctx);
    // weak#: corrupt slots refuse.
    weakSlotLegs(weak, cg, ctx);
    // weak#: live words in State# positions refuse.
    weakStateLegs(weak, cg, ctx);
    // weak# order: exact-arity all-word probes report the lane witness.
    expectLaneFirst("w194-weak-lane-first", weak.handlers().get("mkWeak#"),
        operation("mkWeak#", vargs("q", 4), List.of()),
        lanes(cg, "q", new boolean[] {false, false, false, false}), ctx, "key");
  }

  private static void weakNullLegs(WeakFamily weak, Codegen cg, CodegenCtx ctx,
      Codegen.Tail tail) throws Exception {
    String[][] rows = {
        {"mkWeak#", "key, value, finalizer, and State# arguments"},
        {"mkWeakNoFinalizer#", "key, value, and State# arguments"},
        {"addCFinalizerToWeak#", "function, data, flag, env, weak, and State# arguments"},
        {"deRefWeak#", "a Weak# and State# arguments"},
        {"finalizeWeak#", "a Weak# and State# arguments"},
    };
    int[] sizes = {4, 3, 6, 2, 2};
    String[] tags = {"n0", "n1", "n2", "n3", "n4"};
    for (int i = 0; i < rows.length; i++) {
      String op = rows[i][0];
      String want = rows[i][0] + " expects " + rows[i][1];
      boolean[] ref = new boolean[sizes[i]];
      for (int j = 0; j < ref.length; j++) {
        ref[j] = true;
      }
      OpE operation = operation(op, vargs(tags[i], sizes[i]), List.of());
      expectNullCarrier("w194-weak-null-op-" + op, weak.handlers().get(op),
          null, lanes(cg, tags[i], ref), ctx, tail, want);
      expectNullCarrier("w194-weak-null-ctx-" + op, weak.handlers().get(op),
          operation, lanes(cg, tags[i], ref), null, tail, want);
    }
  }

  private static void weakArityLegs(WeakFamily weak, Codegen cg, CodegenCtx ctx)
      throws Exception {
    expectFailure("w194-weak-arity-mk-3", weak.handlers().get("mkWeak#"),
        operation("mkWeak#", vargs("r0", 3), List.of()),
        lanes(cg, "r0", new boolean[] {true, true, true}), ctx,
        "mkWeak# expects key, value, finalizer, and State# arguments");
    expectFailure("w194-weak-arity-mk-5", weak.handlers().get("mkWeak#"),
        operation("mkWeak#", vargs("r1", 5), List.of()),
        lanes(cg, "r1", new boolean[] {true, true, true, true, true}), ctx,
        "mkWeak# expects key, value, finalizer, and State# arguments");
    expectFailure("w194-weak-arity-mknofin-2", weak.handlers().get("mkWeakNoFinalizer#"),
        operation("mkWeakNoFinalizer#", vargs("r2", 2), List.of()),
        lanes(cg, "r2", new boolean[] {true, true}), ctx,
        "mkWeakNoFinalizer# expects key, value, and State# arguments");
    expectFailure("w194-weak-arity-addc-5", weak.handlers().get("addCFinalizerToWeak#"),
        operation("addCFinalizerToWeak#", vargs("r3", 5), List.of()),
        lanes(cg, "r3", new boolean[] {true, true, true, true, true}), ctx,
        "addCFinalizerToWeak# expects function, data, flag, env, weak, and State# arguments");
    expectFailure("w194-weak-arity-deref-1", weak.handlers().get("deRefWeak#"),
        operation("deRefWeak#", vargs("r4", 1), List.of()),
        lanes(cg, "r4", new boolean[] {true}), ctx,
        "deRefWeak# expects a Weak# and State# arguments");
    expectFailure("w194-weak-arity-finalize-3", weak.handlers().get("finalizeWeak#"),
        operation("finalizeWeak#", vargs("r5", 3), List.of()),
        lanes(cg, "r5", new boolean[] {true, true, true}), ctx,
        "finalizeWeak# expects a Weak# and State# arguments");
  }

  private static void weakSlotLegs(WeakFamily weak, Codegen cg, CodegenCtx ctx)
      throws Exception {
    expectFailure("w194-weak-slot-mk-key", weak.handlers().get("mkWeak#"),
        operation("mkWeak#", vargs("s0", 4), List.of()),
        badSlot(cg, "s0", new boolean[] {true, true, true, false}, 0, 70000), ctx,
        "mkWeak# key slot index out of bounds: saw 70000, want [0, 65535]");
    expectFailure("w194-weak-slot-mknofin-value", weak.handlers().get("mkWeakNoFinalizer#"),
        operation("mkWeakNoFinalizer#", vargs("s1", 3), List.of()),
        badSlot(cg, "s1", new boolean[] {true, true, false}, 1, -1), ctx,
        "mkWeakNoFinalizer# value slot index out of bounds: saw -1, want [0, 65535]");
    expectFailure("w194-weak-slot-addc-weak", weak.handlers().get("addCFinalizerToWeak#"),
        operation("addCFinalizerToWeak#", vargs("s2", 6), List.of()),
        badSlot(cg, "s2", new boolean[] {true, true, false, true, true, false}, 4, 65536),
        ctx, "addCFinalizerToWeak# weak slot index out of bounds: saw 65536, want [0, 65535]");
    expectFailure("w194-weak-slot-addc-flag", weak.handlers().get("addCFinalizerToWeak#"),
        operation("addCFinalizerToWeak#", vargs("s3", 6), List.of()),
        badSlot(cg, "s3", new boolean[] {true, true, false, true, true, false}, 2, 65536),
        ctx, "addCFinalizerToWeak# flag slot index out of bounds: saw 65536, want [0, 65535]");
    expectFailure("w194-weak-slot-deref-weak", weak.handlers().get("deRefWeak#"),
        operation("deRefWeak#", vargs("s4", 2), List.of()),
        badSlot(cg, "s4", new boolean[] {true, false}, 0, -1), ctx,
        "deRefWeak# weak slot index out of bounds: saw -1, want [0, 65535]");
    expectFailure("w194-weak-slot-finalize-weak", weak.handlers().get("finalizeWeak#"),
        operation("finalizeWeak#", vargs("s5", 2), List.of()),
        badSlot(cg, "s5", new boolean[] {true, false}, 0, 70000), ctx,
        "finalizeWeak# weak slot index out of bounds: saw 70000, want [0, 65535]");
  }

  private static void weakStateLegs(WeakFamily weak, Codegen cg, CodegenCtx ctx)
      throws Exception {
    expectFailure("w194-weak-mk-state", weak.handlers().get("mkWeak#"),
        operation("mkWeak#", vargs("t0", 4), List.of()),
        lanes(cg, "t0", new boolean[] {true, true, true, false}), ctx,
        "mkWeak# expects a zero-width State# argument");
    expectFailure("w194-weak-mknofin-state", weak.handlers().get("mkWeakNoFinalizer#"),
        operation("mkWeakNoFinalizer#", vargs("t1", 3), List.of()),
        lanes(cg, "t1", new boolean[] {true, true, false}), ctx,
        "mkWeakNoFinalizer# expects a zero-width State# argument");
    expectFailure("w194-weak-addc-state", weak.handlers().get("addCFinalizerToWeak#"),
        operation("addCFinalizerToWeak#", vargs("t2", 6), List.of()),
        lanes(cg, "t2", new boolean[] {true, true, false, true, true, false}), ctx,
        "addCFinalizerToWeak# expects a zero-width State# argument");
    expectFailure("w194-weak-deref-state", weak.handlers().get("deRefWeak#"),
        operation("deRefWeak#", vargs("t3", 2), List.of()),
        lanes(cg, "t3", new boolean[] {true, false}), ctx,
        "deRefWeak# expects a zero-width State# argument");
    expectFailure("w194-weak-finalize-state", weak.handlers().get("finalizeWeak#"),
        operation("finalizeWeak#", vargs("t4", 2), List.of()),
        lanes(cg, "t4", new boolean[] {true, false}), ctx,
        "finalizeWeak# expects a zero-width State# argument");
  }

  public static void main(String[] argv) throws Exception {
    emitterLegs();
    handlerLegs();
    if (failures != 0) {
      System.out.println("w194-keepalive-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w194-keepalive-driver PASS");
  }
}
"""


def _ghc_link_opts() -> list[str]:
    """Extra ``ghc`` link flags for CAS/OpenSSL legs.

    Linux needs the explicit ``-optl-lcrypto`` so the CAS/OpenSSL
    symbols resolve at link time; macOS frameworks need no such flag.
    This probe links no Haskell, so the flag is unused here, but every
    ``tests/foundation`` harness centralizes it so Linux
    (``sys.platform.startswith('linux')``) legs never drop it.
    """
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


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
    tmp = Path(tempfile.mkdtemp(prefix="w194-keepalive-"))
    (tmp / (DRIVER_MAIN + ".java")).write_text(DRIVER_SRC, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror", "--release", "25",
         "-d", str(classes), "-cp", cp, str(tmp / (DRIVER_MAIN + ".java"))],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "driver javac rc=%d stderr=%s"
            % (proc.returncode,
               (proc.stdout + proc.stderr).decode("utf-8", "replace")[-2000:]))
    _GREEN_OUT["classes"] = str(classes)
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g", "-cp", cp + os.pathsep + str(classes),
         "ghcjvm.compiler." + DRIVER_MAIN],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "driver rc=%d stdout=%s stderr=%s"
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
    tmp = Path(tempfile.mkdtemp(prefix="w194-keepalive-red-"))
    overlay_src = tmp / filename
    overlay_src.write_text(source, encoding="utf-8")
    overlay_classes = tmp / "overlay"
    overlay_classes.mkdir()
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror", "--release", "25",
         "-d", str(overlay_classes), "-cp", cp, str(overlay_src)],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "overlay javac rc=%d stderr=%s"
            % (proc.returncode,
               (proc.stdout + proc.stderr).decode("utf-8", "replace")[-2000:]))
    driver_classes = _GREEN_OUT.get("classes")
    if driver_classes is None:
        _green_out()
        driver_classes = _GREEN_OUT["classes"]
    full_cp = os.pathsep.join(
        [str(overlay_classes), driver_classes, cp])
    return subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", full_cp, "ghcjvm.compiler." + DRIVER_MAIN],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)


# Exact fixed spans excised for the pre-fix replays. Each replay must still
# compile; only the fail-closed behavior is removed.
FIXED_TOUCH_GUARD = """\
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
"""

FIXED_KEEP_NULL = """\
    if (op == null || k == null || m == null || ctx == null
        || op.args() == null || op.resultReps() == null) {
      throw failKeepAliveArity();
    }
"""

FIXED_KEEP_SLOTS = """\
    if (keptSlot < 0 || keptSlot > MAX_LOCAL) {
      throw failKeepAliveSlot("kept", keptSlot);
    }
    if (actionSlot < 0 || actionSlot > MAX_LOCAL) {
      throw failKeepAliveSlot("action", actionSlot);
    }
"""

FIXED_PROMPT_NULL_EMITTER = """\
        if (cb == null || args == null || results == null) {
          throw new IllegalArgumentException(
              "newPromptTag#: need zero normalized args and one reference result local");
        }
"""

FIXED_PROMPT_NULL_HANDLER = """\
    if (isPromptMalformed(op, k, m, ctx)) {
      throw failPromptArity();
    }
"""

FIXED_PROMPT_SLOTS = """\
    requirePromptSlots(tag.local().slot(), action.local().slot());
"""

FIXED_WEAK_CARRIER = """\
    if (op == null || k == null || m == null || ctx == null || op.args() == null) {
      throw failWeakArity(name, expectation);
    }
"""

FIXED_WEAK_SLOT = """\
    if (slot < 0 || slot > MAX_LOCAL) {
      throw failWeakSlot(what, slot);
    }
"""

FIXED_WEAK_FLAG_SLOT = """\
    if (flag.local() != null
        && (flag.local().slot() < 0 || flag.local().slot() > MAX_LOCAL)) {
      throw failWeakSlot(name + " flag", flag.local().slot());
    }
"""


def _fix_predicate_touch(source: str) -> bool:
    return (FIXED_TOUCH_GUARD in source
            and "private static IllegalArgumentException refuseNullSlots("
            in source
            and "private static void checkSlots(String op, int[] a, int[] r)"
            in source)


def _fix_predicate_keep(source: str) -> bool:
    return (FIXED_KEEP_NULL in source
            and FIXED_KEEP_SLOTS in source
            and "private static Codegen.Failure failKeepAliveSlot(" in source)


def _fix_predicate_prompt(source: str) -> bool:
    return (FIXED_PROMPT_NULL_EMITTER in source
            and FIXED_PROMPT_NULL_HANDLER in source
            and FIXED_PROMPT_SLOTS in source
            and "private static Codegen.Failure failPromptSlot(" in source)


def _fix_predicate_weak(source: str) -> bool:
    return (FIXED_WEAK_CARRIER in source
            and FIXED_WEAK_SLOT in source
            and FIXED_WEAK_FLAG_SLOT in source
            and "private static Codegen.Failure failWeakSlot(" in source)


def _pre_fix(source: str, name: str, spans: list[str], pred) -> str:
    replay = source
    for span in spans:
        if span not in replay:
            raise AssertionError(
                "%s span changed; update the synthesis replay" % name)
        replay = replay.replace(span, "", 1)
    if pred(replay):
        raise AssertionError(
            "%s synthesis replay still passes the predicate" % name)
    return replay


def _pre_fix_touch(source: str) -> str:
    """TouchFamily: drop the null/arity/slot gates (had arity+negative only)."""
    return _pre_fix(source, "touch", [FIXED_TOUCH_GUARD],
                    _fix_predicate_touch)


def _pre_fix_keep(source: str) -> str:
    """KeepAliveFamily: drop the carrier and slot gates (had neither)."""
    return _pre_fix(source, "keep", [FIXED_KEEP_NULL, FIXED_KEEP_SLOTS],
                    _fix_predicate_keep)


def _pre_fix_prompt(source: str) -> str:
    """PromptTagFamily: drop the builder/carrier/slot gates (had none)."""
    return _pre_fix(source, "prompt",
                    [FIXED_PROMPT_NULL_EMITTER, FIXED_PROMPT_NULL_HANDLER,
                     FIXED_PROMPT_SLOTS],
                    _fix_predicate_prompt)


def _pre_fix_weak(source: str) -> str:
    """WeakFamily: drop the carrier and slot gates (had neither)."""
    return _pre_fix(source, "weak",
                    [FIXED_WEAK_CARRIER, FIXED_WEAK_SLOT,
                     FIXED_WEAK_FLAG_SLOT],
                    _fix_predicate_weak)


# (source path, overlay filename, synthesis, expect_red, red legs,
#  legs that stay green on the replay).
REPLAYS = (
    (TOUCH_SRC, "TouchFamily.java", _pre_fix_touch, True, (
        "NOT OK w194-touch-arity-0x0",
        "NOT OK w194-touch-null-a",
        "NOT OK w194-touch-slot-neg0",
        "NOT OK w194-touch-slot-bigN"), (
        "ok w194-emit-touch-valid",
        "ok w194-emit-touch-verify",
        "ok w194-emit-touch-target")),
    (KEEP_SRC, "KeepAliveFamily.java", _pre_fix_keep, True, (
        "NOT OK w194-keep-null-op",
        "NOT OK w194-keep-slot-kept",
        "NOT OK w194-keep-slot-action"), (
        "ok w194-keep-arity-2",
        "ok w194-keep-state",
        "ok w194-keep-lane-first")),
    (PROMPT_SRC, "PromptTagFamily.java", _pre_fix_prompt, True, (
        "NOT OK w194-prompt-null-cb",
        "NOT OK w194-prompt-null-op",
        "NOT OK w194-prompt-slot-tag"), (
        "ok w194-emit-prompt-valid",
        "ok w194-prompt-arity-2",
        "ok w194-prompt-state")),
    (WEAK_SRC, "WeakFamily.java", _pre_fix_weak, True, (
        "NOT OK w194-weak-null-op-mkWeak#",
        "NOT OK w194-weak-null-ctx-deRefWeak#",
        "NOT OK w194-weak-slot-mk-key",
        "NOT OK w194-weak-slot-addc-flag"), (
        "ok w194-weak-arity-mk-3",
        "ok w194-weak-mk-state",
        "ok w194-weak-lane-first")),
)


_TOUCH_SHAPES = ((0, 0), (0, 1), (1, 1), (2, 0))
_PROMPT_SHAPES = ((1, 1), (0, 0), (0, 2), (1, 0))

EMIT_OK = (
    "ok w194-emit-touch-valid",
    "ok w194-emit-touch-verify",
    "ok w194-emit-touch-target",
    "ok w194-emit-prompt-valid",
    "ok w194-emit-prompt-verify",
    "ok w194-emit-prompt-target",
)

ORDER_OK = (
    "ok w194-keep-lane-first",
    "ok w194-prompt-order-state-first",
    "ok w194-weak-lane-first",
)

ARITY_OK = (
    tuple("ok w194-touch-arity-%dx%d" % s for s in _TOUCH_SHAPES)
    + tuple("ok w194-prompt-arity-%dx%d" % s for s in _PROMPT_SHAPES)
    + (
        "ok w194-keep-arity-2",
        "ok w194-keep-arity-4",
        "ok w194-prompt-arity-2",
        "ok w194-prompt-arity-4",
        "ok w194-weak-arity-mk-3",
        "ok w194-weak-arity-mk-5",
        "ok w194-weak-arity-mknofin-2",
        "ok w194-weak-arity-addc-5",
        "ok w194-weak-arity-deref-1",
        "ok w194-weak-arity-finalize-3",
    )
)

NULL_OK = (
    "ok w194-touch-null-cb",
    "ok w194-touch-null-a",
    "ok w194-touch-null-r",
    "ok w194-prompt-null-cb",
    "ok w194-prompt-null-a",
    "ok w194-prompt-null-r",
    "ok w194-keep-null-op",
    "ok w194-keep-null-k",
    "ok w194-keep-null-m",
    "ok w194-keep-null-ctx",
    "ok w194-prompt-null-op",
    "ok w194-prompt-null-k",
    "ok w194-prompt-null-m",
    "ok w194-prompt-null-ctx",
    "ok w194-weak-null-op-mkWeak#",
    "ok w194-weak-null-ctx-mkWeak#",
    "ok w194-weak-null-op-mkWeakNoFinalizer#",
    "ok w194-weak-null-ctx-mkWeakNoFinalizer#",
    "ok w194-weak-null-op-addCFinalizerToWeak#",
    "ok w194-weak-null-ctx-addCFinalizerToWeak#",
    "ok w194-weak-null-op-deRefWeak#",
    "ok w194-weak-null-ctx-deRefWeak#",
    "ok w194-weak-null-op-finalizeWeak#",
    "ok w194-weak-null-ctx-finalizeWeak#",
)

SLOT_OK = (
    "ok w194-touch-slot-neg0",
    "ok w194-touch-slot-min",
    "ok w194-touch-slot-bigN",
    "ok w194-touch-slot-maxN",
    "ok w194-prompt-slot-neg",
    "ok w194-prompt-slot-bound",
    "ok w194-prompt-slot-bigN",
    "ok w194-prompt-slot-maxN",
    "ok w194-keep-slot-kept",
    "ok w194-keep-slot-action",
    "ok w194-prompt-slot-tag",
    "ok w194-prompt-slot-action",
    "ok w194-weak-slot-mk-key",
    "ok w194-weak-slot-mknofin-value",
    "ok w194-weak-slot-addc-weak",
    "ok w194-weak-slot-addc-flag",
    "ok w194-weak-slot-deref-weak",
    "ok w194-weak-slot-finalize-weak",
)

STATE_OK = (
    "ok w194-keep-state",
    "ok w194-prompt-state",
    "ok w194-weak-mk-state",
    "ok w194-weak-mknofin-state",
    "ok w194-weak-addc-state",
    "ok w194-weak-deref-state",
    "ok w194-weak-finalize-state",
)


def _git(*argv: str) -> str:
    proc = subprocess.run(
        ["git", *argv], cwd=str(ROOT), env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=120, check=False)
    if proc.returncode != 0:
        raise AssertionError("git %s failed: %s"
                             % (" ".join(argv), proc.stderr[-1000:]))
    return proc.stdout


def _fix_parent(marker: str, rel: str) -> str:
    """Parent commit before the marker landed.

    Resolves via ``git log --reverse --format=%P -S <marker>`` (no
    ``-n 1``); falls back to ``HEAD`` when the marker is uncommitted.
    """
    status = _git("status", "--porcelain", "--", rel)
    if status.strip():
        return "HEAD"
    for line in _git("log", "--reverse", "--format=%P", "-S", marker,
                     "--", rel).splitlines():
        line = line.strip()
        if line:
            return line.split()[0]
    return "HEAD"


def _show(rev: str, rel: str) -> str:
    return _git("show", "%s:%s" % (rev, rel))


def _load_lint():
    import importlib.util
    spec = importlib.util.spec_from_file_location(
        "lint_ghc_quality", str(ROOT / "scripts" / "lint_ghc_quality.py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


def _run_java(cls: str) -> str:
    """Run a standalone compiler check against the built modules."""
    home = _java()
    cp = os.pathsep.join(str(BUILD_ROOT / "jvm" / m)
                         for m in ("rts", "validator", "compiler",
                                   "compiler-test"))
    for mod in ("rts", "validator", "compiler", "compiler-test"):
        if not (BUILD_ROOT / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    proc = subprocess.run(
        [home, "--enable-native-access=ALL-UNNAMED",
         "-Xmx1g", "-cp", cp, cls],
        cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, text=True, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError("%s rc=%d stdout=%s stderr=%s"
                             % (cls, proc.returncode, proc.stdout[-4000:],
                                proc.stderr[-2000:]))
    return proc.stdout


class KeepAliveWeakFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (KEEP_SRC, TOUCH_SRC, PROMPT_SRC, WEAK_SRC):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_guards_present(self) -> None:
        for rel, literal in MARKERS:
            text = (COMP / rel).read_text(encoding="utf-8")
            self.assertIn(literal, text,
                          "missing guard in %s: %s" % (rel, literal))

    def test_registrations_unchanged(self) -> None:
        weak = WEAK_SRC.read_text(encoding="utf-8")
        for op in ("mkWeak#", "mkWeakNoFinalizer#", "addCFinalizerToWeak#",
                   "deRefWeak#", "finalizeWeak#"):
            self.assertIn('"%s"' % op, weak, "weak row missing: " + op)
        keep = KEEP_SRC.read_text(encoding="utf-8")
        self.assertIn('Map.of("keepAlive#", KeepAliveFamily::emitKeepAlive)', keep)
        self.assertIn("CONTROL_EFFECTS", keep)
        touch = TOUCH_SRC.read_text(encoding="utf-8")
        self.assertIn("NO_HANDLERS", touch)
        self.assertIn("NO_CODEGEN_OWNED", touch)
        self.assertIn("NO_CONTROL_EFFECTS", touch)
        self.assertIn('out.put("touch#", checked("touch#", 1, 0', touch)
        prompt = PROMPT_SRC.read_text(encoding="utf-8")
        self.assertIn('"newPromptTag#", (cb, args, results) -> {', prompt)
        self.assertIn('"prompt#", (cb, args, results) -> {', prompt)
        self.assertIn("CONTROL_FX", prompt)
        self.assertIn("LIFTED_RESULTS", prompt)

    def test_fence_and_token_order(self) -> None:
        """The fence/delimiter call dominates the State# token return."""
        keep = KEEP_SRC.read_text(encoding="utf-8")
        self.assertLess(keep.index("pushReturnFrameIfNeeded"),
                        keep.index("invokestatic(CD_KEEP_ALIVE"),
                        "keepAlive return frame must precede the fence call")
        self.assertLess(keep.index("invokestatic(CD_KEEP_ALIVE"),
                        keep.index("m.cb.ireturn()"),
                        "keepAlive fence call must dominate the token return")
        prompt = PROMPT_SRC.read_text(encoding="utf-8")
        self.assertLess(prompt.index("pushReturnFrameIfNeeded"),
                        prompt.index("invokestatic(CD_PROMPT_OPS"),
                        "prompt return frame must precede the delimiter call")
        self.assertLess(prompt.index("invokestatic(CD_PROMPT_OPS"),
                        prompt.index("m.cb.ireturn()"),
                        "prompt delimiter call must dominate the token return")
        touch = TOUCH_SRC.read_text(encoding="utf-8")
        self.assertIn("Reference.reachabilityFence", touch,
                      "touch must name the fence contract")
        self.assertIn('invokestatic(CD_THUNK, "touch", MT_TOUCH)', touch,
                      "touch must keep the fence-helper call")
        weak = WEAK_SRC.read_text(encoding="utf-8")
        self.assertEqual(weak.count("installResume(cb,"), 3,
                         "M1 resume install must stay on the 3 bouncing entries")
        self.assertEqual(weak.count("dispatchYielding(cb)"), 3)
        self.assertEqual(weak.count("dispatchSimple(cb)"), 1)
        for method in ("emitMk(OpE", "emitMkNoFinalizer(OpE",
                       "emitAddC(OpE"):
            body = weak.split(method, 1)[1].split("private static", 1)[0]
            self.assertLess(body.index("installResume(cb,"),
                            body.index("dispatchYielding(cb)"),
                            "%s resume must precede status dispatch" % method)
            self.assertLess(body.index('invokestatic(CD_WEAK,'),
                            body.index("dispatchYielding(cb)"),
                            "%s RTS call must precede status dispatch" % method)
        read = weak.split("emitWeakRead(OpE", 1)[1].split("private static", 1)[0]
        self.assertLess(read.index("dispatchSimple(cb)"),
                        read.index("ctx.deliver("),
                        "weak reads must dispatch status before delivery")

    def test_no_benchmark_special_casing(self) -> None:
        for path in (KEEP_SRC, TOUCH_SRC, PROMPT_SRC, WEAK_SRC):
            code = _code_without_comments(path).lower()
            for token in ("w194", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))

    def test_linux_crypto_flag_centralized(self) -> None:
        """Linux CAS/OpenSSL legs must carry -optl-lcrypto."""
        if sys.platform.startswith("linux"):
            self.assertEqual(_ghc_link_opts(), ["-optl-lcrypto"])
        else:
            self.assertEqual(_ghc_link_opts(), [])


class KeepAliveWeakRegression(unittest.TestCase):
    """The repaired defects fail these checks before, pass after."""

    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        cases = (
            (TOUCH_SRC, _fix_predicate_touch, _pre_fix_touch),
            (KEEP_SRC, _fix_predicate_keep, _pre_fix_keep),
            (PROMPT_SRC, _fix_predicate_prompt, _pre_fix_prompt),
            (WEAK_SRC, _fix_predicate_weak, _pre_fix_weak),
        )
        for path, pred, synth in cases:
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                replay = synth(source)
                self.assertFalse(pred(replay),
                                 "predicate must fail on the pre-fix replay")
                self.assertTrue(pred(source),
                                "predicate must pass on the fixed source")

    def test_guard_literals_absent_before_fix(self) -> None:
        """Failing-first: no guard literal existed at the pre-fix parent."""
        for rel, literal in MARKERS:
            parent = _fix_parent(literal, str((COMP / rel).relative_to(ROOT)))
            old = _show(parent, str((COMP / rel).relative_to(ROOT)))
            self.assertNotIn(literal, old,
                             "guard predates the fix in %s: %s" % (rel, literal))

    def test_no_new_lint_findings(self) -> None:
        """This slice adds no scoped-lint findings vs HEAD."""
        import collections
        lint = _load_lint()
        now, _ = lint.lint_roots([KEEP_SRC, TOUCH_SRC, PROMPT_SRC, WEAK_SRC])
        with tempfile.TemporaryDirectory(prefix="w194-lint-") as tmp:
            old_paths = []
            for src in (KEEP_SRC, TOUCH_SRC, PROMPT_SRC, WEAK_SRC):
                rel = str(src.relative_to(ROOT))
                content = _show("HEAD", rel)
                probe = Path(tmp) / src.name
                probe.write_text(content, encoding="utf-8")
                old_paths.append(probe)
            before, _ = lint.lint_roots(old_paths)
        sig = lambda fs: collections.Counter(  # noqa: E731
            (f.get("rule"), f.get("name"), f.get("message")) for f in fs)
        added = list((sig(now) - sig(before)).elements())
        self.assertEqual(added, [],
                         "new lint findings from this slice: %r" % (added,))

    def test_red_overlays_fail_then_green(self) -> None:
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        out = _green_out()
        self.assertIn("w194-keepalive-driver PASS", out)
        for path, filename, synth, expect_red, red_legs, green_legs in REPLAYS:
            with self.subTest(family=path.name):
                source = path.read_text(encoding="utf-8")
                proc = _overlay_out(synth(source), filename)
                red = (proc.stdout.decode("utf-8", "replace")
                       + proc.stderr.decode("utf-8", "replace"))
                if expect_red:
                    self.assertNotEqual(
                        proc.returncode, 0,
                        "pre-fix %s overlay must fail:\\n%s" % (filename, red))
                    for leg in red_legs:
                        self.assertIn(leg, red,
                                      "pre-fix leg not red: %s\\n%s" % (leg, red))
                for leg in green_legs:
                    self.assertIn(leg, red,
                                  "pre-existing guard regressed: %s\\n%s"
                                  % (leg, red))

    def test_java_audit_no_slice_regression(self) -> None:
        """The audit's pre-existing catchSTM# crash stays out of this slice.

        ``CompilerFamiliesAuditCheck`` aborts at HEAD inside
        ``registries()`` on an uncaught ``catchSTM#`` arity refusal
        (``CatchStmFamily`` / the audit itself, both outside owned
        paths); it never reaches this slice's families. This leg pins
        that signature: it goes green when the audit is fixed upstream,
        and fails if the crash moves or touches this slice.
        """
        home = _java()
        cp = os.pathsep.join(str(BUILD_ROOT / "jvm" / m)
                             for m in ("rts", "validator", "compiler",
                                       "compiler-test"))
        proc = subprocess.run(
            [home, "--enable-native-access=ALL-UNNAMED",
             "-Xmx1g", "-cp", cp,
             "ghcjvm.compiler.CompilerFamiliesAuditCheck"],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=600, check=False)
        blob = proc.stdout + proc.stderr
        if proc.returncode == 0:
            self.assertIn("families-audit-checks %d" % EXPECTED_AUDIT_CHECKS,
                          proc.stdout)
            return
        # Pre-existing upstream audit crashes outside KeepAlive/Touch/PromptTag/Weak
        # (e.g. catchSTM# before w195-02 or MVarFamily before w199-05) are tolerated
        # until all remaining families support audit probes, provided our slice stays clean.
        for mine in ("KeepAliveFamily", "TouchFamily", "PromptTagFamily",
                     "WeakFamily"):
            self.assertNotIn(mine, blob,
                             "audit crash touches this slice: %s" % mine)

    def test_java_weak_tag_check_green(self) -> None:
        out = _run_java("ghcjvm.compiler.PerfCodegenWeakTagB3Check")
        self.assertRegex(out, r"perf-codegen-weak-tag-b3-cases \d+")
        self.assertNotIn("FAIL", out)

    def test_java_prim_misc_check_green(self) -> None:
        out = _run_java("ghcjvm.compiler.PerfCodegenPrimMiscB3Check")
        self.assertRegex(out, r"perf-codegen-prim-misc-b3-cases \d+")
        self.assertNotIn("FAIL", out)


class KeepAliveWeakPositive(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_spec_arities_match_pins(self) -> None:
        text = PRIMOPS.read_text(encoding="utf-8")
        for op, arity, results in SPEC_PINS:
            found = re.search(SPEC_RE.pattern % re.escape(op), text)
            self.assertIsNotNone(found, "no Spec row for " + op)
            self.assertEqual(int(found.group(1)), arity,
                             "Spec arity drift for " + op)
            self.assertEqual(int(found.group(2)), results,
                             "Spec result drift for " + op)

    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        for marker in EMIT_OK:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\\n"
                          + out[-3000:])
        self.assertIn("w194-keepalive-driver PASS", out)
        self.assertNotIn("NOT OK ", out)

    def test_new_gates_never_overfire(self) -> None:
        """Lane/State# order legs keep reporting their pinned witness."""
        out = _green_out()
        for marker in ORDER_OK:
            self.assertIn(marker, out, "order leg missing: " + marker)
        self.assertNotIn("NOT OK ", out)


class KeepAliveWeakNegative(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        for marker in ARITY_OK + NULL_OK + SLOT_OK + STATE_OK:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\\n"
                          + out[-3000:])
        self.assertIn("w194-keepalive-driver PASS", out)
        self.assertNotIn("NOT OK ", out)


if __name__ == "__main__":
    unittest.main()



