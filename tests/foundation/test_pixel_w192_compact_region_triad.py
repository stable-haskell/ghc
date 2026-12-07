# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w192-03 audit of
compact-region CNF ``compact`` primop handling across
``CompactRegionOps.java``, ``CompactGraphOps.java``, ``CompactBlockOps.java``
and ``CompactRegionFamily.java``.

Audit scope: the ``compact`` CNF testsuite cases lower through these four
units -- the empty-region ``compactNew#`` / ``compactResize#`` /
``compactSize#`` entries (``CompactRegionOps``), the graph-copy driver and
membership query (``CompactGraphOps``), the eight remaining primops
(``CompactBlockOps``), and the compiler slot-arity / handler guards
(``CompactRegionFamily``).

Defects found (reproduced live against the pre-fix classes; the six
null legs below failed pre-fix and pass post-fix):

* ``CompactRegionFamily.checked`` computed arities via ``a.length`` /
  ``r.length`` directly, so a null arg/result array threw a raw
  ``NullPointerException`` instead of the attributed
  ``IllegalArgumentException`` arity refusal (the w186 slice had closed
  the short/long shapes; null stayed open).
* Every codegen-owned compact handler read ``op.args()`` directly, so a
  null op or a null arg list threw a raw ``NullPointerException``
  instead of the fail-closed ``Codegen.Failure`` arity diagnostic (and
  ``refArg`` / the ``compactAllocateBlock#`` size read forwarded a null
  element into ``Codegen.argVal``'s pattern switch, which throws a raw
  ``NullPointerException`` on null).
* The RTS entries were audited leg-by-leg and already fail closed on
  every named axis (null region/closure arguments, zero/negative block
  sizes, cyclic/oversize graph bounds); the triad pins that behavior so
  the hardening cannot regress silently. (Prior-slice pins reused here:
  short/long emitter arity and non-carrier/elision faults from w186.)

Fix (owned paths only): null-safe slot counts (null saws -1, never 0)
in ``checked``, a ``requireOpArgs`` choke point used by all five handler
lowering paths, and null-element guards in ``refArg`` and the
``compactAllocateBlock#`` size read. No behavior change on valid inputs:
valid arities emit byte-identical bodies (``CompactRegionFamilyCheck``
stays green) and every RTS entry keeps its exact refusal contract.

* Regression: live failing-first legs pin the exact pre-fix transcript
  (raw ``NullPointerException`` on every null leg) against the post-fix
  contract, plus worktree source pins for every added guard literal;
  the short/long arity legs re-pin the w186 contract unchanged.
* Positive (``+``): valid new/resize/size shapes (including unsigned
  wrap and 252-block clamp), sharing copies with dedup and holder
  backedges, static-scalar elision, membership bits, import-block
  allocation, handler admission of valid shapes, the unchanged 11-name
  family registration surface, and the four existing Java checks
  (``CompactGraphCheck``, ``CompactBlockCheck``,
  ``CompactRegionFamilyCheck``, ``CompactBlockEmitCheck``) green.
* Negative (``-``): null fibers/regions/blocks/ops/arg-lists/elements
  refuse fail-closed, zero-block new/resize/alloc faults refuse,
  negative-to-overflow sizes fault or throw the pinned heap-overflow
  ``OutOfMemoryError``, unknown flag bits and unknown block handles
  refuse, thunk/legacy roots refuse, cycles without sharing diverge
  into the bounded ``MAX_TOTAL_STEPS`` fault (never ``<<loop>>``), and
  non-positive copy quanta refuse.

Platform note: this harness compiles and runs pure-JDK probes only
(``javac``/``java`` from ``JAVA_HOME`` or ``PATH``); it compiles no
Haskell and links no OpenSSL, so it runs unchanged on macOS and Linux
under ``nix develop --offline`` with no ``-optl-lcrypto`` handling.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
RTS_SRC = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
COMPILER_SRC = REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
FAMILY = COMPILER_SRC / "CompactRegionFamily.java"
REGION_OPS = RTS_SRC / "CompactRegionOps.java"
GRAPH_OPS = RTS_SRC / "CompactGraphOps.java"
BLOCK_OPS = RTS_SRC / "CompactBlockOps.java"
BUILD = REPO / ".build"
COMPILER_CLASSES = BUILD / "jvm" / "compiler"
RTS_CLASSES = BUILD / "jvm" / "rts"
COMPILER_TEST_CLASSES = BUILD / "jvm" / "compiler-test"
RTS_TEST_CLASSES = BUILD / "jvm" / "rts-test"

PROBE_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Code;
import ghcjvm.rts.CompactBlockOps;
import ghcjvm.rts.CompactCopySession;
import ghcjvm.rts.CompactGraphOps;
import ghcjvm.rts.CompactGraphStorage;
import ghcjvm.rts.CompactRegionOps;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Thunk;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/** Live probe for the w192-03 compact-region fail-closed audit (test-only). */
public final class W192CompactRegionProbe {
  static final Ident A0 = new Ident("a0", "value", null, null, "var", "a0", null, 0);
  static final Ident A1 = new Ident("a1", "value", null, null, "var", "a1", null, 1);
  static final Ident W0 = new Ident("w0", "value", null, null, "var", "w0", null, 2);
  static final Ident STATE = new Ident("state", "value", null, null, "var", "state", null, 3);

  static final Info LEAF = Info.constructor("Probe.Leaf", 1,
      new byte[] {Abi.REP_INT}, new String[] {"int"});
  static final Info PAIR = Info.constructor("Probe.Pair", 1,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  static final Info NODE = Info.constructor("Probe.Node", 1,
      new byte[] {Abi.REP_REF}, new String[] {"lifted"});
  static final Info LEGACY = Info.constructor("Legacy.ProbeOpaque", 1,
      new byte[] {Abi.REP_REF});

  static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  static Object freshRegion() {
    return CompactRegionOps.newRegion(0);
  }

  static Con leaf(long v) {
    return Con.make(LEAF, new long[] {v}, new Object[0]);
  }

  static final class NeverEntered extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("W192CompactRegionProbe: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("W192CompactRegionProbe: thunk info read");
    }
  }

  static Thunk thunk() {
    return new Thunk(Info.thunk(new NeverEntered(), 0, "probe"), new long[0], new Object[0]);
  }

  static void thrown(String tag, Throwable t) {
    System.out.println(tag + " ex=" + t.getClass().getName() + " msg=" + t.getMessage());
  }

  static void status(String tag, int st, Fiber f) {
    System.out.println(tag + " st=" + (st == Abi.RETURN ? "RETURN" : st == Abi.FAULT ? "FAULT" : st)
        + " msg=" + f.faultMessage());
  }

  static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("w192-compact-test", name, List.of(), List.of(), Map.of(), Map.of(),
        Map.of(), new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    java.lang.reflect.Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  static Codegen.Method method(Codegen cg, boolean a0Ref, boolean a1Ref, boolean w0Ref) {
    Codegen.Method m = cg.new Method(null, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(A0.key(), new Codegen.Local(4, a0Ref));
    m.locals.put(A1.key(), new Codegen.Local(5, a1Ref));
    m.locals.put(W0.key(), new Codegen.Local(6, w0Ref));
    m.zeroWidth.add(STATE.key());
    m.next = 8;
    return m;
  }

  static Op op(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  static OpE operation(String name, List<Arg> args) {
    return new OpE(op(name), args, List.of(), null);
  }

  public static void main(String[] args) throws Exception {
    String mode = args[0];
    CompactRegionFamily family = new CompactRegionFamily();
    switch (mode) {
      case "r-new0" -> System.out.println("r-new0 bytes=" + CompactRegionOps.size(freshRegion()));
      case "r-resize-chain" -> {
        Object region = freshRegion();
        CompactRegionOps.resize(region, 0);
        CompactRegionOps.resize(region, 0);
        System.out.println("r-resize-chain bytes=" + CompactRegionOps.size(region));
      }
      case "r-clamp" ->
        System.out.println("r-clamp bytes=" + CompactRegionOps.size(CompactRegionOps.newRegion(10000000)));
      case "r-wrap" ->
        System.out.println("r-wrap bytes=" + CompactRegionOps.size(CompactRegionOps.newRegion(-1L)));
      case "r-null-resize" -> {
        try {
          CompactRegionOps.resize(null, 0);
          System.out.println("r-null-resize ex=none");
        } catch (Throwable t) {
          thrown("r-null-resize", t);
        }
      }
      case "r-null-size" -> {
        try {
          CompactRegionOps.size(null);
          System.out.println("r-null-size ex=none");
        } catch (Throwable t) {
          thrown("r-null-size", t);
        }
      }
      case "r-zero-new" -> {
        try {
          CompactRegionOps.newRegion(-104L);
          System.out.println("r-zero-new ex=none");
        } catch (Throwable t) {
          thrown("r-zero-new", t);
        }
      }
      case "r-zero-resize" -> {
        try {
          CompactRegionOps.resize(freshRegion(), -24L);
          System.out.println("r-zero-resize ex=none");
        } catch (Throwable t) {
          thrown("r-zero-resize", t);
        }
      }
      case "g-null-fiber" -> {
        try {
          CompactGraphOps.copyInto(null, freshRegion(), leaf(1), 0);
          System.out.println("g-null-fiber ex=none");
        } catch (Throwable t) {
          thrown("g-null-fiber", t);
        }
      }
      case "g-null-region" -> {
        Fiber f = fiber();
        status("g-null-region", CompactGraphOps.copyInto(f, null, leaf(1), 0), f);
      }
      case "g-foreign-region" -> {
        Fiber f = fiber();
        status("g-foreign-region",
            CompactGraphOps.copyInto(f, new Object(), leaf(1), 0), f);
      }
      case "g-bad-flags" -> {
        Fiber f = fiber();
        status("g-bad-flags",
            CompactGraphOps.copyInto(f, freshRegion(), leaf(1), 2), f);
      }
      case "g-null-root" -> {
        Object region = freshRegion();
        new CompactGraphStorage(region);
        Fiber f = fiber();
        status("g-null-root", CompactGraphOps.copyInto(f, region, null, 0), f);
      }
      case "g-thunk-root" -> {
        Object region = freshRegion();
        new CompactGraphStorage(region);
        Fiber f = fiber();
        status("g-thunk-root", CompactGraphOps.copyInto(f, region, thunk(), 0), f);
      }
      case "g-legacy-root" -> {
        Object region = freshRegion();
        new CompactGraphStorage(region);
        Con legacy = Con.make(LEGACY, new long[0], new Object[] {leaf(1)});
        Fiber f = fiber();
        status("g-legacy-root", CompactGraphOps.copyInto(f, region, legacy, 0), f);
      }
      case "g-sharing-copy" -> {
        Object region = freshRegion();
        new CompactGraphStorage(region);
        Con root = Con.make(PAIR, new long[0], new Object[] {leaf(3), leaf(4)});
        Fiber f = fiber();
        int st = CompactGraphOps.copyInto(f, region, root, CompactGraphOps.FLAG_SHARING);
        Con.R2 copy = (Con.R2) f.r[0];
        System.out.println("g-sharing-copy st=" + (st == Abi.RETURN ? "RETURN" : "FAULT")
            + " fresh=" + (f.r[0] != root)
            + " owned=" + (CompactGraphOps.regionOf(copy) == region)
            + " canonical=" + (copy.info == PAIR));
      }
      case "g-sharing-dedups" -> {
        Object region = freshRegion();
        new CompactGraphStorage(region);
        Con shared = leaf(5);
        Con root = Con.make(PAIR, new long[0], new Object[] {shared, shared});
        Fiber f = fiber();
        int st = CompactGraphOps.copyInto(f, region, root, CompactGraphOps.FLAG_SHARING);
        Con.R2 copy = (Con.R2) f.r[0];
        System.out.println("g-sharing-dedups st=" + (st == Abi.RETURN ? "RETURN" : "FAULT")
            + " same=" + (copy.r0 == copy.r1));
      }
      case "g-elision" -> {
        Object region = freshRegion();
        CompactGraphStorage storage = new CompactGraphStorage(region);
        Con scalar = leaf(7);
        scalar.markGuestStatic();
        Fiber f = fiber();
        int st = CompactGraphOps.copyInto(f, region, scalar, CompactGraphOps.FLAG_SHARING);
        System.out.println("g-elision st=" + (st == Abi.RETURN ? "RETURN" : "FAULT")
            + " same=" + (f.r[0] == scalar)
            + " unowned=" + (CompactGraphOps.regionOf(scalar) == null)
            + " uncharged=" + (storage.usedWords() == 0));
      }
      case "g-sharing-self-cycle" -> {
        Object region = freshRegion();
        new CompactGraphStorage(region);
        Thunk back = Thunk.linkHolder();
        Con self = Con.make(NODE, new long[0], new Object[] {back});
        back.publish(self);
        Fiber f = fiber();
        int st = CompactGraphOps.copyInto(f, region, self, CompactGraphOps.FLAG_SHARING);
        Con.R1 copy = (Con.R1) f.r[0];
        System.out.println("g-sharing-self-cycle st=" + (st == Abi.RETURN ? "RETURN" : "FAULT")
            + " fresh=" + (f.r[0] != self)
            + " resolves=" + (Thunk.derefLinkHolder(copy.r0) == copy)
            + " owned=" + (CompactGraphOps.regionOf(copy) == region));
      }
      case "g-nosharing-diverges" -> {
        Object region = freshRegion();
        CompactGraphStorage storage = new CompactGraphStorage(region);
        Thunk toB = Thunk.linkHolder();
        Thunk toA = Thunk.linkHolder();
        Con a = Con.make(NODE, new long[0], new Object[] {toB});
        Con b = Con.make(NODE, new long[0], new Object[] {toA});
        toB.publish(b);
        toA.publish(a);
        Fiber f = fiber();
        int st = CompactGraphOps.copyInto(f, region, a, 0);
        System.out.println("g-nosharing-diverges st=" + (st == Abi.RETURN ? "RETURN" : "FAULT")
            + " msg=" + f.faultMessage());
        System.out.println("g-nosharing-diverges noloop=" + !f.faultMessage().contains("<<loop>>")
            + " rolledback=" + (storage.usedWords() == 0 && storage.memberCount() == 0));
      }
      case "g-advance-nonpositive" -> {
        Object region = freshRegion();
        CompactGraphStorage storage = new CompactGraphStorage(region);
        try {
          new CompactCopySession(storage, leaf(1), true).advance(0);
          System.out.println("g-advance-nonpositive zero=none");
        } catch (Throwable t) {
          System.out.println("g-advance-nonpositive zero=" + t.getClass().getName());
        }
        try {
          new CompactCopySession(storage, leaf(1), true).advance(-3);
          System.out.println("g-advance-nonpositive neg=none");
        } catch (Throwable t) {
          System.out.println("g-advance-nonpositive neg=" + t.getClass().getName());
        }
        System.out.println("g-advance-nonpositive quantum=" + CompactGraphOps.STEP_QUANTUM
            + " maxsteps=" + CompactGraphOps.MAX_TOTAL_STEPS);
      }
      case "g-regionof" -> {
        Object region = freshRegion();
        new CompactGraphStorage(region);
        Con root = Con.make(PAIR, new long[0], new Object[] {leaf(1), leaf(2)});
        Fiber f = fiber();
        CompactGraphOps.copyInto(f, region, root, CompactGraphOps.FLAG_SHARING);
        System.out.println("g-regionof member=" + (CompactGraphOps.regionOf(f.r[0]) == region)
            + " original=" + (CompactGraphOps.regionOf(root) == null)
            + " nullroot=" + (CompactGraphOps.regionOf(null) == null)
            + " foreign=" + (CompactGraphOps.regionOf(new Object()) == null));
      }
      case "b-null-fiber" -> {
        try {
          CompactBlockOps.contains(null, freshRegion(), leaf(1));
          System.out.println("b-null-fiber ex=none");
        } catch (Throwable t) {
          thrown("b-null-fiber", t);
        }
      }
      case "b-null-region" -> {
        String which = args[1];
        Fiber f = fiber();
        int st = switch (which) {
          case "first" -> CompactBlockOps.firstBlock(f, null);
          case "add" -> CompactBlockOps.add(f, null, leaf(1));
          default -> CompactBlockOps.contains(f, null, leaf(1));
        };
        status("b-null-region", st, f);
      }
      case "b-alloc-zero" -> {
        Fiber f = fiber();
        status("b-alloc-zero", CompactBlockOps.allocateBlock(f, 0L, Addr.nullAddr()), f);
      }
      case "b-alloc-neg" -> {
        Fiber f = fiber();
        status("b-alloc-neg", CompactBlockOps.allocateBlock(f, -1L, Addr.nullAddr()), f);
      }
      case "b-alloc-huge" -> {
        try {
          CompactBlockOps.allocateBlock(fiber(), Long.MAX_VALUE, Addr.nullAddr());
          System.out.println("b-alloc-huge ex=none");
        } catch (Throwable t) {
          thrown("b-alloc-huge", t);
        }
      }
      case "b-alloc-ok" -> {
        Fiber f = fiber();
        int st = CompactBlockOps.allocateBlock(f, 100L, Addr.nullAddr());
        System.out.println("b-alloc-ok st=" + (st == Abi.RETURN ? "RETURN" : "FAULT")
            + " handle=" + (f.r[0] instanceof Addr));
      }
      case "b-next-unknown" -> {
        Fiber f = fiber();
        status("b-next-unknown",
            CompactBlockOps.nextBlock(f, freshRegion(), Addr.pure(777L)), f);
      }
      case "b-first-charged" -> {
        Object region = freshRegion();
        Fiber f = fiber();
        CompactBlockOps.add(f, region, leaf(11));
        Fiber g = fiber();
        status("b-first-charged", CompactBlockOps.firstBlock(g, region), g);
      }
      case "b-contains" -> {
        Object region = freshRegion();
        Fiber f = fiber();
        CompactBlockOps.add(f, region, leaf(13));
        Object member = f.r[0];
        Fiber g = fiber();
        CompactBlockOps.contains(g, region, member);
        long hit = g.w[0];
        Fiber h = fiber();
        CompactBlockOps.contains(h, region, leaf(14));
        long miss = h.w[0];
        Fiber i = fiber();
        CompactBlockOps.containsAny(i, member);
        long anyHit = i.w[0];
        Fiber j = fiber();
        CompactBlockOps.containsAny(j, leaf(15));
        long anyMiss = j.w[0];
        System.out.println("b-contains hit=" + hit + " miss=" + miss
            + " anyhit=" + anyHit + " anymiss=" + anyMiss);
      }
      case "b-fixup-null" -> {
        Fiber f = fiber();
        status("b-fixup-null",
            CompactBlockOps.fixupPointers(f, null, leaf(1)), f);
      }
      case "e-null-slots" -> {
        String name = args[1];
        try {
          family.emitters().get(name).emit(null, null, null);
          System.out.println("e-null-slots ex=none");
        } catch (Throwable t) {
          thrown("e-null-slots", t);
        }
      }
      case "e-short-slots" -> {
        try {
          family.emitters().get("compactNew#").emit(null, new int[0], new int[1]);
          System.out.println("e-short-slots ex=none");
        } catch (Throwable t) {
          thrown("e-short-slots", t);
        }
      }
      case "e-long-results" -> {
        try {
          family.emitters().get("compactResize#").emit(null, new int[] {1, 4}, new int[] {9});
          System.out.println("e-long-results ex=none");
        } catch (Throwable t) {
          thrown("e-long-results", t);
        }
      }
      case "e-family-surface" -> {
        System.out.println("e-family-surface identity=" + family.id()
            + " emitters=" + family.emitters().size()
            + " handlers=" + family.handlers().size()
            + " ownset=" + family.codegenOwned().equals(family.handlers().keySet()));
      }
      case "h-null-op" -> {
        String name = args[1];
        try {
          Codegen cg = codegen("NullOp");
          family.handlers().get(name).lower(null, new Codegen.Tail(),
              method(cg, true, true, false), context(cg));
          System.out.println("h-null-op ex=none");
        } catch (Throwable t) {
          thrown("h-null-op", t);
        }
      }
      case "h-null-args" -> {
        try {
          Codegen cg = codegen("NullArgs");
          family.handlers().get("compactAdd#").lower(
              new OpE(op("compactAdd#"), null, List.of(), null), new Codegen.Tail(),
              method(cg, true, true, false), context(cg));
          System.out.println("h-null-args ex=none");
        } catch (Throwable t) {
          thrown("h-null-args", t);
        }
      }
      case "h-null-element" -> {
        try {
          Codegen cg = codegen("NullElement");
          List<Arg> withNull = new ArrayList<>(
              List.of(new VarArg(A0), new VarArg(A1), new VarArg(STATE)));
          withNull.set(1, null);
          family.handlers().get("compactAdd#").lower(operation("compactAdd#", withNull),
              new Codegen.Tail(), method(cg, true, true, false), context(cg));
          System.out.println("h-null-element ex=none");
        } catch (Throwable t) {
          thrown("h-null-element", t);
        }
      }
      case "h-arity-short" -> {
        try {
          Codegen cg = codegen("ArityShort");
          family.handlers().get("compactAdd#").lower(
              operation("compactAdd#", List.of(new VarArg(A0))), new Codegen.Tail(),
              method(cg, true, true, false), context(cg));
          System.out.println("h-arity-short ex=none");
        } catch (Throwable t) {
          thrown("h-arity-short", t);
        }
      }
      case "h-alloc-null-size" -> {
        try {
          Codegen cg = codegen("AllocNullSize");
          List<Arg> withNull = new ArrayList<>(
              List.of(new VarArg(W0), new VarArg(A0), new VarArg(STATE)));
          withNull.set(0, null);
          family.handlers().get("compactAllocateBlock#").lower(
              operation("compactAllocateBlock#", withNull), new Codegen.Tail(),
              method(cg, true, true, false), context(cg));
          System.out.println("h-alloc-null-size ex=none");
        } catch (Throwable t) {
          thrown("h-alloc-null-size", t);
        }
      }
      case "h-alloc-const-admits" -> {
        // The constant-size shape admits (skeletal method: reaching emission
        // with a null CodeBuilder proves admission, mirroring
        // CompactBlockEmitCheck's own const-size leg).
        try {
          Codegen cg = codegen("AllocConst");
          family.handlers().get("compactAllocateBlock#").lower(
              operation("compactAllocateBlock#", List.of(
                  new LitArg(new Lit("number", "int", "100", null, null, null, null, null)),
                  new VarArg(A0), new VarArg(STATE))),
              new Codegen.Tail(), method(cg, true, true, false), context(cg));
          System.out.println("h-alloc-const-admits admitted=true");
        } catch (Codegen.Failure refused) {
          System.out.println("h-alloc-const-admits admitted=false msg=" + refused.getMessage());
        } catch (NullPointerException | IllegalArgumentException pastGuards) {
          System.out.println("h-alloc-const-admits admitted=true");
        }
      }
      default -> System.out.println("unknown mode");
    }
  }
}
"""


def _java() -> str | None:
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which("java")


def _javac() -> str | None:
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "javac"
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which("javac")


def _java_runs() -> bool:
    exe = _java()
    if exe is None:
        return False
    try:
        proc = subprocess.run([exe, "-version"], capture_output=True,
                              timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return False
    return proc.returncode == 0


def _have_toolchain() -> bool:
    return (bool(_javac()) and _java_runs()
            and COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir())


def needs_toolchain(test: unittest.TestCase) -> None:
    if not _have_toolchain():
        test.skipTest("w192 legs need java/javac and built classes")


def _run(argv: list[str], cwd: Path, timeout_s: int) -> tuple[int, str, str]:
    try:
        proc = subprocess.run([str(a) for a in argv], cwd=str(cwd),
                              capture_output=True, text=True,
                              timeout=timeout_s)
    except (OSError, subprocess.TimeoutExpired):
        return 999, "", "TIMEOUT"
    return proc.returncode, proc.stdout, proc.stderr


class _Probe:
    """Compile-once live probe over the built compiler+RTS classes."""

    _classes: Path | None = None
    _tmp: tempfile.TemporaryDirectory[str] | None = None

    @classmethod
    def classes(cls, test: unittest.TestCase) -> Path:
        needs_toolchain(test)
        if _Probe._classes is not None:
            return _Probe._classes
        tmp = tempfile.TemporaryDirectory(prefix="w192-compact-region-")
        _Probe._tmp = tmp
        root = Path(tmp.name)
        src = root / "src" / "ghcjvm" / "compiler" / "W192CompactRegionProbe.java"
        src.parent.mkdir(parents=True)
        src.write_text(PROBE_JAVA, encoding="utf-8")
        out = root / "classes"
        out.mkdir()
        cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)])
        # NOTE: -nowarn only; the repo build itself carries -Xlint:all -Werror.
        rc, _, err = _run([str(_javac()), "-nowarn", "-cp", cp,
                           "-d", str(out), str(src)], REPO, 300)
        test.assertEqual(rc, 0, "probe compile failed: %s" % err[-2000:])
        _Probe._classes = out
        return out

    @classmethod
    def run(cls, test: unittest.TestCase, *argv: str,
            timeout_s: int = 300) -> tuple[int, str, str]:
        classes = cls.classes(test)
        cp = os.pathsep.join([str(classes), str(COMPILER_CLASSES),
                              str(RTS_CLASSES)])
        return _run([str(_java()), "-Xmx1g", "-cp", cp,
                     "ghcjvm.compiler.W192CompactRegionProbe", *argv],
                    REPO, timeout_s)

    @classmethod
    def kv(cls, test: unittest.TestCase, *argv: str,
           timeout_s: int = 300) -> dict[str, str]:
        rc, out, err = cls.run(test, *argv, timeout_s=timeout_s)
        test.assertEqual(rc, 0, "probe %r failed: %s" % (argv, err[-2000:]))
        got: dict[str, str] = {}
        # One `key=value` line per probe leg; the trailing `msg=`
        # diagnostic may contain spaces, so it is split off first.
        for line in out.splitlines():
            line = line.strip()
            if not line or "=" not in line:
                continue
            if "msg=" in line:
                head, _, msg = line.partition(" msg=")
                got["msg"] = msg.strip()
                line = head
            for tok in line.split():
                if "=" in tok:
                    key, _, value = tok.partition("=")
                    got.setdefault(key.strip(), value.strip())
        return got


class W192CompactRegionSourceTest(unittest.TestCase):
    """Regression: every added fail-closed guard literal is pinned."""

    def _text(self, path: Path) -> str:
        self.assertTrue(path.is_file(), "owned path missing: %s" % path)
        return path.read_text(encoding="utf-8")

    def test_regression_checked_null_guards_present(self) -> None:
        text = self._text(FAMILY)
        for literal in ("slots == null ? -1 : slots.length",
                        "saw (\"",
                        "saw/want",
                        "null side saws -1"):
            self.assertIn(literal, text)

    def test_regression_handler_null_guards_present(self) -> None:
        text = self._text(FAMILY)
        for literal in ("requireOpArgs(op, name,",
                        "if (op == null || op.args() == null)",
                        "Arg arg = args.get(i)",
                        "if (arg == null)",
                        "Arg sizeArg = args.get(0)",
                        "if (sizeArg == null)"):
            self.assertIn(literal, text)

    def test_regression_no_raw_arity_reads_remain(self) -> None:
        text = self._text(FAMILY)
        # Every handler entry point routes through requireOpArgs; the only
        # remaining op.args() reads are the guard itself.
        self.assertNotIn("List<Arg> args = op.args()", text)

    def test_regression_rts_refusal_contracts_present(self) -> None:
        for path, literals in (
                (REGION_OPS, ("requireRegion", "refuseZeroBlock", "non-CompactRegion")),
                (GRAPH_OPS, ("faultNullRegion", "faultUnknownFlags", "MAX_TOTAL_STEPS")),
                (BLOCK_OPS, ("requireFiber", "faultAllocateZero", "heap overflow"))):
            text = self._text(path)
            for literal in literals:
                self.assertIn(literal, text)


class W192CompactRegionRegressionTest(unittest.TestCase):
    """Failing-first legs: every null leg threw raw NPE pre-fix."""

    def test_regression_null_slot_arrays_refuse(self) -> None:
        for name in ("compactNew#", "compactResize#", "compactSize#"):
            kv = _Probe.kv(self, "e-null-slots", name)
            self.assertEqual(kv.get("ex"),
                             "java.lang.IllegalArgumentException", name)
            self.assertIn("saw (-1,-1)", kv.get("msg", ""), name)
            self.assertIn(name, kv.get("msg", ""), name)

    def test_regression_short_and_long_slots_still_refuse(self) -> None:
        kv = _Probe.kv(self, "e-short-slots")
        self.assertEqual(kv.get("ex"),
                         "java.lang.IllegalArgumentException", kv)
        self.assertIn("saw (0,1)", kv.get("msg", ""), kv)
        kv = _Probe.kv(self, "e-long-results")
        self.assertEqual(kv.get("ex"),
                         "java.lang.IllegalArgumentException", kv)
        self.assertIn("want (2,0)", kv.get("msg", ""), kv)

    def test_regression_null_op_refuses(self) -> None:
        expectations = {
            "compactContains#": "Compact#, value, and State# arguments",
            "compactAdd#": "Compact#, root, and State# arguments",
            "compactGetFirstBlock#": "Compact# and State# arguments",
            "compactAllocateBlock#": "size, previous, and State# arguments",
        }
        for name, expectation in expectations.items():
            kv = _Probe.kv(self, "h-null-op", name)
            self.assertEqual(kv.get("ex"),
                             "ghcjvm.compiler.Codegen$Failure", name)
            self.assertIn(expectation, kv.get("msg", ""), name)

    def test_regression_null_args_refuse(self) -> None:
        kv = _Probe.kv(self, "h-null-args")
        self.assertEqual(kv.get("ex"),
                         "ghcjvm.compiler.Codegen$Failure", kv)
        self.assertIn("expects Compact#, root, and State# arguments",
                      kv.get("msg", ""), kv)

    def test_regression_null_element_refuses(self) -> None:
        kv = _Probe.kv(self, "h-null-element")
        self.assertEqual(kv.get("ex"),
                         "ghcjvm.compiler.Codegen$Failure", kv)
        self.assertIn("compactAdd# root expects a reference local",
                      kv.get("msg", ""), kv)

    def test_regression_null_size_refuses(self) -> None:
        kv = _Probe.kv(self, "h-alloc-null-size")
        self.assertEqual(kv.get("ex"),
                         "ghcjvm.compiler.Codegen$Failure", kv)
        self.assertIn("a Word# size", kv.get("msg", ""), kv)


class W192CompactRegionPositiveTest(unittest.TestCase):
    """Positive (+) legs: valid compact shapes keep working exactly."""

    def test_positive_region_new_resize_chain(self) -> None:
        kv = _Probe.kv(self, "r-new0")
        self.assertEqual(kv.get("bytes"), "4096", kv)

    def test_positive_region_sizes(self) -> None:
        kv = _Probe.kv(self, "r-resize-chain")
        self.assertEqual(kv.get("bytes"), "12288", kv)
        kv = _Probe.kv(self, "r-clamp")
        self.assertEqual(kv.get("bytes"), "1032192", kv)
        kv = _Probe.kv(self, "r-wrap")
        self.assertEqual(kv.get("bytes"), "4096", kv)

    def test_positive_sharing_copy_keeps_shape(self) -> None:
        kv = _Probe.kv(self, "g-sharing-copy")
        self.assertEqual(kv.get("st"), "RETURN", kv)
        self.assertEqual(kv.get("fresh"), "true", kv)
        self.assertEqual(kv.get("owned"), "true", kv)
        self.assertEqual(kv.get("canonical"), "true", kv)

    def test_positive_sharing_dedups_identity(self) -> None:
        kv = _Probe.kv(self, "g-sharing-dedups")
        self.assertEqual(kv.get("st"), "RETURN", kv)
        self.assertEqual(kv.get("same"), "true", kv)

    def test_positive_static_scalar_elides(self) -> None:
        kv = _Probe.kv(self, "g-elision")
        self.assertEqual(kv.get("st"), "RETURN", kv)
        self.assertEqual(kv.get("same"), "true", kv)
        self.assertEqual(kv.get("unowned"), "true", kv)
        self.assertEqual(kv.get("uncharged"), "true", kv)

    def test_positive_sharing_cycle_terminates(self) -> None:
        kv = _Probe.kv(self, "g-sharing-self-cycle")
        self.assertEqual(kv.get("st"), "RETURN", kv)
        self.assertEqual(kv.get("fresh"), "true", kv)
        self.assertEqual(kv.get("resolves"), "true", kv)
        self.assertEqual(kv.get("owned"), "true", kv)

    def test_positive_membership_roundtrip(self) -> None:
        kv = _Probe.kv(self, "g-regionof")
        self.assertEqual(kv.get("member"), "true", kv)
        self.assertEqual(kv.get("original"), "true", kv)
        self.assertEqual(kv.get("nullroot"), "true", kv)
        self.assertEqual(kv.get("foreign"), "true", kv)

    def test_positive_block_allocation_and_bits(self) -> None:
        kv = _Probe.kv(self, "b-alloc-ok")
        self.assertEqual(kv.get("st"), "RETURN", kv)
        self.assertEqual(kv.get("handle"), "true", kv)
        kv = _Probe.kv(self, "b-contains")
        self.assertEqual(kv.get("hit"), "1", kv)
        self.assertEqual(kv.get("miss"), "0", kv)
        self.assertEqual(kv.get("anyhit"), "1", kv)
        self.assertEqual(kv.get("anymiss"), "0", kv)

    def test_positive_family_surface_unchanged(self) -> None:
        kv = _Probe.kv(self, "e-family-surface")
        self.assertEqual(kv.get("identity"), "compactregion", kv)
        self.assertEqual(kv.get("emitters"), "11", kv)
        self.assertEqual(kv.get("handlers"), "8", kv)
        self.assertEqual(kv.get("ownset"), "true", kv)

    def test_positive_valid_shapes_still_admit(self) -> None:
        kv = _Probe.kv(self, "h-arity-short")
        # The short-arity leg must still refuse (control): admission is
        # proven by the const-size leg below reaching emission.
        self.assertEqual(kv.get("ex"),
                         "ghcjvm.compiler.Codegen$Failure", kv)
        kv = _Probe.kv(self, "h-alloc-const-admits")
        self.assertEqual(kv.get("admitted"), "true", kv)


class W192CompactRegionNegativeTest(unittest.TestCase):
    """Negative (-) legs: corrupt and out-of-contract inputs refuse closed."""

    def test_negative_null_regions_refuse(self) -> None:
        kv = _Probe.kv(self, "r-null-resize")
        self.assertEqual(kv.get("ex"),
                         "java.lang.IllegalStateException", kv)
        self.assertIn("non-CompactRegion", kv.get("msg", ""), kv)
        kv = _Probe.kv(self, "r-null-size")
        self.assertEqual(kv.get("ex"),
                         "java.lang.IllegalStateException", kv)
        for which in ("contains", "first", "add"):
            kv = _Probe.kv(self, "b-null-region", which)
            self.assertEqual(kv.get("st"), "FAULT", which)
            self.assertIn("non-CompactRegion", kv.get("msg", ""), which)

    def test_negative_null_fibers_throw(self) -> None:
        kv = _Probe.kv(self, "g-null-fiber")
        self.assertEqual(kv.get("ex"),
                         "java.lang.NullPointerException", kv)
        kv = _Probe.kv(self, "b-null-fiber")
        self.assertEqual(kv.get("ex"),
                         "java.lang.NullPointerException", kv)

    def test_negative_zero_block_sizes_refuse(self) -> None:
        kv = _Probe.kv(self, "r-zero-new")
        self.assertEqual(kv.get("ex"),
                         "java.lang.IllegalStateException", kv)
        self.assertIn("zero-block", kv.get("msg", ""), kv)
        kv = _Probe.kv(self, "r-zero-resize")
        self.assertEqual(kv.get("ex"),
                         "java.lang.IllegalStateException", kv)
        self.assertIn("zero-block", kv.get("msg", ""), kv)
        kv = _Probe.kv(self, "b-alloc-zero")
        self.assertEqual(kv.get("st"), "FAULT", kv)
        self.assertIn("zero-block", kv.get("msg", ""), kv)
        kv = _Probe.kv(self, "b-alloc-neg")
        self.assertEqual(kv.get("st"), "FAULT", kv)
        self.assertIn("zero-block", kv.get("msg", ""), kv)

    def test_negative_oversize_allocation_faults(self) -> None:
        kv = _Probe.kv(self, "b-alloc-huge")
        self.assertEqual(kv.get("ex"),
                         "java.lang.OutOfMemoryError", kv)
        self.assertIn("heap overflow", kv.get("msg", ""), kv)

    def test_negative_bad_roots_refuse(self) -> None:
        kv = _Probe.kv(self, "g-null-region")
        self.assertEqual(kv.get("st"), "FAULT", kv)
        self.assertIn("null region", kv.get("msg", ""), kv)
        kv = _Probe.kv(self, "g-foreign-region")
        self.assertEqual(kv.get("st"), "FAULT", kv)
        self.assertIn("non-CompactRegion", kv.get("msg", ""), kv)
        kv = _Probe.kv(self, "g-bad-flags")
        self.assertEqual(kv.get("st"), "FAULT", kv)
        self.assertIn("unknown flag", kv.get("msg", ""), kv)
        kv = _Probe.kv(self, "g-null-root")
        self.assertEqual(kv.get("st"), "FAULT", kv)
        self.assertIn("non-constructor", kv.get("msg", ""), kv)
        kv = _Probe.kv(self, "g-thunk-root")
        self.assertEqual(kv.get("st"), "FAULT", kv)
        self.assertIn("unevaluated thunk", kv.get("msg", ""), kv)
        kv = _Probe.kv(self, "g-legacy-root")
        self.assertEqual(kv.get("st"), "FAULT", kv)

    def test_negative_cycle_without_sharing_diverges_bounded(self) -> None:
        kv = _Probe.kv(self, "g-nosharing-diverges", timeout_s=300)
        self.assertEqual(kv.get("st"), "FAULT", kv)
        self.assertIn("diverged", kv.get("msg", ""), kv)
        self.assertEqual(kv.get("noloop"), "true", kv)
        self.assertEqual(kv.get("rolledback"), "true", kv)

    def test_negative_nonpositive_quantum_refuses(self) -> None:
        kv = _Probe.kv(self, "g-advance-nonpositive")
        self.assertEqual(kv.get("zero"),
                         "java.lang.IllegalArgumentException", kv)
        self.assertEqual(kv.get("neg"),
                         "java.lang.IllegalArgumentException", kv)
        self.assertEqual(kv.get("quantum"), "1024", kv)
        self.assertEqual(kv.get("maxsteps"), "262144", kv)

    def test_negative_unknown_handle_and_charged_export_refuse(self) -> None:
        kv = _Probe.kv(self, "b-next-unknown")
        self.assertEqual(kv.get("st"), "FAULT", kv)
        self.assertIn("unknown compact-block token", kv.get("msg", ""), kv)
        kv = _Probe.kv(self, "b-first-charged")
        self.assertEqual(kv.get("st"), "FAULT", kv)
        self.assertIn("copied graph", kv.get("msg", ""), kv)
        kv = _Probe.kv(self, "b-fixup-null")
        self.assertEqual(kv.get("st"), "FAULT", kv)
        self.assertIn("first block", kv.get("msg", ""), kv)


class W192CompactRegionLiveChecksTest(unittest.TestCase):
    """Existing Java checks stay green: no valid-input behavior changed."""

    def _check(self, main: str, *cp: Path, timeout_s: int = 300) -> None:
        needs_toolchain(self)
        for entry in cp:
            self.assertTrue(entry.is_dir(), "built classes missing: %s" % entry)
        rc, out, err = _run(
            [str(_java()), "-Xmx1g", "-Xverify:all", "-cp",
             os.pathsep.join([str(c) for c in cp]), main],
            REPO, timeout_s)
        tail = (out + err)[-2000:]
        self.assertEqual(rc, 0, "%s failed: %s" % (main, tail))
        self.assertTrue("ok " in out or "checks passed" in out,
                        "%s printed no checks: %s" % (main, tail))

    def test_live_compact_graph_check_green(self) -> None:
        self._check("ghcjvm.rts.CompactGraphCheck",
                    RTS_CLASSES, RTS_TEST_CLASSES)

    def test_live_compact_block_check_green(self) -> None:
        self._check("ghcjvm.rts.CompactBlockCheck",
                    RTS_CLASSES, RTS_TEST_CLASSES)

    def test_live_compact_region_family_check_green(self) -> None:
        self._check("ghcjvm.compiler.CompactRegionFamilyCheck",
                    COMPILER_CLASSES, RTS_CLASSES, COMPILER_TEST_CLASSES)

    def test_live_compact_block_emit_check_green(self) -> None:
        self._check("ghcjvm.compiler.CompactBlockEmitCheck",
                    COMPILER_CLASSES, RTS_CLASSES, COMPILER_TEST_CLASSES)


if __name__ == "__main__":
    unittest.main()

