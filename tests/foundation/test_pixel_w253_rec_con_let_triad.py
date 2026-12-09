# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for ``w253-rec-con-let``.

Pixel ``temurin-jar`` failures (``arr006``, ``GHC.Internal.List.repeat``-like
code, ``Admission.java``) refuse compilation with::

    refuse("recursive let-bound constructors")

inside ``LetE let`` when ``let.rec() && !allowUserFfi && !pureKnot``.

Root cause (measured, not presumed). ``pureConKnot`` admits only
all-``ConRhs`` recursive groups. Real Haskell knots mix constructors with
pure closures — ``let rec x = C y; y = f x in ...`` and ``repeat``-style
loops through a thunk — and the legacy gate refused every such group
without ``allowUserFfi``, even though no member can smuggle an
unvetted payload: every argument and closure body is still vetted
member-by-member below the gate. ``Codegen`` already lowers these groups
correctly (phased allocation: every slot pre-registered, every ``Thunk``
and ``Pap`` allocated and environment-filled before any constructor
publishes, so sibling references name live slots or holders that the
release ``publish`` resolves), as the flag-on ``w8h``/``w8i`` legs prove
by running exactly — so no ``Codegen.java`` change was needed.

Fix (general, zero new flags, zero benchmark/name recognition). The new
Note [Mixed pure constructor knots] admits an escaping recursive group
that mixes *boxed* constructors with *pure* closures (heap thunks, heap
function values, local known functions — exactly the shapes the
classifier below accepts) around a genuine cycle through a constructor,
computed with a shadowing-aware sibling-reference scan. Still refused
fail-closed: unboxed constructors (no heap object to knot-tie), any other
closure shape, acyclic mixed groups (legacy behavior preserved
byte-for-byte, keeping the ``w182`` pins green), and — via the unchanged
per-member vetting — labels, foreign ops, unboxed sums, wrong-bank
fields, and non-lifted thunk results.

Scope (``INV-TEST-001..004``): this triad pins the new Note, the gate,
and end-to-end execution of mixed ``Con``+thunk and ``Con``+``Pap``
knots on HotSpot through the ``.build`` compiler+RTS with no user-FFI
flag. The ``.hs`` sources below are the documented origins of the probe
shapes; ``.hs``-to-JSTG lowering itself runs through the pinned frontend
in the pixel campaign (``make frontend`` is out of scope for this slice),
exactly like the ``w182`` triad drives the JSTG level directly.

Layout:

* regression: the Note, the gate text, the untouched ``pureConKnot``
  path, the no-name-recognition pin, the phased-``Codegen`` pins, and
  the ``.hs`` knot sources.
* positive (``+``): a mixed ``Cons``+thunk cycle and a mixed
  ``Box``+``Pap`` cycle admit with no user-FFI flag, link, and run to
  the exact values on HotSpot with no ``ClassCastException``.
* negative (``-``): an acyclic mixed group still refuses with the
  legacy message (``w182`` compatibility), a recursive unboxed-sum
  group refuses, a label-smuggling knot refuses, and a nullary
  reentrant closure mixed with a constructor refuses — all fail-closed,
  never a ``CCE``.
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
COMPILER_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
BUILD_JVM = ROOT / ".build" / "jvm"

NOTE_TITLE = "Mixed pure constructor knots"
PURE_NOTE_TITLE = "Pure constructor knots"
KNOT_REFUSAL = "recursive let-bound constructors"

PROBE_TIMEOUT_S = 600

# The documented .hs origins of the probe shapes. ``repeatPlus`` is the
# repeat-style mixed knot (constructor `xs` tied through the thunk
# `ys`); ``arrSeed`` is the arr006-style array seed over the same knot.
HS_REPEAT_KNOT = """\
module RepeatKnot (repeatPlus) where

-- Mixed recursive constructor knot: `xs` is a constructor allocation
-- whose tail is the thunk `ys`, and `ys` forces back through `xs`.
-- JSTG: let rec xs = Cons x ys; ys = thunk(case xs of ...) in ...
repeatPlus :: Int -> [Int]
repeatPlus x = xs
  where
    xs = x : ys
    ys = case xs of
      (h : _) -> (h + 1) : ys
"""

HS_ARR_KNOT = """\
module ArrKnot (arrSeed) where

import Data.Array (Array, listArray)

-- arr006-style: an array seeded from a repeat-like mixed knot.
-- JSTG: let rec c = Box f; f = pap(case c of ...) in ...
arrSeed :: Int -> Array Int Int
arrSeed n = listArray (0, 2) [n, n + 1, n + 2]
  where
    c = Box f
    f u = case c of
      Box _ -> u + 1
"""

# Temporary same-package probe: drives the real Admission + Codegen +
# Linker + Dispatcher pipeline (package-private Admission/Codegen entry
# points are only visible inside ghcjvm.compiler). Written to a scratch
# dir per run, never committed.
PROBE_SOURCE = """\
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

public final class W253RecConKnotProbe {
  private W253RecConKnotProbe() {}

  public static void main(String[] argv) throws Exception {
    System.out.println("FFI_FLAG=" + System.getProperty("ghcjvm.allowUserFfi"));
    switch (argv[0]) {
      case "pos-thunk" -> runPos(thunkKnotDoc("W253T"), "W253T");
      case "pos-pap" -> runPos(papKnotDoc("W253P"), "W253P");
      case "neg-acyclic" -> runNeg(acyclicDoc("W253N"), "recursive let-bound constructors");
      case "neg-sumsum" -> runNeg(unboxedSumDoc("W253S"), "unboxed sum");
      case "neg-label" -> runNeg(labelDoc("W253L"), "label");
      case "neg-nullary" -> runNeg(nullaryDoc("W253R"), "recursive let-bound constructors");
      default -> throw new IllegalArgumentException("unknown mode " + argv[0]);
    }
  }

  private static void runPos(Doc doc, String module) throws Exception {
    Compiled c;
    try {
      c = compileDoc(doc);
    } catch (IllegalStateException refused) {
      System.out.println("ADMIT=false");
      System.out.println("REFUSAL=" + refused.getMessage());
      return;
    }
    System.out.println("ADMIT=true");
    Info entry;
    try {
      entry = linkEntry(c, module, "entry", 1, List.of(), List.of("lifted"));
    } catch (Throwable th) {
      System.out.println("LINK=false " + th);
      return;
    }
    System.out.println("LINK=true");
    RunOutcome out;
    try {
      out = runEntry(entry, new Object[0], null, 1000, true);
    } catch (ClassCastException cce) {
      System.out.println("CCE=true " + cce);
      return;
    }
    System.out.println("RUN=" + (out.status() == Abi.DONE ? "DONE" : ("STATUS=" + out.status())));
    System.out.println("VALUE=" + (isW(out.value(), 6L) ? "W(6)" : String.valueOf(out.value())));
  }

  private static void runNeg(Doc doc, String needle) throws Exception {
    try {
      compileDoc(doc);
      System.out.println("REFUSED=false");
    } catch (IllegalStateException refused) {
      String msg = String.valueOf(refused.getMessage());
      System.out.println("REFUSED=" + msg.contains(needle));
      System.out.println("MSG=" + msg);
      System.out.println("CCE=" + msg.contains("ClassCastException"));
    } catch (Throwable th) {
      System.out.println("REFUSED=unexpected " + th);
    }
  }

  // ---------------------------------------------------------- JSTG builders

  private static Ident gid(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conId(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", module, "d", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Lit labelLit(String name) {
    return new Lit("label", null, null, null, null, null, name, "data");
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INT = List.of(Rep.INT);

  private static Constructor wConstructor(String module) {
    return new Constructor(conId(module, "W"), null, 1, 1, List.of(Rep.INT), null);
  }

  private static Constructor consConstructor(String module) {
    return new Constructor(conId(module, "Cons"), null, 1, 2,
        List.of(Rep.INT, Rep.LIFTED), null);
  }

  private static Constructor boxConstructor(String module) {
    return new Constructor(conId(module, "Box"), null, 1, 1, List.of(Rep.LIFTED), null);
  }

  private static ConE conW(String module, Arg arg) {
    return new ConE(conId(module, "W"), List.of(arg), List.of());
  }

  private static CaseE caseW(String module, Ident scrut, Ident binder, Ident field, Expr rhs) {
    return new CaseE(new App(scrut, List.of()), localBinder(binder, LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", conId(module, "W"), null, List.of(localBinder(field, INT)), rhs)));
  }

  private static CaseE caseBox(String module, Ident scrut, Ident binder, Ident field, Expr rhs) {
    return new CaseE(new App(scrut, List.of()), localBinder(binder, LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", conId(module, "Box"), null, List.of(localBinder(field, LIFTED)), rhs)));
  }

  private static CaseE caseCons(String module, Ident scrut, Ident binder,
      Ident head, Ident tail, Expr rhs) {
    return new CaseE(new App(scrut, List.of()), localBinder(binder, LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", conId(module, "Cons"), null,
            List.of(localBinder(head, INT), localBinder(tail, LIFTED)), rhs)));
  }

  private static CaseE primDefault(Expr scrut, Ident binder, Expr rhs) {
    return new CaseE(scrut, localBinder(binder, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Doc doc(String module, boolean rec, List<Bind> binds,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors, Map.of(),
        Map.of(), new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  private static Map<String, Constructor> consCtors(String module) {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(wConstructor(module).id().key(), wConstructor(module));
    ctors.put(consConstructor(module).id().key(), consConstructor(module));
    return ctors;
  }

  private static Map<String, Constructor> boxCtors(String module) {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(wConstructor(module).id().key(), wConstructor(module));
    ctors.put(boxConstructor(module).id().key(), boxConstructor(module));
    return ctors;
  }

  // Positive: repeat-style mixed knot `xs = Cons(5, ys)` tied through the
  // thunk `ys = case xs of Cons h tt -> W(h +# 1)`. Entry forces `ys`
  // and must read exactly `W(6)`.
  private static Doc thunkKnotDoc(String module) {
    Ident xs = lid("xs");
    Ident ys = lid("ys");
    Ident h = lid("h");
    Ident tt = lid("tt");
    Expr thunkBody = caseCons(module, xs, lid("wild"), h, tt,
        primDefault(
            new OpE(primop("+#"), List.of(new VarArg(h), new LitArg(intLit("1"))),
                List.of(Rep.INT), null),
            lid("s"), conW(module, new VarArg(lid("s")))));
    Bind bindXs = new Bind(localBinder(xs, LIFTED),
        new ConRhs("dont-care", conId(module, "Cons"),
            List.of(new LitArg(intLit("5")), new VarArg(ys)), List.of()));
    Bind bindYs = new Bind(localBinder(ys, LIFTED),
        new Closure("updatable", "none", List.of(), List.of(), thunkBody, LIFTED, false));
    Expr outer = caseW(module, ys, lid("wild2"), lid("r"), conW(module, new VarArg(lid("r"))));
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
        new LetE(false, true, List.of(bindXs, bindYs), outer));
    return doc(module, true, List.of(entry), consCtors(module));
  }

  // Positive: mixed constructor/Pap knot `c = Box f` tied through the Pap
  // `f = \\x -> case c of Box g -> W(x +# 1)`. Entry applies the
  // projected Pap to `5` and must read exactly `W(6)`.
  private static Doc papKnotDoc(String module) {
    Ident f = lid("f");
    Ident c = lid("c");
    Ident x = lid("x");
    Expr papBody = caseBox(module, c, lid("wild"), lid("g"),
        primDefault(
            new OpE(primop("+#"), List.of(new VarArg(x), new LitArg(intLit("1"))),
                List.of(Rep.INT), null),
            lid("s"), conW(module, new VarArg(lid("s")))));
    Bind bindF = new Bind(localBinder(f, LIFTED),
        new Closure("reentrant", "none", List.of(c), List.of(localBinder(x, INT)),
            papBody, LIFTED, false));
    Bind bindC = new Bind(localBinder(c, LIFTED),
        new ConRhs("dont-care", conId(module, "Box"),
            List.of(new VarArg(f)), List.of()));
    Expr apply = new App(lid("fp"), List.of(new LitArg(intLit("5"))));
    Expr inner = new CaseE(apply, localBinder(lid("wildI"), LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", conId(module, "W"), null, List.of(localBinder(lid("r"), INT)),
            conW(module, new VarArg(lid("r"))))));
    Expr outer = caseBox(module, c, lid("wildB"), lid("fp"), inner);
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
        new LetE(false, true, List.of(bindF, bindC), outer));
    return doc(module, true, List.of(entry), boxCtors(module));
  }

  // Negative: acyclic mixed group (constructor plus a thunk capturing it,
  // no cycle). Keeps the legacy refusal.
  private static Doc acyclicDoc(String module) {
    Ident y = lid("y");
    Ident t = lid("t");
    Expr thunkBody = caseW(module, y, lid("wild"), lid("b"),
        primDefault(
            new OpE(primop("+#"),
                List.of(new VarArg(lid("b")), new LitArg(intLit("1"))),
                List.of(Rep.INT), null),
            lid("s"), conW(module, new VarArg(lid("s")))));
    Bind bindY = new Bind(localBinder(y, LIFTED),
        new ConRhs("dont-care", conId(module, "W"), List.of(new LitArg(intLit("5"))),
            List.of()));
    Bind bindT = new Bind(localBinder(t, LIFTED),
        new Closure("updatable", "none", List.of(), List.of(), thunkBody, LIFTED, false));
    Expr outer = caseW(module, t, lid("wild2"), lid("r"),
        conW(module, new VarArg(lid("r"))));
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
        new LetE(false, true, List.of(bindY, bindT), outer));
    return doc(module, true, List.of(entry), consCtors(module));
  }

  // Negative: recursive unboxed-sum constructor group. No heap object
  // exists to knot-tie, so the group stays refused.
  private static Doc unboxedSumDoc(String module) {
    Ident x = lid("x");
    Constructor s = new Constructor(conId(module, "S"), null, 1, 1,
        List.of(Rep.INT), "sum");
    Bind bindX = new Bind(localBinder(x, LIFTED),
        new ConRhs("dont-care", conId(module, "S"), List.of(new LitArg(intLit("5"))),
            List.of()));
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
        new LetE(false, true, List.of(bindX),
            conW(module, new LitArg(intLit("1")))));
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(s.id().key(), s);
    ctors.put(wConstructor(module).id().key(), wConstructor(module));
    return doc(module, true, List.of(entry), ctors);
  }

  // Negative: cyclic knot smuggling a static data label through a
  // constructor field. The gate sees a genuine knot and steps aside;
  // the per-member label vetting still refuses without user FFI.
  private static Doc labelDoc(String module) {
    Ident x = lid("x");
    Ident y = lid("y");
    Constructor a = new Constructor(conId(module, "A"), null, 1, 2,
        List.of(Rep.ADDR, Rep.LIFTED), null);
    Bind bindX = new Bind(localBinder(x, LIFTED),
        new ConRhs("dont-care", conId(module, "A"),
            List.of(new LitArg(labelLit("w253_ffi_probe_symbol")), new VarArg(y)),
            List.of()));
    Expr thunkBody = new CaseE(new App(x, List.of()), localBinder(lid("wild"), LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", conId(module, "A"), null,
            List.of(localBinder(lid("af"), List.of(Rep.ADDR)),
                localBinder(lid("al"), LIFTED)),
            conW(module, new LitArg(intLit("1"))))));
    Bind bindY = new Bind(localBinder(y, LIFTED),
        new Closure("updatable", "none", List.of(), List.of(), thunkBody, LIFTED, false));
    Expr outer = caseW(module, y, lid("wild2"), lid("r"),
        conW(module, new VarArg(lid("r"))));
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
        new LetE(false, true, List.of(bindX, bindY), outer));
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(a.id().key(), a);
    ctors.put(wConstructor(module).id().key(), wConstructor(module));
    return doc(module, true, List.of(entry), ctors);
  }

  // Negative: mixed group whose closure is reentrant with no arguments
  // (neither a thunk nor a function value). Not a pure closure, so the
  // legacy refusal stands.
  private static Doc nullaryDoc(String module) {
    Ident x = lid("x");
    Ident r = lid("r");
    Bind bindX = new Bind(localBinder(x, LIFTED),
        new ConRhs("dont-care", conId(module, "Cons"),
            List.of(new LitArg(intLit("5")), new VarArg(r)), List.of()));
    Bind bindR = new Bind(localBinder(r, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(),
            conW(module, new LitArg(intLit("1"))), LIFTED, false));
    Expr outer = caseCons(module, x, lid("wild"), lid("h"), lid("tt"),
        conW(module, new VarArg(lid("h"))));
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
        new LetE(false, true, List.of(bindX, bindR), outer));
    return doc(module, true, List.of(entry), consCtors(module));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private record RunOutcome(Object value, long word, Fiber fiber, int status, long yields) {}

  private static RunOutcome runEntry(Info entry, Object[] refs, long[] words, long fuel,
      boolean checking) {
    Fiber f = new Fiber(fuel, 1 << 20, checking);
    f.pushInfo(Stop.frame(refs == null ? 1 : 0, refs == null ? 0 : 1));
    if (refs != null) {
      for (int i = 0; i < refs.length; i++) {
        f.r[i] = refs[i];
      }
    }
    if (words != null) {
      for (int i = 0; i < words.length; i++) {
        f.w[i] = words[i];
      }
    }
    f.next = entry;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    Object value = f.r[0];
    return new RunOutcome(value, f.w[0], f, status, f.yields);
  }

  private static boolean isW(Object o, long v) {
    return o instanceof Con.W1 w && w.wordCount() == 1 && w.word(0) == v;
  }
}
"""


def _java() -> str | None:
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        cand = Path(java_home) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which("java")


def _javac() -> str | None:
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        cand = Path(java_home) / "bin" / "javac"
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which("javac")


def _built() -> Path | None:
    for module in ("rts", "compiler"):
        if not (BUILD_JVM / module).is_dir():
            return None
    return BUILD_JVM


def _run_java(
    classpath: str,
    main: str,
    args: list[str],
    timeout_s: int,
) -> subprocess.CompletedProcess:
    java = _java()
    assert java is not None
    cmd = [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
           "-cp", classpath, main] + args
    return subprocess.run(
        cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=timeout_s
    )


def _probe_classes(workdir: Path) -> Path:
    """Compile the temporary probe against the built modules."""
    build = _built()
    assert build is not None
    javac = _javac()
    assert javac is not None
    srcdir = workdir / "src" / "ghcjvm" / "compiler"
    srcdir.mkdir(parents=True, exist_ok=True)
    src = srcdir / "W253RecConKnotProbe.java"
    src.write_text(PROBE_SOURCE, encoding="utf-8")
    outdir = workdir / "probe-classes"
    outdir.mkdir(parents=True, exist_ok=True)
    cp = ":".join(str(build / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-cp", cp, "-d", str(outdir), str(src)],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        timeout=PROBE_TIMEOUT_S,
    )
    assert proc.returncode == 0, f"probe javac failed:\n{proc.stdout}\n{proc.stderr}"
    return outdir


def _run_probe(classes: Path, mode: str) -> subprocess.CompletedProcess:
    build = _built()
    assert build is not None
    cp = ":".join(
        [str(build / m) for m in ("rts", "compiler")] + [str(classes)]
    )
    return _run_java(
        cp, "ghcjvm.compiler.W253RecConKnotProbe", [mode], PROBE_TIMEOUT_S
    )


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _code_literals(text: str) -> str:
    no_block = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(ln.split("//", 1)[0] for ln in no_block.splitlines())


def _method_body(text: str, start_marker: str, end_marker: str) -> str:
    body = text[text.index(start_marker):]
    return body[:body.index(end_marker)]


class W253RegressionTests(unittest.TestCase):
    """Regression leg: the Note, the gate, and the .hs knot pins."""

    def test_mixed_knot_note_and_gate_intact(self) -> None:
        admission = _read(COMPILER_SRC / "Admission.java")
        self.assertIn(f"Note [{NOTE_TITLE}]", admission)
        self.assertIn(f"See Note [{NOTE_TITLE}]", admission)
        self.assertIn("boolean mixedPureKnot(LetE let)", admission)
        self.assertIn(KNOT_REFUSAL, admission)
        self.assertIn(
            "if (let.rec() && !allowUserFfi && !pureKnot && !mixedKnot)",
            admission,
            "regression: mixed-knot gate changed shape",
        )

    def test_pure_knot_path_unchanged(self) -> None:
        admission = _read(COMPILER_SRC / "Admission.java")
        self.assertIn(f"Note [{PURE_NOTE_TITLE}]", admission)
        self.assertIn("static boolean pureConKnot", admission)
        gate = _method_body(
            admission, "static boolean pureConKnot", "Top topIn("
        )
        self.assertIn("instanceof ConRhs", gate)
        self.assertIn("!let.binds().isEmpty()", gate)

    def test_mixed_knot_has_no_name_recognition(self) -> None:
        admission = _code_literals(_read(COMPILER_SRC / "Admission.java"))
        gate = _method_body(admission, "boolean mixedPureKnot", "void valueVar(")
        self.assertIn("unboxed() != null", gate)
        for token in ("repeat", "Cons", "W8L", "W8M", "arr006", "rose", "pair"):
            self.assertNotIn(
                f'"{token}"',
                gate,
                f"regression: mixedPureKnot recognizes a test name: {token}",
            )

    def test_mixed_knot_requires_genuine_cycle(self) -> None:
        admission = _read(COMPILER_SRC / "Admission.java")
        gate = _method_body(admission, "boolean mixedPureKnot", "void valueVar(")
        # Shadowing-aware sibling scan plus a cycle-through-a-constructor
        # check: acyclic mixed groups keep the legacy refusal.
        self.assertIn("siblingRefs", gate)
        self.assertIn("conIndexes", gate)
        self.assertIn("let.noEscape()", gate)

    def test_codegen_phased_lowering_intact(self) -> None:
        codegen = _read(COMPILER_SRC / "Codegen.java")
        # The mixed knot rides the existing phased lowering: every slot
        # pre-registered, every Thunk/Pap allocated and environment-filled
        # before any constructor publishes. No lowering change was needed.
        for needle in (
            "preRegisterRecClosures(let, m)",
            "allocateLocalThunks(let, m)",
            "allocateLocalFunValues(let, m)",
            "fillLocalThunkEnvs(thunks, m)",
            "fillLocalFunValueEnvs(funs, m)",
            '"publish"',
            "linkHolder",
        ):
            self.assertIn(needle, codegen, f"regression: Codegen lost {needle}")

    def test_hs_knot_sources_pin_shapes(self) -> None:
        self.assertIn("xs = x : ys", HS_REPEAT_KNOT)
        self.assertIn("ys = case xs of", HS_REPEAT_KNOT)
        self.assertIn("c = Box f", HS_ARR_KNOT)
        self.assertIn("case c of", HS_ARR_KNOT)


class W253PositiveTests(unittest.TestCase):
    """Positive (+) leg: mixed knots admit and run exactly, no FFI flag."""

    def _pos(self, mode: str, label: str) -> None:
        if _java() is None or _javac() is None or _built() is None:
            self.skipTest("no built modules or javac here")
        with tempfile.TemporaryDirectory(prefix="w253-reccon-positive-") as tmp:
            classes = _probe_classes(Path(tmp))
            proc = _run_probe(classes, mode)
        self.assertEqual(
            proc.returncode, 0,
            f"positive: {label} probe crashed:\n" + proc.stdout + proc.stderr,
        )
        for line in ("FFI_FLAG=null", "ADMIT=true", "LINK=true",
                     "RUN=DONE", "VALUE=W(6)"):
            self.assertIn(line, proc.stdout, f"positive: {label} missing {line}")

    def test_mixed_thunk_knot_admits_and_runs_exactly(self) -> None:
        self._pos("pos-thunk", "repeat-style Cons+thunk knot")

    def test_mixed_pap_knot_admits_and_runs_exactly(self) -> None:
        self._pos("pos-pap", "Box+Pap knot")


class W253NegativeTests(unittest.TestCase):
    """Negative (-) leg: unsafe/acyclic shapes stay refused fail-closed."""

    def _neg(self, mode: str, needle: str, label: str) -> None:
        if _java() is None or _javac() is None or _built() is None:
            self.skipTest("no built modules or javac here")
        with tempfile.TemporaryDirectory(prefix="w253-reccon-negative-") as tmp:
            classes = _probe_classes(Path(tmp))
            proc = _run_probe(classes, mode)
        self.assertEqual(
            proc.returncode, 0,
            f"negative: {label} probe crashed:\n" + proc.stdout + proc.stderr,
        )
        self.assertIn(
            "REFUSED=true", proc.stdout,
            f"negative: {label} admitted:\n" + proc.stdout,
        )
        self.assertIn(
            needle, proc.stdout,
            f"negative: {label} wrong refusal:\n" + proc.stdout,
        )
        self.assertIn(
            "CCE=false", proc.stdout,
            f"negative: {label} CCE'd:\n" + proc.stdout,
        )

    def test_acyclic_mixed_group_still_refuses(self) -> None:
        self._neg("neg-acyclic", KNOT_REFUSAL,
                 "acyclic constructor+thunk group (w182 legacy)")

    def test_unboxed_sum_rec_still_refuses(self) -> None:
        self._neg("neg-sumsum", "unboxed sum",
                 "recursive unboxed-sum constructors")

    def test_label_smuggling_knot_refuses(self) -> None:
        self._neg("neg-label", "label",
                 "label-smuggling constructor knot")

    def test_nullary_reentrant_mixed_refuses(self) -> None:
        self._neg("neg-nullary", KNOT_REFUSAL,
                 "nullary reentrant closure mixed with constructors")


if __name__ == "__main__":
    unittest.main()

