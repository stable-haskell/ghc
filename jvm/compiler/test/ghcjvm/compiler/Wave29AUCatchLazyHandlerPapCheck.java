// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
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
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Apply;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MVar;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.StackClone;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

/**
 * Wave 29AU check: lazy {@code Pap} elision for single-use local {@code
 * catch#} handlers.
 *
 * <p>Every other inline layer of {@code modifyMVar_} / {@code bracket_} /
 * {@code onException} is already active (see {@code
 * Wave29ATModifyMVarBracketSub2xCheck}); the one remaining per-level heap
 * object is the {@code catch#} handler {@code Pap}. This check pins the
 * replacement: an admitted local non-recursive {@code [REF, VOID]} closure
 * used exactly once as a {@code catch#} handler, capturing 0-2 reference
 * lanes, pushes a {@code COMPILED_LAZY_HANDLER} frame (packed mask+freeCount
 * word; captures plus the handler entry, no heap {@code Pap}) via one atomic
 * {@code reserve(1, 5)}.
 *
 * <p>Legs: (1) {@code Codegen} + {@link Loader} verification of compiled
 * JSTG programs — 0-, 1-, 2-capture shapes use {@code
 * pushCompiledLazy2WithPop} with zero {@code new ghcjvm/rts/Pap} in
 * bytecode, the 4-capture shape falls back cleanly to {@code
 * pushCompiledWithPop}; (2) end-to-end {@link Linker} + {@link Dispatcher}
 * runs (fast and checking fibers): normal return, sync raise + cleanup +
 * rethrow, handler raising a new exception, mask-inside-io dispatcher
 * materialization; (3) direct RTS legs: inline return pop, inline sync-raise
 * commit (above 0 and post-fast above -1) plus decline parity (checking,
 * retry, overflow, async, frames-above), cold dispatcher {@code unwind}
 * materialization on USER and STACK_OVERFLOW, STM_RETRY bypass with packed
 * mask restore, and {@link StackClone} agreement across 300+ lazy frames.
 */
public final class Wave29AUCatchLazyHandlerPapCheck {
  private Wave29AUCatchLazyHandlerPapCheck() {}

  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();
  private static final String UNIT = "u";
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> UNLIFTED = List.of(Rep.UNLIFTED);
  private static final List<Rep> INT = List.of(Rep.INT);

  private static final long FUEL = 1_000_000L;
  private static final int LIMIT = 1 << 20;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  // ------------------------------------------------------------ JSTG builders

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Ident tyconId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(Json.render(m), "tycon", unit, module, "t", name, null, -1);
  }

  private static Ident boxCon(String mod) {
    return conIdent(UNIT, mod, "Box");
  }

  private static Ident boxTy(String mod) {
    return tyconId(UNIT, mod, "BoxT");
  }

  private static Ident soloCon() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "MkSolo#");
  }

  private static Ident unitCon() {
    return conIdent("ghc-internal", "GHC.Internal.Prim", "(##)");
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder voidBinder(Ident id) {
    return new Binder(id, List.of(), false);
  }

  private static Bind fun(String mod, Ident id, List<Binder> formals, List<Rep> typeReps,
      Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  /**
   * Nested single-bind non-recursive lets (JSTG V6.5 admits exactly one bind
   * per non-recursive let).
   */
  private static Expr lets(List<Bind> bs, Expr body) {
    Expr cur = body;
    for (int i = bs.size() - 1; i >= 0; i--) {
      cur = new LetE(false, false, List.of(bs.get(i)), cur);
    }
    return cur;
  }

  private static Ident voidTok() {
    return gid("ghc-internal", "GHC.Internal.Prim", "void#");
  }

  private static Map<String, Constructor> ctors(String mod) {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Constructor box = new Constructor(boxCon(mod), boxTy(mod), 1, 1, List.of(Rep.INT), null);
    out.put(box.id().key(), box);
    Constructor solo = new Constructor(soloCon(), boxTy(mod), 1, 1, List.of(Rep.LIFTED), "tuple");
    out.put(solo.id().key(), solo);
    Constructor unit = new Constructor(unitCon(), boxTy(mod), 1, 0, List.of(), "tuple");
    out.put(unit.id().key(), unit);
    return out;
  }

  private static Map<String, TyConEntry> tycons(String mod) {
    Map<String, TyConEntry> out = new LinkedHashMap<>();
    out.put(boxTy(mod).key(), new TyConEntry(boxTy(mod), List.of(boxCon(mod)), List.of(1)));
    return out;
  }

  private static AltType multi1() {
    return new AltType("multi", 1, null, null);
  }

  private static AltType multi0() {
    return new AltType("multi", 0, null, null);
  }

  private static AltType algBox(String mod) {
    return new AltType("alg", 0, boxTy(mod), null);
  }

  private static AltType primInt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  /**
   * {@code catch#} over a normally-returning action with a local handler
   * capturing {@code n} LIFTED entry variables. The handler is dead on this
   * path; 0/1/2 captures must still elide the heap {@code Pap}, while 4
   * captures fall back to the materialized {@code Pap} push.
   */
  private static Bind buildH(String mod, String name, int n, int base) {
    List<Binder> formals = new ArrayList<>();
    List<Ident> caps = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      Ident c = lid(name + "_c" + i, base + i);
      caps.add(c);
      formals.add(localBinder(c, LIFTED));
    }
    Ident s = lid(name + "_s", base + 90);
    formals.add(voidBinder(s));
    Ident actB = lid(name + "_act", base + 91);
    Ident sa = lid(name + "_sa", base + 92);
    Ident hndB = lid(name + "_hnd", base + 93);
    Ident he = lid(name + "_e", base + 94);
    Ident hs = lid(name + "_sh", base + 95);
    Bind act = new Bind(localBinder(actB, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(sa)),
            new ConE(boxCon(mod), List.of(new LitArg(intLit("7"))), List.of()), LIFTED, false));
    // Handler result folds every capture (exact free list, no dead env slots).
    Expr hBody;
    if (n == 0) {
      hBody = new ConE(boxCon(mod), List.of(new LitArg(intLit("0"))), List.of());
    } else {
      hBody = new App(caps.get(0), List.of());
      for (int i = n - 1; i >= 1; i--) {
        Ident scr = lid(name + "_scr" + i, base + 60 + i);
        Ident fld = lid(name + "_fld" + i, base + 70 + i);
        hBody = new CaseE(new App(caps.get(i), List.of()), localBinder(scr, LIFTED),
            algBox(mod),
            List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(fld, INT)), hBody)));
      }
    }
    Bind hnd = new Bind(localBinder(hndB, LIFTED),
        new Closure("reentrant", "none", new ArrayList<>(caps),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hBody, LIFTED, false));
    Expr body = lets(List.of(act, hnd),
        new OpE(primop("catch#"),
            List.of(new VarArg(actB), new VarArg(hndB), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name), formals, LIFTED, body);
  }

  /** Shared {@code takeMVar#} then {@code putMVar#}-back core. */
  private static Expr takePutBody(String mod, Ident mv, Ident sTok, String name, int base) {
    Ident v = lid(name + "_v", base);
    Ident d0 = lid(name + "_d0", base + 1);
    Ident d1 = lid(name + "_d1", base + 2);
    Expr putStep = new CaseE(
        new OpE(primop("putMVar#"),
            List.of(new VarArg(mv), new VarArg(v), new VarArg(voidTok())), List.of(), null),
        localBinder(d0, List.of()), multi0(),
        List.of(new Alt("data", unitCon(), null, List.of(), new App(v, List.of()))));
    return new CaseE(
        new OpE(primop("takeMVar#"), List.of(new VarArg(mv), new VarArg(sTok)), LIFTED, null),
        localBinder(d1, LIFTED), multi1(),
        List.of(new Alt("data", soloCon(), null, List.of(localBinder(v, LIFTED)), putStep)));
  }

  /** Outer handler: unbox the caught {@code Box}, add one, rebox. */
  private static Bind buildOuter(String mod, Ident binderId, Ident e2, Ident s2, Ident scr,
      Ident n, Ident nPlus) {
    Expr add = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(nPlus, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(boxCon(mod), List.of(new VarArg(nPlus)), List.of()))));
    Expr body = new CaseE(new App(e2, List.of()), localBinder(scr, LIFTED), algBox(mod),
        List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(n, INT)), add)));
    return new Bind(localBinder(binderId, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(e2, LIFTED), voidBinder(s2)), body, LIFTED, false));
  }

  /**
   * {@code onException} cleanup shape: the action raises 77, the handler
   * capturing the {@code MVar} writes back 9 then rethrows, and the outer
   * handler observes 78 — proving the original payload survived the
   * cleanup. The outer handler (0 captures) is lazy-eligible; the inner
   * handler is captured by its own use site, so it keeps the materialized
   * path.
   */
  private static Bind buildRaise(String mod, String name, int base) {
    Ident mv = lid(name + "_mv", base);
    Ident s = lid(name + "_s", base + 1);
    Ident raiseB = lid(name + "_raise", base + 2);
    Ident sa = lid(name + "_sa", base + 3);
    Ident excB = lid(name + "_exc", base + 4);
    Ident cleanB = lid(name + "_clean", base + 5);
    Ident he = lid(name + "_e", base + 6);
    Ident hs = lid(name + "_sh", base + 7);
    Ident cb = lid(name + "_cb", base + 8);
    Ident d0 = lid(name + "_d0", base + 9);
    Ident outerId = lid(name + "_outer", base + 10);
    Ident e2 = lid(name + "_e2", base + 11);
    Ident s2 = lid(name + "_s2", base + 12);
    Ident scr = lid(name + "_scr", base + 13);
    Ident on = lid(name + "_n", base + 14);
    Ident nPlus = lid(name + "_np", base + 15);
    Ident innerB = lid(name + "_inner", base + 16);
    Ident si = lid(name + "_si", base + 17);
    Bind raiseAct = new Bind(localBinder(raiseB, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(sa)),
            new LetE(false, false,
                List.of(new Bind(localBinder(excB, LIFTED),
                    new ConRhs("dont-care", boxCon(mod), List.of(new LitArg(intLit("77"))),
                        List.of()))),
                new OpE(primop("raiseIO#"),
                    List.of(new VarArg(excB), new VarArg(sa)), LIFTED, null)),
            LIFTED, false));
    Expr rethrow = new OpE(primop("raiseIO#"),
        List.of(new VarArg(he), new VarArg(voidTok())), LIFTED, null);
    Bind clean = new Bind(localBinder(cleanB, LIFTED),
        new Closure("reentrant", "none", List.of(mv),
            List.of(localBinder(he, LIFTED), voidBinder(hs)),
            new LetE(false, false,
                List.of(new Bind(localBinder(cb, LIFTED),
                    new ConRhs("dont-care", boxCon(mod), List.of(new LitArg(intLit("9"))),
                        List.of()))),
                new CaseE(
                    new OpE(primop("putMVar#"),
                        List.of(new VarArg(mv), new VarArg(cb), new VarArg(hs)), List.of(),
                        null),
                    localBinder(d0, List.of()), multi0(),
                    List.of(new Alt("data", unitCon(), null, List.of(), rethrow)))),
            LIFTED, false));
    Bind outer = buildOuter(mod, outerId, e2, s2, scr, on, nPlus);
    Bind inner = new Bind(localBinder(innerB, LIFTED),
        new Closure("reentrant", "none", List.of(raiseB, cleanB), List.of(voidBinder(si)),
            new OpE(primop("catch#"),
                List.of(new VarArg(raiseB), new VarArg(cleanB), new VarArg(si)), LIFTED,
                null),
            LIFTED, false));
    Expr body = lets(List.of(raiseAct, clean, outer, inner),
        new OpE(primop("catch#"),
            List.of(new VarArg(innerB), new VarArg(outerId), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name), List.of(localBinder(mv, UNLIFTED), voidBinder(s)),
        LIFTED, body);
  }

  /**
   * Handler-itself-raising shape: the inner action raises, the handler
   * discards it and raises a new 200 payload, and the outer handler observes
   * 201. The outer handler (0 captures) is lazy-eligible.
   */
  private static Bind buildNew(String mod, String name, int base) {
    Ident s = lid(name + "_s", base + 1);
    Ident raiseB = lid(name + "_raise", base + 2);
    Ident sa = lid(name + "_sa", base + 3);
    Ident excB = lid(name + "_exc", base + 4);
    Ident newB = lid(name + "_new", base + 5);
    Ident he = lid(name + "_e", base + 6);
    Ident hs = lid(name + "_sh", base + 7);
    Ident ne = lid(name + "_ne", base + 8);
    Ident outerId = lid(name + "_outer", base + 10);
    Ident e2 = lid(name + "_e2", base + 11);
    Ident s2 = lid(name + "_s2", base + 12);
    Ident scr = lid(name + "_scr", base + 13);
    Ident on = lid(name + "_n", base + 14);
    Ident nPlus = lid(name + "_np", base + 15);
    Ident innerB = lid(name + "_inner", base + 16);
    Ident si = lid(name + "_si", base + 17);
    Bind raiseAct = new Bind(localBinder(raiseB, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(sa)),
            new LetE(false, false,
                List.of(new Bind(localBinder(excB, LIFTED),
                    new ConRhs("dont-care", boxCon(mod), List.of(new LitArg(intLit("77"))),
                        List.of()))),
                new OpE(primop("raiseIO#"),
                    List.of(new VarArg(excB), new VarArg(sa)), LIFTED, null)),
            LIFTED, false));
    Bind newH = new Bind(localBinder(newB, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(he, LIFTED), voidBinder(hs)),
            new LetE(false, false,
                List.of(new Bind(localBinder(ne, LIFTED),
                    new ConRhs("dont-care", boxCon(mod), List.of(new LitArg(intLit("200"))),
                        List.of()))),
                new OpE(primop("raiseIO#"),
                    List.of(new VarArg(ne), new VarArg(hs)), LIFTED, null)),
            LIFTED, false));
    Bind outer = buildOuter(mod, outerId, e2, s2, scr, on, nPlus);
    Bind inner = new Bind(localBinder(innerB, LIFTED),
        new Closure("reentrant", "none", List.of(raiseB, newB), List.of(voidBinder(si)),
            new OpE(primop("catch#"),
                List.of(new VarArg(raiseB), new VarArg(newB), new VarArg(si)), LIFTED, null),
            LIFTED, false));
    Expr body = lets(List.of(raiseAct, newH, outer, inner),
        new OpE(primop("catch#"),
            List.of(new VarArg(innerB), new VarArg(outerId), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name), List.of(voidBinder(s)), LIFTED, body);
  }

  /**
   * Mask-inside-io shape: the guarded action masks (pushing a {@code
   * MaskFrame} above the lazy catch) and then raises, so the inline
   * sync-raise path declines and the cold dispatcher path materializes the
   * handler. The handler (0 captures) observes 77 and answers 66.
   */
  private static Bind buildMask(String mod, String name, int base) {
    Ident s = lid(name + "_s", base + 1);
    Ident raiseB = lid(name + "_raise", base + 2);
    Ident sa = lid(name + "_sa", base + 3);
    Ident excB = lid(name + "_exc", base + 4);
    Ident innerB = lid(name + "_inner", base + 5);
    Ident si = lid(name + "_si", base + 6);
    Ident hB = lid(name + "_h", base + 8);
    Ident he = lid(name + "_e", base + 9);
    Ident hs = lid(name + "_sh", base + 10);
    Ident scr = lid(name + "_scr", base + 11);
    Ident on = lid(name + "_n", base + 12);
    Bind raiseAct = new Bind(localBinder(raiseB, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(sa)),
            new LetE(false, false,
                List.of(new Bind(localBinder(excB, LIFTED),
                    new ConRhs("dont-care", boxCon(mod), List.of(new LitArg(intLit("77"))),
                        List.of()))),
                new OpE(primop("raiseIO#"),
                    List.of(new VarArg(excB), new VarArg(sa)), LIFTED, null)),
            LIFTED, false));
    Bind inner = new Bind(localBinder(innerB, LIFTED),
        new Closure("reentrant", "none", List.of(raiseB), List.of(voidBinder(si)),
            new OpE(primop("maskAsyncExceptions#"),
                List.of(new VarArg(raiseB), new VarArg(si)), LIFTED, null),
            LIFTED, false));
    Expr hadd = new CaseE(new App(he, List.of()), localBinder(scr, LIFTED), algBox(mod),
        List.of(new Alt("data", boxCon(mod), null, List.of(localBinder(on, INT)),
            new ConE(boxCon(mod), List.of(new LitArg(intLit("66"))), List.of()))));
    Bind h = new Bind(localBinder(hB, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hadd, LIFTED, false));
    Expr body = lets(List.of(raiseAct, inner, h),
        new OpE(primop("catch#"),
            List.of(new VarArg(innerB), new VarArg(hB), new VarArg(s)), LIFTED, null));
    return fun(mod, gid(UNIT, mod, name), List.of(voidBinder(s)), LIFTED, body);
  }

  // ------------------------------------------------------- compile + inspect

  private record Prog(String mod, Map<String, byte[]> files, byte[] classBytes) {}

  private static Prog compile(String tag, String mod, List<Bind> binds) throws Exception {
    Ident vt = voidTok();
    Map<String, External> externals = Map.of(vt.key(),
        new External(vt, 0, "other", "other", List.of(), false));
    List<Item> items = new ArrayList<>();
    for (Bind b : binds) {
      items.add(new BindGroup(false, List.of(b)));
    }
    Doc doc = new Doc(UNIT, mod, List.of(),
        items,
        ctors(mod), tycons(mod), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    Path dir = Files.createTempDirectory("w29au-" + tag);
    Path path = dir.resolve(mod + ".jstg.json");
    Files.writeString(path, Writer.write(doc));
    Map<String, byte[]> files = Main.compile(List.of(path));
    byte[] bytes = null;
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class") && e.getKey().contains(mod)) {
        if (bytes == null || e.getValue().length > bytes.length) {
          bytes = e.getValue();
        }
      }
    }
    if (bytes == null) {
      throw new IllegalStateException("no class in " + files.keySet());
    }
    ClassModel cm = ClassFile.of().parse(bytes);
    String internal = cm.thisClass().asInternalName();
    try {
      Loader.check(internal, internal, bytes);
      check("w29au[" + tag + "]: Loader.check passes", true, "");
    } catch (Loader.Rejected r) {
      check("w29au[" + tag + "]: Loader.check passes", false, String.valueOf(r));
    }
    return new Prog(mod, files, bytes);
  }

  private static int countInvokes(byte[] bytes, String owner, String name) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          n++;
        }
      }
    }
    return n;
  }

  /** Heap {@code Pap} materializations in generated bytecode (any Pap shape). */
  private static int countNewPap(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof NewObjectInstruction nw) {
          String cn = nw.className().asInternalName();
          if (cn.equals("ghcjvm/rts/Pap") || cn.startsWith("ghcjvm/rts/Pap$")) {
            n++;
          }
        }
      }
    }
    return n;
  }

  // ------------------------------------------------------- emission + execution

  private static final Map<String, Linker> LINKERS = new LinkedHashMap<>();

  private static Prog emit(String tag, String mod, List<Bind> binds, boolean expectLazy,
      boolean expectLegacy, boolean expectZeroPap) {
    try {
      Prog p = compile(tag, mod, binds);
      byte[] b = p.classBytes();
      int lazyPush = countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledLazy2WithPop");
      int legPush = countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledWithPop");
      int lazyPop = countInvokes(b, "ghcjvm/rts/CatchFrame", "popCompiledLazy2Inline");
      int lazyUnwind =
          countInvokes(b, "ghcjvm/rts/CatchFrame", "tryUnwindSyncRaiseLazy2Inline");
      int papNews = countNewPap(b);
      check("w29au[" + tag + "]: lazy push " + (expectLazy ? "present" : "absent"),
          expectLazy ? lazyPush >= 1 : lazyPush == 0, "lazyPush=" + lazyPush);
      check("w29au[" + tag + "]: legacy push " + (expectLegacy ? "present" : "absent"),
          expectLegacy ? legPush >= 1 : legPush == 0, "legacyPush=" + legPush);
      if (expectZeroPap) {
        check("w29au[" + tag + "]: zero heap Pap news", papNews == 0, "papNews=" + papNews);
      }
      if (expectLazy) {
        check("w29au[" + tag + "]: lazy inline pop", lazyPop >= 1, "lazyPop=" + lazyPop);
        check("w29au[" + tag + "]: lazy sync unwind", lazyUnwind >= 1,
            "lazyUnwind=" + lazyUnwind);
      }
      LINKERS.put(mod, new Linker(p.files()));
      return p;
    } catch (Throwable t) {
      check("w29au[" + tag + "]: emission", false, String.valueOf(t));
      return null;
    }
  }

  private static int pump(Fiber f) {
    int st = Dispatcher.run(f);
    while (st == Abi.YIELD) {
      st = Dispatcher.run(f);
    }
    return st;
  }

  private static Object runBoxed(Prog prog, String name, int arity, List<String> lanes,
      Consumer<Fiber> setup, boolean checking) {
    try {
      Info entry = LINKERS.get(prog.mod()).link(prog.mod(), name, arity, lanes, List.of("lifted"));
      Fiber f = new Fiber(FUEL, LIMIT, checking);
      f.pushInfo(Stop.frame(0, 1));
      f.next = entry;
      setup.accept(f);
      int st = pump(f);
      check("w29au: " + name + "/c" + checking + " done",
          st == Abi.DONE && f.faultMessage() == null,
          "st=" + st + " fault=" + f.faultMessage());
      check("w29au: " + name + "/c" + checking + " mask clean", f.mask == Abi.UNMASKED,
          "mask=" + f.mask);
      check("w29au: " + name + "/c" + checking + " stack empty",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      return f.r[0];
    } catch (Throwable t) {
      check("w29au: " + name + "/c" + checking + " runs", false, String.valueOf(t));
      return null;
    }
  }

  private static void expectBox(String name, Object got, long want, boolean checking) {
    check("w29au: " + name + "/c" + checking + " returns Box(" + want + ")",
        got instanceof Con.W1 w && w.w0 == want, "got=" + got);
  }

  private static Con.W1 boxVal(long v) {
    return new Con.W1(Info.constructor("Box", 1, new byte[] {Abi.REP_INT}), v);
  }

  private static Object drainMVar(MVar mv) {
    Fiber probe = new Fiber(10_000, 1 << 16, false);
    mv.tryTake(probe);
    return probe.w[0] == 1L ? probe.r[0] : null;
  }

  // ------------------------------------------------------------- driver legs

  private static Prog pH0;
  private static Prog pH1;
  private static Prog pH2;
  private static Prog pH4;
  private static Prog pRaise;
  private static Prog pNew;
  private static Prog pMask;

  private static void emission() {
    pH0 = emit("h0", "W29AUH0", List.of(buildH("W29AUH0", "h", 0, 100)), true, false, true);
    pH1 = emit("h1", "W29AUH1", List.of(buildH("W29AUH1", "h", 1, 100)), true, false, true);
    pH2 = emit("h2", "W29AUH2", List.of(buildH("W29AUH2", "h", 2, 100)), true, false, true);
    // 4 captures exceed the lazy budget: clean fallback to the materialized push.
    pH4 = emit("h4", "W29AUH4", List.of(buildH("W29AUH4", "h", 4, 100)), false, true, true);
    pRaise = emit("rRaise", "W29AUR", List.of(buildRaise("W29AUR", "r", 400)), true, true, false);
    pNew = emit("rNew", "W29AUN", List.of(buildNew("W29AUN", "r", 500)), true, true, false);
    pMask = emit("rMask", "W29AUM", List.of(buildMask("W29AUM", "r", 600)), true, false, false);
  }

  private static void execution() {
    for (boolean checking : new boolean[] {false, true}) {
      expectBox("h", runBoxed(pH0, "h", 1, List.of(), f -> {}, checking), 7, checking);
      expectBox("h", runBoxed(pH1, "h", 2, List.of("lifted"), f -> {
        f.r[0] = boxVal(11);
      }, checking), 7, checking);
      expectBox("h", runBoxed(pH2, "h", 3, List.of("lifted", "lifted"), f -> {
        f.r[0] = boxVal(11);
        f.r[1] = boxVal(22);
      }, checking), 7, checking);
      expectBox("h", runBoxed(pH4, "h", 5,
          List.of("lifted", "lifted", "lifted", "lifted"), f -> {
            f.r[0] = boxVal(1);
            f.r[1] = boxVal(2);
            f.r[2] = boxVal(3);
            f.r[3] = boxVal(4);
          }, checking), 7, checking);
      MVar dirty = new MVar();
      expectBox("r", runBoxed(pRaise, "r", 2, List.of("unlifted"), f -> {
        f.r[0] = dirty;
      }, checking), 78, checking);
      check("w29au: r/c" + checking + " cleanup wrote back 9",
          drainMVar(dirty) instanceof Con.W1 w9 && w9.w0 == 9L, "cleanup missing");
      expectBox("r", runBoxed(pNew, "r", 1, List.of(), f -> {}, checking), 201, checking);
      expectBox("r", runBoxed(pMask, "r", 1, List.of(), f -> {}, checking), 66, checking);
    }
  }

  // ------------------------------------------------------------ RTS lazy legs

  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  private static void withProp(String key, String value, ThrowingRunnable body) throws Exception {
    String saved = System.getProperty(key);
    System.setProperty(key, value);
    try {
      body.run();
    } finally {
      if (saved == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, saved);
      }
    }
  }

  /** Default-unwind probe frame (identity and default unwind only). */
  private static final class NopCode extends ghcjvm.rts.Code {
    final Info entry;

    NopCode(String name) {
      this.entry = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static Info popCatchInfo(String name) {
    return Info.block(new NopCode(name + "-probe"), 0, Abi.RETURN_POINT, name, 0, 1, 0, 0);
  }

  /**
   * Probe handler entry: records the delivered registers (captures then the
   * exception, per {@code Pap.enterWithRef}), answers Box(4242), and ends
   * the fiber. Proves the cold-path materialized {@code Pap} delivers the
   * frame's captures to the handler entry exactly like a phase-1 {@code Pap}.
   */
  private static final class ProbeHandler extends ghcjvm.rts.Code {
    final Info entry;
    final Object[] seen = new Object[3];
    boolean ran;

    ProbeHandler(int freeCount) {
      this.entry = Info.block(this, 0, Abi.FUNCTION, "w29au-probe", 0, freeCount + 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      ran = true;
      seen[0] = f.r[0];
      seen[1] = f.r[1];
      seen[2] = f.r[2];
      f.r[0] = boxVal(4242);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static Fiber freshFiber(boolean checking) {
    return new Fiber(FUEL, LIMIT, checking);
  }

  /** Inline return pop over 0-, 1-, and 2-capture lazy frames. */
  private static void lazyReturnInline() {
    for (int freeCount = 0; freeCount <= 2; freeCount++) {
      try {
        Fiber f = freshFiber(false);
        Info popCatch = popCatchInfo("w29au-ret" + freeCount);
        ProbeHandler probe = new ProbeHandler(freeCount);
        Object c0 = freeCount > 0 ? new Object() : null;
        Object c1 = freeCount > 1 ? new Object() : null;
        if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, c1, Abi.UNMASKED,
            popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int depth = f.stackDepthRefs();
        boolean ok = CatchFrame.popCompiledLazy2Inline(f, popCatch, depth);
        check("w29au: return pop f" + freeCount,
            ok && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0
                && f.mask == Abi.UNMASKED,
            "ok=" + ok + " refs=" + f.stackDepthRefs());
        // A wrong depth declines with zero mutation.
        if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, c1, Abi.UNMASKED,
            popCatch)) {
          throw new IllegalStateException("repush: " + f.faultMessage());
        }
        int depth2 = f.stackDepthRefs();
        boolean declined = !CatchFrame.popCompiledLazy2Inline(f, popCatch, depth2 + 99);
        check("w29au: return pop mismatch f" + freeCount,
            declined && f.stackDepthRefs() == depth2 && f.topInfo() == popCatch,
            "declined=" + declined);
      } catch (Throwable t) {
        check("w29au: return inline f" + freeCount, false, String.valueOf(t));
      }
    }
  }

  /** Inline sync-raise commit over 0-, 1-, and 2-capture lazy frames. */
  private static void lazyRaiseAboveZero() {
    for (int freeCount = 0; freeCount <= 2; freeCount++) {
      try {
        Fiber f = freshFiber(false);
        Info popCatch = popCatchInfo("w29au-r0-" + freeCount);
        ProbeHandler probe = new ProbeHandler(freeCount);
        Object c0 = freeCount > 0 ? new Object() : null;
        Object c1 = freeCount > 1 ? new Object() : null;
        if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, c1, Abi.UNMASKED,
            popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int depth = f.stackDepthRefs();
        f.raised = new HsException(HsException.USER, boxVal(70 + freeCount));
        int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, popCatch, depth);
        boolean committed = sd != Integer.MIN_VALUE;
        boolean finished = false;
        if (committed) {
          finished = MaskFrame.finishInline(f, sd, null);
        }
        check("w29au: sync raise f" + freeCount,
            committed && finished && f.raised == null
                && f.r[0] instanceof Con.W1 w && w.w0 == 70 + freeCount
                && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0
                && f.mask == Abi.UNMASKED,
            "sd=" + sd + " finished=" + finished + " r0=" + f.r[0]);
      } catch (Throwable t) {
        check("w29au: sync raise f" + freeCount, false, String.valueOf(t));
      }
    }
  }

  /** Fail-closed parity: every disallowed shape declines with zero mutation. */
  private static void lazyRaiseDeclines() {
    // Checking fibers never take the inline path.
    try {
      Fiber f = freshFiber(true);
      Info popCatch = popCatchInfo("w29au-decline-checking");
      ProbeHandler probe = new ProbeHandler(1);
      Object c0 = new Object();
      if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, null, Abi.UNMASKED,
          popCatch)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      int refs = f.stackDepthRefs();
      f.raised = new HsException(HsException.USER, boxVal(1));
      int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, popCatch, refs);
      check("w29au: checking declines",
          sd == Integer.MIN_VALUE && f.stackDepthRefs() == refs && f.raised != null,
          "sd=" + sd);
    } catch (Throwable t) {
      check("w29au: checking decline", false, String.valueOf(t));
    }
    // Disallowed raise tags decline untouched (the push stores the saved
    // mask in the frame word; the live fiber mask is unchanged).
    for (String tag : new String[] {HsException.STM_RETRY, HsException.STACK_OVERFLOW}) {
      try {
        Fiber f = freshFiber(false);
        Info popCatch = popCatchInfo("w29au-decline-" + tag);
        ProbeHandler probe = new ProbeHandler(0);
        if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, null, null,
            Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int refs = f.stackDepthRefs();
        int words = f.stackDepthWords();
        f.raised = new HsException(tag, tag.equals(HsException.USER) ? boxVal(1) : null);
        int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, popCatch, refs);
        check("w29au: " + tag + " declines",
            sd == Integer.MIN_VALUE && f.stackDepthRefs() == refs
                && f.stackDepthWords() == words && f.raised != null
                && f.mask == Abi.UNMASKED,
            "sd=" + sd);
      } catch (Throwable t) {
        check("w29au: " + tag + " decline", false, String.valueOf(t));
      }
    }
    // W29AY (P2): <=64 MaskFrame/ThunkUpdate/default-unwind refs above the
    // fused catch now unwind inline via ScanSlow; >64 refs still decline
    // fail-closed so the dispatcher unwinds them.
    try {
      Fiber f = freshFiber(false);
      Info popCatch = popCatchInfo("w29au-scanslow-above1");
      ProbeHandler probe = new ProbeHandler(0);
      if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, null, null, Abi.UNMASKED,
          popCatch)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      int depth = f.stackDepthRefs();
      if (!MaskFrame.push(f, Abi.UNMASKED)) {
        throw new IllegalStateException("mask push: " + f.faultMessage());
      }
      f.raised = new HsException(HsException.USER, boxVal(2));
      int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, popCatch, depth);
      check("w29au: 1-mask above unwinds inline (P2 ScanSlow)",
          sd != Integer.MIN_VALUE && f.raised == null, "sd=" + sd);
    } catch (Throwable t) {
      check("w29au: 1-mask above unwinds inline (P2 ScanSlow)", false, String.valueOf(t));
    }
    try {
      Fiber f = freshFiber(false);
      Info popCatch = popCatchInfo("w29au-decline-above65");
      ProbeHandler probe = new ProbeHandler(0);
      if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, null, null, Abi.UNMASKED,
          popCatch)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      int depth = f.stackDepthRefs();
      for (int i = 0; i < 65; i++) {
        if (!MaskFrame.push(f, Abi.UNMASKED)) {
          throw new IllegalStateException("mask push " + i + ": " + f.faultMessage());
        }
      }
      f.raised = new HsException(HsException.USER, boxVal(2));
      int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, popCatch, depth);
      check("w29au: >64 above-frames decline", sd == Integer.MIN_VALUE && f.raised != null,
          "sd=" + sd);
    } catch (Throwable t) {
      check("w29au: >64 above-frames decline", false, String.valueOf(t));
    }
  }

  /**
   * Post-{@code unwindRangeFast} commit: the range pre-pass already stripped
   * everything above the lazy frame (including {@code popCatch}); the
   * {@code above == -1} leg pops the lazy frame and delivers the exception.
   */
  private static void lazyPostFast() {
    try {
      Fiber f = freshFiber(false);
      Info popCatch = popCatchInfo("w29au-postfast");
      ProbeHandler probe = new ProbeHandler(2);
      Object c0 = new Object();
      Object c1 = new Object();
      if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, c1, Abi.UNMASKED,
          popCatch)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      int depth = f.stackDepthRefs();
      f.popR(); // simulated pre-pass strip of popCatch; the lazy frame is on top.
      f.raised = new HsException(HsException.USER, boxVal(5));
      int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, popCatch, depth);
      boolean finished = sd != Integer.MIN_VALUE && MaskFrame.finishInline(f, sd, null);
      check("w29au: post-fast commit",
          finished && f.raised == null && f.r[0] instanceof Con.W1 w && w.w0 == 5
              && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0
              && f.mask == Abi.UNMASKED,
          "sd=" + sd + " r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w29au: post-fast commit", false, String.valueOf(t));
    }
  }

  /**
   * Drives one lazy {@code unwind} plus its installed entries to completion
   * without the dispatcher loop (standalone fibers carry no initial {@code
   * next}): pops the default {@code popCatch} first, runs the lazy leg,
   * then drives each installed entry until it stops continuing.
   */
  private static int driveUnwind(Fiber f) {
    f.popR(); // popCatch: the dispatcher loop pops the default frame first.
    int st = f.topInfo().code.unwind(f);
    for (int i = 0; i < 4 && st == Abi.CONTINUE; i++) {
      Info nx = f.next;
      if (nx == null) {
        break;
      }
      st = nx.code.run(nx.label, f);
    }
    return st;
  }

  /**
   * Cold dispatcher unwind over a lazy frame: materializes the handler {@code
   * Pap} from the frame and delivers every capture plus the exception. With
   * the FFI grant the direct transfer runs; without it the shared legacy
   * install runs — the probe proves both.
   */
  private static void lazyDispatcherUnwind(boolean grantFfi) {
    for (int freeCount = 0; freeCount <= 2; freeCount++) {
      final int fc = freeCount;
      try {
        withProp("ghcjvm.allowUserFfi", grantFfi ? "true" : "false", () -> {
          Fiber f = freshFiber(false);
          Info popCatch = popCatchInfo("w29au-disp" + fc);
          ProbeHandler probe = new ProbeHandler(fc);
          Object c0 = fc > 0 ? new Object() : null;
          Object c1 = fc > 1 ? new Object() : null;
          f.pushInfo(Stop.frame(0, 1));
          if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, c1, Abi.UNMASKED,
              popCatch)) {
            throw new IllegalStateException("push: " + f.faultMessage());
          }
          Con.W1 payload = boxVal(300 + fc);
          f.raised = new HsException(HsException.USER, payload);
          int st = driveUnwind(f);
          check("w29au: dispatcher f" + fc + "/g" + grantFfi + " runs probe",
              st == Abi.DONE && probe.ran,
              "st=" + st + " ran=" + probe.ran + " fault=" + f.faultMessage());
          check("w29au: dispatcher f" + fc + "/g" + grantFfi + " answers",
              f.r[0] instanceof Con.W1 w && w.w0 == 4242, "r0=" + f.r[0]);
          boolean capsOk = (fc < 1 || probe.seen[0] == c0)
              && (fc < 2 || probe.seen[1] == c1)
              && probe.seen[fc] == payload;
          check("w29au: dispatcher f" + fc + "/g" + grantFfi + " delivers captures",
              capsOk, "seen0=" + probe.seen[0] + " seen1=" + probe.seen[1]);
        });
      } catch (Throwable t) {
        check("w29au: dispatcher f" + freeCount + "/g" + grantFfi, false, String.valueOf(t));
      }
    }
  }

  /** STACK_OVERFLOW through the lazy leg still runs the handler. */
  private static void lazyStackOverflow() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        Fiber f = freshFiber(false);
        Info popCatch = popCatchInfo("w29au-overflow");
        ProbeHandler probe = new ProbeHandler(1);
        Object c0 = new Object();
        f.pushInfo(Stop.frame(0, 1));
        if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, null, Abi.UNMASKED,
            popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        HsException ovf = new HsException(HsException.STACK_OVERFLOW, null);
        f.raised = ovf;
        int st = driveUnwind(f);
        check("w29au: overflow runs probe", st == Abi.DONE && probe.ran,
            "st=" + st + " fault=" + f.faultMessage());
        check("w29au: overflow delivers capture",
            probe.seen[0] == c0 && probe.seen[1] == ovf, "seen0=" + probe.seen[0]);
      });
    } catch (Throwable t) {
      check("w29au: overflow", false, String.valueOf(t));
    }
  }

  /** STM_RETRY bypasses the lazy catch, restoring the packed saved mask. */
  private static void lazyRetryBypass() {
    try {
      Fiber f = freshFiber(false);
      Info popCatch = popCatchInfo("w29au-retry");
      ProbeHandler probe = new ProbeHandler(2);
      if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, new Object(), new Object(),
          Abi.MASKED_INTERRUPTIBLE, popCatch)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      int refsBefore = f.stackDepthRefs();
      int wordsBefore = f.stackDepthWords();
      f.raised = new HsException(HsException.STM_RETRY, null);
      int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, popCatch, refsBefore);
      check("w29au: retry bypasses inline", sd == Integer.MIN_VALUE, "sd=" + sd);
      // The dispatcher retry leg pops the lazy frame and restores the mask.
      f.popR(); // popCatch: the dispatcher loop pops the default frame first.
      int st = f.topInfo().code.unwind(f);
      check("w29au: retry unwinds past",
          st == Abi.RAISE && f.mask == Abi.MASKED_INTERRUPTIBLE
              && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0
              && f.raised != null,
          "st=" + st + " mask=" + f.mask);
      check("w29au: retry mutates only the frame",
          refsBefore == 5 && wordsBefore == 1, "refs=" + refsBefore);
    } catch (Throwable t) {
      check("w29au: retry bypass", false, String.valueOf(t));
    }
  }

  /**
   * 300 lazy frames on one fiber (past the spill point): {@link StackClone}
   * still clones every live slot across the underflow link.
   */
  private static void stackSnapshotSpill() {
    try {
      Fiber f = freshFiber(false);
      Info popCatch = popCatchInfo("w29au-spill-pop");
      ProbeHandler probe = new ProbeHandler(1);
      int pushes = 300;
      for (int i = 0; i < pushes; i++) {
        int fc = i % 3;
        Object c0 = fc > 0 ? new Object() : null;
        Object c1 = fc > 1 ? new Object() : null;
        if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, c1, Abi.UNMASKED,
            popCatch)) {
          throw new IllegalStateException("push " + i + ": " + f.faultMessage());
        }
      }
      StackClone.Snapshot snap = StackClone.snapshot(f);
      check("w29au: spill snapshot needs 2+ segments", snap.segmentCount() >= 2,
          "segments=" + snap.segmentCount());
      check("w29au: spill snapshot clones every lazy slot",
          snap.totalRefs() >= (long) pushes * 5, "refs=" + snap.totalRefs());
      check("w29au: spill snapshot decodes frames", !snap.framesBottomFirst().isEmpty(),
          "no frames");
    } catch (Throwable t) {
      check("w29au: snapshot spill", false, String.valueOf(t));
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: Wave29AUCatchLazyHandlerPapCheck");
    }
    // The sync inline paths gate on the FFI grant (exactly like their
    // compiled-frame counterparts); enable it for the whole check. The
    // no-grant legacy-install leg is covered separately below.
    System.setProperty("ghcjvm.allowUserFfi", "true");
    emission();
    if (pH0 == null || pH1 == null || pH2 == null || pH4 == null || pRaise == null || pNew == null
        || pMask == null) {
      check("w29au: all modules emitted", false, "missing module");
    } else {
      execution();
    }
    lazyReturnInline();
    lazyRaiseAboveZero();
    lazyRaiseDeclines();
    lazyPostFast();
    lazyDispatcherUnwind(true);
    lazyDispatcherUnwind(false);
    lazyStackOverflow();
    lazyRetryBypass();
    stackSnapshotSpill();
    if (!FAILURES.isEmpty()) {
      System.out.println(
          "Wave29AUCatchLazyHandlerPapCheck: " + passed + " passed, " + FAILURES.size()
              + " failed");
      for (String fl : FAILURES) {
        System.out.println("FAIL " + fl);
      }
      System.exit(1);
    }
    System.out.println("Wave29AUCatchLazyHandlerPapCheck: " + passed + " passed, 0 failed");
  }
}

