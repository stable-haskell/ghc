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
import ghcjvm.rts.Capability;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.MVar;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.StackClone;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.lang.reflect.Field;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

/**
 * Wave 29AT check: {@code modifyMVar_} / {@code bracket_} / {@code onException}
 * fast-path contract for the {@code exception-catch-unwind:sync} (2,000 rounds
 * x depth 64 = 128,000 levels) and {@code atomic-primops-cas} (4 workers x
 * 5,000 {@code modifyMVar_} calls) shapes.
 *
 * <p>Work-order finding (verified by reading {@code Codegen},
 * {@code ExceptionFamily}, {@code MVarFamily}, {@code MVar},
 * {@code CatchFrame}, {@code MaskFrame}, and {@code Fiber} bodies, read-only
 * here): every success-path layer of these shapes is already inline with zero
 * dispatcher traffic —
 * <ul>
 *   <li>fused {@code CatchFrame.pushCompiledWithPop} ({@code reserve(1, 4)})
 *       plus inline {@code popCompiledInline} and the synchronous
 *       {@code tryUnwindSyncRaiseInline} raise path (the standard-trampoline
 *       marker keeps dispatcher recognition to a reference compare);</li>
 *   <li>mask identity elision plus inline {@code MaskFrame.finishInline} on
 *       both return and raise;</li>
 *   <li>single-use {@code [VOID]} action elision (heap {@code Pap} only in
 *       the cold {@code !tryEnterApplyDirect} arm);</li>
 *   <li>lock-free CAS {@code tryTakeSyncFast} / {@code tryPutSyncFast} on
 *       flat cells in both single- and multi-capability runs
 *       ({@code INV-RTS-004} ordering preserved by the acquire/CAS/release
 *       discipline plus the locked refill/handoff slow paths);</li>
 *   <li>{@code raiseUser} wrapper reuse for the identical rethrown payload
 *       (the per-level {@code onException} rethrow allocates no new wrapper).
 *   </li>
 * </ul>
 *
 * <p>The one remaining per-level heap object is the {@code catch#} handler
 * {@code Pap} (always materialized: it rides in the pushed
 * {@code CatchFrame}). Removing it needs a null-handler push plus a total
 * decline-path reinstall (the dispatcher must never observe the null slot),
 * which cannot be verified without execution; it is deliberately NOT
 * attempted here. This check pins everything the fast path already
 * guarantees so that follow-up stays honest.
 *
 * <p>Legs: (1) full {@code Codegen} + {@link Loader} verification of compiled
 * JSTG programs exercising the {@code bracket_} / {@code onException} /
 * {@code modifyMVar_} shapes — handlers capturing 0, 1, 2, and 4 variables,
 * normal return, sync raise + cleanup + rethrow, handler raising a new
 * exception, and unmask; (2) end-to-end {@link Linker} + {@link Dispatcher}
 * runs of those programs (fast and checking fibers, exact values, mask
 * restore, empty stacks); (3) the multi-capability conservation legs —
 * lock-free sync pairs under a mounted 4-capability scheduler plus 4 fibers
 * x 2,000 {@code take}/{@code put} rounds over one shared cell with exact
 * final value and clean scheduler exit; (4) {@code STM_RETRY} bypass,
 * armed-async unmask bounce, and {@link StackClone} agreement across a
 * 64+ deep spill.
 */
public final class Wave29ATModifyMVarBracketSub2xCheck {
  private Wave29ATModifyMVarBracketSub2xCheck() {}

  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();
  private static final String UNIT = "u";
  private static final String MOD = "W29ATBracket";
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

  private static Ident gId(String name) {
    return gid(UNIT, MOD, name);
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

  private static Ident boxCon() {
    return conIdent(UNIT, MOD, "Box");
  }

  private static Ident boxTy() {
    return tyconId(UNIT, MOD, "BoxT");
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

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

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

  private static Map<String, Constructor> ctors() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Constructor box = new Constructor(boxCon(), boxTy(), 1, 1, List.of(Rep.INT), null);
    out.put(box.id().key(), box);
    Constructor solo = new Constructor(soloCon(), boxTy(), 1, 1, List.of(Rep.LIFTED), "tuple");
    out.put(solo.id().key(), solo);
    Constructor unit = new Constructor(unitCon(), boxTy(), 1, 0, List.of(), "tuple");
    out.put(unit.id().key(), unit);
    return out;
  }

  private static Map<String, TyConEntry> tycons() {
    Map<String, TyConEntry> out = new LinkedHashMap<>();
    out.put(boxTy().key(), new TyConEntry(boxTy(), List.of(boxCon()), List.of(1)));
    return out;
  }

  private static AltType multi1() {
    return new AltType("multi", 1, null, null);
  }

  private static AltType multi0() {
    return new AltType("multi", 0, null, null);
  }

  private static AltType algBox() {
    return new AltType("alg", 0, boxTy(), null);
  }

  private static AltType primInt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  /**
   * {@code catch#} over a normally-returning action with a local handler
   * capturing {@code n} entry variables (the {@code onException} cleanup
   * shape: 0, 1, 2, and 4 captures). The handler is dead on this path but
   * must still materialize for the pushed frame.
   */
  private static Bind buildH(String name, int n, int base) {
    List<Binder> formals = new ArrayList<>();
    List<Ident> caps = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      Ident c = lid(name + "_c" + i, base + i);
      caps.add(c);
      formals.add(localBinder(c, INT));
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
            new ConE(boxCon(), List.of(new LitArg(intLit("7"))), List.of()), LIFTED, false));
    // Handler result folds every capture (exact free list, no dead env slots).
    Expr hBody;
    if (n == 0) {
      hBody = new ConE(boxCon(), List.of(new LitArg(intLit("0"))), List.of());
    } else {
      List<Ident> accs = new ArrayList<>();
      for (int i = 1; i < n; i++) {
        accs.add(lid(name + "_acc" + i, base + 80 + i));
      }
      Ident last = n == 1 ? caps.get(0) : accs.get(accs.size() - 1);
      hBody = new ConE(boxCon(), List.of(new VarArg(last)), List.of());
      for (int i = n - 1; i >= 1; i--) {
        Ident lhs = i == 1 ? caps.get(0) : accs.get(i - 2);
        hBody = new CaseE(
            new OpE(primop("+#"),
                List.of(new VarArg(lhs), new VarArg(caps.get(i))), INT, null),
            localBinder(accs.get(i - 1), INT), primInt(),
            List.of(new Alt("default", null, null, List.of(), hBody)));
      }
    }
    Bind hnd = new Bind(localBinder(hndB, LIFTED),
        new Closure("reentrant", "none", new ArrayList<>(caps),
            List.of(localBinder(he, LIFTED), voidBinder(hs)), hBody, LIFTED, false));
    Expr body = lets(List.of(act, hnd),
        new OpE(primop("catch#"),
            List.of(new VarArg(actB), new VarArg(hndB), new VarArg(s)), LIFTED, null));
    return fun(gId(name), formals, LIFTED, body);
  }

  /** Shared {@code takeMVar#} then {@code putMVar#}-back core (the GHC -O1
   * inlined {@code modifyMVar_} shape). */
  private static Expr takePutBody(Ident mv, Ident sTok, String name, int base) {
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

  private static Bind buildTakePut(String name, int base) {
    Ident mv = lid(name + "_mv", base);
    Ident s = lid(name + "_s", base + 1);
    return fun(gId(name), List.of(localBinder(mv, UNLIFTED), voidBinder(s)), LIFTED,
        takePutBody(mv, s, name, base + 10));
  }

  /** {@code maskAsyncExceptions#} over the local take/put core. */
  private static Bind buildMasked(String name, int base) {
    Ident mv = lid(name + "_mv", base);
    Ident s = lid(name + "_s", base + 1);
    Ident coreB = lid(name + "_core", base + 2);
    Ident si = lid(name + "_si", base + 3);
    Bind core = new Bind(localBinder(coreB, LIFTED),
        new Closure("reentrant", "none", List.of(mv), List.of(voidBinder(si)),
            takePutBody(mv, si, name, base + 10), LIFTED, false));
    Expr body = new LetE(false, false, List.of(core),
        new OpE(primop("maskAsyncExceptions#"),
            List.of(new VarArg(coreB), new VarArg(s)), LIFTED, null));
    return fun(gId(name), List.of(localBinder(mv, UNLIFTED), voidBinder(s)), LIFTED, body);
  }

  /** {@code unmaskAsyncExceptions#} over a tiny local action. */
  private static Bind buildUnmask(String name, int base) {
    Ident s = lid(name + "_s", base);
    Ident actB = lid(name + "_act", base + 1);
    Ident su = lid(name + "_su", base + 2);
    Bind act = new Bind(localBinder(actB, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(su)),
            new ConE(boxCon(), List.of(new LitArg(intLit("5"))), List.of()), LIFTED, false));
    Expr body = new LetE(false, false, List.of(act),
        new OpE(primop("unmaskAsyncExceptions#"),
            List.of(new VarArg(actB), new VarArg(s)), LIFTED, null));
    return fun(gId(name), List.of(voidBinder(s)), LIFTED, body);
  }

  /** Outer handler: unbox the caught {@code Box}, add one, rebox. */
  private static Bind buildOuter(Ident binderId, Ident e2, Ident s2, Ident scr, Ident n,
      Ident nPlus) {
    Expr add = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(nPlus, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(boxCon(), List.of(new VarArg(nPlus)), List.of()))));
    Expr body = new CaseE(new App(e2, List.of()), localBinder(scr, LIFTED), algBox(),
        List.of(new Alt("data", boxCon(), null, List.of(localBinder(n, INT)), add)));
    return new Bind(localBinder(binderId, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(e2, LIFTED), voidBinder(s2)), body, LIFTED, false));
  }

  /**
   * {@code onException} cleanup shape: the action raises 77, the handler
   * capturing the {@code MVar} writes back 9 then rethrows, and the outer
   * handler observes 78 — proving the original payload survived the
   * cleanup.
   */
  private static Bind buildRaise(String name, int base) {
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
                    new ConRhs("dont-care", boxCon(), List.of(new LitArg(intLit("77"))),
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
                    new ConRhs("dont-care", boxCon(), List.of(new LitArg(intLit("9"))),
                        List.of()))),
                new CaseE(
                    new OpE(primop("putMVar#"),
                        List.of(new VarArg(mv), new VarArg(cb), new VarArg(hs)), List.of(),
                        null),
                    localBinder(d0, List.of()), multi0(),
                    List.of(new Alt("data", unitCon(), null, List.of(), rethrow)))),
            LIFTED, false));
    Bind outer = buildOuter(outerId, e2, s2, scr, on, nPlus);
    Bind inner = new Bind(localBinder(innerB, LIFTED),
        new Closure("reentrant", "none", List.of(raiseB, cleanB), List.of(voidBinder(si)),
            new OpE(primop("catch#"),
                List.of(new VarArg(raiseB), new VarArg(cleanB), new VarArg(si)), LIFTED,
                null),
            LIFTED, false));
    Expr body = lets(List.of(raiseAct, clean, outer, inner),
        new OpE(primop("catch#"),
            List.of(new VarArg(innerB), new VarArg(outerId), new VarArg(s)), LIFTED, null));
    return fun(gId(name), List.of(localBinder(mv, UNLIFTED), voidBinder(s)), LIFTED, body);
  }

  /**
   * Handler-itself-raising shape: the inner action raises, the handler
   * discards it and raises a new 200 payload, and the outer handler observes
   * 201.
   */
  private static Bind buildNew(String name, int base) {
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
                    new ConRhs("dont-care", boxCon(), List.of(new LitArg(intLit("77"))),
                        List.of()))),
                new OpE(primop("raiseIO#"),
                    List.of(new VarArg(excB), new VarArg(sa)), LIFTED, null)),
            LIFTED, false));
    Bind newH = new Bind(localBinder(newB, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(he, LIFTED), voidBinder(hs)),
            new LetE(false, false,
                List.of(new Bind(localBinder(ne, LIFTED),
                    new ConRhs("dont-care", boxCon(), List.of(new LitArg(intLit("200"))),
                        List.of()))),
                new OpE(primop("raiseIO#"),
                    List.of(new VarArg(ne), new VarArg(hs)), LIFTED, null)),
            LIFTED, false));
    Bind outer = buildOuter(outerId, e2, s2, scr, on, nPlus);
    Bind inner = new Bind(localBinder(innerB, LIFTED),
        new Closure("reentrant", "none", List.of(raiseB, newB), List.of(voidBinder(si)),
            new OpE(primop("catch#"),
                List.of(new VarArg(raiseB), new VarArg(newB), new VarArg(si)), LIFTED, null),
            LIFTED, false));
    Expr body = lets(List.of(raiseAct, newH, outer, inner),
        new OpE(primop("catch#"),
            List.of(new VarArg(innerB), new VarArg(outerId), new VarArg(s)), LIFTED, null));
    return fun(gId(name), List.of(voidBinder(s)), LIFTED, body);
  }

  private record Prog(Map<String, byte[]> files, byte[] classBytes) {}

  private static Prog compile(String tag, List<Bind> binds) throws Exception {
    Ident vt = voidTok();
    Map<String, External> externals = Map.of(vt.key(),
        new External(vt, 0, "other", "other", List.of(), false));
    List<Item> items = new ArrayList<>();
    for (Bind b : binds) {
      items.add(new BindGroup(false, List.of(b)));
    }
    Doc doc = new Doc(UNIT, MOD, List.of(),
        items,
        ctors(), tycons(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    Path dir = Files.createTempDirectory("w29at-" + tag);
    Path path = dir.resolve(MOD + ".jstg.json");
    Files.writeString(path, Writer.write(doc));
    Map<String, byte[]> files = Main.compile(List.of(path));
    byte[] bytes = null;
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class") && e.getKey().contains(MOD)) {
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
      check("w29at[" + tag + "]: Loader.check passes", true, "");
    } catch (Loader.Rejected r) {
      check("w29at[" + tag + "]: Loader.check passes", false, String.valueOf(r));
    }
    return new Prog(files, bytes);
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

  private static int countBranchEq(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof BranchInstruction br && br.opcode() == Opcode.IF_ICMPEQ) {
          n++;
        }
      }
    }
    return n;
  }

  private static int countNewHsException(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof NewObjectInstruction nw
            && nw.className().asInternalName().equals("ghcjvm/rts/HsException")) {
          n++;
        }
      }
    }
    return n;
  }

  // ------------------------------------------------------- emission + execution

  private static Prog prog;
  private static Linker linker;

  private static void emission() {
    try {
      prog = compile("bracket",
          List.of(buildH("h0", 0, 100), buildH("h1", 1, 110), buildH("h2", 2, 120),
              buildH("h4", 4, 130), buildTakePut("mcore", 200), buildMasked("mmask", 300),
              buildRaise("rRaise", 400), buildNew("rNew", 500), buildUnmask("uumask", 600)));
      byte[] b = prog.classBytes();
      // Wave 29AU/29AW elided-handler geometries: small-capture handlers ride
      // the narrow lazy frame (pushCompiledLazy2WithPop / popCompiledLazy2Inline
      // / tryUnwindSyncRaiseLazy2Inline) and word-carrying shapes up to the
      // 4-ref/2-word envelope ride the wide frame (...LazyWide...), while the
      // over-envelope h4 handler stays materialized on the standard fused
      // path. All three geometries are inline with zero dispatcher traffic,
      // so the x8 pins sum all three (observed split: 3 std + 3 lazy2 + 2
      // wide per operation); the per-geometry minimums below lock each
      // geometry in use.
      int pushStd = countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledWithPop");
      int pushLazy2 = countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledLazy2WithPop");
      int pushWide = countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiledLazyWideWithPop");
      int popStd = countInvokes(b, "ghcjvm/rts/CatchFrame", "popCompiledInline");
      int popLazy2 = countInvokes(b, "ghcjvm/rts/CatchFrame", "popCompiledLazy2Inline");
      int popWide = countInvokes(b, "ghcjvm/rts/CatchFrame", "popCompiledLazyWideInline");
      int unwindStd = countInvokes(b, "ghcjvm/rts/CatchFrame", "tryUnwindSyncRaiseInline");
      int unwindLazy2 =
          countInvokes(b, "ghcjvm/rts/CatchFrame", "tryUnwindSyncRaiseLazy2Inline");
      int unwindWide =
          countInvokes(b, "ghcjvm/rts/CatchFrame", "tryUnwindSyncRaiseLazyWideInline");
      check("w29at: fused catch push x8", pushStd + pushLazy2 + pushWide >= 8,
          "std=" + pushStd + " lazy2=" + pushLazy2 + " wide=" + pushWide);
      check("w29at: standard push geometry in use", pushStd >= 1, "std=" + pushStd);
      check("w29at: narrow lazy push geometry in use", pushLazy2 >= 1, "lazy2=" + pushLazy2);
      check("w29at: wide lazy push geometry in use", pushWide >= 1, "wide=" + pushWide);
      check("w29at: legacy catch push absent",
          countInvokes(b, "ghcjvm/rts/CatchFrame", "pushCompiled") == 0, "legacy present");
      check("w29at: inline catch pop x8", popStd + popLazy2 + popWide >= 8,
          "std=" + popStd + " lazy2=" + popLazy2 + " wide=" + popWide);
      check("w29at: sync raise unwind x8", unwindStd + unwindLazy2 + unwindWide >= 8,
          "std=" + unwindStd + " lazy2=" + unwindLazy2 + " wide=" + unwindWide);
      check("w29at: raiseUser x4",
          countInvokes(b, "ghcjvm/rts/Fiber", "raiseUser") >= 4, "raiseUser");
      check("w29at: no inline new HsException", countNewHsException(b) == 0, "alloc");
      check("w29at: mask push x2",
          countInvokes(b, "ghcjvm/rts/MaskFrame", "push") >= 2, "mask push");
      check("w29at: mask identity branch x2", countBranchEq(b) >= 2, "if_acmpeq");
      check("w29at: tryTakeSyncFast x2",
          countInvokes(b, "ghcjvm/rts/MVar", "tryTakeSyncFast") >= 2, "take probe");
      check("w29at: tryPutSyncFast x3",
          countInvokes(b, "ghcjvm/rts/MVar", "tryPutSyncFast") >= 3, "put probe");
      linker = new Linker(prog.files());
    } catch (Throwable t) {
      check("w29at: emission", false, String.valueOf(t));
    }
  }

  private static int pump(Fiber f) {
    int st = Dispatcher.run(f);
    while (st == Abi.YIELD) {
      st = Dispatcher.run(f);
    }
    return st;
  }

  private static Object runBoxed(String name, int arity, List<String> lanes,
      Consumer<Fiber> setup, boolean checking) {
    try {
      Info entry = linker.link(MOD, name, arity, lanes, List.of("lifted"));
      Fiber f = new Fiber(FUEL, LIMIT, checking);
      f.pushInfo(Stop.frame(0, 1));
      f.next = entry;
      setup.accept(f);
      int st = pump(f);
      check("w29at: " + name + "/c" + checking + " done",
          st == Abi.DONE && f.faultMessage() == null,
          "st=" + st + " fault=" + f.faultMessage());
      check("w29at: " + name + "/c" + checking + " mask clean", f.mask == Abi.UNMASKED,
          "mask=" + f.mask);
      check("w29at: " + name + "/c" + checking + " stack empty",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      return f.r[0];
    } catch (Throwable t) {
      check("w29at: " + name + "/c" + checking + " runs", false, String.valueOf(t));
      return null;
    }
  }

  private static void expectBox(String name, Object got, long want, boolean checking) {
    check("w29at: " + name + "/c" + checking + " returns Box(" + want + ")",
        got instanceof Con.W1 w && w.w0 == want, "got=" + got);
  }

  private static Con.W1 boxVal(long v) {
    return new Con.W1(Info.constructor("Box", 1, new byte[] {Abi.REP_INT}), v);
  }

  private static MVar fullMVar(Object v) {
    MVar mv = new MVar();
    Fiber putter = new Fiber(10_000, 1 << 16, false);
    putter.r[1] = v;
    if (mv.put(putter) != Abi.CONTINUE) {
      throw new IllegalStateException("setup MVar.put failed");
    }
    return mv;
  }

  private static Object drainMVar(MVar mv) {
    Fiber probe = new Fiber(10_000, 1 << 16, false);
    mv.tryTake(probe);
    return probe.w[0] == 1L ? probe.r[0] : null;
  }

  private static void execution() {
    for (boolean checking : new boolean[] {false, true}) {
      expectBox("h0", runBoxed("h0", 1, List.of(), f -> {}, checking), 7, checking);
      expectBox("h1",
          runBoxed("h1", 2, List.of("int"), f -> {
            f.w[0] = 11L;
          }, checking),
          7, checking);
      expectBox("h2",
          runBoxed("h2", 3, List.of("int", "int"), f -> {
            f.w[0] = 11L;
            f.w[1] = 22L;
          }, checking),
          7, checking);
      expectBox("h4",
          runBoxed("h4", 5, List.of("int", "int", "int", "int"), f -> {
            f.w[0] = 1L;
            f.w[1] = 2L;
            f.w[2] = 3L;
            f.w[3] = 4L;
          }, checking),
          7, checking);
      MVar cell = fullMVar(boxVal(41));
      expectBox("mcore", runBoxed("mcore", 2, List.of("unlifted"), f -> {
        f.r[0] = cell;
      }, checking), 41, checking);
      check("w29at: mcore/c" + checking + " restores the cell",
          drainMVar(cell) instanceof Con.W1 w && w.w0 == 41L, "cell disturbed");
      MVar cell2 = fullMVar(boxVal(41));
      expectBox("mmask", runBoxed("mmask", 2, List.of("unlifted"), f -> {
        f.r[0] = cell2;
      }, checking), 41, checking);
      check("w29at: mmask/c" + checking + " restores the cell",
          drainMVar(cell2) instanceof Con.W1 w2 && w2.w0 == 41L, "cell disturbed");
      MVar dirty = new MVar();
      expectBox("rRaise", runBoxed("rRaise", 2, List.of("unlifted"), f -> {
        f.r[0] = dirty;
      }, checking), 78, checking);
      check("w29at: rRaise/c" + checking + " cleanup wrote back 9",
          drainMVar(dirty) instanceof Con.W1 w9 && w9.w0 == 9L, "cleanup missing");
      expectBox("rNew", runBoxed("rNew", 1, List.of(), f -> {}, checking), 201, checking);
      expectBox("uumask", runBoxed("uumask", 1, List.of(), f -> {}, checking), 5, checking);
    }
  }

  // ------------------------------------------------- multi-capability legs

  private static boolean mvarFastAvailable() {
    try {
      Fiber f = new Fiber(FUEL, LIMIT, false);
      MVar m = new MVar();
      Object v = new Object();
      return m.tryPutSyncFast(f, v) && m.tryTakeSyncFast(f) == v;
    } catch (Throwable t) {
      return false;
    }
  }

  /**
   * Lock-free CAS {@code tryTakeSyncFast} / {@code tryPutSyncFast} on flat
   * cells under a mounted 4-capability scheduler (the
   * {@code atomic-primops-cas} contention shape at zero waiters), plus the
   * 2,000-round conservation loop with untouched banks and a balanced stack.
   */
  private static void multiCapSync() {
    Scheduler sched = new Scheduler(4);
    try {
      boolean fast = mvarFastAvailable();
      Capability cap = sched.caps.get(0);
      Fiber f = new Fiber(FUEL, LIMIT, false);
      f.scheduler = sched;
      f.capId = 0;
      f.mountedCap = cap;
      MVar m = new MVar();
      Object v0 = new Object();
      if (fast) {
        check("w29at: multicap put hits", m.tryPutSyncFast(f, v0), "miss");
        Object cur = v0;
        for (int i = 0; i < 2000; i++) {
          Object a = m.tryTakeSyncFast(f);
          if (a == MVar.FAST_MISS) {
            check("w29at: multicap pair take hits", false, "miss at " + i);
            break;
          }
          Object b = new Object();
          if (!m.tryPutSyncFast(f, b)) {
            check("w29at: multicap pair put hits", false, "miss at " + i);
            break;
          }
          cur = b;
        }
        check("w29at: multicap 2000 pairs conserve", m.tryTakeSyncFast(f) == cur,
            "diverged");
        check("w29at: multicap stack balance",
            f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
            "refs=" + f.stackDepthRefs());
      } else {
        check("w29at: unarmed multicap take misses",
            m.tryTakeSyncFast(f) == MVar.FAST_MISS, "hit unarmed");
        check("w29at: unarmed multicap put misses", !m.tryPutSyncFast(f, v0),
            "hit unarmed");
      }
    } catch (Throwable t) {
      check("w29at: multicap sync", false, String.valueOf(t));
    } finally {
      sched.shutdown();
    }
  }

  /** One contended {@code modifyMVar_} worker: take, increment, put back. */
  private static final class Counter extends ghcjvm.rts.Code {
    final MVar cell;
    final int rounds;
    int done;
    boolean failed;
    final Info self;
    final Info afterTake;
    final Info afterPut;

    Counter(MVar cell, int rounds, String name) {
      this.cell = cell;
      this.rounds = rounds;
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
      this.afterTake = Info.block(this, 1, Abi.RETURN_POINT, name + "$afterTake", 0, 1, 0, 0);
      this.afterPut = Info.block(this, 2, Abi.RETURN_POINT, name + "$afterPut", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (label == 0) {
        f.next = afterTake;
        int st = cell.take(f);
        if (st == Abi.BLOCK) {
          return Abi.BLOCK;
        }
        if (st != Abi.CONTINUE) {
          failed = true;
          return Abi.DONE;
        }
        label = 1;
      }
      if (label == 1) {
        int got = ((Integer) f.r[0]).intValue();
        f.r[0] = null;
        f.r[1] = Integer.valueOf(got + 1);
        f.next = afterPut;
        int st = cell.put(f);
        if (st == Abi.BLOCK) {
          return Abi.BLOCK;
        }
        if (st != Abi.CONTINUE) {
          failed = true;
          return Abi.DONE;
        }
      }
      done++;
      if (done == rounds) {
        return Abi.DONE;
      }
      f.next = self;
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return label == 1 ? afterTake : (label == 2 ? afterPut : self);
    }
  }

  private static Object dispatchingFiberOf(Capability c) throws Exception {
    Field fld = Capability.class.getDeclaredField("dispatchingFiber");
    fld.setAccessible(true);
    return fld.get(c);
  }

  /**
   * 4 fibers x 2,000 {@code take}/{@code put} rounds over one shared cell on
   * a 4-capability scheduler: exact final value 8,000, every fiber DONE,
   * clean scheduler exit (zero lost wakes show up as a wrong total or a
   * stuck fiber; both fail loudly here).
   */
  private static void multiCapConservation() {
    int rounds = 2000;
    Scheduler s = new Scheduler(4);
    try {
      MVar cell = new MVar();
      Fiber seed = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      seed.r[1] = Integer.valueOf(0);
      if (cell.put(seed) != Abi.CONTINUE) {
        throw new IllegalStateException("seed put blocked");
      }
      Counter[] sides = new Counter[] {
        new Counter(cell, rounds, "w29at-c0"), new Counter(cell, rounds, "w29at-c1"),
        new Counter(cell, rounds, "w29at-c2"), new Counter(cell, rounds, "w29at-c3")};
      Fiber[] fibers = new Fiber[4];
      for (int i = 0; i < 4; i++) {
        fibers[i] = s.newFiber(i);
        fibers[i].next = sides[i].self;
      }
      s.runUntilIdle();
      for (int i = 0; i < 4; i++) {
        check("w29at: counter " + i + " exact rounds",
            sides[i].done == rounds && !sides[i].failed,
            "done=" + sides[i].done + " failed=" + sides[i].failed);
        check("w29at: counter " + i + " DONE", fibers[i].state == FiberState.DONE,
            "state=" + fibers[i].state);
      }
      for (Capability cap : s.caps) {
        check("w29at: dispatchingFiber cleaned on cap " + cap.id,
            dispatchingFiberOf(cap) == null, "leak");
      }
      check("w29at: scheduler exit clean", s.exitStatus() != Abi.EXIT_FAULT,
          "exit=" + s.exitStatus());
      Fiber drain = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      int v = cell.take(drain) == Abi.CONTINUE ? ((Integer) drain.r[0]).intValue() : -1;
      check("w29at: 4x2000 conservation exact 8000", v == 4 * rounds, "v=" + v);
    } catch (Throwable t) {
      check("w29at: multicap conservation", false, String.valueOf(t));
    } finally {
      s.shutdown();
    }
  }

  // ------------------------------------------------------- unwind/async legs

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

  private static Fiber freshFiber() {
    return new Fiber(FUEL, LIMIT, false);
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

  private static Info catchTrampInfo() {
    return Info.block(new NopCode("w29at-tramp"), 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0,
        0);
  }

  /** {@code STM_RETRY} propagates past {@code catch#} with zero mutation. */
  private static void stmRetryBypass() {
    try {
      Fiber f = freshFiber();
      Info popCatch = popCatchInfo("w29at-retry-pop");
      Info tramp = catchTrampInfo();
      if (!CatchFrame.pushCompiledWithPop(f, tramp, new Object(), Abi.UNMASKED, popCatch)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      int refsBefore = f.stackDepthRefs();
      int wordsBefore = f.stackDepthWords();
      f.raised = new HsException(HsException.STM_RETRY, "w29at-retry");
      int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, refsBefore);
      check("w29at: STM_RETRY bypasses the catch inline", sd == Integer.MIN_VALUE, "sd=" + sd);
      check("w29at: STM_RETRY mutates nothing",
          f.stackDepthRefs() == refsBefore && f.stackDepthWords() == wordsBefore
              && f.raised != null,
          "refs=" + f.stackDepthRefs());
    } catch (Throwable t) {
      check("w29at: stm retry", false, String.valueOf(t));
    }
  }

  /**
   * Armed async state declines every inline path with zero mutation, forcing
   * the delivery through the dispatcher boundary (INV-RTS-002): the sync
   * MVar gates miss and a polled unmask bounces instead of resuming inline.
   */
  private static void asyncUnmask() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        Fiber f = freshFiber();
        f.deliveringAsync = true;
        try {
          MVar m = fullMVar("w29at-a");
          check("w29at: armed take misses", m.tryTakeSyncFast(f) == MVar.FAST_MISS,
              "hit while armed");
          check("w29at: armed read misses", m.tryReadSyncFast(f) == MVar.FAST_MISS,
              "hit while armed");
          check("w29at: armed put misses", !(new MVar()).tryPutSyncFast(f, "x"),
              "hit while armed");
        } finally {
          f.deliveringAsync = false;
        }
        Fiber g = freshFiber();
        if (!MaskFrame.push(g, Abi.UNMASKED)) {
          throw new IllegalStateException("mask push: " + g.faultMessage());
        }
        int depth = g.stackDepthRefs();
        g.pollFlags = 1;
        try {
          boolean resumed = MaskFrame.finishInline(g, depth, null);
          check("w29at: polled unmask bounces to the dispatcher",
              !resumed && g.fuel == 0L, "resumed=" + resumed + " fuel=" + g.fuel);
        } finally {
          g.pollFlags = 0;
          g.fuel = FUEL;
        }
      });
    } catch (Throwable t) {
      check("w29at: async unmask", false, String.valueOf(t));
    }
  }

  /**
   * 300 fused catches on one fiber (past the 1,024-slot spill point):
   * {@link StackClone} still clones every live slot across the underflow
   * link, which is the agreement the 64-deep {@code bracket_} unwind walks.
   */
  private static void stackSnapshotSpill() {
    try {
      Fiber f = freshFiber();
      Info popCatch = popCatchInfo("w29at-spill-pop");
      Info tramp = catchTrampInfo();
      Object handler = new Object();
      int pushes = 300;
      for (int i = 0; i < pushes; i++) {
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handler, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push " + i + ": " + f.faultMessage());
        }
      }
      StackClone.Snapshot snap = StackClone.snapshot(f);
      check("w29at: spill snapshot needs 2+ segments", snap.segmentCount() >= 2,
          "segments=" + snap.segmentCount());
      check("w29at: spill snapshot clones every catch slot", snap.totalRefs() >= pushes * 4,
          "refs=" + snap.totalRefs());
      check("w29at: spill snapshot decodes frames", !snap.framesBottomFirst().isEmpty(),
          "no frames");
    } catch (Throwable t) {
      check("w29at: snapshot spill", false, String.valueOf(t));
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: Wave29ATModifyMVarBracketSub2xCheck");
    }
    emission();
    execution();
    multiCapSync();
    multiCapConservation();
    stmRetryBypass();
    asyncUnmask();
    stackSnapshotSpill();
    if (!FAILURES.isEmpty()) {
      System.out.println(
          "Wave29ATModifyMVarBracketSub2xCheck: " + passed + " passed, " + FAILURES.size()
              + " failed");
      for (String fl : FAILURES) {
        System.out.println("FAIL " + fl);
      }
      System.exit(1);
    }
    System.out.println("Wave29ATModifyMVarBracketSub2xCheck: " + passed + " passed, 0 failed");
  }
}
