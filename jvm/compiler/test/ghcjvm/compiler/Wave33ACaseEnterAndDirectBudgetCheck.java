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
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.ThunkUpdate;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 33A check: local-lambda {@code allowInlineCase}, loop
 * {@code canInlineSharedCase} (96 nodes + cold-fallback guard),
 * zero-duplication {@code Thunk.enterForCaseReturn}, and leaf/direct
 * local-budget headroom.
 *
 * <ul>
 *   <li>Local {@code FunPlan} {@code Pap} allocated inside an
 *   {@code enterReturnBlock} re-arms {@code allowInlineCase} and dispatches
 *   {@code case x of I# n -> ...} inline (tier-1 slow lane
 *   {@code forceDirect}, no {@code enterForCaseReturn} in its
 *   {@code $direct} body).</li>
 *   <li>A 65-node-class loop case (over the 48-node Wave 9 budget, under
 *   the 96-node loop budget) with a partial-application {@code Pap} plus
 *   higher-order apply stays inside {@code b<N>$direct}, passes
 *   {@code Loader.check}, and computes exact results.</li>
 *   <li>{@code Thunk.enterForCaseReturn} handles direct {@code Con},
 *   direct {@code Pap}, evaluated {@code Thunk}, unevaluated synchronous
 *   {@code Thunk}, raising {@code Thunk} ({@code RAISE}), and
 *   {@code CONTINUE}-bouncing {@code Thunk} with exact stack/register
 *   semantics.</li>
 *   <li>A wide-frame worker loop (actual locals past the old 192 budget)
 *   with four word-bit wrapper calls keeps its {@code $direct} entry,
 *   invokes every wrapper {@code $direct} entry directly, passes
 *   {@code Loader.check}, and matches the reference output.</li>
 *   <li>A 24-deep {@code CaseE} chain stays compact
 *   ({@code < 65,535} constant-pool entries, {@code Loader.check} clean,
 *   exact result).</li>
 * </ul>
 *
 * <p>Run in both modes: {@code java ... ghcjvm.compiler.Wave33ACaseEnterAndDirectBudgetCheck}
 * with default flags and with {@code -Dghcjvm.fastRuntime=true
 * -Dghcjvm.allowUserFfi=true}.
 */
public final class Wave33ACaseEnterAndDirectBudgetCheck {
  private Wave33ACaseEnterAndDirectBudgetCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    localPapInlineCase();
    loopSharedCaseInline();
    enterForCaseReturnRts();
    leafBudgetLoopEmission();
    deepCaseChainCompact();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave33a-case-enter-and-direct-budget-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static boolean isFast() {
    return Boolean.getBoolean("ghcjvm.fastRuntime")
        || Boolean.getBoolean("ghcjvm.allowUserFfi");
  }

  private static String savedProp(String key) {
    return System.getProperty(key);
  }

  private static void restoreProp(String key, String saved) {
    if (saved == null) {
      System.clearProperty(key);
    } else {
      System.setProperty(key, saved);
    }
  }

  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  private static void withBootstrapForce(ThrowingRunnable body) throws Exception {
    withProp("ghcjvm.codegen.importBootstrapForce", "true", body);
  }

  /**
   * The production whole-method frame estimate for {@code e} charged against
   * {@code budget} (remaining budget, or negative on overflow): the exact
   * formula the direct-call gate uses, reached reflectively since the
   * helper is an internal detail.
   */
  private static int slotBound(Expr e, int budget) throws Exception {
    java.lang.reflect.Method m =
        Codegen.class.getDeclaredMethod("exprSlotUpperBound", Expr.class, int.class);
    m.setAccessible(true);
    return (int) m.invoke(null, e, budget);
  }

  private static void withProp(String key, String value, ThrowingRunnable body) throws Exception {
    String saved = savedProp(key);
    System.setProperty(key, value);
    try {
      body.run();
    } finally {
      restoreProp(key, saved);
    }
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  // ------------------------------------------------------- JSTG fixtures

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INTS = List.of(Rep.INT);

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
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

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Bind topThunk(Ident id, Expr body) {
    return new Bind(topBinder(id, LIFTED),
        new Closure("updatable", "none", List.of(), List.of(), body, LIFTED, false));
  }

  private static Ident intBoxId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  }

  private static Constructor intBoxCtor() {
    return new Constructor(intBoxId(), null, 1, 1, INTS, null);
  }

  private static Doc docOf(String module, List<Bind> binds, boolean rec) {
    Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Doc docOfCtors(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * True when some {@code b<N>$direct} method both invokes another
   * same-class {@code b<M>$direct} (the loop body, via its saturated known
   * call) and carries the required slow lane ({@code reqOwner.reqName})
   * with no banned slow lane ({@code banOwner.banName}).
   */
  private static boolean directSelfCallerHas(byte[] bytes, String internal,
      String reqOwner, String reqName, String banOwner, String banName) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().matches("b[0-9]+\\$direct")) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      boolean callsDirect = false;
      boolean hasReq = false;
      boolean hasBan = false;
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv) {
          String o = inv.method().owner().asInternalName();
          String nm = inv.method().name().stringValue();
          if (o.equals(internal) && nm.matches("b[0-9]+\\$direct")) {
            callsDirect = true;
          }
          if (o.equals(reqOwner) && nm.equals(reqName)) {
            hasReq = true;
          }
          if (o.equals(banOwner) && nm.equals(banName)) {
            hasBan = true;
          }
        }
      }
      if (callsDirect && hasReq && !hasBan) {
        return true;
      }
    }
    return false;
  }

  /** True when some {@code b<N>$direct} invokes another same-class {@code b<M>$direct}. */
  private static boolean directInvokesDirect(byte[] bytes, String internalClass) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().matches("b[0-9]+\\$direct")) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(internalClass)
            && inv.method().name().stringValue().matches("b[0-9]+\\$direct")) {
          return true;
        }
      }
    }
    return false;
  }

  // --------------------------------------- Pillar 2: enterForCaseReturn RTS

  private static Fiber returnFramedFiber() {
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void checkFraming(String name, Fiber f, int refs, int words, Info top, int mask) {
    check("w33a: " + name + " leaves ref depth", f.stackDepthRefs() == refs,
        "refs=" + f.stackDepthRefs() + " expected=" + refs);
    check("w33a: " + name + " leaves word depth", f.stackDepthWords() == words,
        "words=" + f.stackDepthWords() + " expected=" + words);
    check("w33a: " + name + " leaves top frame", f.topInfo() == top,
        "top=" + f.topInfo() + " expected=" + top);
    check("w33a: " + name + " leaves mask", f.mask == mask, "mask=" + f.mask);
  }

  /**
   * Direct RTS cover for {@link Thunk#enterForCaseReturn}: direct
   * {@code Con}, direct {@code Pap}, evaluated {@code Thunk}, unevaluated
   * synchronous {@code Thunk}, raising {@code Thunk} ({@code RAISE}), and
   * {@code CONTINUE}-bouncing {@code Thunk}. Synchronous successes leave
   * the WHNF value in {@code f.r[0]} with the return frame still on top;
   * asynchronous outcomes propagate with the explicit stack 100% valid.
   * The forcing paths need the fast runtime; default mode keeps the
   * legacy {@code ENTER} bounce with identical delivery.
   */
  private static void enterForCaseReturnRts() {
    try {
      // (a) direct Con: kill-switchable, no forcing, both modes.
      {
        Fiber f = returnFramedFiber();
        int refs = f.stackDepthRefs();
        int words = f.stackDepthWords();
        Info top = f.topInfo();
        int mask = f.mask;
        Con con = intCon(7);
        int st = Thunk.enterForCaseReturn(f, con);
        check("w33a: direct Con returns RETURN", st == Abi.RETURN, "st=" + st);
        check("w33a: direct Con lands in r[0]", f.r[0] == con, String.valueOf(f.r[0]));
        checkFraming("direct Con", f, refs, words, top, mask);
      }
      // (b) direct Pap: WHNF for poly cases, same contract.
      {
        Fiber f = returnFramedFiber();
        int refs = f.stackDepthRefs();
        int words = f.stackDepthWords();
        Info top = f.topInfo();
        int mask = f.mask;
        Pap pap = Pap.ofFunction(new NopCode("w33a-nop").entry);
        int st = Thunk.enterForCaseReturn(f, pap);
        check("w33a: direct Pap returns RETURN", st == Abi.RETURN, "st=" + st);
        check("w33a: direct Pap lands in r[0]", f.r[0] == pap, String.valueOf(f.r[0]));
        checkFraming("direct Pap", f, refs, words, top, mask);
      }
      // (c) evaluated Thunk: unwraps to the Con without running anything.
      {
        Con con = intCon(9);
        BoxCode body = new BoxCode(con, "w33a-ev");
        Thunk t = Thunk.of0(body.entry);
        t.publish(con);
        Fiber f = returnFramedFiber();
        int refs = f.stackDepthRefs();
        int words = f.stackDepthWords();
        Info top = f.topInfo();
        int mask = f.mask;
        int st = Thunk.enterForCaseReturn(f, t);
        check("w33a: evaluated Thunk returns RETURN", st == Abi.RETURN, "st=" + st);
        check("w33a: evaluated Thunk unwraps to Con", f.r[0] == con, String.valueOf(f.r[0]));
        check("w33a: evaluated Thunk runs nothing", body.runs == 0, "runs=" + body.runs);
        checkFraming("evaluated Thunk", f, refs, words, top, mask);
      }
      // (d) unevaluated synchronous Thunk.
      {
        Con con = intCon(11);
        BoxCode body = new BoxCode(con, "w33a-sync");
        Thunk t = Thunk.of0(body.entry);
        Fiber f = returnFramedFiber();
        int refs = f.stackDepthRefs();
        int words = f.stackDepthWords();
        Info top = f.topInfo();
        int mask = f.mask;
        long fuel = f.fuel;
        int st = Thunk.enterForCaseReturn(f, t);
        if (isFast()) {
          check("w33a: sync Thunk returns RETURN", st == Abi.RETURN, "st=" + st);
          check("w33a: sync Thunk delivers Con", f.r[0] == con, String.valueOf(f.r[0]));
          check("w33a: sync Thunk runs once", body.runs == 1, "runs=" + body.runs);
          check("w33a: sync Thunk debits fuel", f.fuel < fuel, "fuel=" + f.fuel);
          checkFraming("sync Thunk", f, refs, words, top, mask);
          check("w33a: sync Thunk publishes", t.unwrapWhnfOrNull() == con,
              String.valueOf(t.unwrapWhnfOrNull()));
          int st2 = Thunk.enterForCaseReturn(f, t);
          check("w33a: published Thunk takes the fast path",
              st2 == Abi.RETURN && f.r[0] == con && body.runs == 1,
              "st=" + st2 + " r0=" + f.r[0] + " runs=" + body.runs);
        } else {
          check("w33a: default mode bounces sync Thunk with ENTER", st == Abi.ENTER, "st=" + st);
          check("w33a: default mode keeps target in r[0]", f.r[0] == t,
              String.valueOf(f.r[0]));
        }
      }
      // (e) raising Thunk: RAISE propagates with the update frame intact.
      {
        RaiseCode rc = new RaiseCode();
        Thunk t = Thunk.of0(rc.entry);
        Fiber f = returnFramedFiber();
        int refs = f.stackDepthRefs();
        int words = f.stackDepthWords();
        int st = Thunk.enterForCaseReturn(f, t);
        if (isFast()) {
          check("w33a: raising Thunk propagates RAISE", st == Abi.RAISE, "st=" + st);
          check("w33a: raising Thunk keeps the update frame",
              f.topInfo() == ThunkUpdate.frame(), String.valueOf(f.topInfo()));
          check("w33a: raising Thunk stacks (updatee, frame)",
              f.stackDepthRefs() == refs + 2 && f.stackDepthWords() == words,
              "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
        } else {
          check("w33a: default mode bounces raising Thunk with ENTER", st == Abi.ENTER,
              "st=" + st);
        }
      }
      // (f) CONTINUE-bouncing Thunk: status propagates with the frame intact.
      {
        Thunk t = Thunk.of0(new ContinueCode().entry);
        Fiber f = returnFramedFiber();
        int refs = f.stackDepthRefs();
        int words = f.stackDepthWords();
        int st = Thunk.enterForCaseReturn(f, t);
        if (isFast()) {
          check("w33a: bouncing Thunk propagates CONTINUE", st == Abi.CONTINUE, "st=" + st);
          check("w33a: bouncing Thunk keeps the update frame",
              f.topInfo() == ThunkUpdate.frame(), String.valueOf(f.topInfo()));
          check("w33a: bouncing Thunk stacks (updatee, frame)",
              f.stackDepthRefs() == refs + 2 && f.stackDepthWords() == words,
              "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
        } else {
          check("w33a: default mode bounces CONTINUE Thunk with ENTER", st == Abi.ENTER,
              "st=" + st);
        }
      }
      // (g) kill switch: direct Con falls back to the legacy ENTER shape.
      {
        String prev = savedProp("ghcjvm.rts.directThunkForce");
        System.setProperty("ghcjvm.rts.directThunkForce", "false");
        Thunk.refreshDirectThunkForceFlag();
        try {
          Fiber f = returnFramedFiber();
          Con con = intCon(13);
          int st = Thunk.enterForCaseReturn(f, con);
          check("w33a: killed switch bounces direct Con with ENTER", st == Abi.ENTER, "st=" + st);
          check("w33a: killed switch keeps target in r[0]", f.r[0] == con,
              String.valueOf(f.r[0]));
        } finally {
          restoreProp("ghcjvm.rts.directThunkForce", prev);
          Thunk.refreshDirectThunkForceFlag();
        }
      }
    } catch (Throwable t) {
      check("w33a: enterForCaseReturn RTS", false, String.valueOf(t));
    }
  }

  // ---------------------------------- Pillar 1b: loop shared-case inline

  private static Ident nilId() {
    return conIdent("u", "W33B", "Nil");
  }

  private static Ident consId() {
    return conIdent("u", "W33B", "Cons");
  }

  private static long t2Expected(List<Long> elems) {
    long acc = 0;
    for (long y : elems) {
      long c = y + 10;
      long d = c + 1;
      long rv = (acc + c) + d;
      acc = rv + 1 + 2 + 3;
    }
    return acc;
  }

  /**
   * The {@code sff_jloop} Cause 1b shape: a self-tail-recursive loop whose
   * Cons-branch case measures over the 48-node Wave 9 budget but under the
   * 96-node loop budget, carrying a two-word partial-application
   * {@code Pap} applied through a higher-order wrapper. Post-fix the loop
   * case takes the tier-2 shared lane (slow lane {@code forceDirect})
   * inside {@code b<N>$direct}; pre-fix it declined into
   * {@code enterThenCase} (no {@code forceDirect} in the loop body).
   */
  private static void loopSharedCaseInline() {
    try {
      Ident xs = lid("w33b-xs");
      Ident acc = lid("w33b-acc");
      Ident y = lid("w33b-y");
      Ident ys = lid("w33b-ys");
      Ident n = lid("w33b-n");
      Ident c = lid("w33b-c");
      Ident d = lid("w33b-d");
      Ident q = lid("w33b-q");
      Ident k = lid("w33b-k");
      Ident t1 = lid("w33b-t1");
      Ident t2 = lid("w33b-t2");
      Ident rv = lid("w33b-rv");
      Ident p1 = lid("w33b-p1");
      Ident p2 = lid("w33b-p2");
      Ident p3 = lid("w33b-p3");
      Ident rb = lid("w33b-rb");
      Ident go = gid("u", "W33B", "go");
      Ident add2 = gid("u", "W33B", "add2");
      Ident apply1 = gid("u", "W33B", "apply1");
      // pw = \q -> case q of I# k -> case k +# c of t1 -> case t1 +# d of t2 -> I# t2
      Expr pwLeaf = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(t1), new VarArg(d)), INTS, null),
          localBinder(t2, INTS), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(intBoxId(), List.of(new VarArg(t2)), List.of(INTS)))));
      Expr pwMid = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(k), new VarArg(c)), INTS, null),
          localBinder(t1, INTS), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), pwLeaf)));
      Expr pwBody = new CaseE(new App(q, List.of()), localBinder(lid("w33b-qb"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", intBoxId(), null, List.of(localBinder(k, INTS)), pwMid)));
      Bind pwBind = new Bind(localBinder(lid("w33b-pw"), LIFTED),
          new Closure("reentrant", "none", List.of(c, d), List.of(localBinder(q, LIFTED)), pwBody,
              LIFTED, false));
      // case apply1 pw acc of I# rv -> pad -> go ys rb
      Expr backPad = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(p2), new LitArg(intLit("3"))), INTS, null),
          localBinder(p3, INTS), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new LetE(false, false,
                  List.of(new Bind(localBinder(rb, LIFTED),
                      new ConRhs("none", intBoxId(), List.of(new VarArg(p3)), List.of()))),
                  new App(go, List.of(new VarArg(ys), new VarArg(rb)))))));
      Expr midPad = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(p1), new LitArg(intLit("2"))), INTS, null),
          localBinder(p2, INTS), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), backPad)));
      Expr frontPad = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(rv), new LitArg(intLit("1"))), INTS, null),
          localBinder(p1, INTS), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), midPad)));
      Expr caseApply = new CaseE(new App(apply1, List.of(new VarArg(lid("w33b-pw")), new VarArg(acc))),
          localBinder(lid("w33b-ab"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", intBoxId(), null, List.of(localBinder(rv, INTS)), frontPad)));
      LetE pwLet = new LetE(false, false, List.of(pwBind), caseApply);
      Expr caseD = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(c), new LitArg(intLit("1"))), INTS, null),
          localBinder(d, INTS), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), pwLet)));
      Expr caseC = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(n), new LitArg(intLit("10"))), INTS, null),
          localBinder(c, INTS), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), caseD)));
      Expr bigCase = new CaseE(new App(y, List.of()), localBinder(lid("w33b-yb"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", intBoxId(), null, List.of(localBinder(n, INTS)), caseC)));
      Expr spine = new CaseE(new App(xs, List.of()), localBinder(lid("w33b-xb"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(
              new Alt("data", nilId(), null, List.of(), new App(acc, List.of())),
              new Alt("data", consId(), null,
                  List.of(localBinder(y, LIFTED), localBinder(ys, LIFTED)), bigCase)));
      int cost = Wave9Region.countNodesFull(spine, 96);
      System.out.println("w33b loop spine cost = " + cost);
      check("w33a: loop spine exceeds the 48-node non-loop budget", cost > 48, "cost=" + cost);
      check("w33a: loop spine fits the 96-node loop budget", cost <= 96, "cost=" + cost);
      Ident p = lid("w33b-ap");
      Ident qq = lid("w33b-aq");
      Ident mm = lid("w33b-am");
      Ident kk = lid("w33b-ak");
      Ident ss = lid("w33b-as");
      Expr addInner = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(mm), new VarArg(kk)), INTS, null),
          localBinder(ss, INTS), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(intBoxId(), List.of(new VarArg(ss)), List.of(INTS)))));
      Expr addBody = new CaseE(new App(p, List.of()), localBinder(lid("w33b-ab2"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", intBoxId(), null, List.of(localBinder(mm, INTS)), addInner)));
      // add2 is referenced only to keep the module realistic; the loop uses apply1.
      Bind add2Bind = fun(add2, List.of(localBinder(p, LIFTED), localBinder(qq, LIFTED)), LIFTED,
          new CaseE(new App(qq, List.of()), localBinder(lid("w33b-ab3"), LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", intBoxId(), null, List.of(localBinder(kk, INTS)), addBody))));
      Ident h = lid("w33b-h");
      Ident z = lid("w33b-z");
      Bind apply1Bind = fun(apply1, List.of(localBinder(h, LIFTED), localBinder(z, LIFTED)), LIFTED,
          new App(h, List.of(new VarArg(z))));
      Bind goBind = fun(go, List.of(localBinder(xs, LIFTED), localBinder(acc, LIFTED)), LIFTED,
          spine);
      Map<String, Constructor> ctors = new LinkedHashMap<>();
      ctors.put(intBoxId().key(), intBoxCtor());
      ctors.put(nilId().key(), new Constructor(nilId(), null, 0, 0, List.of(), null));
      ctors.put(consId().key(),
          new Constructor(consId(), null, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
      Compiled cc = compileSingle(docOfCtors("W33B", List.of(add2Bind, apply1Bind, goBind), true, ctors));
      checkLoader(cc, "loop module");
      check("w33a: loop module emits $direct entries", !directMethodNames(cc.bytes()).isEmpty(),
          "methods=" + directMethodNames(cc.bytes()));
      // go's $direct is the only one invoking another same-class $direct
      // (the saturated apply1 call inside the loop body). It must carry
      // the tier-2 slow lanes (forceDirect) with no enterThenCase slow
      // lane (enterForCaseReturn): both the spine case (over 48, at most
      // 96 nodes) and the Cons-branch case fit the 96-node loop budget.
      // Pre-fix both declined into enterThenCase (48-node cap), so the
      // loop body kept the unconditional bounce.
      check("w33a: loop $direct inlines the wide cases without bouncing",
          directSelfCallerHas(cc.bytes(), cc.cg().className,
              "ghcjvm/rts/Thunk", "forceDirect",
              "ghcjvm/rts/Thunk", "enterForCaseReturn"),
          "no inlining loop $direct body");
      check("w33a: loop calls stay inside $direct entries",
          directInvokesDirect(cc.bytes(), cc.cg().className),
          "methods=" + directMethodNames(cc.bytes()));
      // Run over [1,2,3] built in JSTG (a dummy-arg function keeps the link shape uniform).
      Ident xsTop = gid("u", "W33B", "mkXs");
      Ident b1 = lid("w33b-b1");
      Ident b2 = lid("w33b-b2");
      Ident b3 = lid("w33b-b3");
      Ident lNil = lid("w33b-lnil");
      Ident l3 = lid("w33b-l3");
      Ident l2 = lid("w33b-l2");
      Ident l1 = lid("w33b-l1");
      // Non-recursive lets admit each RHS only against the outer scope, so
      // the list spine is built with nested lets (innermost bind first).
      Expr mkList = new App(l1, List.of());
      mkList = new LetE(false, false,
          List.of(new Bind(localBinder(l1, LIFTED), new ConRhs("none", consId(),
              List.of(new VarArg(b1), new VarArg(l2)), List.of()))),
          mkList);
      mkList = new LetE(false, false,
          List.of(new Bind(localBinder(l2, LIFTED), new ConRhs("none", consId(),
              List.of(new VarArg(b2), new VarArg(l3)), List.of()))),
          mkList);
      mkList = new LetE(false, false,
          List.of(new Bind(localBinder(l3, LIFTED), new ConRhs("none", consId(),
              List.of(new VarArg(b3), new VarArg(lNil)), List.of()))),
          mkList);
      mkList = new LetE(false, false,
          List.of(new Bind(localBinder(b3, LIFTED),
              new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("3"))), List.of()))),
          mkList);
      mkList = new LetE(false, false,
          List.of(new Bind(localBinder(b2, LIFTED),
              new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("2"))), List.of()))),
          mkList);
      mkList = new LetE(false, false,
          List.of(new Bind(localBinder(b1, LIFTED),
              new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("1"))), List.of()))),
          mkList);
      mkList = new LetE(false, false,
          List.of(new Bind(localBinder(lNil, LIFTED),
              new ConRhs("none", nilId(), List.of(), List.of()))),
          mkList);
      Bind mkXsBind = fun(xsTop, List.of(localBinder(lid("w33b-dummy"), LIFTED)), LIFTED, mkList);
      Compiled full = compileSingle(
          docOfCtors("W33B", List.of(add2Bind, apply1Bind, goBind, mkXsBind), true, ctors));
      checkLoader(full, "loop module with list");
      Info entry = linkSingle(full, "W33B", "go", 2, List.of("lifted", "lifted"),
          List.of("lifted"));
      Info xsEntry = linkSingle(full, "W33B", "mkXs", 1, List.of("lifted"), List.of("lifted"));
      Fiber fx = freshFiber();
      if (!fx.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + fx.faultMessage());
      }
      fx.pushInfo(Stop.frame(0, 1));
      fx.r[0] = intCon(0);
      fx.next = xsEntry;
      int xsStatus = pump(fx);
      if (!(xsStatus == Abi.DONE && fx.r[0] instanceof Con)) {
        check("w33a: loop list builds", false, "status=" + xsStatus + " r0=" + fx.r[0]);
        return;
      }
      Object list = fx.r[0];
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 2));
      f.r[0] = list;
      f.r[1] = intCon(0);
      f.next = entry;
      int status = pump(f);
      long expected = t2Expected(List.of(1L, 2L, 3L));
      check("w33a: loop over [1,2,3] runs exact",
          status == Abi.DONE && f.r[0] instanceof Con c0 && conWord(c0) == expected,
          "status=" + status + " r0=" + f.r[0] + " expected=" + expected + " fault="
              + f.faultMessage());
    } catch (Throwable t) {
      check("w33a: loop shared case", false, String.valueOf(t));
    }
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileSingle(Doc doc) throws Exception {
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

  private static Compiled compileDoc(Doc doc, Map<String, Doc> extraModules) throws Exception {
    Map<String, Doc> all = new LinkedHashMap<>();
    all.put(doc.module(), doc);
    if (extraModules != null) {
      all.putAll(extraModules);
    }
    Admission admission = new Admission(all);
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

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w33a: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w33a: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static Info linkSingle(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  /** True when any method of the class invokes {@code ownerSlash.name}. */
  private static boolean anyMethodInvokes(byte[] bytes, String ownerSlash, String name)
      throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(ownerSlash)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  /**
   * True when the single {@code $direct} method invoking {@code probeOwner.probeName}
   * (restricted to methods also invoking {@code requireOwner.requireName}) never
   * invokes {@code ownerSlash.name}. Used to isolate one function's
   * {@code $direct} body (e.g. the local Pap's) from sibling entries that
   * legitimately keep the legacy shape.
   */
  private static boolean directCallerAvoids(byte[] bytes, String internalClass,
      String probeOwner, String probeName, String requireOwner, String requireName,
      String ownerSlash, String name) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    boolean found = false;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().matches("b[0-9]+\\$direct")) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      boolean probes = false;
      boolean requires = false;
      boolean avoids = true;
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv) {
          String o = inv.method().owner().asInternalName();
          String nm = inv.method().name().stringValue();
          if (o.equals(probeOwner) && nm.equals(probeName)) {
            probes = true;
          }
          if (o.equals(requireOwner) && nm.equals(requireName)) {
            requires = true;
          }
          if (o.equals(ownerSlash) && nm.equals(name)) {
            avoids = false;
          }
        }
      }
      if (probes && requires && avoids) {
        found = true;
      }
    }
    return found;
  }

  /** Names of all {@code b<N>$direct} methods in the class. */
  private static List<String> directMethodNames(byte[] bytes) throws Exception {
    List<String> names = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      String nm = m.methodName().stringValue();
      if (nm.matches("b[0-9]+\\$direct")) {
        names.add(nm);
      }
    }
    return names;
  }

  /** True when {@code methodRegex} invokes {@code ownerSlash.name}. */
  private static boolean methodInvokes(byte[] bytes, String methodRegex,
      String ownerSlash, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().matches(methodRegex)) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(ownerSlash)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  /** Max {@code maxLocals} over all {@code b<N>$direct} methods. */
  private static int directMaxLocals(byte[] bytes) throws Exception {
    int max = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().matches("b[0-9]+\\$direct")) {
        continue;
      }
      if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
        max = Math.max(max, attr.maxLocals());
      }
    }
    return max;
  }

  /** Number of entries in the class constant pool. */
  private static int constantPoolSize(byte[] bytes) throws Exception {
    return ClassFile.of().parse(bytes).constantPool().size();
  }

  private static Info intBoxInfo() {
    return Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  }

  private static Con intCon(long v) {
    return Con.make(intBoxInfo(), new long[] {v}, new Object[0]);
  }

  private static long conWord(Object o) {
    if (o instanceof Con.W1 w) {
      return w.w0;
    }
    throw new IllegalStateException("not I#: " + o);
  }

  // ------------------------------------------------------- RTS fixtures

  /** Thunk body returning a preset value while counting evaluations. */
  private static final class BoxCode extends Code {
    final Info entry;
    final Object value;
    int runs;

    BoxCode(Object value, String name) {
      this.value = value;
      this.entry = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Thunk body raising a payload like a synchronous {@code raise#}. */
  private static final class RaiseCode extends Code {
    final Info entry = Info.thunk(this, 0, "w33a-raise");
    final Object payload = new Object();

    @Override
    public int run(int label, Fiber f) {
      return f.raiseUser(payload);
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Thunk body answering {@code CONTINUE} like a tail transfer via f.next. */
  private static final class ContinueCode extends Code {
    final Info entry = Info.thunk(this, 0, "w33a-continue");

    @Override
    public int run(int label, Fiber f) {
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Trivial function entry for direct-Pap probes (never executed). */
  private static final class NopCode extends Code {
    final Info entry;

    NopCode(String name) {
      this.entry = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  // --------------------------------------- Pillar 1a: local Pap inline case

  /**
   * The {@code higher-order-pap} Cause 1a shape: a local {@code FunPlan}
   * {@code Pap} (used as a value, so never a known local function)
   * allocated inside an {@code enterReturnBlock} (the {@code case t}
   * scrutinee sits in non-tail position). Its body ({@code \x -> case x
   * of I# n -> case y of I# m -> I# (n +# m)}, only a dozen AST nodes)
   * must dispatch both unboxings inline: with the standalone
   * {@code fm.allowInlineCase} re-arm the tier-1 slow lane is
   * {@code forceDirect}, and no {@code enterForCaseReturn} call remains in
   * the Pap's {@code $direct} body.
   */
  private static void localPapInlineCase() {
    try {
      Ident x = lid("w33a-fx");
      Ident y = lid("w33a-fy");
      Ident n = lid("w33a-fn");
      Ident m = lid("w33a-fm2");
      Ident s = lid("w33a-fs");
      Expr addBody = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(n), new VarArg(m)), INTS, null),
          localBinder(s, INTS),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(intBoxId(), List.of(new VarArg(s)), List.of(INTS)))));
      Expr fInner = new CaseE(new App(y, List.of()), localBinder(lid("w33a-fb2"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", intBoxId(), null, List.of(localBinder(m, INTS)), addBody)));
      Expr fBody = new CaseE(new App(x, List.of()), localBinder(lid("w33a-fb"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", intBoxId(), null, List.of(localBinder(n, INTS)), fInner)));
      Bind fBind = new Bind(localBinder(lid("w33a-f"), LIFTED),
          new Closure("reentrant", "none", List.of(y), List.of(localBinder(x, LIFTED)), fBody,
              LIFTED, false));
      Bind fiveBind = new Bind(localBinder(lid("w33a-five"), LIFTED),
          new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("5"))), List.of()));
      Ident app2 = gid("u", "W33A", "app2");
      Expr callApp2 = new App(app2,
          List.of(new VarArg(lid("w33a-f")), new VarArg(lid("w33a-five"))));
      LetE innerLet = new LetE(false, false, List.of(fBind, fiveBind), callApp2);
      Ident t = gid("u", "W33A", "t");
      Expr innerCase = new CaseE(new App(t, List.of()), localBinder(y, LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", intBoxId(), null,
              List.of(localBinder(lid("w33a-yu"), INTS)), innerLet)));
      Ident r = lid("w33a-r");
      Expr mainBody = new CaseE(innerCase, localBinder(lid("w33a-w"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", intBoxId(), null, List.of(localBinder(r, INTS)),
              new ConE(intBoxId(), List.of(new VarArg(r)), List.of(INTS)))));
      Ident g = lid("w33a-g");
      Ident z = lid("w33a-z");
      Bind app2Bind = fun(app2, List.of(localBinder(g, LIFTED), localBinder(z, LIFTED)), LIFTED,
          new App(g, List.of(new VarArg(z))));
      Bind tBind = topThunk(t,
          new ConE(intBoxId(), List.of(new LitArg(intLit("41"))), List.of(INTS)));
      Bind mainBind = fun(gid("u", "W33A", "main2"), List.of(localBinder(lid("w33a-arg"), LIFTED)),
          LIFTED, mainBody);
      Compiled c = compileSingle(docOf("W33A", List.of(app2Bind, tBind, mainBind), true));
      checkLoader(c, "local-pap module");
      check("w33a: local-pap module emits $direct entries",
          !directMethodNames(c.bytes()).isEmpty(),
          "methods=" + directMethodNames(c.bytes()));
      check("w33a: local-pap module uses enterForCaseReturn on the slow lane",
          anyMethodInvokes(c.bytes(), "ghcjvm/rts/Thunk", "enterForCaseReturn"),
          "missing slow-lane call");
      check("w33a: local Pap $direct takes the forceDirect lane without enterForCaseReturn",
          directCallerAvoids(c.bytes(), c.cg().className,
              "ghcjvm/rts/Thunk", "forceDirect",
              "ghcjvm/rts/Thunk", "forceDirect",
              "ghcjvm/rts/Thunk", "enterForCaseReturn"),
          "no $direct body with forceDirect-only shape");
      Info entry = linkSingle(c, "W33A", "main2", 1, List.of("lifted"), List.of("lifted"));
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = intCon(0);
      f.next = entry;
      int status = pump(f);
      check("w33a: local-pap program runs exact", status == Abi.DONE && conWord(f.r[0]) == 46L,
          "status=" + status + " r0=" + f.r[0] + " fault=" + f.faultMessage());
    } catch (Throwable t) {
      check("w33a: local pap inline case", false, String.valueOf(t));
    }
  }

  // ----------------------------------- Pillar 3: leaf-budget wide loop

  private static final String W33C_POP = "$fBitsWord64_$cpopCount";
  private static final String W33C_CLZ = "$fFiniteBitsWord64_$ccountLeadingZeros";
  private static final String W33C_CTZ = "$fFiniteBitsWord64_$ccountTrailingZeros";
  private static final String W33C_SWAP = "byteSwap64";

  private static Ident w33cWordFun(String name) {
    return gid("ghc-internal", "GHC.Internal.Word", name);
  }

  /**
   * The {@code word-bitops:wrapper} shape: a self-tail-recursive loop whose
   * frame sits past the old 192-slot budget (an 11-deep {@code remInt#}
   * chain ahead of the wrapper nest, each level charging
   * {@code 2 * args + 2 * results + 4} plus its case header) but inside the
   * widened 384-slot budget and the 256-slot leaf-call headroom. The four
   * word-bit wrappers stay separate functions served in {@code $direct}
   * (proved via the WHNF-conditional fork exactly like Wave 32D), and the
   * loop computes the exact reference output.
   */
  private static void leafBudgetLoopEmission() {
    try {
      withBootstrapForce(() -> {
      Ident acc = lid("w33c-acc");
      Ident n = lid("w33c-n");
      Ident m = lid("w33c-m");
      Ident fPop = lid("w33c-fa");
      Ident fClz = lid("w33c-fb");
      Ident fCtz = lid("w33c-fc");
      Ident fSwap = lid("w33c-fd");
      Expr nest = new CaseE(new App(gid("u", "W33C", "wrapPop"), List.of(new VarArg(acc))),
          localBinder(lid("w33c-p"), LIFTED),
          new AltType("alg", 1, null, Rep.LIFTED),
          List.of(new Alt("default", null, null, List.of(),
              new CaseE(new App(gid("u", "W33C", "wrapClz"), List.of(new VarArg(lid("w33c-p")))),
                  localBinder(lid("w33c-c"), LIFTED),
                  new AltType("alg", 1, null, Rep.LIFTED),
                  List.of(new Alt("default", null, null, List.of(),
                      new CaseE(
                          new App(gid("u", "W33C", "wrapCtz"), List.of(new VarArg(lid("w33c-c")))),
                          localBinder(lid("w33c-t"), LIFTED),
                          new AltType("alg", 1, null, Rep.LIFTED),
                          List.of(new Alt("default", null, null, List.of(),
                              new CaseE(
                                  new App(gid("u", "W33C", "wrapSwap"),
                                      List.of(new VarArg(lid("w33c-t")))),
                                  localBinder(lid("w33c-s"), LIFTED),
                                  new AltType("alg", 1, null, Rep.LIFTED),
                                  List.of(new Alt("default", null, null, List.of(),
                                      new CaseE(
                                          new OpE(primop("-#"),
                                              List.of(new VarArg(n), new LitArg(intLit("1"))),
                                              INTS, null),
                                          localBinder(m, INTS),
                                          new AltType("prim", 0, null, Rep.INT),
                                          List.of(new Alt("default", null, null, List.of(),
                                              new App(gid("u", "W33C", "go"),
                                                  List.of(new VarArg(lid("w33c-s")),
                                                      new VarArg(m))))))))))))))))));
      // Wide pad: an 11-deep remInt# chain ahead of the wrapper nest. The
      // pad runs first so every wrapper call site already sees 160+
      // monotonic locals (the legacy direct-call gate declines) while the
      // whole-body estimate stays inside the widened 384 budget (the old
      // 192 budget rejects it) and the 256 leaf-call headroom admits the
      // frame-free wrapper calls. Non-zero literal divisors keep it total.
      int[] divisors = {
        3, 5, 7, 9, 11, 13, 15, 17, 19, 21, 23, 25, 27, 29, 31, 33, 35, 37, 39, 41, 43, 45
      };
      Expr pad = nest;
      for (int i = divisors.length - 1; i >= 0; i--) {
        Ident prev = (i == 0) ? n : lid("w33c-u" + (i - 1));
        Ident cur = lid("w33c-u" + i);
        pad = new CaseE(
            new OpE(primop("remInt#"),
                List.of(new VarArg(prev), new LitArg(intLit(Integer.toString(divisors[i])))),
                INTS, null),
            localBinder(cur, INTS),
            new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(), pad)));
      }
      Expr goBody = new CaseE(
          new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INTS, null),
          localBinder(lid("w33c-t0"), INTS),
          new AltType("prim", 0, null, Rep.INT),
          List.of(
              new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
              new Alt("default", null, null, List.of(), pad)));
      Ident go = gid("u", "W33C", "go");
      List<Bind> binds = new ArrayList<>();
      binds.add(fun(gid("u", "W33C", "mkW"), List.of(localBinder(lid("w33c-w"), INTS)), LIFTED,
          new ConE(w33cW64Id(), List.of(new VarArg(lid("w33c-w"))), List.of(INTS))));
      binds.add(w33cWrap("wrapPop", W33C_POP, fPop));
      binds.add(w33cWrap("wrapClz", W33C_CLZ, fClz));
      binds.add(w33cWrap("wrapCtz", W33C_CTZ, fCtz));
      binds.add(w33cWrap("wrapSwap", W33C_SWAP, fSwap));
      binds.add(fun(go, List.of(localBinder(acc, LIFTED), localBinder(n, INTS)), LIFTED, goBody));
      Map<String, Constructor> ctors = new LinkedHashMap<>();
      ctors.put(w33cW64Id().key(), w33cW64());
      ctors.put(intBoxId().key(), intBoxCtor());
      Map<String, External> externals = new LinkedHashMap<>();
      for (String op : List.of(W33C_POP, W33C_CLZ, W33C_CTZ, W33C_SWAP)) {
        externals.put(w33cWordFun(op).key(), w33cExternal(op));
      }
      Doc stubs = w33cStubModule(List.of(W33C_POP, W33C_CLZ, W33C_CTZ, W33C_SWAP));
      Map<String, Doc> extra = Map.of(stubs.module(), stubs, "W33C",
          new Doc("u", "W33C", List.of(), new ArrayList<Item>(List.of(new BindGroup(true, binds))),
              ctors, Map.of(), externals,
              new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of())));
      Compiled on = compileDoc(extra.get("W33C"), extra);
      checkLoader(on, "wide loop module");
      int maxLocals = directMaxLocals(on.bytes());
      System.out.println("w33c wide-loop maxLocals = " + maxLocals);
      check("w33a: wide loop fits the widened 448-slot budget", maxLocals < 448,
          "maxLocals=" + maxLocals);
      // The production frame estimate for the loop body (same formula the
      // gate uses; go has 2 formals and no free variables, hence base 6):
      // it must overflow the old 192 budget yet fit the widened 448 budget.
      int est448 = slotBound(goBody, 448 - 6);
      int est192 = slotBound(goBody, 192 - 6);
      System.out.println("w33c estimate: remaining448=" + est448 + " remaining192=" + est192);
      check("w33a: wide loop exceeds the old 192-slot estimate", est192 < 0, "rem=" + est192);
      check("w33a: wide loop fits the widened 448-slot estimate", est448 >= 0, "rem=" + est448);
      check("w33a: wide loop keeps a $direct entry", !directMethodNames(on.bytes()).isEmpty(),
          "methods=" + directMethodNames(on.bytes()));
      check("w33a: wide loop proves wrapper args WHNF",
          anyMethodInvokes(on.bytes(), "ghcjvm/rts/Thunk", "isWhnfCon"),
          "missing WHNF-conditional fork");
      String internal = on.cg().className;
      java.util.Set<String> callees = whnfForkCallees(on.bytes(), internal);
      System.out.println("w33c WHNF-fork $direct callees = " + callees);
      check("w33a: wide loop serves all 4 wrappers via $direct calls", callees.size() == 4,
          "callees=" + callees);
      // Exact run: replicate the W32D loop semantics.
      Map<String, byte[]> files = new LinkedHashMap<>();
      files.put(on.cg().className + ".class", on.bytes());
      files.put(on.cg().className + ".link.json",
          on.cg().manifest(on.order()).getBytes(StandardCharsets.UTF_8));
      Compiled stubC = compileDoc(stubs, extra);
      files.put(stubC.cg().className + ".class", stubC.bytes());
      files.put(stubC.cg().className + ".link.json",
          stubC.cg().manifest(stubC.order()).getBytes(StandardCharsets.UTF_8));
      Info[] pair = new Linker(files).linkUnion("W33C", "mkW", 1,
          List.of("int"), List.of("lifted"), "W33C", "go", 2,
          List.of("lifted", "int"), List.of("lifted"));
      long[] edges = {0L, 1L, -1L, 0x0123456789ABCDEFL};
      int[] counts = {0, 1, 3};
      for (long v : edges) {
        Object box = runW33cMkW(pair[0], v).r[0];
        for (int nn : counts) {
          Fiber got = runW33cGo(pair[1], box, nn);
          long expected = w33cExpected(v, nn);
          check("w33a: wide loop(" + v + "," + nn + ") exact",
              got.r[0] instanceof Con.W1 cw && cw.w0 == expected,
              "got=" + got.r[0] + " expected=" + expected);
        }
      }
      });
    } catch (Throwable t) {
      check("w33a: leaf budget loop", false, String.valueOf(t));
    }
  }

  /**
   * Distinct same-class {@code b<M>$direct} targets invoked from a
   * {@code b<N>$direct} method that forks on {@code Thunk.isWhnfCon} (the
   * WHNF-conditional wrapper service shape). The loop body is the only such
   * forker; its four wrapper targets prove every wrapper call runs as a
   * direct {@code $direct} invoke.
   */
  private static java.util.Set<String> whnfForkCallees(byte[] bytes, String internal)
      throws Exception {
    java.util.Set<String> out = new java.util.TreeSet<>();
    for (MethodModel mm : ClassFile.of().parse(bytes).methods()) {
      if (!mm.methodName().stringValue().matches("b[0-9]+\\$direct")) {
        continue;
      }
      if (mm.code().isEmpty()) {
        continue;
      }
      boolean forks = false;
      for (CodeElement el : mm.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/Thunk")
            && inv.method().name().stringValue().equals("isWhnfCon")) {
          forks = true;
          break;
        }
      }
      if (!forks) {
        continue;
      }
      for (CodeElement el : mm.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(internal)
            && inv.method().name().stringValue().matches("b[0-9]+\\$direct")) {
          out.add(inv.method().name().stringValue());
        }
      }
    }
    return out;
  }

  private static Bind w33cWrap(String wrapName, String opName, Ident formal) {
    return fun(gid("u", "W33C", wrapName), List.of(localBinder(formal, LIFTED)), LIFTED,
        new App(w33cWordFun(opName), List.of(new VarArg(formal))));
  }

  private static Ident w33cW64Id() {
    return conIdent("ghc-internal", "GHC.Internal.Word", "W64#");
  }

  private static Constructor w33cW64() {
    return new Constructor(w33cW64Id(), null, 1, 1, List.of(Rep.INT), null);
  }

  private static External w33cExternal(String name) {
    return new External(w33cWordFun(name), 1, "function", "", LIFTED, false);
  }

  private static Doc w33cStubModule(List<String> opNames) {
    Ident a = lid("w33cB-a");
    List<Bind> binds = new ArrayList<>();
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(w33cW64Id().key(), w33cW64());
    for (String name : opNames) {
      ConE slow = new ConE(w33cW64Id(), List.of(new LitArg(intLit("57005"))), List.of(INTS));
      binds.add(fun(w33cWordFun(name), List.of(localBinder(a, LIFTED)), LIFTED, slow));
    }
    return new Doc("ghc-internal", "GHC.Internal.Word", List.of(),
        new ArrayList<Item>(List.of(new BindGroup(false, binds))), ctors, Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static long w33cStep(long a) {
    long p = Long.bitCount(a);
    long l = Long.numberOfLeadingZeros(p);
    long t = Long.numberOfTrailingZeros(l);
    return Long.reverseBytes(t);
  }

  private static long w33cExpected(long v, int n) {
    long a = v;
    for (int i = 0; i < n; i++) {
      a = w33cStep(a);
    }
    return a;
  }

  private static Fiber runW33cMkW(Info entry, long word) throws Exception {
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    f.w[0] = word;
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f;
  }

  private static Fiber runW33cGo(Info entry, Object acc, long n) throws Exception {
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = acc;
    f.w[0] = n;
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f;
  }

  // --------------------------------------- Pillar 3: deep chain compact

  /**
   * A 24-deep {@code CaseE} chain: every level scrutinizes an unevaluated
   * (then evaluated) thunk in non-tail position, so each level takes the
   * {@code enterThenCase} return-block lane. The chain must stay O(N):
   * with the cold-fallback guard the cold copies never re-inline, so the
   * class stays far under the 64 KiB / 65,535-entry limits and computes the
   * exact depth.
   */
  private static void deepCaseChainCompact() {
    try {
      Ident t = gid("u", "W33D", "t");
      Expr chain = new ConE(intBoxId(), List.of(new LitArg(intLit("24"))), List.of(INTS));
      for (int i = 0; i < 24; i++) {
        Expr scrut = new App(t, List.of());
        chain = new CaseE(scrut, localBinder(lid("w33d-x" + i), LIFTED),
            new AltType("alg", 0, null, null),
            List.of(new Alt("default", null, null, List.of(), chain)));
      }
      Bind tBind = topThunk(t,
          new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INTS)));
      Bind mainBind = fun(gid("u", "W33D", "main24"),
          List.of(localBinder(lid("w33d-arg"), LIFTED)), LIFTED, chain);
      Compiled c = compileSingle(docOf("W33D", List.of(tBind, mainBind), true));
      checkLoader(c, "deep chain module");
      int cp = constantPoolSize(c.bytes());
      System.out.println("w33d deep-chain CP entries = " + cp);
      check("w33a: 24-deep chain stays compact", cp < 65535, "cp=" + cp);
      Info entry = linkSingle(c, "W33D", "main24", 1, List.of("lifted"), List.of("lifted"));
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = intCon(0);
      f.next = entry;
      int status = pump(f);
      check("w33a: 24-deep chain runs exact",
          status == Abi.DONE && f.r[0] instanceof Con.W1 cw && cw.w0 == 24L,
          "status=" + status + " r0=" + f.r[0] + " fault=" + f.faultMessage());
    } catch (Throwable t) {
      check("w33a: deep case chain", false, String.valueOf(t));
    }
  }
}
