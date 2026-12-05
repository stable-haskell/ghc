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
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OptFacts;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.DemandThunkElisionPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * {@code strict-actual-prefetch} wrapper-binder representation check.
 *
 * <p>The prefetch rule wraps a demanded call site {@code case (F y) of
 * b[int] { ... }} (lifted variable actual {@code y}, unboxed site binder)
 * as {@code case y of w { default -> case (F y) of b ... }}. The wrapper
 * scrutinizes the actual, so its binder must carry the actual's
 * representations; reusing the site binder's unboxed reps binds a lifted
 * scrutinee as unboxed and emits an ill-typed local store (a lifted {@code
 * Con} reference stored with a long store), which the JVM verifier refuses
 * with {@code Operand stack underflow}. Every fixture below is a general
 * STG/JSTG shape (strict callee, lifted actual, unboxed site binder);
 * nothing is benchmark-, module-, or symbol-specific.
 */
public final class StrictActualPrefetchCheck {
  private StrictActualPrefetchCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static final String CALLEE_MOD = "SAPFB";
  private static final String CALLER_MOD = "SAPFA";

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionWrapperCarriesActualReps();
    regressionPrefetchShapeRefused();
    positiveFixedVerifiesAndParity();
    negativeMultiRepActual();
    negativeUnliftedActual();
    negativeForcedActualWrapsOnce();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("strict-actual-prefetch-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static long prefetchRewrites(OptCtx ctx) {
    return ctx.statsFor(DemandThunkElisionPass.NAME).counters()
        .getOrDefault("rewrote/" + DemandThunkElisionPass.STRICT_ACTUAL_PREFETCH, 0L);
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

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Ident intBoxId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  }

  private static Constructor intBoxCtor() {
    return new Constructor(intBoxId(), null, 1, 1, INT, null);
  }

  private static ConE intBox(String value) {
    return new ConE(intBoxId(), List.of(new LitArg(intLit(value))), List.of(INT));
  }

  private static Doc singleGroup(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return singleGroupExt(module, binds, rec, ctors, Map.of());
  }

  private static Doc singleGroupExt(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors, Map<String, External> externals) {
    return new Doc("u", module, List.of(), new ArrayList<Item>(List.of(new BindGroup(rec, binds))),
        ctors, Map.of(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDocAgainst(Map<String, Doc> units, Doc doc) throws Exception {
    Admission admission = new Admission(units);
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

  private static void putFiles(Map<String, byte[]> files, Compiled c) throws Exception {
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
  }

  private static Info linkMerged(List<Compiled> units, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    for (Compiled c : units) {
      putFiles(files, c);
    }
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static int runToDone(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private static Info intBoxInfo() {
    return Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  }

  private static Con intCon(long v) {
    return Con.make(intBoxInfo(), new long[] {v}, new Object[0]);
  }

  private static long conWord(Object o) {
    if (!(o instanceof Con c)) {
      throw new IllegalStateException("expected Con, got " + o);
    }
    return c.word(0);
  }

  private static long runEntry(Info entry, Object arg0) throws Exception {
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = arg0;
    f.next = entry;
    int status = runToDone(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException("status=" + status + " fault=" + f.faultMessage());
    }
    return conWord(f.r[0]);
  }

  // ------------------------------------------------------------ fixture: callee

  private static Ident calleeId() {
    return gid("u", CALLEE_MOD, "strictInt");
  }

  /**
   * Callee {@code strictInt :: Lifted -> Int#}; strictness comes from the
   * frontend fact. The body is deliberately lazy in {@code x} (a bare
   * literal): a body casing {@code x} on entry would contribute {@code
   * ENTRY} strictness, which wins over the frontend {@code LAZY_S} the
   * prefetch rule requires.
   */
  private static Doc calleeDoc(Map<String, Constructor> ctors) {
    Ident f = calleeId();
    Ident x = lid("sapf-x");
    Bind fBind = new Bind(topBinder(f, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(x, LIFTED)),
            new LitE(intLit("41")),
            INT, false));
    return singleGroup(CALLEE_MOD, List.of(fBind), false, ctors);
  }

  private static Map<String, External> calleeExternal() {
    Ident f = calleeId();
    return Map.of(f.key(), new External(f, 1, "", "", INT, false));
  }

  private static Map<String, DemandThunkElisionPass.StrictSig> strictEnv(
      Doc callee, Doc caller) {
    ImportDirectLowering.registerDoc(callee, "2.3-draft",
        Map.of(calleeId().key(), new OptFacts(null, null, List.of("S"), null)));
    return DemandThunkElisionPass.strictnessEnvOf(List.of(callee, caller));
  }

  // ------------------------------------------------------------ fixture: call site

  /** {@code case (strictInt y) of b[siteReps] { 0# -> I# 0; _ -> <boxed> }}. */
  private static CaseE demandSite(Ident f, Ident y, Ident b, List<Rep> siteReps, ConE dflt) {
    return new CaseE(new App(f, List.of(new VarArg(y))), localBinder(b, siteReps),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), intBox("0")),
            new Alt("default", null, null, List.of(), dflt)));
  }

  /** Caller {@code run :: rep -> Lifted} over one demanded site. */
  private static Doc callerDoc(List<Rep> formalReps, List<Rep> siteReps,
      Map<String, Constructor> ctors) {
    Ident run = gid("u", CALLER_MOD, "run");
    Ident y = lid("sapf-y");
    Ident b = lid("sapf-b");
    Bind runBind = new Bind(topBinder(run, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(y, formalReps)),
            demandSite(calleeId(), y, b, siteReps, intBox("1")), LIFTED, false));
    return singleGroupExt(CALLER_MOD, List.of(runBind), false, ctors, calleeExternal());
  }

  /** Outermost wrapper: {@code case y of w { default -> ... }}. */
  private static CaseE findWrapper(Expr body, String formalKey) {
    if (body instanceof CaseE c
        && c.scrut() instanceof App app
        && app.args().isEmpty()
        && app.fun() != null
        && app.fun().key().equals(formalKey)) {
      return c;
    }
    return null;
  }

  private static Bind topBind(Doc doc, String key) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().key().equals(key)) {
            return b;
          }
        }
      }
    }
    return null;
  }

  private static Expr runBody(Doc doc) {
    Bind run = topBind(doc, gid("u", CALLER_MOD, "run").key());
    if (run == null || !(run.rhs() instanceof Closure c)) {
      return null;
    }
    return c.body();
  }

  /** Isolated loader: defining plus linking runs the JVM verifier, no reflection. */
  private static final class IsolatedLoader extends ClassLoader {
    IsolatedLoader(ClassLoader parent) {
      super(parent);
    }

    Class<?> define(String name, byte[] bytes) {
      return defineClass(name, bytes, 0, bytes.length);
    }
  }

  /** Define {@code bytes} in an isolated loader and link it (runs the JVM verifier). */
  private static void linkIsolated(String className, byte[] bytes) throws Exception {
    IsolatedLoader holder =
        new IsolatedLoader(StrictActualPrefetchCheck.class.getClassLoader());
    Class<?> defined = holder.define(className.replace('/', '.'), bytes);
    Class.forName(defined.getName(), false, holder);
  }

  // ------------------------------------------- regression: wrapper binder reps

  private static void regressionWrapperCarriesActualReps() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Doc callee = calleeDoc(ctors);
      Doc caller = callerDoc(LIFTED, INT, ctors);
      Map<String, DemandThunkElisionPass.StrictSig> env = strictEnv(callee, caller);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.runPasses(caller,
          List.of(new DemandThunkElisionPass(env)), ctx);
      check("sapf: prefetch wrapper fires once", prefetchRewrites(ctx) == 1,
          "rewrites=" + prefetchRewrites(ctx));
      Expr body = runBody(post);
      String formalKey = lid("sapf-y").key();
      CaseE wrapper = body == null ? null : findWrapper(body, formalKey);
      check("sapf: wrapper scrutinizes the actual", wrapper != null, "no wrapper");
      if (wrapper == null) {
        return;
      }
      check("sapf: wrapper key reuses the site key",
          wrapper.binder() != null && wrapper.binder().id() != null
              && wrapper.binder().id().key().equals(lid("sapf-b").key()),
          "binder=" + wrapper.binder());
      check("sapf: wrapper binder carries the actual lifted reps",
          wrapper.binder() != null && LIFTED.equals(wrapper.binder().reps()),
          "reps=" + (wrapper.binder() == null ? null : wrapper.binder().reps()));
    } catch (Throwable e) {
      check("sapf: wrapper binder carries the actual lifted reps", false, String.valueOf(e));
    }
  }

  /**
   * The exact pre-fix emission (site binder reps reused for a lifted
   * scrutinee) must never reach the JVM: the pipeline fails closed with
   * the production {@code Operand stack underflow} refusal, at emission
   * if not earlier. Later layers ({@link Loader#check}, the HotSpot
   * verifier) stay as backstops if emission ever grows lenient.
   */
  private static void regressionPrefetchShapeRefused() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Doc callee = calleeDoc(ctors);
      Ident run = gid("u", CALLER_MOD, "badrep");
      Ident y = lid("sapf-y");
      Ident b = lid("sapf-b");
      // Hand-built pre-fix wrapper: scrutinizes lifted `y` but binds it
      // with the site's unboxed reps.
      Expr bad = new CaseE(new App(y, List.of()),
          new Binder(b, List.copyOf(INT), false),
          new AltType("poly", 0, null, null),
          List.of(new Alt("default", null, null, List.of(),
              demandSite(calleeId(), y, b, INT, intBox("1")))));
      Bind runBind = new Bind(topBinder(run, LIFTED),
          new Closure("reentrant", "none", List.of(), List.of(localBinder(y, LIFTED)),
              bad, LIFTED, false));
      Doc badDoc = singleGroupExt(CALLER_MOD, List.of(runBind), false, ctors,
          calleeExternal());
      Map<String, Doc> units = Map.of(CALLEE_MOD, callee, CALLER_MOD, badDoc);
      Compiled calleeC = compileDocAgainst(units, callee);
      boolean refused = false;
      String how = "";
      Compiled badC = null;
      try {
        badC = compileDocAgainst(units, badDoc);
      } catch (Exception e) {
        refused = e.getMessage() != null && e.getMessage().contains("Operand stack underflow");
        how = "codegen-fail-closed: " + e.getMessage();
      }
      if (badC != null) {
        try {
          Loader.check(badC.cg().className, badC.cg().className, badC.bytes());
          how = "loader-check-passed";
        } catch (Loader.Rejected rej) {
          refused = true;
          how = "loader-check: " + rej;
        }
      }
      if (!refused && badC != null) {
        try {
          linkIsolated(badC.cg().className, badC.bytes());
        } catch (VerifyError ve) {
          refused = true;
          how = "verifier: " + ve.getMessage();
        }
      }
      check("sapf: pre-fix wrapper shape refused", refused,
          "ill-typed store survived every layer (" + how + ")");
      if (refused) {
        System.out.println("info sapf: pre-fix refusal via " + how);
      }
      // The callee itself stays verifiable; only the bad wrapper refuses.
      try {
        Loader.check(calleeC.cg().className, calleeC.cg().className, calleeC.bytes());
        check("sapf: callee control passes verification", true, "");
      } catch (Loader.Rejected rej) {
        check("sapf: callee control passes verification", false, String.valueOf(rej));
      }
    } catch (Throwable e) {
      check("sapf: pre-fix wrapper shape refused", false, String.valueOf(e));
    }
  }

  // ------------------------------------------- positive: verifies and parity

  private static void positiveFixedVerifiesAndParity() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Doc callee = calleeDoc(ctors);
      Doc caller = callerDoc(LIFTED, INT, ctors);
      Map<String, DemandThunkElisionPass.StrictSig> env = strictEnv(callee, caller);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.runPasses(caller,
          List.of(new DemandThunkElisionPass(env)), ctx);
      check("sapf: fixed rewrite fires once", prefetchRewrites(ctx) == 1,
          "rewrites=" + prefetchRewrites(ctx));
      Map<String, Doc> unitsPre = Map.of(CALLEE_MOD, callee, CALLER_MOD, caller);
      Map<String, Doc> unitsPost = Map.of(CALLEE_MOD, callee, CALLER_MOD, post);
      Compiled calleeC = compileDocAgainst(unitsPre, callee);
      Compiled preC = compileDocAgainst(unitsPre, caller);
      Compiled postC = compileDocAgainst(unitsPost, post);
      try {
        Loader.check(postC.cg().className, postC.cg().className, postC.bytes());
        check("sapf: fixed wrapper passes Loader.check", true, "");
      } catch (Loader.Rejected rej) {
        check("sapf: fixed wrapper passes Loader.check", false, String.valueOf(rej));
      }
      try {
        linkIsolated(postC.cg().className, postC.bytes());
        check("sapf: fixed wrapper passes JVM verification", true, "");
      } catch (VerifyError ve) {
        check("sapf: fixed wrapper passes JVM verification", false, String.valueOf(ve));
      }
      Info preInfo = linkMerged(List.of(calleeC, preC),
          CALLER_MOD, "run", 1, List.of("lifted"), List.of("lifted"));
      Map<String, byte[]> postFiles = new LinkedHashMap<>();
      putFiles(postFiles, calleeC);
      putFiles(postFiles, postC);
      Info postInfo = new Linker(postFiles).link(CALLER_MOD, "run", 1,
          List.of("lifted"), List.of("lifted"));
      long preV = runEntry(preInfo, intCon(0));
      long postV = runEntry(postInfo, intCon(0));
      check("sapf: pre evaluates", preV == 1L, "got=" + preV);
      check("sapf: parity", postV == preV, "pre=" + preV + " post=" + postV);
    } catch (Throwable e) {
      check("sapf: fixed wrapper passes Loader.check", false, String.valueOf(e));
    }
  }

  // ------------------------------------------- negatives: fail closed

  private static void negativeMultiRepActual() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Doc callee = calleeDoc(ctors);
      // A two-lane formal is not a single lifted value: the wrapper could
      // not rebind it, so the site must stay untouched.
      Doc caller = callerDoc(List.of(Rep.LIFTED, Rep.INT), INT, ctors);
      Map<String, DemandThunkElisionPass.StrictSig> env = strictEnv(callee, caller);
      OptCtx ctx = new OptCtx(true, 4);
      JstgOpt.runPasses(caller, List.of(new DemandThunkElisionPass(env)), ctx);
      check("sapf: negative multi-rep actual never rewrites",
          prefetchRewrites(ctx) == 0, "rewrites=" + prefetchRewrites(ctx));
    } catch (Throwable e) {
      check("sapf: negative multi-rep actual never rewrites", false, String.valueOf(e));
    }
  }

  private static void negativeUnliftedActual() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Doc callee = calleeDoc(ctors);
      // An unboxed actual needs no thunk prefetch: forcing it is a no-op,
      // so the site stays untouched.
      Doc caller = callerDoc(INT, INT, ctors);
      Map<String, DemandThunkElisionPass.StrictSig> env = strictEnv(callee, caller);
      OptCtx ctx = new OptCtx(true, 4);
      JstgOpt.runPasses(caller, List.of(new DemandThunkElisionPass(env)), ctx);
      check("sapf: negative unlifted actual never rewrites",
          prefetchRewrites(ctx) == 0, "rewrites=" + prefetchRewrites(ctx));
    } catch (Throwable e) {
      check("sapf: negative unlifted actual never rewrites", false, String.valueOf(e));
    }
  }

  private static void negativeForcedActualWrapsOnce() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Doc callee = calleeDoc(ctors);
      Ident run = gid("u", CALLER_MOD, "run");
      Ident y = lid("sapf-y");
      Ident b1 = lid("sapf-b1");
      Ident b2 = lid("sapf-b2");
      // Two demanded sites over the same lifted actual: the outer wrapper
      // marks it forced, so the inner site must fail closed instead of
      // stacking a second wrapper.
      Expr inner = demandSite(calleeId(), y, b2, INT, intBox("2"));
      CaseE outer = new CaseE(new App(calleeId(), List.of(new VarArg(y))),
          localBinder(b1, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(
              new Alt("lit", null, intLit("0"), List.of(), intBox("0")),
              new Alt("default", null, null, List.of(), inner)));
      Bind runBind = new Bind(topBinder(run, LIFTED),
          new Closure("reentrant", "none", List.of(), List.of(localBinder(y, LIFTED)),
              outer, LIFTED, false));
      Doc caller = singleGroupExt(CALLER_MOD, List.of(runBind), false, ctors,
          calleeExternal());
      Map<String, DemandThunkElisionPass.StrictSig> env = strictEnv(callee, caller);
      OptCtx ctx = new OptCtx(true, 4);
      JstgOpt.runPasses(caller, List.of(new DemandThunkElisionPass(env)), ctx);
      check("sapf: negative forced actual wraps once", prefetchRewrites(ctx) == 1,
          "rewrites=" + prefetchRewrites(ctx));
    } catch (Throwable e) {
      check("sapf: negative forced actual wraps once", false, String.valueOf(e));
    }
  }
}
