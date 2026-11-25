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
import ghcjvm.compiler.Jstg.OptFacts;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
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
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 40 check: general demand-driven thunk elision and single-entry
 * conversion ({@code demand-thunk-elision}).
 *
 * <p>Every fixture is a general STG/JSTG shape (strict callees, single-use
 * thunks, immediately demanded scrutinees, total value right-hand sides);
 * nothing is benchmark-, module-, or symbol-specific. Positive cases prove
 * the rewrite fires, the module still passes {@link Loader#check}, the
 * classfile allocates fewer {@code Thunk}s, and linked evaluation is
 * identical. Negative fail-closed cases prove lazy callees, bottom
 * right-hand sides, multi-shot lambda captures, shared thunks, recursive
 * thunks, and order-unsafe frontend demand never rewrite.
 */
public final class Wave40DemandThunkElisionCheck {
  private Wave40DemandThunkElisionCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    strictCallIntraModule();
    strictCallCrossModule();
    singleEntryDemote();
    syntheticRecursiveEvaluator();
    trivialThunkShapes();
    lazyBottomFailClosed();
    multiShotCaptureFailClosed();
    sharedAndRecursiveFailClosed();
    orderUnsafeDemandFailClosed();
    runtimeAllocationBytesDrop();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave40-demand-thunk-elision-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static long rewrites(OptCtx ctx, String rule) {
    return ctx.statsFor(DemandThunkElisionPass.NAME).counters()
        .getOrDefault("rewrote/" + rule, 0L);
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

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Bind thunk(Ident id, Expr body) {
    return new Bind(topBinder(id, LIFTED),
        new Closure("updatable", "none", List.of(), List.of(), body, LIFTED, false));
  }

  private static Bind localThunk(Binder binder, List<Ident> free, Expr body) {
    return new Bind(binder,
        new Closure("updatable", "none", List.copyOf(free), List.of(), body, LIFTED, false));
  }

  /** Closed local thunk: no outer locals referenced. */
  private static Bind localThunk(Binder binder, Expr body) {
    return localThunk(binder, List.of(), body);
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

  private static Compiled compileDoc(Doc doc) throws Exception {
    return compileDocAgainst(Map.of(doc.module(), doc), doc);
  }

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

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w40: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w40: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  /** Number of {@code Thunk} cell allocation sites in the classfile. */
  private static int countThunkSites(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv && isThunkAlloc(inv)) {
          n++;
        }
      }
    }
    return n;
  }

  /** True for {@code Thunk} cell allocations (factories and constructors). */
  private static boolean isThunkAlloc(InvokeInstruction inv) {
    if (!inv.method().owner().asInternalName().equals("ghcjvm/rts/Thunk")) {
      return false;
    }
    String name = inv.method().name().stringValue();
    return "<init>".equals(name) || "of".equals(name) || name.startsWith("ofRef")
        || name.startsWith("ofWord") || "of0".equals(name);
  }

  /** Per-method {@code Thunk} allocation table for failure diagnostics. */
  private static String thunkSiteTable(byte[] bytes) throws Exception {
    StringBuilder sb = new StringBuilder("{");
    boolean first = true;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      int n = 0;
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv && isThunkAlloc(inv)) {
          n++;
        }
      }
      if (n > 0) {
        if (!first) {
          sb.append(", ");
        }
        first = false;
        sb.append(m.methodName().stringValue()).append("=").append(n);
      }
    }
    return sb.append("}").toString();
  }

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    putFiles(files, c);
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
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

  private static long conWord(Object o) {
    if (!(o instanceof Con c)) {
      throw new IllegalStateException("expected Con, got " + o);
    }
    return c.word(0);
  }

  private static Info intBoxInfo() {
    return Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  }

  private static Con intCon(long v) {
    return Con.make(intBoxInfo(), new long[] {v}, new Object[0]);
  }

  /** Every {@code LetE} bind under {@code e}, including nested closures. */
  private static void collectBinds(Expr e, List<Bind> out) {
    if (e == null) {
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b);
        if (b.rhs() instanceof Closure c) {
          collectBinds(c.body(), out);
        }
      }
      collectBinds(l.body(), out);
    } else if (e instanceof CaseE c) {
      collectBinds(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectBinds(a.rhs(), out);
      }
    } else if (e instanceof TickE t) {
      collectBinds(t.body(), out);
    }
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

  private static boolean hasUpdatableBind(Expr e, String key) {
    List<Bind> binds = new ArrayList<>();
    collectBinds(e, binds);
    for (Bind b : binds) {
      if (b.binder().id().key().equals(key) && b.rhs() instanceof Closure c
          && "updatable".equals(c.update())) {
        return true;
      }
    }
    return false;
  }

  private static String updateOf(Expr e, String key) {
    List<Bind> binds = new ArrayList<>();
    collectBinds(e, binds);
    for (Bind b : binds) {
      if (b.binder().id().key().equals(key) && b.rhs() instanceof Closure c) {
        return c.update();
      }
    }
    return "<absent>";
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

  private static long threadAllocatedBytes() {
    java.lang.management.ThreadMXBean m =
        java.lang.management.ManagementFactory.getThreadMXBean();
    if (m instanceof com.sun.management.ThreadMXBean tm) {
      if (!tm.isThreadAllocatedMemoryEnabled()) {
        return -1;
      }
      return tm.getThreadAllocatedBytes(Thread.currentThread().threadId());
    }
    return -1;
  }

  // ------------------------------------------------- T1: intra-module strict call

  private static void strictCallIntraModule() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident f = gid("u", "W40S", "strictId");
      Ident h = gid("u", "W40S", "seven");
      Ident run = gid("u", "W40S", "run");
      Ident x = lid("w40s-x");
      Ident b = lid("w40s-b");
      Ident t = lid("w40s-t");
      Ident z = lid("w40s-z");
      Bind fBind = fun(f, List.of(localBinder(x, LIFTED)), LIFTED,
          new CaseE(new App(x, List.of()), localBinder(b, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("default", null, null, List.of(), new App(x, List.of())))));
      Bind hBind = thunk(h,
          new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INT)));
      Bind runBind = fun(run, List.of(localBinder(z, LIFTED)), LIFTED,
          new LetE(false, false,
              List.of(localThunk(localBinder(t, LIFTED), new App(h, List.of()))),
              new App(f, List.of(new VarArg(t)))));
      Doc pre = singleGroup("W40S", List.of(fBind, hBind, runBind), false, ctors);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "demand-thunk-elision", ctx);
      check("w40: intra strict-call rewrites",
          rewrites(ctx, DemandThunkElisionPass.STRICT_CALL_ARG) >= 1,
          "rewrites=" + rewrites(ctx, DemandThunkElisionPass.STRICT_CALL_ARG));
      Bind postRun = topBind(post, run.key());
      check("w40: intra strict-call drops the thunk bind",
          postRun != null && postRun.rhs() instanceof Closure c
              && !hasUpdatableBind(c.body(), t.key()),
          "t still updatable");
      Compiled preC = compileDoc(pre);
      Compiled postC = compileDoc(post);
      checkLoader(preC, "intra strict-call pre");
      checkLoader(postC, "intra strict-call post");
      int preN = countThunkSites(preC.bytes());
      int postN = countThunkSites(postC.bytes());
      check("w40: intra strict-call drops Thunk sites", postN < preN, "pre=" + preN
          + thunkSiteTable(preC.bytes()) + " post=" + postN + thunkSiteTable(postC.bytes()));
      Info preInfo = linkEntry(preC, "W40S", "run", 1, List.of("lifted"), List.of("lifted"));
      Info postInfo =
          linkEntry(postC, "W40S", "run", 1, List.of("lifted"), List.of("lifted"));
      long preV = runEntry(preInfo, intCon(0));
      long postV = runEntry(postInfo, intCon(0));
      check("w40: intra strict-call pre evaluates", preV == 7L, "got=" + preV);
      check("w40: intra strict-call parity", postV == preV, "pre=" + preV + " post=" + postV);
    } catch (Throwable e) {
      check("w40: intra strict-call", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------- T2: cross-module strict call

  private static void strictCallCrossModule() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident bf = gid("u", "W40B", "strictConst");
      Ident x = lid("w40x-x");
      // Callee module: lazy-constant body, but the frontend demand signature
      // says the argument is strict. The pass must honor exactly that fact.
      Bind bfBind = fun(bf, List.of(localBinder(x, LIFTED)), LIFTED,
          new ConE(intBoxId(), List.of(new LitArg(intLit("1"))), List.of(INT)));
      Doc callee = singleGroup("W40B", List.of(bfBind), false, ctors);
      ImportDirectLowering.registerDoc(callee, "2.3-draft",
          Map.of(bf.key(), new OptFacts(null, null, List.of("S"), null)));
      Ident run = gid("u", "W40A", "run");
      Ident t = lid("w40x-t");
      Ident z = lid("w40x-z");
      // Caller module: total-value thunk capturing `z` at the strict position
      // (non-empty free set ensures Codegen allocates a dynamic Thunk in `pre`).
      Bind runBind = fun(run, List.of(localBinder(z, LIFTED)), LIFTED,
          new LetE(false, false,
              List.of(localThunk(localBinder(t, LIFTED), List.of(z),
                  new ConE(intBoxId(), List.of(new LitArg(intLit("9"))), List.of(INT)))),
              new App(bf, List.of(new VarArg(t)))));
      Doc callerPre = singleGroupExt("W40A", List.of(runBind), false, ctors,
          Map.of(bf.key(), new External(bf, 1, "", "", LIFTED, false)));
      Map<String, DemandThunkElisionPass.StrictSig> env =
          DemandThunkElisionPass.strictnessEnvOf(List.of(callee, callerPre));
      check("w40: cross env reads the frontend demand fact",
          env.containsKey(bf.key()), "env=" + env.keySet());
      OptCtx ctx = new OptCtx(true, 4);
      Doc callerPost = JstgOpt.runPasses(callerPre,
          List.of(new DemandThunkElisionPass(env)), ctx);
      check("w40: cross strict-call rewrites",
          rewrites(ctx, DemandThunkElisionPass.STRICT_CALL_ARG) >= 1,
          "rewrites=" + rewrites(ctx, DemandThunkElisionPass.STRICT_CALL_ARG));
      Bind postRun = topBind(callerPost, run.key());
      check("w40: cross strict-call drops the thunk bind",
          postRun != null && postRun.rhs() instanceof Closure c
              && !hasUpdatableBind(c.body(), t.key()),
          "t still updatable");
      Map<String, Doc> units = Map.of("W40B", callee, "W40A", callerPre);
      Map<String, Doc> unitsPost = Map.of("W40B", callee, "W40A", callerPost);
      Compiled calleeC = compileDocAgainst(units, callee);
      Compiled preC = compileDocAgainst(units, callerPre);
      Compiled postC = compileDocAgainst(unitsPost, callerPost);
      checkLoader(calleeC, "cross callee");
      checkLoader(preC, "cross caller pre");
      checkLoader(postC, "cross caller post");
      int preN = countThunkSites(preC.bytes());
      int postN = countThunkSites(postC.bytes());
      check("w40: cross strict-call leaves zero Thunk sites", postN == 0 && postN <= preN, "pre=" + preN
          + thunkSiteTable(preC.bytes()) + " post=" + postN + thunkSiteTable(postC.bytes()));
      Info preInfo = linkMerged(List.of(calleeC, preC),
          "W40A", "run", 1, List.of("lifted"), List.of("lifted"));
      Info postInfo = linkMerged(List.of(calleeC, postC),
          "W40A", "run", 1, List.of("lifted"), List.of("lifted"));
      long preV = runEntry(preInfo, intCon(0));
      long postV = runEntry(postInfo, intCon(0));
      check("w40: cross strict-call pre evaluates", preV == 1L, "got=" + preV);
      check("w40: cross strict-call parity", postV == preV, "pre=" + preV + " post=" + postV);
    } catch (Throwable e) {
      check("w40: cross strict-call", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------- T3: single-entry demotion

  private static void singleEntryDemote() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident h = gid("u", "W40D", "seven");
      Ident run = gid("u", "W40D", "run");
      Ident n = lid("w40d-n");
      Ident nb = lid("w40d-nb");
      Ident i = lid("w40d-i");
      Ident m = lid("w40d-m");
      Ident t = lid("w40d-t");
      Ident b = lid("w40d-b");
      Bind hBind = thunk(h,
          new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INT)));
      Expr forceT = new CaseE(new App(t, List.of()), localBinder(b, LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INT)))));
      Expr inner = new CaseE(new App(i, List.of()), localBinder(m, INT),
          new AltType("prim", 0, null, Rep.INT),
          List.of(
              new Alt("lit", null, intLit("0"), List.of(), forceT),
              new Alt("default", null, null, List.of(),
                  new ConE(intBoxId(), List.of(new LitArg(intLit("0"))), List.of(INT)))));
      Expr outer = new CaseE(new App(n, List.of()), localBinder(nb, LIFTED),
          new AltType("alg", 0, null, null),
          List.of(
              new Alt("data", intBoxId(), null, List.of(localBinder(i, INT)), inner),
              new Alt("default", null, null, List.of(),
                  new ConE(intBoxId(), List.of(new LitArg(intLit("0"))), List.of(INT)))));
      Expr body = new LetE(false, false,
          List.of(localThunk(localBinder(t, LIFTED), new App(h, List.of()))), outer);
      Bind runBind = fun(run, List.of(localBinder(n, LIFTED)), LIFTED, body);
      Doc pre = singleGroup("W40D", List.of(hBind, runBind), false, ctors);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "demand-thunk-elision", ctx);
      check("w40: demote rewrites",
          rewrites(ctx, DemandThunkElisionPass.SINGLE_ENTRY_DEMOTE) >= 1,
          "rewrites=" + rewrites(ctx, DemandThunkElisionPass.SINGLE_ENTRY_DEMOTE));
      Bind postRun = topBind(post, run.key());
      check("w40: demote marks single-entry",
          postRun != null && postRun.rhs() instanceof Closure c
              && "single-entry".equals(updateOf(c.body(), t.key())),
          "update=" + (postRun == null ? "<none>" : "?"));
      Compiled preC = compileDoc(pre);
      Compiled postC = compileDoc(post);
      checkLoader(preC, "demote pre");
      checkLoader(postC, "demote post");
      Info preInfo = linkEntry(preC, "W40D", "run", 1, List.of("lifted"), List.of("lifted"));
      Info postInfo =
          linkEntry(postC, "W40D", "run", 1, List.of("lifted"), List.of("lifted"));
      check("w40: demote pre takes the forcing arm",
          runEntry(preInfo, intCon(0)) == 7L, "mismatch");
      check("w40: demote pre takes the default arm",
          runEntry(linkEntry(preC, "W40D", "run", 1, List.of("lifted"), List.of("lifted")),
              intCon(1))
              == 0L,
          "mismatch");
      check("w40: demote parity on the forcing arm",
          runEntry(postInfo, intCon(0)) == 7L, "mismatch");
      check("w40: demote parity on the default arm",
          runEntry(linkEntry(postC, "W40D", "run", 1, List.of("lifted"), List.of("lifted")),
              intCon(1))
              == 0L,
          "mismatch");
    } catch (Throwable e) {
      check("w40: single-entry demote", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------- T5: trivial thunk shapes

  private static void trivialThunkShapes() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident run = gid("u", "W40T", "run");
      Ident t = lid("w40t-t");
      Ident b = lid("w40t-b");
      Ident z = lid("w40t-z");
      // Constructor-wrapper thunk demanded by its immediately enclosing case.
      Bind runBind = fun(run, List.of(localBinder(z, LIFTED)), LIFTED,
          new LetE(false, false,
              List.of(localThunk(localBinder(t, LIFTED),
                  new ConE(intBoxId(), List.of(new LitArg(intLit("5"))), List.of(INT)))),
              new CaseE(new App(t, List.of()), localBinder(b, LIFTED),
                  new AltType("alg", 0, null, null),
                  List.of(new Alt("default", null, null, List.of(),
                      new App(t, List.of()))))));
      Doc pre = singleGroup("W40T", List.of(runBind), false, ctors);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "demand-thunk-elision", ctx);
      check("w40: enclosing case collapses",
          rewrites(ctx, DemandThunkElisionPass.ENCLOSING_CASE_COLLAPSE) >= 1,
          "rewrites=" + rewrites(ctx, DemandThunkElisionPass.ENCLOSING_CASE_COLLAPSE));
      Bind postRun = topBind(post, run.key());
      check("w40: collapsed case drops the wrapper bind",
          postRun != null && postRun.rhs() instanceof Closure c
              && "<absent>".equals(updateOf(c.body(), t.key())),
          "t remains");
      Compiled preC = compileDoc(pre);
      Compiled postC = compileDoc(post);
      checkLoader(preC, "trivial pre");
      checkLoader(postC, "trivial post");
      Info preInfo = linkEntry(preC, "W40T", "run", 1, List.of("lifted"), List.of("lifted"));
      Info postInfo =
          linkEntry(postC, "W40T", "run", 1, List.of("lifted"), List.of("lifted"));
      long preV = runEntry(preInfo, intCon(0));
      long postV = runEntry(postInfo, intCon(0));
      check("w40: trivial pre evaluates", preV == 5L, "got=" + preV);
      check("w40: trivial parity", postV == preV, "pre=" + preV + " post=" + postV);

      // Indirection chain on a demanded spine splices through.
      Ident h = gid("u", "W40T", "seven");
      Ident run2 = gid("u", "W40T", "run2");
      Ident u = lid("w40t-u");
      Ident t2 = lid("w40t-t2");
      Ident z2 = lid("w40t-z2");
      Bind hBind = thunk(h,
          new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INT)));
      Bind run2Bind = fun(run2, List.of(localBinder(z2, LIFTED)), LIFTED,
          new LetE(false, false,
              List.of(localThunk(localBinder(u, LIFTED), new App(h, List.of()))),
              new LetE(false, false,
                  List.of(localThunk(localBinder(t2, LIFTED), List.of(u),
                      new App(u, List.of()))),
                  new App(t2, List.of()))));
      Doc pre2 = singleGroup("W40T", List.of(hBind, run2Bind), false, ctors);
      OptCtx ctx2 = new OptCtx(true, 4);
      Doc post2 = JstgOpt.run(pre2, "demand-thunk-elision", ctx2);
      check("w40: indirection chain inlines",
          rewrites(ctx2, DemandThunkElisionPass.TRIVIAL_THUNK_INLINE) >= 2,
          "rewrites=" + rewrites(ctx2, DemandThunkElisionPass.TRIVIAL_THUNK_INLINE));
      Bind postRun2 = topBind(post2, run2.key());
      boolean spliced = postRun2 != null && postRun2.rhs() instanceof Closure c2
          && c2.body() instanceof App a && a.args().isEmpty() && h.key().equals(a.fun().key());
      check("w40: indirection chain splices to the source", spliced, "body mismatch");
      Compiled pre2C = compileDoc(pre2);
      Compiled post2C = compileDoc(post2);
      checkLoader(pre2C, "indirection pre");
      checkLoader(post2C, "indirection post");
      long pre2V = runEntry(
          linkEntry(pre2C, "W40T", "run2", 1, List.of("lifted"), List.of("lifted")), intCon(0));
      long post2V = runEntry(
          linkEntry(post2C, "W40T", "run2", 1, List.of("lifted"), List.of("lifted")), intCon(0));
      check("w40: indirection pre evaluates", pre2V == 7L, "got=" + pre2V);
      check("w40: indirection parity", post2V == pre2V, "pre=" + pre2V + " post=" + post2V);
    } catch (Throwable e) {
      check("w40: trivial shapes", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------- T4: synthetic recursive evaluator

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  /**
   * A strict recursive evaluator over a synthetic two-constructor ADT, in
   * the general shape of tree-walking NoFib evaluators: the recursive step
   * binds one thunk per child and passes exactly one to a strict position.
   * The strict child must be forced at the call site; the lazy child must
   * stay a thunk.
   */
  private static void syntheticRecursiveEvaluator() {
    try {
      Ident addC = conIdent("u", "W40E", "AddC");
      Map<String, Constructor> ctors = new LinkedHashMap<>();
      ctors.put(intBoxId().key(), intBoxCtor());
      ctors.put(addC.key(),
          new Constructor(addC, null, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
      Ident eval = gid("u", "W40E", "evalTerm");
      Ident add = gid("u", "W40E", "addBoxed");
      Ident run = gid("u", "W40E", "run");
      Ident e = lid("w40e-e");
      Ident eb = lid("w40e-eb");
      Ident i = lid("w40e-i");
      Ident a = lid("w40e-a");
      Ident b = lid("w40e-b");
      Ident ta = lid("w40e-ta");
      Ident tb = lid("w40e-tb");
      Ident x = lid("w40e-x");
      Ident xb = lid("w40e-xb");
      Ident xi = lid("w40e-xi");
      Ident y = lid("w40e-y");
      Ident yb = lid("w40e-yb");
      Ident yi = lid("w40e-yi");
      Ident s = lid("w40e-s");
      Ident z = lid("w40e-z");
      // addBoxed x y = case x of { I# xi -> case y of { I# yi -> I# (xi+#yi);
      // default -> I# 0 }; default -> I# 0 }.
      Expr addInner = new CaseE(new App(y, List.of()), localBinder(yb, LIFTED),
          new AltType("alg", 0, null, null),
          List.of(
              new Alt("data", intBoxId(), null, List.of(localBinder(yi, INT)),
                  new CaseE(
                      new OpE(primop("+#"),
                          List.of(new VarArg(xi), new VarArg(yi)), INT, null),
                      localBinder(s, INT), new AltType("prim", 0, null, Rep.INT),
                      List.of(new Alt("default", null, null, List.of(),
                          new ConE(intBoxId(), List.of(new VarArg(s)), List.of(INT)))))),
              new Alt("default", null, null, List.of(),
                  new ConE(intBoxId(), List.of(new LitArg(intLit("0"))), List.of(INT)))));
      Bind addBind = fun(add, List.of(localBinder(x, LIFTED), localBinder(y, LIFTED)), LIFTED,
          new CaseE(new App(x, List.of()), localBinder(xb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(
                  new Alt("data", intBoxId(), null, List.of(localBinder(xi, INT)), addInner),
                  new Alt("default", null, null, List.of(),
                      new ConE(intBoxId(), List.of(new LitArg(intLit("0"))),
                          List.of(INT))))));
      // evalTerm e = case e of { I# i -> I# i;
      // AddC a b -> let ta = evalTerm a; tb = evalTerm b in addBoxed ta tb;
      // default -> I# 0 }. The two child thunks are independent, so one
      // non-recursive group is valid.
      Expr evalAdd = new LetE(false, false,
          List.of(localThunk(localBinder(ta, LIFTED), List.of(a),
                  new App(eval, List.of(new VarArg(a)))),
              localThunk(localBinder(tb, LIFTED), List.of(b),
                  new App(eval, List.of(new VarArg(b))))),
          new App(add, List.of(new VarArg(ta), new VarArg(tb))));
      Bind evalBind = fun(eval, List.of(localBinder(e, LIFTED)), LIFTED,
          new CaseE(new App(e, List.of()), localBinder(eb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(
                  new Alt("data", intBoxId(), null, List.of(localBinder(i, INT)),
                      new ConE(intBoxId(), List.of(new VarArg(i)), List.of(INT))),
                  new Alt("data", addC, null,
                      List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), evalAdd),
                  new Alt("default", null, null, List.of(),
                      new ConE(intBoxId(), List.of(new LitArg(intLit("0"))),
                          List.of(INT))))));
      // run z = ((1+2)+4) = 7 as nested single-bind lets (each
      // right-hand side sees only outer scope).
      Ident l1 = lid("w40e-l1");
      Ident l2 = lid("w40e-l2");
      Ident ad1 = lid("w40e-ad1");
      Ident l4 = lid("w40e-l4");
      Ident ad2 = lid("w40e-ad2");
      Expr nest = new App(eval, List.of(new VarArg(ad2)));
      nest = new LetE(false, false,
          List.of(new Bind(localBinder(ad2, LIFTED),
              new ConRhs("none", addC,
                  List.of(new VarArg(ad1), new VarArg(l4)), List.of()))),
          nest);
      nest = new LetE(false, false,
          List.of(new Bind(localBinder(l4, LIFTED),
              new ConRhs("none", intBoxId(),
                  List.of(new LitArg(intLit("4"))), List.of()))),
          nest);
      nest = new LetE(false, false,
          List.of(new Bind(localBinder(ad1, LIFTED),
              new ConRhs("none", addC,
                  List.of(new VarArg(l1), new VarArg(l2)), List.of()))),
          nest);
      nest = new LetE(false, false,
          List.of(new Bind(localBinder(l2, LIFTED),
              new ConRhs("none", intBoxId(),
                  List.of(new LitArg(intLit("2"))), List.of()))),
          nest);
      nest = new LetE(false, false,
          List.of(new Bind(localBinder(l1, LIFTED),
              new ConRhs("none", intBoxId(),
                  List.of(new LitArg(intLit("1"))), List.of()))),
          nest);
      Bind runBind = fun(run, List.of(localBinder(z, LIFTED)), LIFTED, nest);
      Doc pre = singleGroup("W40E",
          List.of(addBind, evalBind, runBind), true, Map.copyOf(ctors));
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "demand-thunk-elision", ctx);
      check("w40: evaluator strict-call rewrites",
          rewrites(ctx, DemandThunkElisionPass.STRICT_CALL_ARG) >= 1,
          "rewrites=" + rewrites(ctx, DemandThunkElisionPass.STRICT_CALL_ARG));
      Bind postEval = topBind(post, eval.key());
      boolean strictGone = postEval != null && postEval.rhs() instanceof Closure ce
          && !hasUpdatableBind(ce.body(), ta.key());
      boolean lazyStays = postEval != null && postEval.rhs() instanceof Closure ce2
          && hasUpdatableBind(ce2.body(), tb.key());
      check("w40: evaluator forces the strict child", strictGone, "ta remains a thunk");
      check("w40: evaluator keeps the lazy child lazy", lazyStays, "tb rewritten");
      Compiled preC = compileDoc(pre);
      Compiled postC = compileDoc(post);
      checkLoader(preC, "evaluator pre");
      checkLoader(postC, "evaluator post");
      int preN = countThunkSites(preC.bytes());
      int postN = countThunkSites(postC.bytes());
      check("w40: evaluator drops Thunk sites", postN < preN, "pre=" + preN
          + thunkSiteTable(preC.bytes()) + " post=" + postN + thunkSiteTable(postC.bytes()));
      Info preInfo = linkEntry(preC, "W40E", "run", 1, List.of("lifted"), List.of("lifted"));
      Info postInfo =
          linkEntry(postC, "W40E", "run", 1, List.of("lifted"), List.of("lifted"));
      long preV = runEntry(preInfo, intCon(0));
      long postV = runEntry(postInfo, intCon(0));
      check("w40: evaluator pre folds to 7", preV == 7L, "got=" + preV);
      check("w40: evaluator parity", postV == preV, "pre=" + preV + " post=" + postV);
    } catch (Throwable e) {
      check("w40: synthetic evaluator", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------- T6: lazy callee stays lazy

  /**
   * A lazy callee with a bottom argument must never be forced early: the
   * pass leaves the document identical, and the linked program returns
   * without ever entering the diverging thunk.
   */
  private static void lazyBottomFailClosed() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident loopF = gid("u", "W40N", "loopForever");
      Ident g = gid("u", "W40N", "constOne");
      Ident run = gid("u", "W40N", "run");
      Ident p = lid("w40n-p");
      Ident x = lid("w40n-x");
      Ident t = lid("w40n-t");
      Ident z = lid("w40n-z");
      Bind loopBind = fun(loopF, List.of(localBinder(p, LIFTED)), LIFTED,
          new App(loopF, List.of(new VarArg(p))));
      Bind gBind = fun(g, List.of(localBinder(x, LIFTED)), LIFTED,
          new ConE(intBoxId(), List.of(new LitArg(intLit("1"))), List.of(INT)));
      Bind runBind = fun(run, List.of(localBinder(z, LIFTED)), LIFTED,
          new LetE(false, false,
              List.of(localThunk(localBinder(t, LIFTED), List.of(z),
                  new App(loopF, List.of(new VarArg(z))))),
              new App(g, List.of(new VarArg(t)))));
      Doc pre = singleGroup("W40N", List.of(loopBind, gBind, runBind), true, ctors);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "demand-thunk-elision", ctx);
      check("w40: lazy callee never rewrites", post == pre, "document changed");
      check("w40: lazy callee records nothing",
          ctx.statsFor(DemandThunkElisionPass.NAME).matchedSites() == 0
              && ctx.statsFor(DemandThunkElisionPass.NAME).rewrittenSites() == 0,
          "stats=" + ctx.statsFor(DemandThunkElisionPass.NAME));
      Compiled preC = compileDoc(pre);
      checkLoader(preC, "lazy-bottom pre");
      Info info = linkEntry(preC, "W40N", "run", 1, List.of("lifted"), List.of("lifted"));
      long v = runEntry(info, intCon(0));
      check("w40: lazy callee returns without forcing bottom", v == 1L, "got=" + v);
    } catch (Throwable e) {
      check("w40: lazy bottom fail-closed", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------- T7: multi-shot capture stays updatable

  /**
   * A thunk captured by a nested closure (which may run zero or many
   * times) must stay {@code updatable}: memoization is load-bearing, so no
   * rule may fire.
   */
  private static void multiShotCaptureFailClosed() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident h = gid("u", "W40M", "seven");
      Ident run = gid("u", "W40M", "run");
      Ident t = lid("w40m-t");
      Ident s = lid("w40m-s");
      Ident y = lid("w40m-y");
      Ident z = lid("w40m-z");
      Bind hBind = thunk(h,
          new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INT)));
      Bind sBind = new Bind(localBinder(s, LIFTED),
          new Closure("reentrant", "none", List.of(t), List.of(localBinder(y, LIFTED)),
              new App(t, List.of()), LIFTED, false));
      Bind runBind = fun(run, List.of(localBinder(z, LIFTED)), LIFTED,
          new LetE(false, false,
              List.of(localThunk(localBinder(t, LIFTED), new App(h, List.of()))),
              new LetE(false, false, List.of(sBind), new App(s, List.of(new VarArg(z))))));
      Doc pre = singleGroup("W40M", List.of(hBind, runBind), false, ctors);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "demand-thunk-elision", ctx);
      check("w40: multi-shot capture never rewrites", post == pre, "document changed");
      Compiled preC = compileDoc(pre);
      checkLoader(preC, "multi-shot pre");
      Info info = linkEntry(preC, "W40M", "run", 1, List.of("lifted"), List.of("lifted"));
      long v = runEntry(info, intCon(0));
      check("w40: multi-shot capture evaluates through the closure", v == 7L, "got=" + v);
    } catch (Throwable e) {
      check("w40: multi-shot fail-closed", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------- T8: shared and recursive thunks

  /**
   * A thunk referenced twice (shared through a heap cell) and a thunk in a
   * recursive group must stay {@code updatable}: both documents are left
   * identical.
   */
  private static void sharedAndRecursiveFailClosed() {
    try {
      Ident pairC = conIdent("u", "W40H", "PairC");
      Map<String, Constructor> ctors = new LinkedHashMap<>();
      ctors.put(intBoxId().key(), intBoxCtor());
      ctors.put(pairC.key(),
          new Constructor(pairC, null, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
      Ident h = gid("u", "W40H", "seven");
      Ident run = gid("u", "W40H", "run");
      Ident t = lid("w40h-t");
      Ident z = lid("w40h-z");
      Bind hBind = thunk(h,
          new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INT)));
      Bind runBind = fun(run, List.of(localBinder(z, LIFTED)), LIFTED,
          new LetE(false, false,
              List.of(localThunk(localBinder(t, LIFTED), new App(h, List.of()))),
              new ConE(pairC, List.of(new VarArg(t), new VarArg(t)),
                  List.of(LIFTED, LIFTED))));
      Doc pre = singleGroup("W40H", List.of(hBind, runBind), false, Map.copyOf(ctors));
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "demand-thunk-elision", ctx);
      check("w40: shared thunk never rewrites", post == pre, "document changed");
      Compiled preC = compileDoc(pre);
      checkLoader(preC, "shared pre");
      Info info = linkEntry(preC, "W40H", "run", 1, List.of("lifted"), List.of("lifted"));
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = intCon(0);
      f.next = info;
      int status = runToDone(f);
      // Laziness preserved: both fields hold the same unevaluated thunk cell.
      boolean pairOk = status == Abi.DONE && f.r[0] instanceof Con c && c.tag() == 2
          && c.ref(0) instanceof Thunk t0 && c.ref(1) == t0;
      check("w40: shared thunk shares one value in both fields", pairOk,
          "status=" + status + " r0=" + f.r[0]);

      // Recursive group: the rule driver never visits `rec` lets.
      Ident g = gid("u", "W40H", "constOne");
      Ident runR = gid("u", "W40H", "runRec");
      Ident tr = lid("w40h-tr");
      Ident x = lid("w40h-x");
      Ident zr = lid("w40h-zr");
      Bind gBind = fun(g, List.of(localBinder(x, LIFTED)), LIFTED,
          new ConE(intBoxId(), List.of(new LitArg(intLit("1"))), List.of(INT)));
      Bind runRBind = fun(runR, List.of(localBinder(zr, LIFTED)), LIFTED,
          new LetE(false, true,
              List.of(localThunk(localBinder(tr, LIFTED), List.of(tr),
                  new App(tr, List.of()))),
              new App(g, List.of(new VarArg(tr)))));
      Doc preR = singleGroup("W40H",
          List.of(hBind, gBind, runRBind), true, Map.copyOf(ctors));
      OptCtx ctxR = new OptCtx(true, 4);
      Doc postR = JstgOpt.run(preR, "demand-thunk-elision", ctxR);
      check("w40: recursive thunk never rewrites", postR == preR, "document changed");
      Compiled preRC = compileDoc(preR);
      checkLoader(preRC, "recursive pre");
      Info infoR = linkEntry(preRC, "W40H", "runRec", 1, List.of("lifted"), List.of("lifted"));
      long vR = runEntry(infoR, intCon(0));
      check("w40: recursive group stays lazy", vR == 1L, "got=" + vR);
    } catch (Throwable e) {
      check("w40: shared/recursive fail-closed", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------- T9: order-unsafe demand stays lazy

  /**
   * Frontend {@code S} demand without entry order admits only total-value
   * right-hand sides: a diverging thunk at such a position must stay lazy
   * (evaluating it early could overtake the callee's own prior effects),
   * while a value at the same position is still forced at the call site.
   */
  private static void orderUnsafeDemandFailClosed() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident sf = gid("u", "W40O", "strictFirst");
      Ident loopF = gid("u", "W40O", "loopForever");
      Ident run = gid("u", "W40O", "run");
      Ident runC = gid("u", "W40O", "runTotal");
      Ident p = lid("w40o-p");
      Ident q = lid("w40o-q");
      Ident qb = lid("w40o-qb");
      Ident pb = lid("w40o-pb");
      Ident t = lid("w40o-t");
      Ident tc = lid("w40o-tc");
      Ident w = lid("w40o-w");
      Ident z = lid("w40o-z");
      // strictFirst p q = case q of _ -> case p of _ -> I# 1:
      // entry-strict in q, frontend-S in p (order unspecified there).
      Bind sfBind = fun(sf, List.of(localBinder(p, LIFTED), localBinder(q, LIFTED)), LIFTED,
          new CaseE(new App(q, List.of()), localBinder(qb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("default", null, null, List.of(),
                  new CaseE(new App(p, List.of()), localBinder(pb, LIFTED),
                      new AltType("alg", 0, null, null),
                      List.of(new Alt("default", null, null, List.of(),
                          new ConE(intBoxId(), List.of(new LitArg(intLit("1"))),
                              List.of(INT)))))))));
      Bind loopBind = fun(loopF, List.of(localBinder(w, LIFTED)), LIFTED,
          new App(loopF, List.of(new VarArg(w))));
      Bind runBind = fun(run, List.of(localBinder(z, LIFTED)), LIFTED,
          new LetE(false, false,
              List.of(localThunk(localBinder(t, LIFTED), List.of(z),
                  new App(loopF, List.of(new VarArg(z))))),
              new App(sf, List.of(new VarArg(t), new VarArg(z)))));
      Bind runCBind = fun(runC, List.of(localBinder(z, LIFTED)), LIFTED,
          new LetE(false, false,
              List.of(localThunk(localBinder(tc, LIFTED),
                  new ConE(intBoxId(), List.of(new LitArg(intLit("9"))), List.of(INT)))),
              new App(sf, List.of(new VarArg(tc), new VarArg(z)))));
      Doc pre = singleGroup("W40O", List.of(sfBind, loopBind, runBind, runCBind), true, ctors);
      ImportDirectLowering.registerDoc(pre, "2.3-draft",
          Map.of(sf.key(), new OptFacts(null, null, List.of("S", "L"), null)));
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "demand-thunk-elision", ctx);
      check("w40: total value at S position still rewrites",
          rewrites(ctx, DemandThunkElisionPass.STRICT_CALL_ARG) >= 1,
          "rewrites=" + rewrites(ctx, DemandThunkElisionPass.STRICT_CALL_ARG));
      Bind postRun = topBind(post, run.key());
      check("w40: diverging thunk at S position stays lazy",
          postRun != null && postRun.rhs() instanceof Closure c
              && hasUpdatableBind(c.body(), t.key()),
          "t rewritten (order-unsafe)");
      Compiled preC = compileDoc(pre);
      Compiled postC = compileDoc(post);
      checkLoader(preC, "order-unsafe pre");
      checkLoader(postC, "order-unsafe post");
      Info postInfoC = linkEntry(postC, "W40O", "runTotal", 1,
          List.of("lifted"), List.of("lifted"));
      long vC = runEntry(postInfoC, intCon(0));
      check("w40: total-value control evaluates", vC == 1L, "got=" + vC);
    } catch (Throwable e) {
      check("w40: order-unsafe fail-closed", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------- T10: allocation bytes per run drop

  /**
   * The strict-call program from T1 is linked before and after the pass and
   * each is evaluated repeatedly on one thread: thread-allocated bytes over
   * the batch must drop, proving the removed {@code Thunk} traffic was
   * load-bearing at runtime, not just absent from the classfile.
   */
  private static void runtimeAllocationBytesDrop() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident f = gid("u", "W40R", "strictId");
      Ident h = gid("u", "W40R", "seven");
      Ident run = gid("u", "W40R", "run");
      Ident x = lid("w40r-x");
      Ident b = lid("w40r-b");
      Ident t = lid("w40r-t");
      Ident z = lid("w40r-z");
      Bind fBind = fun(f, List.of(localBinder(x, LIFTED)), LIFTED,
          new CaseE(new App(x, List.of()), localBinder(b, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("default", null, null, List.of(), new App(x, List.of())))));
      Bind hBind = thunk(h,
          new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INT)));
      Bind runBind = fun(run, List.of(localBinder(z, LIFTED)), LIFTED,
          new LetE(false, false,
              List.of(localThunk(localBinder(t, LIFTED), new App(h, List.of()))),
              new App(f, List.of(new VarArg(t)))));
      Doc pre = singleGroup("W40R", List.of(fBind, hBind, runBind), false, ctors);
      Doc post = JstgOpt.run(pre, "demand-thunk-elision", new OptCtx(true, 4));
      Compiled preC = compileDoc(pre);
      Compiled postC = compileDoc(post);
      checkLoader(preC, "bytes pre");
      checkLoader(postC, "bytes post");
      Info preInfo = linkEntry(preC, "W40R", "run", 1, List.of("lifted"), List.of("lifted"));
      Info postInfo =
          linkEntry(postC, "W40R", "run", 1, List.of("lifted"), List.of("lifted"));
      if (threadAllocatedBytes() < 0) {
        check("w40: thread allocation accounting available", false, "unsupported JVM");
        return;
      }
      for (int k = 0; k < 50; k++) {
        runEntry(preInfo, intCon(0));
        runEntry(postInfo, intCon(0));
      }
      long preMin = Long.MAX_VALUE;
      long postMin = Long.MAX_VALUE;
      for (int round = 0; round < 3; round++) {
        preMin = Math.min(preMin, measureBatch(preInfo, 1500));
        postMin = Math.min(postMin, measureBatch(postInfo, 1500));
      }
      check("w40: runtime allocation bytes/op drop", postMin < preMin,
          "preMin=" + preMin + " postMin=" + postMin);
    } catch (Throwable e) {
      check("w40: runtime bytes drop", false, String.valueOf(e));
    }
  }

  private static long measureBatch(Info entry, int runs) throws Exception {
    Con arg = intCon(0);
    long first = runEntry(entry, arg);
    if (first != 7L) {
      throw new IllegalStateException("unexpected value " + first);
    }
    long before = threadAllocatedBytes();
    for (int k = 0; k < runs; k++) {
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = arg;
      f.next = entry;
      int status = runToDone(f);
      if (status != Abi.DONE || !(f.r[0] instanceof Con) || conWord(f.r[0]) != 7L) {
        throw new IllegalStateException("status=" + status + " r0=" + f.r[0]);
      }
    }
    return threadAllocatedBytes() - before;
  }
}
