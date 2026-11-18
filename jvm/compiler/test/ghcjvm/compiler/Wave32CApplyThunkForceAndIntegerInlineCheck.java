// SPDX-License-Identifier: Apache-2.0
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
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Apply;
import ghcjvm.rts.ApplyBootstrap;
import ghcjvm.rts.ApplyFrame;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Pap;
import ghcjvm.rts.RtsExceptions;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.ThreadId;
import ghcjvm.rts.ThreadObserveOps;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 32C check: JFR-guided direct {@code Thunk} forcing in {@code Apply.*},
 * call-site {@code IS} {@code Integer} fast paths, strict-arg {@code
 * OptimisticEval}, WHNF-conditional {@code shadowLeafCall} / {@code
 * directDepth} release, and fast {@code ListOps.elemThreadId}.
 *
 * <p>Run in both modes: {@code java ... ghcjvm.compiler.Wave32CApplyThunkForceAndIntegerInlineCheck}
 * with default flags and with {@code -Dghcjvm.fastRuntime=true
 * -Dghcjvm.allowUserFfi=true}.
 */
public final class Wave32CApplyThunkForceAndIntegerInlineCheck {
  private Wave32CApplyThunkForceAndIntegerInlineCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    applyThunkForce();
    bareInfoPic();
    integerAdmission();
    integerTier3EndToEnd();
    integerCallSiteEmission();
    integerRts();
    listOpsFast();
    whnfLeafPredicates();
    shadowLeafEmission();
    return FAILURES.size();
  }

  // ------------------------------------------------- Pillar 4: fast ListOps

  private static Info listConInfo(String module, String name, int tag, byte[] reps) {
    return Info.constructor(module + "." + name, tag, reps);
  }

  private static Info w32cThreadIdInfo() {
    return listConInfo("GHC.Internal.Conc.Sync", "ThreadId", 1, new byte[] {Abi.REP_REF});
  }

  private static Info w32cConsInfo() {
    return listConInfo("GHC.Internal.Types", ":", 2,
        new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Info w32cNilInfo() {
    return listConInfo("GHC.Internal.Types", "[]", 1, new byte[0]);
  }

  private static Info w32cFalseInfo() {
    return listConInfo("GHC.Internal.Types", "False", 1, new byte[0]);
  }

  private static Info w32cTrueInfo() {
    return listConInfo("GHC.Internal.Types", "True", 2, new byte[0]);
  }

  private static Info w32cEqDictInfo() {
    return listConInfo("GHC.Internal.Classes", "C:Eq", 1,
        new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static final class W32CEqBody extends Code {
    final Info self;

    W32CEqBody() {
      this.self = Info.thunk(this, 0, "w32c-eqfun");
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w32c-eqfun entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info w32cEqMethodInfo(String name) {
    return Info.blockWithFormal(new W32CEqBody(), 0, Abi.FUNCTION, name, 0, 2, 2, 0, 0);
  }

  private static Object w32cCanonicalDict() {
    return new Con.R2(w32cEqDictInfo(),
        Pap.ofFunction(w32cEqMethodInfo("GHC.Internal.Conc.Sync.$fEqThreadId_$c==")),
        Pap.ofFunction(
            w32cEqMethodInfo("GHC.Internal.Conc.Sync.$fEqThreadId_$c/=")));
  }

  private static Object w32cBox(Info tidInfo, ThreadId tid) {
    return new Con.R1(tidInfo, tid);
  }

  private static Object w32cSpine(Info cons, Info tid, Object nil, ThreadId... tids) {
    Object acc = nil;
    for (int i = tids.length - 1; i >= 0; i--) {
      acc = new Con.R2(cons, new Con.R1(tid, tids[i]), acc);
    }
    return acc;
  }

  /** Mixed spine: every third cell routes through a published indirection thunk. */
  private static Object w32cMixedSpine(Info cons, Info tid, Object nil, ThreadId... tids) {
    Object acc = nil;
    for (int i = tids.length - 1; i >= 0; i--) {
      Object cell = new Con.R2(cons, new Con.R1(tid, tids[i]), acc);
      if (i % 3 == 0) {
        Thunk t = new Thunk(new W32CEqBody().self);
        t.publish(cell);
        acc = t;
      } else {
        acc = cell;
      }
    }
    return acc;
  }

  private static void listOpsFast() {
    try {
      Info tid = w32cThreadIdInfo();
      Info cons = w32cConsInfo();
      Info nilI = w32cNilInfo();
      Object nil = new Con.C0(nilI);
      Object falseCon = new Con.C0(w32cFalseInfo());
      Object trueCon = new Con.C0(w32cTrueInfo());
      Object dict = w32cCanonicalDict();
      Scheduler s = new Scheduler(1);
      int n = 200;
      Fiber[] fs = new Fiber[n];
      for (int i = 0; i < n; i++) {
        fs[i] = s.newFiber(0);
      }
      ThreadId[] ts = new ThreadId[n];
      for (int i = 0; i < n; i++) {
        ts[i] = ThreadId.forFiber(fs[i]);
      }
      // Pure spine: batch accounting is exact (one fuel per skipped cell).
      Object list = w32cSpine(cons, tid, nil, ts);
      Fiber f = s.newFiber(0);
      f.fuel = 10000;
      int st = ThreadObserveOps.wlenAcc(f, list, 0L, cons, nilI, nil);
      check("w32c: wlenAcc pure counts", st == LIST_DONE && f.w[0] == n,
          "st=" + st + " w0=" + f.w[0]);
      check("w32c: wlenAcc pure fuel exact", f.fuel == 10000 - n, "fuel=" + f.fuel);
      // Absent needle walks the whole batch spine with exact debit.
      Fiber ghost = s.newFiber(0);
      ThreadId absent = ThreadId.forFiber(ghost);
      f.fuel = 10000;
      int se = ThreadObserveOps.elemThreadId(f, dict, w32cBox(tid, absent), list, cons, nilI,
          nil, falseCon, trueCon);
      check("w32c: elem absent walks", se == LIST_DONE && f.r[0] == falseCon,
          "st=" + se + " r0=" + f.r[0]);
      check("w32c: elem absent fuel exact", f.fuel == 10000 - n, "fuel=" + f.fuel);
      // Mixed thunk-indirection spine: same count, same debit.
      Object mixed = w32cMixedSpine(cons, tid, nil, ts);
      f.fuel = 10000;
      int sm = ThreadObserveOps.wlenAcc(f, mixed, 0L, cons, nilI, nil);
      check("w32c: wlenAcc mixed counts", sm == LIST_DONE && f.w[0] == n,
          "st=" + sm + " w0=" + f.w[0]);
      check("w32c: wlenAcc mixed fuel exact", f.fuel == 10000 - n, "fuel=" + f.fuel);
      f.fuel = 10000;
      int me = ThreadObserveOps.elemThreadId(f, dict, w32cBox(tid, ts[n - 1]), mixed, cons,
          nilI, nil, falseCon, trueCon);
      check("w32c: elem mixed finds tail",
          me == LIST_DONE && f.r[0] == trueCon, "st=" + me + " r0=" + f.r[0]);
      check("w32c: elem mixed fuel exact", f.fuel == 10000 - (n - 1), "fuel=" + f.fuel);
      // Lazy partial list: head match never forces the tail.
      Code boom = new Code() {
        final Info entry = Info.thunk(this, 0, "w32c-boom");

        @Override
        public int run(int label, Fiber ff) {
          return ff.fault("w32c-boom entered");
        }

        @Override
        public Info info(int label) {
          return entry;
        }
      };
      Thunk tail = Thunk.of0(boom.info(0));
      Object partial = new Con.R2(cons, new Con.R1(tid, ts[0]), tail);
      f.fuel = 10000;
      int pe = ThreadObserveOps.elemThreadId(f, dict, w32cBox(tid, ts[0]), partial, cons,
          nilI, nil, falseCon, trueCon);
      check("w32c: elem partial head wins",
          pe == LIST_DONE && f.r[0] == trueCon, "st=" + pe + " r0=" + f.r[0]);
      check("w32c: elem partial never forces tail", f.faultMessage() == null,
          String.valueOf(f.faultMessage()));
      // unwrapEvaluatedThreadId fast path: direct box, non-Thunk miss, indirection.
      check("w32c: unwrap direct box",
          ThreadObserveOps.unwrapEvaluatedThreadId(new Con.R1(tid, ts[0])) == ts[0], "miss");
      check("w32c: unwrap non-thunk miss",
          ThreadObserveOps.unwrapEvaluatedThreadId(new Object()) == null, "hit");
      Thunk ind = new Thunk(new W32CEqBody().self);
      ind.publish(new Con.R1(tid, ts[1]));
      check("w32c: unwrap indirection",
          ThreadObserveOps.unwrapEvaluatedThreadId(ind) == ts[1], "miss");
    } catch (Throwable t) {
      check("w32c: fast list ops", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Pillar 2: predicates

  private static Object invokePredicate(String name, Class<?>[] params, Object... args)
      throws Exception {
    java.lang.reflect.Method m = Codegen.class.getDeclaredMethod(name, params);
    m.setAccessible(true);
    return m.invoke(null, args);
  }

  private static Closure wrapLikeClosure() {
    Ident w = lid("w32c-p-w");
    Ident b = lid("w32c-p-b");
    Ident wc = conIdent("u", "W32C", "W");
    Ident cc = conIdent("u", "W32C", "C2");
    CaseE body = new CaseE(new App(w, List.of()), localBinder(lid("w32c-p-c"), LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", wc, null, List.of(localBinder(b, LIFTED)),
            new ConE(cc, List.of(new VarArg(b)), List.of(LIFTED)))));
    return new Closure("reentrant", "none", List.of(), List.of(localBinder(w, LIFTED)), body,
        LIFTED, false);
  }

  private static void whnfLeafPredicates() {
    try {
      // Conditional-leaf wrapper scrutinizing its PtrRep formal: index 0.
      int idx = (int) invokePredicate("whnfConditionalScrutIndex",
          new Class<?>[] {Closure.class}, wrapLikeClosure());
      check("w32c: conditional leaf finds scrutinee", idx == 0, "idx=" + idx);
      // Non-case body refuses.
      Closure conBody = new Closure("reentrant", "none", List.of(),
          List.of(localBinder(lid("w32c-p-w2"), LIFTED)),
          new ConE(conIdent("u", "W32C", "K2"), List.of(), List.of()), LIFTED, false);
      int idxCon = (int) invokePredicate("whnfConditionalScrutIndex",
          new Class<?>[] {Closure.class}, conBody);
      check("w32c: con body refuses", idxCon < 0, "idx=" + idxCon);
      // Call rhs refuses (a call can push frames).
      Ident w3 = lid("w32c-p-w3");
      CaseE callRhs = new CaseE(new App(w3, List.of()), localBinder(lid("w32c-p-c3"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", conIdent("u", "W32C", "W"), null,
              List.of(localBinder(lid("w32c-p-b3"), LIFTED)),
              new App(lid("w32c-p-f3"), List.of()))));
      Closure callCl = new Closure("reentrant", "none", List.of(),
          List.of(localBinder(w3, LIFTED)), callRhs, LIFTED, false);
      int idxCall = (int) invokePredicate("whnfConditionalScrutIndex",
          new Class<?>[] {Closure.class}, callCl);
      check("w32c: call rhs refuses", idxCall < 0, "idx=" + idxCall);
      // Word formal refuses (not a PtrRep scrutinee).
      Ident w4 = lid("w32c-p-w4");
      CaseE wordCase = new CaseE(new App(w4, List.of()), localBinder(lid("w32c-p-c4"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(conIdent("u", "W32C", "K2"), List.of(), List.of()))));
      Closure wordCl = new Closure("reentrant", "none", List.of(),
          List.of(localBinder(w4, INT)), wordCase, LIFTED, false);
      int idxWord = (int) invokePredicate("whnfConditionalScrutIndex",
          new Class<?>[] {Closure.class}, wordCl);
      check("w32c: word formal refuses", idxWord < 0, "idx=" + idxWord);
      // Direct-return inline gate: scalar small admits, scalar big pins takDoc,
      // singleRef small is new, singleRef big refuses.
      CaseE smallScalar = smallScalarCase();
      boolean immSmall = (boolean) invokePredicate("directReturnInlineEligible",
          new Class<?>[] {CaseE.class, List.class}, smallScalar, List.of(Rep.INT));
      check("w32c: scalar small admits", immSmall, "refused");
      CaseE bigScalar = bigScalarCase();
      boolean immBig = (boolean) invokePredicate("directReturnInlineEligible",
          new Class<?>[] {CaseE.class, List.class}, bigScalar, List.of(Rep.INT));
      check("w32c: scalar big pins takDoc", !immBig, "admitted");
      CaseE smallRef = smallRefCase();
      boolean refSmall = (boolean) invokePredicate("directReturnInlineEligible",
          new Class<?>[] {CaseE.class, List.class}, smallRef, List.of(Rep.LIFTED));
      check("w32c: singleRef small admits", refSmall, "refused");
      CaseE bigRef = bigRefCase();
      boolean refBig = (boolean) invokePredicate("directReturnInlineEligible",
          new Class<?>[] {CaseE.class, List.class}, bigRef, List.of(Rep.LIFTED));
      check("w32c: singleRef big refuses", !refBig, "admitted");
      CaseE multiRef = smallRefCase();
      boolean refMulti = (boolean) invokePredicate("directReturnInlineEligible",
          new Class<?>[] {CaseE.class, List.class}, multiRef,
          List.of(Rep.LIFTED, Rep.LIFTED));
      check("w32c: multiRef refuses", !refMulti, "admitted");
    } catch (Throwable t) {
      check("w32c: leaf predicates", false, String.valueOf(t));
    }
  }

  private static CaseE smallScalarCase() {
    Ident s = lid("w32c-s-s");
    return new CaseE(new App(s, List.of()), localBinder(lid("w32c-s-c"), INT),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(conIdent("u", "W32C", "K2"), List.of(), List.of()))));
  }

  private static CaseE bigScalarCase() {
    Expr scrut = new App(lid("w32c-b-0"), List.of());
    for (int i = 1; i <= 10; i++) {
      Ident v = lid("w32c-b-" + i);
      scrut = new CaseE(scrut, localBinder(v, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(conIdent("u", "W32C", "K2"), List.of(), List.of()))));
    }
    return (CaseE) scrut;
  }

  private static CaseE smallRefCase() {
    Ident s = lid("w32c-r-s");
    return new CaseE(new App(s, List.of()), localBinder(lid("w32c-r-c"), LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(conIdent("u", "W32C", "K2"), List.of(), List.of()))));
  }

  private static CaseE bigRefCase() {
    Expr scrut = new App(lid("w32c-br-0"), List.of());
    for (int i = 1; i <= 10; i++) {
      Ident v = lid("w32c-br-" + i);
      scrut = new CaseE(scrut, localBinder(v, LIFTED), new AltType("alg", 0, null, null),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(conIdent("u", "W32C", "K2"), List.of(), List.of()))));
    }
    return (CaseE) scrut;
  }

  // ------------------------------------------------- Pillar 2: shadow emission

  private static Doc shadowLeafModule() {
    Constructor wCon = new Constructor(conIdent("u", "W32C", "W"), null, 1, 1,
        List.of(Rep.LIFTED), null);
    Constructor c2Con = new Constructor(conIdent("u", "W32C", "C2"), null, 2, 1,
        List.of(Rep.LIFTED), null);
    // goE returns K v (the payload wrapped), so this module's K is unary —
    // unlike the nullary K shared by the admission tests.
    Constructor kCon = new Constructor(conIdent("u", "W32C", "K"), null, 1, 1,
        List.of(Rep.LIFTED), null);
    Constructor p2Con = new Constructor(conIdent("u", "W32C", "P2"), null, 1, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(wCon.id().key(), wCon);
    ctors.put(c2Con.id().key(), c2Con);
    ctors.put(kCon.id().key(), kCon);
    ctors.put(p2Con.id().key(), p2Con);
    Ident w = lid("w32c-sh-w");
    Ident b = lid("w32c-sh-b");
    Bind wrap = fun(gid("u", "W32C", "wrap"),
        List.of(localBinder(w, LIFTED)), LIFTED,
        new CaseE(new App(w, List.of()), localBinder(lid("w32c-sh-wc"), LIFTED),
            new AltType("alg", 0, null, null),
            List.of(new Alt("data", wCon.id(), null, List.of(localBinder(b, LIFTED)),
                new ConE(c2Con.id(), List.of(new VarArg(b)), List.of(LIFTED))))));
    Ident x = lid("w32c-sh-x");
    Ident v = lid("w32c-sh-v");
    Bind goE = fun(gid("u", "W32C", "goE"), List.of(localBinder(x, LIFTED)), LIFTED,
        new CaseE(new App(gid("u", "W32C", "wrap"), List.of(new VarArg(x))),
            localBinder(lid("w32c-sh-ec"), LIFTED), new AltType("alg", 0, null, null),
            List.of(new Alt("data", c2Con.id(), null, List.of(localBinder(v, LIFTED)),
                new ConE(kCon.id(), List.of(new VarArg(v)), List.of(LIFTED))))));
    // pairFn returns two references (multiRef): a non-tail call to it cannot
    // take the inline epilogue, so big's call site keeps the bounded-tail
    // b<return> edge. pairFn's body scrutinizes a call (never a bare formal),
    // so neither the leaf fast path nor the WHNF-conditional path claims it.
    Ident px = lid("w32c-sh-px");
    Ident py = lid("w32c-sh-py");
    Ident pa = lid("w32c-sh-pa");
    Bind pairFn = fun(gid("u", "W32C", "pairFn"),
        List.of(localBinder(px, LIFTED), localBinder(py, LIFTED)), LIFTED,
        new CaseE(new App(gid("u", "W32C", "goE"), List.of(new VarArg(px))),
            localBinder(lid("w32c-sh-pc"), LIFTED), new AltType("alg", 0, null, null),
            List.of(new Alt("data", kCon.id(), null, List.of(localBinder(pa, LIFTED)),
                new ConE(p2Con.id(), List.of(new VarArg(pa), new VarArg(py)),
                    List.of(LIFTED, LIFTED))))));
    Ident bx = lid("w32c-sh-bx");
    Ident by = lid("w32c-sh-by");
    Ident ba = lid("w32c-sh-ba");
    Ident bb = lid("w32c-sh-bb");
    // Two alternatives: the inline epilogue refuses multi-alt dispatches,
    // so big's call site keeps the bounded-tail b<return> edge while goE's
    // single-alt singleRef call inlines. The default never fires (pairFn
    // always returns P2) but keeps the dispatch honest.
    Bind big = fun(gid("u", "W32C", "big"),
        List.of(localBinder(bx, LIFTED), localBinder(by, LIFTED)), LIFTED,
        new CaseE(new App(gid("u", "W32C", "pairFn"), List.of(new VarArg(bx), new VarArg(by))),
            localBinder(lid("w32c-sh-bc"), LIFTED), new AltType("alg", 0, null, null),
            List.of(new Alt("data", p2Con.id(), null,
                List.of(localBinder(ba, LIFTED), localBinder(bb, LIFTED)),
                new ConE(kCon.id(), List.of(new VarArg(ba)), List.of(LIFTED))),
                new Alt("default", null, null, List.of(), new App(by, List.of())))));
    return docOf("W32C", List.of(new BindGroup(false, List.of(wrap, goE, pairFn, big))), ctors,
        Map.of());
  }

  /**
   * Counts same-class bare-{@code b<N>} invokes issued from {@code $direct}
   * methods with the given descriptor (non-inlined return continuations).
   * Block dispatch from {@code run} is excluded: only direct entries resume
   * through {@code b<return>} (see {@code emitDirectReturnEpilogue}).
   */
  private static int countDirectReturnEdges(byte[] bytes, String className, String callerDesc)
      throws Exception {
    int n = 0;
    String internal = className.replace('.', '/');
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().matches("b\\d+\\$direct")
          || !m.methodType().stringValue().equals(callerDesc)
          || m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(internal)
            && inv.method().name().stringValue().matches("b\\d+")) {
          n++;
        }
      }
    }
    return n;
  }

  private static boolean hasFiberCall(byte[] bytes, String name) throws Exception {
    return hasInvoke(bytes, "ghcjvm/rts/Fiber", name);
  }

  /**
   * WHNF-conditional leaf calls run inline with no dispatcher bounce and no
   * accumulating depth: evaluated and thunk arguments agree, the release
   * pairing is in the bytecode, and single-reference continuations inline.
   */
  private static void shadowLeafEmission() {
    try {
      Doc doc = shadowLeafModule();
      Compiled c = compileDoc(doc, null);
      checkLoader(c, "shadow module");
      // Single-reference (and scalar) direct returns inline: the one-ref
      // $direct entries resume without a b<return> edge, while the
      // multiRef call in big keeps exactly the bounded-tail pairing
      // (leaveDirect before b<return> under tryEnterBoundedTail).
      String oneRef =
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I";
      String twoRef =
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I";
      check("w32c: shadow emits bounded-tail pairing",
          hasFiberCall(c.bytes(), "tryEnterBoundedTail"), "no tail grant");
      check("w32c: shadow inlines singleRef returns",
          countDirectReturnEdges(c.bytes(), c.cg().className, oneRef) == 0, "b<return> remains");
      check("w32c: shadow keeps multiRef tail edge",
          countDirectReturnEdges(c.bytes(), c.cg().className, twoRef) >= 1, "no b<return> edge");
      Map<String, byte[]> files = filesOf(c.cg().className, c.bytes(), c.cg(), c.order());
      Info goE = linkEntry(files, "W32C", "goE", 1, List.of("lifted"), List.of("lifted"));
      Info wInfo = Info.constructor("W32C.W", 1, new byte[] {Abi.REP_REF});
      Info c2Info = Info.constructor("W32C.C2", 2, new byte[] {Abi.REP_REF});
      Object payload = intCon(301);
      Object wBox = Con.make(wInfo, new long[0], new Object[] {payload});
      Fiber f = runWith(goE, List.of("ref"), new long[0], new Object[] {wBox},
          Abi.DEFAULT_FUEL, 1 << 20);
      Object got = f.r[0];
      check("w32c: shadow evaluated arg is exact",
          got instanceof Con c0 && c0.ref(0) == payload, String.valueOf(got));
      check("w32c: shadow leaves no depth", f.directDepth == 0, "depth=" + f.directDepth);
      Thunk lazyW = singleEntryThunk(wBox, "w32c-sh-lazy");
      Fiber f2 = runWith(goE, List.of("ref"), new long[0], new Object[] {lazyW},
          Abi.DEFAULT_FUEL, 1 << 20);
      Object got2 = f2.r[0];
      check("w32c: eager thunk arg agrees",
          got2 instanceof Con c1 && c1.ref(0) == payload, String.valueOf(got2));
      check("w32c: eager path leaves no depth", f2.directDepth == 0,
          "depth=" + f2.directDepth);
      // Deep sequential chain: 200 iterations keep depth at zero.
      Fiber f3 = freshFiber();
      f3.fuel = Abi.DEFAULT_FUEL;
      for (int i = 0; i < 200; i++) {
        if (!f3.reserve(4, 8)) {
          throw new IllegalStateException("reserve: " + f3.faultMessage());
        }
        f3.pushInfo(Stop.frame(0, 1));
        f3.r[0] = wBox;
        f3.next = goE;
        pump(f3);
        if (!(f3.r[0] instanceof Con cc && cc.ref(0) == payload)) {
          check("w32c: shadow chain stays exact", false, "iter=" + i + " r0=" + f3.r[0]);
          return;
        }
        if (f3.stackDepthRefs() != 0 || f3.directDepth != 0) {
          check("w32c: shadow chain keeps depth zero", false,
              "iter=" + i + " refs=" + f3.stackDepthRefs() + " depth=" + f3.directDepth);
          return;
        }
      }
      check("w32c: shadow chain stays exact", true, "");
      check("w32c: shadow chain keeps depth zero", true, "");
      // The multiRef path releases the direct grant before resuming through
      // the bounded tail budget: 200 big iterations keep depth at zero.
      Info big = linkEntry(files, "W32C", "big", 2, List.of("lifted", "lifted"),
          List.of("lifted"));
      Fiber f4 = freshFiber();
      f4.fuel = Abi.DEFAULT_FUEL;
      for (int i = 0; i < 200; i++) {
        if (!f4.reserve(4, 8)) {
          throw new IllegalStateException("reserve: " + f4.faultMessage());
        }
        f4.pushInfo(Stop.frame(0, 1));
        f4.r[0] = wBox;
        f4.r[1] = wBox;
        f4.next = big;
        pump(f4);
        if (!(f4.r[0] instanceof Con cb && cb.ref(0) == payload)) {
          check("w32c: shadow big stays exact", false, "iter=" + i + " r0=" + f4.r[0]);
          return;
        }
        if (f4.stackDepthRefs() != 0 || f4.directDepth != 0) {
          check("w32c: shadow big keeps depth zero", false,
              "iter=" + i + " refs=" + f4.stackDepthRefs() + " depth=" + f4.directDepth);
          return;
        }
      }
      check("w32c: shadow big stays exact", true, "");
      check("w32c: shadow big keeps depth zero", true, "");
    } catch (Throwable t) {
      check("w32c: shadow emission", false, String.valueOf(t));
    }
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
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

  // ------------------------------------------------------------ RTS fixtures

  private static Info intBoxInfo() {
    return Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  }

  private static Con intCon(long v) {
    return Con.make(intBoxInfo(), new long[] {v}, new Object[0]);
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

  private static int runToDone(Fiber f) {
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return status;
  }

  /** Function probe recording incoming lanes, returning a preset value. */
  private static final class LaneProbe extends Code {
    final Object result;
    Object seen0;
    long seenW0;
    boolean ran;

    LaneProbe(Object result) {
      this.result = result;
    }

    @Override
    public int run(int label, Fiber f) {
      ran = true;
      seen0 = f.r[0];
      seenW0 = f.w[0];
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  private static Info funInfo(String name, int words, int refs, int arity, LaneProbe probe) {
    return Info.blockWithFormal(probe, 0, Abi.FUNCTION, name, words, refs, arity, 0, 0);
  }

  /** Zero-slot return point recording whatever the dispatcher delivers. */
  private static final class ReturnSink extends Code {
    final List<Object> delivered = new ArrayList<>();
    final Info frame;

    ReturnSink(String name) {
      this.frame = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      f.popFrame(frame);
      delivered.add(f.r[0]);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return frame;
    }
  }

  /**
   * One-shot driver mimicking a compiled unknown-apply site: pushes the
   * return frame, runs the transfer, and returns the status with the stack
   * intact for the dispatcher.
   */
  private abstract static class ApplyDriver extends Code {
    final ReturnSink sink;
    final Info entry;
    int status = -999;

    ApplyDriver(ReturnSink sink, String name) {
      this.sink = sink;
      this.entry = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    abstract int transfer(Fiber f);

    @Override
    public int run(int label, Fiber f) {
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      f.pushInfo(sink.frame);
      status = transfer(f);
      return status;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static Fiber driveToDone(ApplyDriver d) {
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    f.next = d.entry;
    runToDone(f);
    if (d.sink.delivered.size() != 1) {
      throw new IllegalStateException("delivered=" + d.sink.delivered);
    }
    return f;
  }

  /** Thunk body evaluating to a preset function value, counting runs. */
  private static final class PapBody extends Code {
    final Object value;
    int runs;
    private final Info entry;

    PapBody(Object value, String name) {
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

  /** Thunk body entering its own cell (self-blackhole). */
  private static final class SelfBody extends Code {
    Thunk self;
    int runs;
    private final Info entry;

    SelfBody() {
      this.entry = Info.thunk(this, 0, "w32c-self");
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.r[0] = self;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Direct {@code catch#} handler recording its payload. */
  private static final class CatchHandler extends Code {
    final List<Object> caught = new ArrayList<>();
    private final Info entry;

    CatchHandler() {
      this.entry = Info.block(this, 0, Abi.FUNCTION, "w32c-catch", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      caught.add(f.r[0]);
      f.r[0] = intCon(777);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Single-entry thunk body evaluating to a preset value. */
  private static final class SingleEntryBody extends Code {
    final Object value;
    int runs;
    private final Info entry;

    SingleEntryBody(Object value, String name) {
      this.value = value;
      this.entry = Info.thunk(this, 0, name);
    }

    Info entry() {
      return entry;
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

  private static Thunk singleEntryThunk(Object value, String name) {
    SingleEntryBody b = new SingleEntryBody(value, name);
    return new Thunk.SingleEntry(b.entry(), new long[0], new Object[0]);
  }

  private static void checkClean(String name, Fiber f) {
    check("w32c: " + name + " leaves ref depth zero", f.stackDepthRefs() == 0,
        "refs=" + f.stackDepthRefs());
    check("w32c: " + name + " leaves word depth zero", f.stackDepthWords() == 0,
        "words=" + f.stackDepthWords());
  }

  // ------------------------------------------------- Pillar 1: Apply forcing

  /**
   * Unevaluated {@code SingleEntry} thunk evaluating to a {@code Pap} takes
   * the synchronous {@code forceForApplyDirect} lane: the body runs inline
   * before the first {@code ENTER} in fast mode (zero bounces for the force
   * itself), while default mode keeps the legacy bounce with identical
   * delivery.
   */
  private static void applyThunkForceVoid() {
    try {
      Con expected = intCon(101);
      LaneProbe probe = new LaneProbe(expected);
      Pap pap = Pap.ofFunction(funInfo("w32c-force-void", 0, 0, 1, probe));
      SingleEntryBody body = new SingleEntryBody(pap, "w32c-force-void-body");
      Thunk thunk = new Thunk.SingleEntry(body.entry(), new long[0], new Object[0]);
      ReturnSink sink = new ReturnSink("w32c-force-void-ret");
      ApplyDriver d = new ApplyDriver(sink, "w32c-force-void-drv") {
        @Override
        int transfer(Fiber f) {
          return Apply.applyVoid(f, thunk);
        }
      };
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.next = d.entry;
      int before = body.runs;
      pump(f);
      if (d.sink.delivered.size() != 1) {
        check("w32c: force void delivers", false, "delivered=" + d.sink.delivered);
        return;
      }
      check("w32c: force void delivers", sink.delivered.get(0) == expected,
          String.valueOf(sink.delivered));
      check("w32c: force void probe ran", probe.ran, "ran=" + probe.ran);
      if (isFast()) {
        // Direct means entered without an ENTER bounce: a saturated void
        // entry answers CONTINUE (Pap.enterWithVoid's contract), the
        // dispatcher then runs the entered function inline.
        check("w32c: force void status is direct", d.status == Abi.CONTINUE,
            "status=" + d.status);
        check("w32c: force void runs inline", body.runs == before + 1,
            "runs=" + body.runs);
      } else {
        check("w32c: force void status bounces", d.status == Abi.ENTER,
            "status=" + d.status);
        check("w32c: force void defers body", body.runs == before + 1,
            "runs=" + body.runs);
      }
      checkClean("force void", f);
    } catch (Throwable t) {
      check("w32c: force void", false, String.valueOf(t));
    }
  }

  /** Same synchronous saturation through {@code applyRef} and {@code apply1R}. */
  private static void applyThunkForceRef() {
    try {
      for (String mode : List.of("applyRef", "apply1R")) {
        Con expected = intCon(102);
        LaneProbe probe = new LaneProbe(expected);
        Pap pap = Pap.ofFunction(funInfo("w32c-force-ref-" + mode, 0, 1, 1, probe));
        Thunk thunk = singleEntryThunk(pap, "w32c-force-ref-body-" + mode);
        Object arg = new Object();
        ReturnSink sink = new ReturnSink("w32c-force-ref-ret-" + mode);
        ApplyDriver d = new ApplyDriver(sink, "w32c-force-ref-drv-" + mode) {
          @Override
          int transfer(Fiber f) {
            return mode.equals("applyRef")
                ? Apply.applyRef(f, thunk, arg)
                : Apply.apply1R(f, thunk, arg);
          }
        };
        driveToDone(d);
        check("w32c: force " + mode + " delivers", sink.delivered.get(0) == expected,
            String.valueOf(sink.delivered));
        check("w32c: force " + mode + " passes arg", probe.ran && probe.seen0 == arg,
            "ran=" + probe.ran);
      }
    } catch (Throwable t) {
      check("w32c: force ref", false, String.valueOf(t));
    }
  }

  /** Same synchronous saturation through {@code applyWord} and {@code apply1W}. */
  private static void applyThunkForceWord() {
    try {
      for (String mode : List.of("applyWord", "apply1W")) {
        Con expected = intCon(103);
        LaneProbe probe = new LaneProbe(expected);
        Pap pap = Pap.ofFunction(funInfo("w32c-force-word-" + mode, 1, 0, 1, probe));
        Thunk thunk = singleEntryThunk(pap, "w32c-force-word-body-" + mode);
        ReturnSink sink = new ReturnSink("w32c-force-word-ret-" + mode);
        ApplyDriver d = new ApplyDriver(sink, "w32c-force-word-drv-" + mode) {
          @Override
          int transfer(Fiber f) {
            return mode.equals("applyWord")
                ? Apply.applyWord(f, thunk, 7L)
                : Apply.apply1W(f, thunk, 7L);
          }
        };
        driveToDone(d);
        check("w32c: force " + mode + " delivers", sink.delivered.get(0) == expected,
            String.valueOf(sink.delivered));
        check("w32c: force " + mode + " passes word", probe.ran && probe.seenW0 == 7L,
            "ran=" + probe.ran + " w0=" + probe.seenW0);
      }
    } catch (Throwable t) {
      check("w32c: force word", false, String.valueOf(t));
    }
  }

  /** Same synchronous saturation through {@code applyRefVoid}/{@code applyWordVoid}. */
  private static void applyThunkForceVoidLanes() {
    try {
      {
        Con expected = intCon(104);
        LaneProbe probe = new LaneProbe(expected);
        Pap pap = Pap.ofFunction(funInfo("w32c-force-rv", 0, 1, 2, probe));
        Thunk thunk = singleEntryThunk(pap, "w32c-force-rv-body");
        Object arg = new Object();
        ReturnSink sink = new ReturnSink("w32c-force-rv-ret");
        ApplyDriver d = new ApplyDriver(sink, "w32c-force-rv-drv") {
          @Override
          int transfer(Fiber f) {
            return Apply.applyRefVoid(f, thunk, arg);
          }
        };
        driveToDone(d);
        check("w32c: force refVoid delivers", sink.delivered.get(0) == expected,
            String.valueOf(sink.delivered));
        check("w32c: force refVoid passes arg", probe.ran && probe.seen0 == arg,
            "ran=" + probe.ran);
      }
      {
        Con expected = intCon(105);
        LaneProbe probe = new LaneProbe(expected);
        Pap pap = Pap.ofFunction(funInfo("w32c-force-wv", 1, 0, 2, probe));
        Thunk thunk = singleEntryThunk(pap, "w32c-force-wv-body");
        ReturnSink sink = new ReturnSink("w32c-force-wv-ret");
        ApplyDriver d = new ApplyDriver(sink, "w32c-force-wv-drv") {
          @Override
          int transfer(Fiber f) {
            return Apply.applyWordVoid(f, thunk, 9L);
          }
        };
        driveToDone(d);
        check("w32c: force wordVoid delivers", sink.delivered.get(0) == expected,
            String.valueOf(sink.delivered));
        check("w32c: force wordVoid passes word", probe.ran && probe.seenW0 == 9L,
            "ran=" + probe.ran + " w0=" + probe.seenW0);
      }
    } catch (Throwable t) {
      check("w32c: force void lanes", false, String.valueOf(t));
    }
  }

  /**
   * Self-blackhole still raises {@code <<loop>>}: the direct force takes
   * the fallback lane (never {@code MIN_VALUE}) and the dispatcher unwinds
   * into {@code catch#} identically in both modes.
   */
  private static void applyThunkForceLoop() {
    try {
      SelfBody body = new SelfBody();
      Thunk self = Thunk.of0(body.entry);
      body.self = self;
      CatchHandler handler = new CatchHandler();
      ReturnSink sink = new ReturnSink("w32c-loop-ret");
      Object arg = new Object();
      ApplyDriver d = new ApplyDriver(sink, "w32c-loop-drv") {
        @Override
        int transfer(Fiber f) {
          return Apply.applyRef(f, self, arg);
        }
      };
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      if (!CatchFrame.push(f, handler.entry, Abi.UNMASKED)) {
        throw new IllegalStateException("catch push: " + f.faultMessage());
      }
      f.next = d.entry;
      int status = pump(f);
      check("w32c: loop reaches DONE via catch", status == Abi.DONE,
          "status=" + status + " fault=" + f.faultMessage());
      check("w32c: loop handler catches non-termination",
          handler.caught.size() == 1 && handler.caught.get(0) == RtsExceptions.nonTermination(),
          "caught=" + handler.caught);
      check("w32c: loop self body runs once", body.runs == 1, "runs=" + body.runs);
      check("w32c: loop never takes the direct lane", d.status == Abi.ENTER,
          "status=" + d.status);
      checkClean("loop", f);
    } catch (Throwable t) {
      check("w32c: loop blackhole", false, String.valueOf(t));
    }
  }

  /**
   * Oversaturated {@code applyRR} on an unevaluated thunk keeps the legacy
   * bounce in both modes and completes with chained over-application.
   */
  private static void applyThunkForceOversat() {
    try {
      Con expected = intCon(106);
      LaneProbe probeB = new LaneProbe(expected);
      Pap papB = Pap.ofFunction(funInfo("w32c-over-b", 0, 1, 1, probeB));
      LaneProbe probeA = new LaneProbe(papB);
      Pap papA = Pap.ofFunction(funInfo("w32c-over-a", 0, 1, 1, probeA));
      Thunk thunk = singleEntryThunk(papA, "w32c-over-body");
      Object a0 = new Object();
      Object a1 = new Object();
      ReturnSink sink = new ReturnSink("w32c-over-ret");
      ApplyDriver d = new ApplyDriver(sink, "w32c-over-drv") {
        @Override
        int transfer(Fiber f) {
          return Apply.applyRR(f, thunk, a0, a1);
        }
      };
      driveToDone(d);
      check("w32c: oversat delivers", sink.delivered.get(0) == expected,
          String.valueOf(sink.delivered));
      check("w32c: oversat chains probes",
          probeA.ran && probeA.seen0 == a0 && probeB.ran && probeB.seen0 == a1,
          "a=" + probeA.ran + " b=" + probeB.ran);
      check("w32c: oversat keeps the legacy bounce", d.status == Abi.ENTER,
          "status=" + d.status);
    } catch (Throwable t) {
      check("w32c: oversat fallback", false, String.valueOf(t));
    }
  }

  /**
   * A thunk body returning {@code BLOCK} propagates {@code BLOCK} out of
   * {@code forceForApplyDirect} with the explicit stack intact (the grant is
   * deliberately not released: {@code Fiber.park} already reset the depth).
   * In default mode the gate refuses up front with the body untouched.
   */
  private static void applyThunkForceBlock() {
    try {
      final int[] runs = {0};
      Code blockBody =
          new Code() {
            final Info entry = Info.thunk(this, 0, "w32c-block-body");

            @Override
            public int run(int label, Fiber f) {
              runs[0]++;
              return Abi.BLOCK;
            }

            @Override
            public Info info(int label) {
              return entry;
            }
          };
      Thunk thunk = Thunk.of0(blockBody.info(0));
      Fiber f = freshFiber();
      if (!f.reserve(0, 3)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      Object arg = new Object();
      f.pushR(arg);
      f.pushInfo(ApplyFrame.ref());
      int depth = f.stackDepthRefs();
      int st = Thunk.forceForApplyDirect(f, thunk, ApplyFrame.ref(), depth);
      if (isFast()) {
        check("w32c: block propagates", st == Abi.BLOCK, "status=" + st);
        check("w32c: block runs body once", runs[0] == 1, "runs=" + runs[0]);
        // The updating-thunk claim (updatee + ThunkUpdate frame) stays for
        // resume, exactly like forceDirect's BLOCK lane (park reset the
        // direct grant, so it is deliberately not released here).
        check("w32c: block keeps frames", f.stackDepthRefs() == depth + 2,
            "depth=" + f.stackDepthRefs() + " expected=" + (depth + 2));
      } else {
        check("w32c: block gate refuses", st == Abi.ENTER, "status=" + st);
        check("w32c: block leaves body alone", runs[0] == 0, "runs=" + runs[0]);
        check("w32c: block keeps stack", f.stackDepthRefs() == depth,
            "depth=" + f.stackDepthRefs());
      }
    } catch (Throwable t) {
      check("w32c: block fallback", false, String.valueOf(t));
    }
  }

  /**
   * An updating thunk body doing synchronous {@code raise#} propagates {@code
   * RAISE} out of the direct force on the first run: the body runs once and
   * is never re-entered (rolling back the update frame would loop forever).
   */
  private static void applyThunkForceRaise() {
    try {
      for (String mode : List.of("applyVoid", "applyRef")) {
        final Object payload = new Object();
        final int[] runs = {0};
        Code raiseBody =
            new Code() {
              final Info entry = Info.thunk(this, 0, "w32c-raise-body-" + mode);

              @Override
              public int run(int label, Fiber f) {
                runs[0]++;
                return f.raiseUser(payload);
              }

              @Override
              public Info info(int label) {
                return entry;
              }
            };
        Thunk thunk = Thunk.of0(raiseBody.info(0));
        CatchHandler handler = new CatchHandler();
        ReturnSink sink = new ReturnSink("w32c-raise-ret-" + mode);
        Object arg = new Object();
        ApplyDriver d = new ApplyDriver(sink, "w32c-raise-drv-" + mode) {
          @Override
          int transfer(Fiber f) {
            return mode.equals("applyVoid")
                ? Apply.applyVoid(f, thunk)
                : Apply.applyRef(f, thunk, arg);
          }
        };
        Fiber f = freshFiber();
        if (!f.reserve(4, 8)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        f.pushInfo(Stop.frame(0, 1));
        if (!CatchFrame.push(f, handler.entry, Abi.UNMASKED)) {
          throw new IllegalStateException("catch push: " + f.faultMessage());
        }
        f.next = d.entry;
        int status = pump(f);
        check("w32c: raise " + mode + " reaches DONE via catch", status == Abi.DONE,
            "status=" + status + " fault=" + f.faultMessage());
        // CatchFrame delivery unwraps USER to the thrown payload itself.
        check("w32c: raise " + mode + " handler catches payload",
            handler.caught.size() == 1 && handler.caught.get(0) == payload,
            "caught=" + handler.caught);
        check("w32c: raise " + mode + " body runs once", runs[0] == 1, "runs=" + runs[0]);
        if (isFast()) {
          check("w32c: raise " + mode + " propagates RAISE first run",
              d.status == Abi.RAISE, "status=" + d.status);
        } else {
          check("w32c: raise " + mode + " keeps the legacy bounce",
              d.status == Abi.ENTER, "status=" + d.status);
        }
        checkClean("raise " + mode, f);
      }
    } catch (Throwable t) {
      check("w32c: raise fallback", false, String.valueOf(t));
    }
  }

  /**
   * A {@code SingleEntry} thunk body tail-transferring ({@code f.next =
   * step2}, {@code CONTINUE}) propagates out of the direct force with the
   * captured env intact: step2 runs cleanly and the body runs once (the
   * env was already cleared, so re-entering it would see nulled frees).
   */
  private static void applyThunkForceSingleEntryTail() {
    try {
      for (String mode : List.of("applyVoid", "applyRef")) {
        Con expected = intCon(201);
        LaneProbe probe = new LaneProbe(expected);
        Pap pap = mode.equals("applyVoid")
            ? Pap.ofFunction(funInfo("w32c-tail-fun-" + mode, 0, 0, 1, probe))
            : Pap.ofFunction(funInfo("w32c-tail-fun-" + mode, 0, 1, 1, probe));
        // Step 2 delivers the forced function value; the pending ApplyFrame
        // applies it to the surplus argument on RETURN.
        Code step2 =
            new Code() {
              final Info entry =
                  Info.block(this, 0, Abi.FUNCTION, "w32c-tail-step2-" + mode, 0, 0, 0, 0);

              @Override
              public int run(int label, Fiber f) {
                f.r[0] = pap;
                return Abi.RETURN;
              }

              @Override
              public Info info(int label) {
                return entry;
              }
            };
        final Object marker = new Object();
        final Object[] seenEnv = {null};
        final int[] runs = {0};
        Code step1 =
            new Code() {
              final Info entry = Info.thunk(this, 0, "w32c-tail-step1-" + mode);

              @Override
              public int run(int label, Fiber f) {
                runs[0]++;
                seenEnv[0] = f.r[0];
                f.next = step2.info(0);
                return Abi.CONTINUE;
              }

              @Override
              public Info info(int label) {
                return entry;
              }
            };
        Thunk thunk = new Thunk.SingleEntry(step1.info(0), new long[0], new Object[] {marker});
        Object arg = new Object();
        ReturnSink sink = new ReturnSink("w32c-tail-ret-" + mode);
        ApplyDriver d = new ApplyDriver(sink, "w32c-tail-drv-" + mode) {
          @Override
          int transfer(Fiber f) {
            return mode.equals("applyVoid")
                ? Apply.applyVoid(f, thunk)
                : Apply.applyRef(f, thunk, arg);
          }
        };
        Fiber f = freshFiber();
        if (!f.reserve(4, 8)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        f.pushInfo(Stop.frame(0, 1));
        f.next = d.entry;
        pump(f);
        check("w32c: tail " + mode + " delivers", sink.delivered.size() == 1
            && sink.delivered.get(0) == expected, "delivered=" + sink.delivered);
        check("w32c: tail " + mode + " probe ran", probe.ran, "ran=" + probe.ran);
        if (mode.equals("applyRef")) {
          check("w32c: tail " + mode + " passes arg", probe.seen0 == arg,
              "seen=" + probe.seen0);
        }
        check("w32c: tail " + mode + " step1 runs once", runs[0] == 1, "runs=" + runs[0]);
        check("w32c: tail " + mode + " env intact", seenEnv[0] == marker,
            "seen=" + seenEnv[0]);
        if (isFast()) {
          check("w32c: tail " + mode + " propagates CONTINUE first run",
              d.status == Abi.CONTINUE, "status=" + d.status);
        } else {
          check("w32c: tail " + mode + " keeps the legacy bounce",
              d.status == Abi.ENTER, "status=" + d.status);
        }
        checkClean("tail " + mode, f);
      }
    } catch (Throwable t) {
      check("w32c: tail fallback", false, String.valueOf(t));
    }
  }

  private static void applyThunkForce() {
    applyThunkForceVoid();
    applyThunkForceRef();
    applyThunkForceWord();
    applyThunkForceVoidLanes();
    applyThunkForceLoop();
    applyThunkForceOversat();
    applyThunkForceBlock();
    applyThunkForceRaise();
    applyThunkForceSingleEntryTail();
  }

  // ------------------------------------------------- Pillar 1: bare-Info PIC

  /**
   * Bare {@code FUNCTION} {@code Info} targets stabilize the {@code Void}
   * (and {@code Ref}) PIC: after warmup the site installs a guard (the
   * target changes exactly once off the fallback handle) and every later
   * call is served identically to {@code Apply} with a stable target — zero
   * repeated {@code fallbackVoid} misses.
   */
  private static void bareInfoPic() {
    try {
      check("w32c: void bootstrap registered",
          ApplyBootstrap.ALLOWED_BOOTSTRAPS.contains("bootstrapVoid"),
          String.valueOf(ApplyBootstrap.ALLOWED_BOOTSTRAPS));
      MethodHandles.Lookup lookup = MethodHandles.lookup();
      Con expected = intCon(201);
      LaneProbe probe = new LaneProbe(expected);
      Info bare = funInfo("w32c-bare-void", 0, 0, 1, probe);
      var site = ApplyBootstrap.bootstrapVoid(lookup, "applyVoid",
          MethodType.methodType(int.class, Fiber.class, Object.class));
      var inv = site.dynamicInvoker();
      // Snapshot before the first call: the first fallback already installs
      // the bare-Info guard (proved by PicProbe: transition on invoke #1).
      Object initial = site.getTarget();
      Fiber f1 = freshFiber();
      int picSt = (int) inv.invoke(f1, (Object) bare);
      Fiber f2 = freshFiber();
      int applySt = Apply.applyVoid(f2, bare);
      check("w32c: bare void status identical", picSt == applySt,
          "pic=" + picSt + " apply=" + applySt);
      check("w32c: bare void stack identical",
          f1.stackDepthRefs() == f2.stackDepthRefs()
              && f1.stackDepthWords() == f2.stackDepthWords() && f1.next == f2.next,
          "pic=" + f1.stackDepthRefs() + " apply=" + f2.stackDepthRefs());
      Object current = initial;
      for (int i = 0; i < 1000 && current == initial; i++) {
        Fiber f = freshFiber();
        int st = (int) inv.invoke(f, (Object) bare);
        if (st != picSt) {
          check("w32c: bare void warms up identically", false, "st=" + st);
          return;
        }
        current = site.getTarget();
      }
      check("w32c: bare void installs a guard", current != initial, "no transition");
      int bad = 0;
      for (int i = 0; i < 1000; i++) {
        Fiber f = freshFiber();
        int st = (int) inv.invoke(f, (Object) bare);
        if (st != picSt || f.next != bare) {
          bad++;
        }
      }
      check("w32c: bare void guard hits stay identical", bad == 0, "bad=" + bad);
      check("w32c: bare void site stays stable", site.getTarget() == current, "churned");
      // Ref twin through bootstrapRef / apply1R.
      Con expectedR = intCon(202);
      LaneProbe probeR = new LaneProbe(expectedR);
      Info bareR = funInfo("w32c-bare-ref", 0, 1, 1, probeR);
      var siteR = ApplyBootstrap.bootstrapRef(lookup, "applyRef",
          MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
      var invR = siteR.dynamicInvoker();
      Object arg = new Object();
      // Snapshot before the first call (first fallback installs the guard).
      Object initialR = siteR.getTarget();
      Fiber g1 = freshFiber();
      int picR = (int) invR.invoke(g1, (Object) bareR, arg);
      Fiber g2 = freshFiber();
      int applyR = Apply.apply1R(g2, bareR, arg);
      check("w32c: bare ref status identical", picR == applyR,
          "pic=" + picR + " apply=" + applyR);
      Object currentR = initialR;
      for (int i = 0; i < 1000 && currentR == initialR; i++) {
        Fiber g = freshFiber();
        Object a = new Object();
        int st = (int) invR.invoke(g, (Object) bareR, a);
        if (st != picR) {
          check("w32c: bare ref warms up identically", false, "st=" + st);
          return;
        }
        currentR = siteR.getTarget();
      }
      check("w32c: bare ref installs a guard", currentR != initialR, "no transition");
      int badR = 0;
      for (int i = 0; i < 1000; i++) {
        Fiber g = freshFiber();
        Object a = new Object();
        int st = (int) invR.invoke(g, (Object) bareR, a);
        if (st != picR) {
          badR++;
        }
      }
      check("w32c: bare ref guard hits stay identical", badR == 0, "bad=" + badR);
      check("w32c: bare ref site stays stable", siteR.getTarget() == currentR, "churned");
      // The guarded PIC path delivers the argument end to end (CONTINUE
      // fibers need a dispatcher pump, so drive through the sink driver).
      LaneProbe probeD = new LaneProbe(expectedR);
      Info bareD = funInfo("w32c-bare-ref-drv", 0, 1, 1, probeD);
      Object argD = new Object();
      ReturnSink sinkD = new ReturnSink("w32c-bare-ref-drv-ret");
      ApplyDriver drvD = new ApplyDriver(sinkD, "w32c-bare-ref-drv") {
        @Override
        int transfer(Fiber f) {
          try {
            return (int) invR.invoke(f, (Object) bareD, argD);
          } catch (Throwable t) {
            return f.fault("w32c pic invoke: " + t);
          }
        }
      };
      driveToDone(drvD);
      check("w32c: bare ref pic delivers", sinkD.delivered.get(0) == expectedR,
          String.valueOf(sinkD.delivered));
      check("w32c: bare ref pic passes arg", probeD.ran && probeD.seen0 == argD,
          "ran=" + probeD.ran);
    } catch (Throwable t) {
      check("w32c: bare info pic", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Pillar 3: Integer admission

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

  private static Ident integerFun(String name) {
    return gid("ghc-internal", "GHC.Internal.Bignum.Integer", name);
  }

  private static Constructor integerISConstructor() {
    Ident id = conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IS");
    return new Constructor(id, null, 1, 1, List.of(Rep.INT), null);
  }

  private static Constructor typesIBoxConstructor() {
    Ident id = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    return new Constructor(id, null, 1, 1, List.of(Rep.INT), null);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INT = List.of(Rep.INT);

  private static OptimisticEval.Ctx integerCtx(Set<String> available, Set<String> evaluated,
      Map<String, Constructor> ctors) {
    // Mirror Codegen's optimisticRefOf seeding: every known local maps to its
    // slot kind (all test binders are LIFTED references).
    Map<String, Boolean> refOf = new LinkedHashMap<>();
    for (String k : available) {
      refOf.put(k, Boolean.TRUE);
    }
    for (String k : evaluated) {
      refOf.put(k, Boolean.TRUE);
    }
    return new OptimisticEval.Ctx("w32c-site", available, evaluated, refOf,
        key -> null, ctors, key -> null, Set.of(), "w32c-site", key -> Set.of(),
        (key, idx) -> null);
  }

  /** Mirrors of the package-private {@code ListOps} outcome codes. */
  private static final int LIST_NO_PROGRESS = 0;
  private static final int LIST_ADVANCED = 1;
  private static final int LIST_DONE = 2;

  private static Constructor kBoxConstructor() {
    Ident id = conIdent("u", "W32C", "K");
    return new Constructor(id, null, 1, 0, List.of(), null);
  }

  private static Map<String, Constructor> integerCtors() {
    Constructor is = integerISConstructor();
    Constructor ibox = typesIBoxConstructor();
    Constructor k = kBoxConstructor();
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(is.id().key(), is);
    out.put(ibox.id().key(), ibox);
    out.put(k.id().key(), k);
    return out;
  }

  /** Admission: total workers with WHNF args and a strict consumer go eager. */
  private static void integerAdmission() {
    try {
      Map<String, Constructor> ctors = integerCtors();
      Ident a = lid("w32c-a");
      Ident b = lid("w32c-b");
      Ident x = lid("w32c-x");
      Set<String> whnf = Set.of(a.key(), b.key());
      // xor with WHNF args, consumed by a case on x.
      App xor = new App(integerFun("integerXor"), List.of(new VarArg(a), new VarArg(b)));
      Closure cl = new Closure("updatable", "none", List.of(), List.of(), xor, LIFTED, false);
      CaseE consumer = new CaseE(new App(x, List.of()), localBinder(lid("w32c-c"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(conIdent("u", "W32C", "K"), List.of(), List.of()))));
      LetE let = new LetE(false, false,
          List.of(new Bind(localBinder(x, LIFTED), cl)), consumer);
      OptimisticEval.Decision d =
          OptimisticEval.classify(let, integerCtx(whnf, whnf, ctors));
      check("w32c: xor let goes eager", d.eager(), d.reason());
      check("w32c: xor let reason pins tier3", d.reason().contains("total-integer-let"),
          d.reason());
      // Quot is never admitted, even with WHNF args.
      App quot = new App(integerFun("integerQuot"), List.of(new VarArg(a), new VarArg(b)));
      Closure clQ = new Closure("updatable", "none", List.of(), List.of(), quot, LIFTED, false);
      LetE letQ = new LetE(false, false,
          List.of(new Bind(localBinder(lid("w32c-xq"), LIFTED), clQ)), consumer);
      OptimisticEval.Decision dq =
          OptimisticEval.classify(letQ, integerCtx(whnf, whnf, ctors));
      check("w32c: quot stays lazy", !dq.eager(), dq.reason());
      // Non-WHNF first arg stays lazy (left-to-right bottom order preserved).
      Set<String> half = Set.of(b.key());
      OptimisticEval.Decision dn =
          OptimisticEval.classify(let, integerCtx(half, half, ctors));
      check("w32c: non-whnf first arg stays lazy", !dn.eager(), dn.reason());
      // x as arg1 with a non-WHNF arg0 stays lazy.
      App addX1 = new App(integerFun("integerAdd"), List.of(new VarArg(b), new VarArg(x)));
      Closure clA = new Closure("updatable", "none", List.of(), List.of(), addX1, LIFTED, false);
      CaseE consumerA = new CaseE(new App(lid("w32c-xa"), List.of()),
          localBinder(lid("w32c-ca"), LIFTED), new AltType("alg", 0, null, null),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(conIdent("u", "W32C", "K"), List.of(), List.of()))));
      Ident xa = lid("w32c-xa");
      LetE letA = new LetE(false, false,
          List.of(new Bind(localBinder(xa, LIFTED), clA)), consumerA);
      Set<String> onlyB = Set.of(b.key());
      OptimisticEval.Decision da =
          OptimisticEval.classify(letA, integerCtx(onlyB, onlyB, ctors));
      check("w32c: lazy arg0 with x-as-arg1 stays lazy", !da.eager(), da.reason());
      // FromInt# with a word literal is admitted with a case consumer.
      App fromInt = new App(integerFun("integerFromInt#"),
          List.of(new LitArg(new Lit("number", "int", "5", null, null, null, null, null))));
      Closure clF = new Closure("updatable", "none", List.of(), List.of(), fromInt, LIFTED, false);
      Ident xf = lid("w32c-xf");
      CaseE consumerF = new CaseE(new App(xf, List.of()),
          localBinder(lid("w32c-cf"), LIFTED), new AltType("alg", 0, null, null),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(conIdent("u", "W32C", "K"), List.of(), List.of()))));
      LetE letF = new LetE(false, false,
          List.of(new Bind(localBinder(xf, LIFTED), clF)), consumerF);
      OptimisticEval.Decision df =
          OptimisticEval.classify(letF, integerCtx(Set.of(), Set.of(), ctors));
      check("w32c: fromInt# goes eager", df.eager(), df.reason());
      // Negate with WHNF arg and App consumer is admitted.
      App neg = new App(integerFun("integerNegate"), List.of(new VarArg(a)));
      Closure clN = new Closure("updatable", "none", List.of(), List.of(), neg, LIFTED, false);
      Ident xn = lid("w32c-xn");
      App consumerN = new App(integerFun("integerAbs"), List.of(new VarArg(xn)));
      LetE letN = new LetE(false, false,
          List.of(new Bind(localBinder(xn, LIFTED), clN)), consumerN);
      OptimisticEval.Decision dnn =
          OptimisticEval.classify(letN, integerCtx(whnf, whnf, ctors));
      check("w32c: negate-then-abs goes eager", dnn.eager(), dnn.reason());
    } catch (Throwable t) {
      check("w32c: integer admission", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Pillar 3: Tier-3 end to end

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(new Binder(id, typeReps, true),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Bind thunk(Binder binder, Expr body) {
    return new Bind(binder,
        new Closure("updatable", "none", List.of(), List.of(), body, LIFTED, false));
  }

  private static Doc docOf(String module, List<BindGroup> groups, Map<String, Constructor> ctors,
      Map<String, External> externals) {
    return docOfUnit("u", module, groups, ctors, externals);
  }

  private static Doc docOfUnit(String unit, String module, List<BindGroup> groups,
      Map<String, Constructor> ctors, Map<String, External> externals) {
    return new Doc(unit, module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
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

  private static Map<String, byte[]> filesOf(String className, byte[] bytes, Codegen cg,
      List<Admission.Verdict> order) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(className + ".class", bytes);
    files.put(className + ".link.json",
        cg.manifest(order).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return files;
  }

  private static Info linkEntry(Map<String, byte[]> files, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private static Fiber runWith(Info info, List<String> resultReps, long[] words, Object[] refs,
      long fuel, int stackLimit) throws Exception {
    Fiber f = new Fiber(fuel, stackLimit, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && resultReps.get(0).equals("int");
    f.pushInfo(wordResult ? Stop.frame(1, 0) : Stop.frame(0, 1));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f;
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w32c: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w32c: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static String siteReason(Compiled c, String module, String localName) {
    String needle = "\"name\":\"" + localName + "\"";
    for (Map.Entry<String, String> e : c.cg().optimisticSiteOutcomes().entrySet()) {
      if (e.getKey().startsWith(module + "::") && e.getKey().contains(needle)) {
        return e.getValue();
      }
    }
    return "<missing>";
  }

  private static boolean hasInvoke(byte[] bytes, String owner, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  /** Integer test module B: linkable but booby-trapped (const 999, never runs on fast paths). */
  private static Doc integerModuleB() {
    Constructor is = integerISConstructor();
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(is.id().key(), is);
    List<Bind> binds = new ArrayList<>();
    Ident a = lid("w32cB-a");
    Ident b = lid("w32cB-b");
    Ident w = lid("w32cB-w");
    for (String name : List.of("integerXor", "integerAdd", "integerQuot")) {
      Ident fid = integerFun(name);
      ConE sentinel = new ConE(is.id(), List.of(new LitArg(
          new Lit("number", "int", "999", null, null, null, null, null))), List.of(INT));
      binds.add(fun(fid,
          List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), LIFTED, sentinel));
    }
    // Note: no box builder here. The caller module (docA) builds the IS
    // boxes so they carry docA's IS identity, exactly like production
    // call sites whose boxes come from the caller's own conversions.
    return docOfUnit("ghc-internal", "GHC.Internal.Bignum.Integer",
        List.of(new BindGroup(false, binds)), ctors, Map.of());
  }

  private static External integerExternal(String name) {
    Ident id = integerFun(name);
    return new External(id, 2, "function", "", List.of(Rep.LIFTED, Rep.LIFTED), false);
  }

  @FunctionalInterface
  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  private static void withBootstrapForce(ThrowingRunnable body) {
    String key = "ghcjvm.codegen.importBootstrapForce";
    String before = System.getProperty(key);
    System.setProperty(key, "true");
    try {
      body.run();
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Exception e) {
      throw new IllegalStateException(e);
    } finally {
      if (before == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, before);
      }
    }
  }

  /**
   * Tier-3 end to end: {@code let x = (let t1 = IS 3; t2 = IS 4 in xor(t1, t2))
   * in add(x, x)} evaluates inline with zero thunk allocation on the fast
   * path; the site reason pins {@code total-integer-let}.
   */
  private static void integerTier3EndToEnd() {
    withBootstrapForce(() -> {
      try {
        Map<String, Constructor> ctors = new LinkedHashMap<>(integerCtors());
        // Fully self-contained Tier-3 shape: the boxes are ConRhs binds
        // nested in the worker closure (WHNF by construction), so admission
        // needs no top-level constants, no staticRefs, and no knownWhnf
        // seeding. Computes (3^4)+(3^4) = 14.
        Ident t1 = lid("w32c-t3-t1");
        Ident t2 = lid("w32c-t3-t2");
        Ident xid = lid("w32c-t3-x");
        Ident sat = lid("w32c-t3-sat");
        Constructor is = integerISConstructor();
        ConRhs box3 = new ConRhs("", is.id(),
            List.of(new LitArg(new Lit("number", "int", "3", null, null, null, null, null))),
            List.of());
        ConRhs box4 = new ConRhs("", is.id(),
            List.of(new LitArg(new Lit("number", "int", "4", null, null, null, null, null))),
            List.of());
        App xorApp =
            new App(integerFun("integerXor"), List.of(new VarArg(t1), new VarArg(t2)));
        LetE xorBody = new LetE(false, false,
            List.of(new Bind(localBinder(t1, LIFTED), box3),
                new Bind(localBinder(t2, LIFTED), box4)),
            xorApp);
        Closure xorCl =
            new Closure("updatable", "none", List.of(), List.of(), xorBody, LIFTED, false);
        App addApp =
            new App(integerFun("integerAdd"), List.of(new VarArg(xid), new VarArg(xid)));
        LetE satBody = new LetE(false, false,
            List.of(new Bind(localBinder(xid, LIFTED), xorCl)), addApp);
        Closure satCl =
            new Closure("updatable", "none", List.of(), List.of(), satBody, LIFTED, false);
        // The Tier-3 let must be a thunk RHS inside the entry body: the
        // optimistic loop classifies plan right-hand sides, so a top-level
        // sat body would never be visited. go takes a dummy argument (a
        // zero-arg reentrant top-level closure is refused).
        Ident d = lid("w32c-t3-d");
        LetE goBody = new LetE(false, false,
            List.of(new Bind(localBinder(sat, LIFTED), satCl)), new App(sat, List.of()));
        Bind go = fun(gid("u", "W32C", "goT3"), List.of(localBinder(d, LIFTED)), LIFTED,
            goBody);
        BindGroup group = new BindGroup(false, List.of(go));
        Doc docA = docOf("W32C", List.of(group), ctors, Map.of());
        Doc docB = integerModuleB();
        Compiled c = compileDoc(docA, Map.of(docB.module(), docB));
        checkLoader(c, "tier3 module");
        String reason = siteReason(c, "W32C", "w32c-t3-sat");
        check("w32c: tier3 site goes eager", reason.startsWith("tier1:"), reason);
        check("w32c: tier3 reason pins integer-let", reason.contains("total-integer-let"), reason);
        check("w32c: tier3 emits boxIS", hasInvoke(c.bytes(), "ghcjvm/rts/BigNatOps", "boxIS"),
            "no boxIS");
        Map<String, byte[]> files = new LinkedHashMap<>();
        files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
        Compiled cb = compileDoc(docB, Map.of(docA.module(), docA));
        files.putAll(filesOf(cb.cg().className, cb.bytes(), cb.cg(), cb.order()));
        Info goInfo = linkEntry(files, "W32C", "goT3", 1, List.of("lifted"),
            List.of("lifted"));
        Fiber f = runWith(goInfo, List.of("lifted"), new long[0],
            new Object[] {new Con.C0(w32cNilInfo())}, Abi.DEFAULT_FUEL, 1 << 20);
        Object got = f.r[0];
        check("w32c: tier3 computes (3^4)+(3^4)=14", got instanceof Con.W1 w1 && w1.w0 == 14L,
            String.valueOf(got));
        check("w32c: tier3 leaves no depth", f.directDepth == 0, "depth=" + f.directDepth);
      } catch (Throwable t) {
        check("w32c: tier3 end to end", false, String.valueOf(t));
      }
    });
  }

  /**
   * Call-site intrinsic: a saturated external {@code integerAdd} with
   * {@code IS} arguments runs the inline fast path (booby-trapped module B
   * never runs), while an overflowing call takes the slow path (B runs).
   * Bytecode pins the {@code boxIS} fast path.
   */
  private static void integerCallSiteEmission() {
    withBootstrapForce(() -> {
      try {
        Map<String, Constructor> ctorsA = new LinkedHashMap<>(integerCtors());
        Ident a = lid("w32c-cs-a");
        Ident b = lid("w32c-cs-b");
        Bind goAdd = fun(gid("u", "W32C", "goAdd"),
            List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), LIFTED,
            new App(integerFun("integerAdd"), List.of(new VarArg(a), new VarArg(b))));
        Bind goQuot = fun(gid("u", "W32C", "goQuot"),
            List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), LIFTED,
            new App(integerFun("integerQuot"), List.of(new VarArg(a), new VarArg(b))));
        // Box builder in the CALLER module: boxes carry docA's IS identity,
        // which is what goAdd's guard compares against.
        Ident w = lid("w32c-cs-w");
        Bind mkISBind = fun(gid("u", "W32C", "mkIS"), List.of(localBinder(w, INT)), LIFTED,
            new ConE(integerISConstructor().id(), List.of(new VarArg(w)), List.of(INT)));
        Doc docA = docOf("W32C", List.of(new BindGroup(false, List.of(mkISBind, goAdd, goQuot))),
            ctorsA, Map.of(integerFun("integerAdd").key(), integerExternal("integerAdd"),
                integerFun("integerQuot").key(), integerExternal("integerQuot")));
        Doc docB = integerModuleB();
        Compiled c = compileDoc(docA, Map.of(docB.module(), docB));
        checkLoader(c, "callsite module");
        check("w32c: callsite emits boxIS fast path",
            hasInvoke(c.bytes(), "ghcjvm/rts/BigNatOps", "boxIS"), "no boxIS");
        Map<String, byte[]> files = new LinkedHashMap<>();
        files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
        Compiled cb = compileDoc(docB, Map.of(docA.module(), docA));
        checkLoader(cb, "integer stub module");
        files.putAll(filesOf(cb.cg().className, cb.bytes(), cb.cg(), cb.order()));
        // One program link per entry pair (linkUnion): a single
        // plan/instantiate/fill pass shares constructor identity (what the
        // IS guard compares) while keeping cross-module imports reachable.
        // Separate link() calls would re-enter the link stage and drop
        // reachable state, so add and quot get their own program links.
        Linker linkerAdd = new Linker(files);
        Info[] pairAdd = linkerAdd.linkUnion("W32C", "mkIS", 1, List.of("int"), List.of("lifted"),
            "W32C", "goAdd", 2, List.of("lifted", "lifted"), List.of("lifted"));
        Info mkIS = pairAdd[0];
        Info goAddInfo = pairAdd[1];
        Fiber f3 = runWith(mkIS, List.of("lifted"), new long[] {3L}, new Object[0],
            Abi.DEFAULT_FUEL, 1 << 20);
        Fiber f4 = runWith(mkIS, List.of("lifted"), new long[] {4L}, new Object[0],
            Abi.DEFAULT_FUEL, 1 << 20);
        Fiber f = runWith(goAddInfo, List.of("lifted"), new long[0],
            new Object[] {f3.r[0], f4.r[0]}, Abi.DEFAULT_FUEL, 1 << 20);
        Object got = f.r[0];
        check("w32c: callsite add is exact", got instanceof Con.W1 w1 && w1.w0 == 7L,
            String.valueOf(got));
        check("w32c: callsite leaves no depth", f.directDepth == 0, "depth=" + f.directDepth);
        // Overflow takes the slow path into module B (const 999 sentinel).
        Fiber fmax = runWith(mkIS, List.of("lifted"), new long[] {Long.MAX_VALUE}, new Object[0],
            Abi.DEFAULT_FUEL, 1 << 20);
        Fiber fone = runWith(mkIS, List.of("lifted"), new long[] {1L}, new Object[0],
            Abi.DEFAULT_FUEL, 1 << 20);
        Fiber fo = runWith(goAddInfo, List.of("lifted"), new long[0],
            new Object[] {fmax.r[0], fone.r[0]}, Abi.DEFAULT_FUEL, 1 << 20);
        Object gotOver = fo.r[0];
        check("w32c: callsite overflow takes slow path",
            gotOver instanceof Con.W1 w2 && w2.w0 == 999L, String.valueOf(gotOver));
        // Zero divisor takes the slow path (module B sentinel, no trap).
        // Fresh program link: boxes must come from the same link as goQuot.
        Linker linkerQuot = new Linker(files);
        Info[] pairQuot = linkerQuot.linkUnion("W32C", "mkIS", 1, List.of("int"),
            List.of("lifted"), "W32C", "goQuot", 2, List.of("lifted", "lifted"),
            List.of("lifted"));
        Info mkIS2 = pairQuot[0];
        Info goQuotInfo = pairQuot[1];
        Fiber f3b = runWith(mkIS2, List.of("lifted"), new long[] {3L}, new Object[0],
            Abi.DEFAULT_FUEL, 1 << 20);
        Fiber f0 = runWith(mkIS2, List.of("lifted"), new long[] {0L}, new Object[0],
            Abi.DEFAULT_FUEL, 1 << 20);
        Fiber fq = runWith(goQuotInfo, List.of("lifted"), new long[0],
            new Object[] {f3b.r[0], f0.r[0]}, Abi.DEFAULT_FUEL, 1 << 20);
        Object gotQuot = fq.r[0];
        check("w32c: callsite divzero takes slow path",
            gotQuot instanceof Con.W1 w3 && w3.w0 == 999L, String.valueOf(gotQuot));
      } catch (Throwable t) {
        check("w32c: callsite emission", false, String.valueOf(t));
      }
    });
  }

  // ------------------------------------------------- Pillar 3: RTS integer legs

  /** RTS legs behind both fast paths: {@code boxIS} and the zero-divisor signal. */
  private static void integerRts() {
    try {
      Fiber f = freshFiber();
      Info isInfo = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
      Con five = BigNatOps.boxIS(f, 5L, isInfo);
      check("w32c: boxIS boxes small values",
          five instanceof Con.W1 w && w.w0 == 5L, String.valueOf(five));
      Con cached = BigNatOps.boxIS(f, 5L, isInfo);
      check("w32c: boxIS shares the small cache", cached == five, "distinct");
      Con big = BigNatOps.boxIS(f, Long.MIN_VALUE, isInfo);
      check("w32c: boxIS boxes min value",
          big instanceof Con.W1 w2 && w2.w0 == Long.MIN_VALUE, String.valueOf(big));
      Con negOne = BigNatOps.boxIS(f, -1L, isInfo);
      check("w32c: boxIS boxes negatives",
          negOne instanceof Con.W1 w3 && w3.w0 == -1L, String.valueOf(negOne));
      // Zero divisor signals false (the slow path raises); no trap, no value.
      Fiber g = freshFiber();
      Con one = BigNatOps.boxIS(g, 1L, isInfo);
      Con zero = BigNatOps.boxIS(g, 0L, isInfo);
      Info ipInfo = Info.constructor("IP", 2, new byte[] {Abi.REP_INT});
      Info inInfo = Info.constructor("IN", 3, new byte[] {Abi.REP_INT});
      boolean quotOk = BigNatOps.integerQuot(g, one, zero, isInfo, ipInfo, inInfo);
      check("w32c: integerQuot refuses zero divisor", !quotOk, "returned true");
      boolean remOk = BigNatOps.integerRem(g, one, zero, isInfo, ipInfo, inInfo);
      check("w32c: integerRem refuses zero divisor", !remOk, "returned true");
      // Overflow packs canonically: MAX_VALUE + 1 is IP(2^63).
      Con max = BigNatOps.boxIS(g, Long.MAX_VALUE, isInfo);
      Con ione = BigNatOps.boxIS(g, 1L, isInfo);
      boolean addOk = BigNatOps.integerAdd(g, max, ione, isInfo, ipInfo, inInfo);
      check("w32c: integerAdd overflows to wide", addOk, "returned false");
      Object wide = g.r[0];
      check("w32c: integerAdd overflow is not IS", !(wide instanceof Con.W1),
          String.valueOf(wide));
    } catch (Throwable t) {
      check("w32c: integer rts", false, String.valueOf(t));
    }
  }
}
