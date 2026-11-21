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
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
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
import ghcjvm.rts.JvmDirectSupport;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 33Q Gate-1 check: verifies the 1024-deep {@code $jvmDirect} recursion
 * budget ({@link JvmDirectSupport#MAX_JVM_DIRECT_DEPTH}) and depth-proportional
 * abort cooldown ({@code Math.max(ABORT_COOLDOWN, maxDepth() * 2)}), ensuring:
 * <ul>
 *   <li>512..800-step non-tail / mutual recursion (matching {@code primetest}
 *   and {@code rsa} modular exponentiation) commits in a single
 *   {@code $jvmDirect} entry with zero depth aborts and zero frame pushes;</li>
 *   <li>&gt;1024-step recursion aborts cleanly with a 2048-step cooldown so a
 *   1500-element spine completes in one speculation attempt instead of
 *   re-speculating every 64 steps.</li>
 * </ul>
 */
public final class Wave33QJvmDirectDeepBignumBudgetCheck {
  private Wave33QJvmDirectDeepBignumBudgetCheck() {}

  private static final String M = "M33Q";
  private static int passed = 0;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", M, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", M, "d", name, null, -1);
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

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static AltType primInt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType alg() {
    return new AltType("alg", 0, null, null);
  }

  private static final Info NIL_INFO = Info.constructor(M + ":Nil", 0, new byte[0]);
  private static final Info CONS_INFO =
      Info.constructor(M + ":Cons", 1, new byte[] {Abi.REP_WORD, Abi.REP_REF});

  private static Object buildList(int n) {
    Object acc = Con.make(NIL_INFO, new long[0], new Object[0]);
    for (long v = n; v >= 1; v--) {
      acc = Con.make(CONS_INFO, new long[] {v}, new Object[] {acc});
    }
    return acc;
  }

  public static void main(String[] args) throws Exception {
    // 1. Constants & property contracts
    check("max-depth-const-1024", JvmDirectSupport.MAX_JVM_DIRECT_DEPTH == 1024,
        "was " + JvmDirectSupport.MAX_JVM_DIRECT_DEPTH);
    check("abort-cooldown-const-64", JvmDirectSupport.ABORT_COOLDOWN == 64,
        "was " + JvmDirectSupport.ABORT_COOLDOWN);
    if (System.getProperty(JvmDirectWorkerLowering.JVM_DIRECT_MAX_DEPTH_PROPERTY) == null) {
      check("lowering-max-depth-1024", JvmDirectWorkerLowering.maxDepth() == 1024,
          "was " + JvmDirectWorkerLowering.maxDepth());
    }

    // 2. Build non-tail recursive sumList + runSum driver
    Ident nil = conIdent("Nil");
    Ident cons = conIdent("Cons");
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(nil.key(), new Constructor(nil, null, 0, 0, List.of(), null));
    ctors.put(cons.key(), new Constructor(cons, null, 1, 2, List.of(Rep.INT, Rep.LIFTED), null));

    Ident sumList = gid("sumList");
    Ident runSum = gid("runSum");
    Ident xs = lid("xs");
    Ident x = lid("x");
    Ident xs1 = lid("xs1");
    Ident sv = lid("s");
    Expr add = new CaseE(new App(sumList, List.of(new VarArg(xs1))),
        localBinder(sv, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(sv)), INT, null))));
    Expr sumBody = new CaseE(new App(xs, List.of()), localBinder(lid("b"), LIFTED), alg(),
        List.of(new Alt("data", nil, null, List.of(), new LitE(intLit("0"))),
            new Alt("data", cons, null,
                List.of(localBinder(x, INT), localBinder(xs1, LIFTED)), add)));
    Bind sumBind = new Bind(topBinder(sumList, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(xs, LIFTED)),
            sumBody, INT, false));

    Ident dxs = lid("dxs");
    Bind runBind = new Bind(topBinder(runSum, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(dxs, LIFTED)),
            new App(sumList, List.of(new VarArg(dxs))), INT, false));

    Doc doc = new Doc("u", M, List.of(),
        List.of(new BindGroup(true, List.of(sumBind, runBind))),
        ctors, Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));

    Admission admission = new Admission(Map.of(M, doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    byte[] bytes = cg.compile();
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(cg.className + ".class", bytes);
    files.put(cg.className + ".link.json",
        cg.manifest(new ArrayList<>(verdicts.values())).getBytes(StandardCharsets.UTF_8));
    Info entry = new Linker(files).link(M, "runSum", 1, List.of("lifted"), List.of("int"));

    // 3. 750-step non-tail recursion (RSA / Miller-Rabin exponent scale) commits in 1 shot
    int n750 = 750;
    long want750 = (long) n750 * (n750 + 1) / 2;
    Fiber f750 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f750.pushInfo(Stop.frame(1, 0));
    f750.r[0] = buildList(n750);
    f750.next = entry;
    int st750 = Dispatcher.run(f750);
    while (st750 == Abi.YIELD) {
      st750 = Dispatcher.run(f750);
    }
    check("depth-750-done", st750 == Abi.DONE && f750.w[0] == want750,
        "st=" + st750 + " got=" + f750.w[0]);
    check("depth-750-single-commit-zero-aborts",
        f750.jvmDirectCommits == 1 && f750.jvmDirectAborts == 0 && f750.framesPushed <= 2,
        "commits=" + f750.jvmDirectCommits + " aborts=" + f750.jvmDirectAborts
            + " frames=" + f750.framesPushed);

    // 4. 1500-step non-tail recursion (>1024) aborts once and skips retry storm via 2048 cooldown
    int n1500 = 1500;
    long want1500 = (long) n1500 * (n1500 + 1) / 2;
    Fiber f1500 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f1500.pushInfo(Stop.frame(1, 0));
    f1500.r[0] = buildList(n1500);
    f1500.next = entry;
    int st1500 = Dispatcher.run(f1500);
    while (st1500 == Abi.YIELD) {
      st1500 = Dispatcher.run(f1500);
    }
    check("depth-1500-done", st1500 == Abi.DONE && f1500.w[0] == want1500,
        "st=" + st1500 + " got=" + f1500.w[0]);
    check("depth-1500-single-abort-no-storm",
        f1500.jvmDirectAborts == 1 && f1500.jvmDirectCommits >= 1,
        "aborts=" + f1500.jvmDirectAborts + " commits=" + f1500.jvmDirectCommits);

    // 5. Bignum recursive worker (Rsa.power shape) collectBignumEntryRefs:
    //    captures lifted bignum operands (ma, mb, nested-thunk mc), excludes unused
    //    error/list refs and lexically shadowed let binders.
    Map<String, Object> modJson = new LinkedHashMap<>();
    modJson.put("entity", "binding");
    modJson.put("module", "GHC.Internal.Bignum.Integer");
    modJson.put("name", "integerMod");
    modJson.put("ns", "v");
    modJson.put("unit", "ghc-internal");
    Ident modFun = new Ident(Json.render(modJson), "binding", "ghc-internal",
        "GHC.Internal.Bignum.Integer", "v", "integerMod", null, -1);
    check("isAnyBignumRefOp-integerMod", JvmDirectWorkerLowering.isAnyBignumRefOp(modFun), "modFun");
    check("isAnyBignumRefOp-non-bignum", !JvmDirectWorkerLowering.isAnyBignumRefOp(sumList), "sumList");

    Ident loopMod = gid("loopMod");
    Ident mn = lid("mn");
    Ident ma = lid("ma");
    Ident mb = lid("mb");
    Ident mc = lid("mc");
    Ident mShadowed = lid("mShadowed");
    Ident mUnused = lid("mUnused");
    Ident mn1 = lid("mn1");
    Ident mtst = lid("mtst");
    Ident subThunk = lid("subThunk");
    Bind innerThunk = new Bind(localBinder(subThunk, LIFTED),
        new Closure("updatable", "current", List.of(mc), List.of(),
            new App(modFun, List.of(new VarArg(mc), new VarArg(mShadowed))),
            LIFTED, false));
    Bind shadowBind = new Bind(localBinder(mShadowed, LIFTED),
        new Closure("updatable", "current", List.of(), List.of(),
            new App(mb, List.of()), LIFTED, false));
    Expr shadowedLet = new LetE(false, false, List.of(shadowBind),
        new LetE(false, false, List.of(innerThunk),
            new App(modFun, List.of(new VarArg(ma), new VarArg(mb)))));
    Expr loopStep = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(mn), new LitArg(intLit("1"))), INT, null),
        localBinder(mn1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(loopMod, List.of(new VarArg(mn1), new VarArg(ma), new VarArg(mb))))));
    Expr loopBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(mn), new LitArg(intLit("0"))), INT, null),
        localBinder(mtst, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), shadowedLet),
            new Alt("default", null, null, List.of(), loopStep)));
    Set<String> entryRefs = Set.of(ma.key(), mb.key(), mc.key(), mShadowed.key(), mUnused.key());
    Set<String> hit = new HashSet<>();
    JvmDirectWorkerLowering.collectBignumEntryRefs(loopBody, entryRefs, Set.of(), hit);
    check("bignum-entry-refs-exact",
        hit.equals(Set.of(ma.key(), mb.key(), mc.key())),
        "got=" + hit);

    System.out.println("PASS Wave33QJvmDirectDeepBignumBudgetCheck (" + passed + " checks)");
  }
}
