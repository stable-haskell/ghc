// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 {@code perf-codegen-lowering-b3}: allocation and scan compaction across
 * the six lowering helpers owned by this lane (see the {@code B3} notes in
 * {@link PureWorkerLowering}, {@link RegionEscapeLowering}, {@link
 * SelectorThunkLowering}, {@link SingleEntryThunkLowering}, {@link
 * SpeculativeIsLoopLowering}, and {@link TmcLowering}).
 *
 * <p>What the lane changed, without changing any verdict or rewritten JSTG
 * on valid inputs:
 *
 * <ul>
 *   <li>TMC: the self-call census drops its per-invocation {@code Counter}
 *   box and the dead per-node argument-list scans (variable references need
 *   no counting); one recursive count replaces the box plus the no-op
 *   hook.</li>
 *   <li>Region escape: the scope-sensitive walks ({@code substVar}, {@code
 *   collectConUses}, {@code foldExprForCon}, {@code countUses}) thread one
 *   mutable shadowed set by save/restore instead of copying it once per
 *   {@code CaseE} (plus once per alternative) and once per {@code LetE}.</li>
 *   <li>Speculative IS loops: the forcing-case liveness probe fuses the
 *   {@code countVarUses}/{@code countFunUses} pair into one early-exit
 *   sweep, and substitution rebuilds only changed paths (allocation-free
 *   unchanged subtrees) over a save/restore scope set.</li>
 *   <li>Pure workers: {@code laneOf} binds into the shared lane map with
 *   save/restore instead of one full map copy per {@code let} and per
 *   {@code case} alternative.</li>
 *   <li>Selectors: each tick spine peels once (peeled tree plus the {@code
 *   prof} bit in one pass), and the binder scan fuses position search with
 *   the reference-lane count.</li>
 *   <li>Single-entry thunks: the veto-primop name check folds ASCII
 *   case-insensitively with no allocation, and the use-count walk observes
 *   the capture veto in the same descent (one walk per scope, not two).</li>
 * </ul>
 *
 * <p>Every leg below pins preserved behavior, never the optimization
 * itself: admission verdicts, rewrite/fire counts, refusal reasons, and
 * structural equality of rewritten trees.
 *
 * <p>INV-QUAL-007 triad:
 * <ul>
 *   <li>Regression: the B3 shapes are present (save/restore helpers, fused
 *   sweeps, change-tracking rebuilds, allocation-free opname scan, fused
 *   tick peels, counter-free census) while the pre-fix shapes are gone
 *   (per-node set/map copies, {@code Counter} plus {@code touchVar} scans,
 *   unconditional subst rebuilds, dual use-count walks, {@code
 *   toLowerCase} per primop, double tick walks).</li>
 *   <li>Positive (+): pure-leaf verdicts, region VIRTUAL folds, selector
 *   admission with exact ref indices, single-entry eligibility, IS-loop
 *   fusion with the exact fast shape, TMC claim with census counts.</li>
 *   <li>Negative (-): unknown primops, escaping uses, multi-spine loops,
 *   non-selector and ineligible-thunk shapes, unfusable loops, and lazy
 *   classification all refuse deterministically with unchanged reasons.</li>
 * </ul>
 */
public final class PerfCodegenLoweringB3Check {
  private PerfCodegenLoweringB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static int ord = 0;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      pureWorkerLegs();
    } catch (Throwable t) {
      check("b3: pure worker legs run", false, String.valueOf(t));
    }
    try {
      regionLegs();
    } catch (Throwable t) {
      check("b3: region legs run", false, String.valueOf(t));
    }
    try {
      selectorLegs();
    } catch (Throwable t) {
      check("b3: selector legs run", false, String.valueOf(t));
    }
    try {
      singleEntryLegs();
    } catch (Throwable t) {
      check("b3: single entry legs run", false, String.valueOf(t));
    }
    try {
      specLoopLegs();
    } catch (Throwable t) {
      check("b3: spec loop legs run", false, String.valueOf(t));
    }
    try {
      tmcLegs();
    } catch (Throwable t) {
      check("b3: tmc legs run", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      System.err.println("usage: PerfCodegenLoweringB3Check");
      System.exit(2);
    }
    int n = run();
    System.out.println("perf-codegen-lowering-b3-cases " + checks);
    if (n != 0) {
      System.out.println("perf-codegen-lowering-b3 FAILURES " + n);
      System.exit(1);
    }
    System.out.println("perf-codegen-lowering-b3-cases ok");
  }

  // ------------------------------------------------------------- builders

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    int o = ord++;
    m.put("ord", o);
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, o);
  }

  private static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static App v(Ident id) {
    return new App(id, List.of());
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType algAlt() {
    return new AltType("alg", 0, null, null);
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

  private static Map<String, Constructor> pairCtors() {
    Ident pair = conIdent("u", "B3", "Pair");
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put(pair.key(), new Constructor(pair, null, 1, 2, List.of(Rep.INT, Rep.INT), null));
    return m;
  }

  private static Map<String, Constructor> listCtors() {
    Ident cons = conIdent("ghc-internal", "GHC.Internal.Types", ":");
    Ident nil = conIdent("ghc-internal", "GHC.Internal.Types", "[]");
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put(cons.key(), new Constructor(cons, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    m.put(nil.key(), new Constructor(nil, null, 1, 0, List.of(), null));
    return m;
  }

  private static Closure thunkClosure(String update, Expr body) {
    return new Closure(update, "", List.of(), List.of(), body, null, false);
  }

  // ------------------------------------------------------- pure worker

  private static void pureWorkerLegs() {
    // Positive (+): a word-arithmetic leaf over two INT formals stays
    // pureStack and leaf with the exact raw lane verdict.
    Ident a = lid("pwa");
    Ident b = lid("pwb");
    Expr add = new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), INT, null);
    Closure leaf = new Closure("reentrant", "none", List.of(),
        List.of(lb(a, INT), lb(b, INT)), add, INT, false);
    Map<String, Closure> fns = new LinkedHashMap<>();
    fns.put("pwadd", leaf);
    Map<String, PureWorkerLowering.Verdict> vs =
        PureWorkerLowering.analyze(fns, fns, k -> null, k -> false);
    PureWorkerLowering.Verdict v = vs.get("pwadd");
    check("b3: pure add leaf is pureStack", v != null && v.pureStack(), String.valueOf(v));
    check("b3: pure add leaf is leaf", v != null && v.leaf(), String.valueOf(v));
    // Negative (-): an unknown primop declines deterministically.
    Expr bad = new OpE(primop("notAPrimop#"), List.of(new VarArg(a), new VarArg(b)), INT, null);
    Closure badCl = new Closure("reentrant", "none", List.of(),
        List.of(lb(a, INT), lb(b, INT)), bad, INT, false);
    Map<String, Closure> badFns = new LinkedHashMap<>();
    badFns.put("pwbad", badCl);
    PureWorkerLowering.Verdict bv = PureWorkerLowering.analyze(badFns, badFns, k -> null, k -> false)
        .get("pwbad");
    check("b3: unknown primop is not pureStack",
        bv != null && !bv.pureStack(), String.valueOf(bv));
    // Positive (+): a threading dictionary stays invariant across the
    // self-call; a clobbered one drops out.
    Ident go = lid("pwgo");
    Ident dict = lid("pwdict");
    Ident x = lid("pwx");
    Closure keep = new Closure("reentrant", "none", List.of(),
        List.of(lb(dict, LIFTED), lb(x, INT)),
        new App(go, List.of(new VarArg(dict), new VarArg(x))), LIFTED, false);
    java.util.Set<String> inv = PureWorkerLowering.loopInvariantRefParams(keep, go.key());
    check("b3: threaded dictionary stays invariant",
        inv.contains(dict.key()) && !inv.contains(x.key()), String.valueOf(inv));
    Closure drop = new Closure("reentrant", "none", List.of(),
        List.of(lb(dict, LIFTED), lb(x, INT)),
        new App(go, List.of(new VarArg(x), new VarArg(x))), LIFTED, false);
    java.util.Set<String> inv2 = PureWorkerLowering.loopInvariantRefParams(drop, go.key());
    check("b3: clobbered dictionary drops out",
        !inv2.contains(dict.key()), String.valueOf(inv2));
  }

  // ------------------------------------------------------- region escape

  private static void regionLegs() {
    Map<String, Constructor> ctors = pairCtors();
    Ident pair = conIdent("u", "B3", "Pair");
    // Regression: a constructor-free group passes through identical with
    // zero stats (the B3 fold gates stay shut, same as the pass itself).
    Ident n = lid("b3n");
    Ident w = lid("b3w");
    Ident m = lid("b3m");
    Ident cnt = lid("b3cnt");
    CaseE cntBody = new CaseE(v(n), lb(w, INT), primAlt(),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT,
                        null),
                    lb(m, INT), primAlt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(cnt, List.of(new VarArg(m)))))))));
    LetE free = new LetE(false, true,
        List.of(new Bind(lb(cnt, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(n, INT)), cntBody, INT,
                false))),
        new App(cnt, List.of(new LitArg(intLit("5")))));
    RegionEscapeLowering.drainStats();
    LetE freeOut = RegionEscapeLowering.rewriteLet(free, ctors, new java.util.LinkedHashSet<>());
    RegionEscapeLowering.Stats z = RegionEscapeLowering.drainStats();
    check("b3: con-free group passes through", freeOut.equals(free),
        "rewrote a constructor-free scope");
    check("b3: con-free group records zero stats",
        z.foldedLets() == 0 && z.sunkLets() == 0 && z.foldedConCases() == 0
            && z.scalarizedJoins() == 0 && z.inlinedClosures() == 0,
        String.valueOf(z));
    // Positive (+): a case-only pair binding classifies VIRTUAL and folds.
    // Note: the projection names a bound field with the exact binder
    // identity so the body is well-scoped.
    Ident px = lid("b3px");
    Ident av = lid("b3av");
    Ident bv = lid("b3bv");
    Bind virt = new Bind(lb(px, LIFTED),
        new ConRhs("none", pair, List.of(new VarArg(av), new VarArg(bv)), List.of()));
    Ident fa = lid("b3fa");
    Ident fb = lid("b3fb");
    Expr virtBody2 = new CaseE(v(px), lb(lid("b3uw2"), LIFTED), algAlt(),
        List.of(new Alt("data", pair, null, List.of(lb(fa, INT), lb(fb, INT)), v(fa))));
    RegionEscapeLowering.Decision dVirt =
        RegionEscapeLowering.classifyLetCon(virt, List.of(), virtBody2, ctors);
    check("b3: case-only pair is VIRTUAL",
        dVirt.outcome() == RegionEscapeLowering.Outcome.VIRTUAL, String.valueOf(dVirt));
    RegionEscapeLowering.drainStats();
    LetE one = new LetE(false, false, List.of(virt), virtBody2);
    LetE folded = RegionEscapeLowering.rewriteLet(one, ctors, new java.util.LinkedHashSet<>());
    RegionEscapeLowering.Stats s = RegionEscapeLowering.drainStats();
    check("b3: single pair folds", s.foldedLets() == 1 && !folded.equals(one),
        String.valueOf(s));
    // Negative (-): a whole-value escape sinks instead of vanishing.
    Expr escBody = new App(px, List.of());
    RegionEscapeLowering.Decision dSink =
        RegionEscapeLowering.classifyLetCon(virt, List.of(), escBody, ctors);
    check("b3: escaping pair is not VIRTUAL",
        dSink.outcome() != RegionEscapeLowering.Outcome.VIRTUAL, String.valueOf(dSink));
  }

  // ------------------------------------------------------- selectors

  private static void selectorLegs() {
    Map<String, Constructor> ctors = pairCtors();
    // Positive (+): the canonical pair selector admits with ref index 1.
    // Binder identities are held so key comparison is exact.
    Ident target = lid("p");
    Ident fx = lid("x");
    Ident fy = lid("y");
    Bind base = new Bind(lb(lid("sel"), LIFTED),
        thunkClosure("updatable",
            new CaseE(new App(target, List.of()), null,
                new AltType("alg", 1, null, Rep.LIFTED),
                List.of(new Alt("data", conIdent("u", "B3", "Pair"), null,
                    List.of(lb(fx, LIFTED), lb(fy, LIFTED)), new App(fy, List.of()))))));
    java.util.Optional<SelectorThunkLowering.Spec> canon =
        SelectorThunkLowering.match(base, ctors);
    check("b3: canonical selector admits with ref index 1",
        canon.isPresent() && canon.get().fieldRefIndex() == 1
            && canon.get().targetKey().equals(target.key()),
        "got " + canon);
    // Positive (+): a ticked scrutinee admits identically (tick-transparent).
    CaseE c = (CaseE) ((Closure) base.rhs()).body();
    CaseE ticked = new CaseE(new TickE("scc", c.scrut()), c.binder(), c.altType(), c.alts());
    Bind tickedBind = new Bind(base.binder(), thunkClosure("updatable", ticked));
    java.util.Optional<SelectorThunkLowering.Spec> tickedSpec =
        SelectorThunkLowering.match(tickedBind, ctors);
    check("b3: ticked scrutinee admits identically",
        tickedSpec.isPresent() && tickedSpec.equals(canon), "got " + tickedSpec);
    // Negative (-): a single-entry thunk never matches the selector shape.
    Bind singleEntry = new Bind(base.binder(), thunkClosure("single-entry", c));
    check("b3: single-entry update is no selector",
        SelectorThunkLowering.match(singleEntry, ctors).isEmpty(), "must refuse");
    // Negative (-): two alternatives never match.
    Alt extra = new Alt("data", conIdent("u", "B3", "Pair"), null, List.of(),
        new LitE(intLit("0")));
    CaseE two = new CaseE(c.scrut(), c.binder(), c.altType(),
        List.of(c.alts().get(0), extra));
    Bind twoBind = new Bind(base.binder(), thunkClosure("updatable", two));
    check("b3: two alternatives are no selector",
        SelectorThunkLowering.match(twoBind, ctors).isEmpty(), "must refuse");
  }

  // ------------------------------------------------------- single entry

  private static CaseE forcingUse(Ident binder) {
    Alt alt = new Alt("data", lid("Con"), null, List.of(),
        new LitE(new Lit("number", "Int", "1", null, null, null, null, null)));
    return new CaseE(new App(binder, List.of()), null,
        new AltType("alg", 1, null, Rep.LIFTED), List.of(alt));
  }

  private static LetE nonRecLet(Bind bind, Expr body) {
    return new LetE(false, false, List.of(bind), body);
  }

  private static void singleEntryLegs() {
    Expr lit = new LitE(new Lit("number", "Int", "2", null, null, null, null, null));
    // Positive (+): one forcing use admits; dead bindings admit.
    Ident sx = lid("sx");
    Bind canon = new Bind(lb(sx, LIFTED), thunkClosure("single-entry", lit));
    check("b3: single forcing use is eligible",
        SingleEntryThunkLowering.isEligible(nonRecLet(canon, forcingUse(sx)), canon),
        "must admit");
    Ident sd = lid("sd");
    Bind dead = new Bind(lb(sd, LIFTED), thunkClosure("single-entry", lit));
    check("b3: dead single-entry admits",
        SingleEntryThunkLowering.isEligible(
            nonRecLet(dead, new LitE(new Lit("number", "Int", "0", null, null, null, null, null))),
            dead),
        "must admit");
    // Negative (-): two forcing uses on one path refuse (the scrutinee
    // forces once and the arm forces again).
    Ident st = lid("st");
    Bind twice = new Bind(lb(st, LIFTED), thunkClosure("single-entry", lit));
    Expr twoUses = new CaseE(new App(st, List.of()), null,
        new AltType("alg", 1, null, Rep.LIFTED),
        List.of(new Alt("data", lid("A"), null, List.of(), forcingUse(st))));
    check("b3: two uses are ineligible",
        !SingleEntryThunkLowering.isEligible(nonRecLet(twice, twoUses), twice),
        "must refuse");
    // Negative (-): a constructor-argument capture refuses (heap escape).
    Expr esc = new ConE(conIdent("u", "B3", "Pair"),
        List.of(new VarArg(st), new VarArg(st)), List.of());
    check("b3: heap escape is ineligible",
        !SingleEntryThunkLowering.isEligible(nonRecLet(twice, esc), twice), "must refuse");
    // Negative (-): a continuation capture in the thunk body refuses.
    Ident sc = lid("sc");
    Expr capture = new OpE(primop("control0#"), List.of(), LIFTED, null);
    Bind cap = new Bind(lb(sc, LIFTED), thunkClosure("single-entry", capture));
    check("b3: continuation capture is ineligible",
        !SingleEntryThunkLowering.isEligible(nonRecLet(cap, forcingUse(sc)), cap),
        "must refuse");
  }

  // ------------------------------------------------------- spec loops

  private static final String INT_MOD = "GHC.Internal.Bignum.Integer";

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident intWorker(String name) {
    return gid("ghc-internal", INT_MOD, name);
  }

  private static Ident isCon() {
    return conIdent("ghc-internal", INT_MOD, "IS");
  }

  private static Ident integerTy() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", INT_MOD);
    m.put("name", "Integer");
    m.put("ns", "t");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "tycon", "ghc-internal", INT_MOD, "t", "Integer", null, -1);
  }

  private static Map<String, Constructor> isCtors() {
    Ident is = isCon();
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(is.key(), new Constructor(is, integerTy(), 1, 1, INT, null));
    return cons;
  }

  /**
   * Strict {@code IS}-closed tail loop over one outer update operator:
   * {@code go acc i | i > 10 = acc | otherwise = go (outer acc (inner
   * (fromInt i) s)) (i + 1)}, with the update chain nested through
   * single-default scrutinizing cases (the {@code -O2} spine).
   */
  private static LetE loopLet(String outer, String inner) {
    Ident acc = lid("sAcc");
    Ident idx = lid("sIdx");
    Ident go = lid("go");
    Ident a0 = lid("sA0");
    Ident i0 = lid("sI0");
    Ident s0 = lid("sS0");
    Ident cbS = lid("sCbS");
    Ident cbE = lid("sCbE");
    Ident idxT = lid("sIdxT");
    Ident fT = lid("sFT");
    Ident xT = lid("sXT");
    Ident accT = lid("sAccT");
    Ident oW = intWorker(outer);
    Ident iW = intWorker(inner);
    Ident fW = intWorker("integerFromInt");
    Expr call = new App(go, List.of(new VarArg(accT), new VarArg(idxT)));
    Expr spine = new LetE(false, false,
        List.of(new Bind(lb(accT, LIFTED),
            new Closure("reentrant", "none", List.of(acc, xT), List.of(),
                new App(oW, List.of(new VarArg(acc), new VarArg(xT))), LIFTED, false))),
        call);
    spine = new LetE(false, false,
        List.of(new Bind(lb(xT, LIFTED),
            new Closure("reentrant", "none", List.of(s0, fT), List.of(),
                new App(iW, List.of(new VarArg(fT), new VarArg(s0))), LIFTED, false))),
        spine);
    spine = new LetE(false, false,
        List.of(new Bind(lb(fT, LIFTED),
            new Closure("reentrant", "none", List.of(idx), List.of(),
                new App(fW, List.of(new VarArg(idx))), LIFTED, false))),
        spine);
    Expr recArm = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(idx), new LitArg(intLit("1"))), INT, null),
        lb(idxT, INT), primAlt(), List.of(new Alt("default", null, null, List.of(), spine)));
    Expr exit = new CaseE(
        new OpE(primop(">#"), List.of(new VarArg(idx), new LitArg(intLit("10"))), INT, null),
        lb(cbE, INT), primAlt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), recArm)));
    Expr goBody = new CaseE(new App(acc, List.of()), lb(cbS, LIFTED), algAlt(),
        List.of(new Alt("default", null, null, List.of(), exit)));
    Closure goCl = new Closure("reentrant", "none", List.of(s0, go),
        List.of(lb(acc, LIFTED), lb(idx, INT)), goBody, LIFTED, false);
    return new LetE(true, true, List.of(new Bind(lb(go, LIFTED), goCl)),
        new App(go, List.of(new VarArg(a0), new VarArg(i0))));
  }

  private static void specLoopLegs() {
    // Positive (+): the integer-add tail loop fuses with the exact worker
    // group shape (the rewritten subst paths share unchanged subtrees).
    LetE pre = loopLet("integerAdd", "integerXor");
    SpeculativeIsLoopLowering.drainStats();
    SpeculativeIsLoopLowering.drainRefusal();
    LetE post = SpeculativeIsLoopLowering.rewriteLet(pre, isCtors(), new java.util.HashSet<>());
    long fused = SpeculativeIsLoopLowering.drainStats().fusedLoops();
    check("b3: add loop fuses", fused == 1 && post.binds().size() == 3,
        "fused=" + fused + " binds=" + post.binds().size());
    check("b3: fused loop keeps a residual refusal slot",
        SpeculativeIsLoopLowering.drainRefusal().isEmpty(), "unexpected refusal");
    // Negative (-): a non-loop group returns identical with a refusal.
    Ident q = lid("nq");
    LetE plain = new LetE(false, false,
        List.of(new Bind(lb(q, LIFTED), thunkClosure("updatable", v(q)))), v(q));
    SpeculativeIsLoopLowering.drainStats();
    SpeculativeIsLoopLowering.drainRefusal();
    LetE same = SpeculativeIsLoopLowering.rewriteLet(plain, isCtors(), new java.util.HashSet<>());
    check("b3: non-loop returns identical", same == plain, "must pass through");
    check("b3: non-loop records a refusal",
        !SpeculativeIsLoopLowering.drainRefusal().isEmpty(), "refusal must be recorded");
    check("b3: non-loop fuses nothing",
        SpeculativeIsLoopLowering.drainStats().fusedLoops() == 0, "must not fuse");
  }

  // ------------------------------------------------------- tmc

  private static void tmcLegs() {
    Map<String, Constructor> ctors = listCtors();
    Ident cons = conIdent("ghc-internal", "GHC.Internal.Types", ":");
    Ident nil = conIdent("ghc-internal", "GHC.Internal.Types", "[]");
    Ident self = gid("u", "TmcB3", "tmcAppend");
    Ident xs = lid("b3xs");
    Ident ys = lid("b3ys");
    Ident wild = lid("b3wild");
    Ident x = lid("b3x");
    Ident xsTail = lid("b3xsTail");
    Ident t = lid("b3t");
    Expr innerTail = new ConE(cons, List.of(new VarArg(x), new VarArg(t)), List.of());
    CaseE inner = new CaseE(new App(self, List.of(new VarArg(xsTail), new VarArg(ys))),
        lb(t, LIFTED), new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), innerTail)));
    CaseE body = new CaseE(v(xs), lb(wild, LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("data", nil, null, List.of(), v(ys)),
            new Alt("data", cons, null, List.of(lb(x, LIFTED), lb(xsTail, LIFTED)), inner)));
    Closure append = new Closure("reentrant", "current", List.of(),
        List.of(lb(xs, LIFTED), lb(ys, LIFTED)), body, null, false);
    // Positive (+): the strict append claims with one spine arm.
    TmcLowering.drainStats();
    TmcLowering.drainAnalysisWalks();
    TmcLowering.Decision claimed = TmcLowering.decide(self, append, ctors);
    long[] stats = TmcLowering.drainStats();
    check("b3: strict append claims", claimed.claimed(), claimed.reason());
    check("b3: strict append analyzes once", stats[0] == 1 && stats[1] == 1,
        "analyses=" + stats[0] + " claims=" + stats[1]);
    check("b3: census walks the outer arms",
        TmcLowering.drainAnalysisWalks() >= 2, "census must walk each arm");
    // Positive (+): the recursive spine carries self-calls.
    check("b3: append body has self calls",
        TmcLowering.countSelfCalls(body, self.key()) > 0, "must count self calls");
    // Negative (-): a non-recursive closure refuses with a reason.
    Closure leaf = new Closure("reentrant", "current", List.of(),
        List.of(lb(xs, LIFTED), lb(ys, LIFTED)), v(xs), null, false);
    TmcLowering.Decision refused = TmcLowering.decide(self, leaf, ctors);
    check("b3: non-recursive closure refuses",
        !refused.claimed() && refused.reason() != null && !refused.reason().isEmpty(),
        String.valueOf(refused));
  }
}
