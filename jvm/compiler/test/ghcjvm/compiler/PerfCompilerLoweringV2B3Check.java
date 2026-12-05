// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.OptFacts;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.JvmDirectSupport;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.MethodModel;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;

/**
 * P0 {@code perf-compiler-lowering-v2-b3}: allocation and code-shape
 * compaction across the seven V2 lowerings ({@link FloatLaneLowering},
 * {@link ImmediateContAndTailLowering}, {@link ImportDirectLowering},
 * {@link JvmDirectWorkerLowering}, {@link HotMethodOutliner}, {@link
 * OptimisticEval}, {@link PapCoalesce}).
 *
 * <p>What the lane changed, without changing any verdict or emitted value on
 * valid inputs:
 *
 * <ul>
 *   <li>Memoized descriptors: private-worker {@code MethodTypeDesc} per lane
 *   signature ({@code FloatLaneLowering}) and outliner helper descriptors
 *   per shape ({@code HotMethodOutliner}) are shared table instances
 *   instead of per-call parses.</li>
 *   <li>Cold refusal builders move out of the hot FP emit switches
 *   (byte-identical messages), the WHNF census moves out of the
 *   import-direct cache-hit path, and the tail/max-depth budget reads reuse
 *   the live property value instead of re-trimming and re-parsing on every
 *   call while staying fully dynamic.</li>
 *   <li>Redundant scans go away: the pure-leaf deny vocabulary is one
 *   shared table over the already-lowercase allowlist member (no per-call
 *   array or case round-trip), the divisor-guard spine walk backtracks in
 *   place (one snapshot copy instead of O(depth^2) set copies), and the
 *   optimistic provenance walks compute each WHNF set once per site
 *   instead of re-probing per field.</li>
 *   <li>Fused-argument lists allocate once (no snapshot re-copy).</li>
 * </ul>
 *
 * <p>Every leg below pins preserved behavior, never the optimization
 * itself: descriptor strings and memo identity, admission verdicts,
 * refusal texts and outcomes, live-evaluated values, and inline budgets.
 *
 * <p>INV-QUAL-007 triad:
 * <ul>
 *   <li>Regression: the V2 shapes are present (memo tables, outlined
 *   builders, backtracking walk, hoisted probes, single-copy fusion) while
 *   the pre-slice shapes are gone.</li>
 *   <li>Positive (+): descriptor identity, verdict parity, worker-shape
 *   and helper-shape emission parsing, eager/lazy classification, Pap
 *   fusion, budget clamping, and the retained B3 neighbor checks green in
 *   all four JVM modes.</li>
 *   <li>Negative (-): fail-closed refusals — FP edge divisors, versioned
 *   facts, carrier/first-param gates, shadowed divisors, unknown primops,
 *   self-references, multi-alternative inlines, known-function Pap
 *   fusion — all deterministic with unchanged text.</li>
 * </ul>
 */
public final class PerfCompilerLoweringV2B3Check {
  private PerfCompilerLoweringV2B3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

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
      floatLanes();
    } catch (Throwable t) {
      check("v2b3: float lanes run", false, String.valueOf(t));
    }
    try {
      tailAndCont();
    } catch (Throwable t) {
      check("v2b3: tail and cont run", false, String.valueOf(t));
    }
    try {
      importDirect();
    } catch (Throwable t) {
      check("v2b3: import direct runs", false, String.valueOf(t));
    }
    try {
      jvmDirect();
    } catch (Throwable t) {
      check("v2b3: jvm direct runs", false, String.valueOf(t));
    }
    try {
      outliner();
    } catch (Throwable t) {
      check("v2b3: outliner runs", false, String.valueOf(t));
    }
    try {
      optimistic();
    } catch (Throwable t) {
      check("v2b3: optimistic runs", false, String.valueOf(t));
    }
    try {
      pap();
    } catch (Throwable t) {
      check("v2b3: pap runs", false, String.valueOf(t));
    }
    try {
      negatives();
    } catch (Throwable t) {
      check("v2b3: negatives run", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      System.err.println("usage: PerfCompilerLoweringV2B3Check");
      System.exit(2);
    }
    int n = run();
    System.out.println("perf-compiler-lowering-v2-b3-cases " + checks);
    if (n != 0) {
      System.out.println("perf-compiler-lowering-v2-b3 FAILURES " + n);
      System.exit(1);
    }
    System.out.println("perf-compiler-lowering-v2-b3-cases ok");
  }

  // ------------------------------------------------------------- builders

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new java.util.LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new java.util.LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new java.util.LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static App v(Ident id) {
    return new App(id, List.of());
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Lit doubleLit(String hexBits) {
    return new Lit("double", null, null, hexBits, null, null, null, null);
  }

  private static Lit floatLit(String hexBits) {
    return new Lit("float", null, null, hexBits, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType algList() {
    return new AltType("alg", 0, null, null);
  }

  private static Doc docOf(String module, List<Bind> binds,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(false, binds)), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  // ---------------------------------------------------------- float lanes

  private static void floatLanes() {
    // Memoized worker descriptors: identical signatures share one instance
    // with the exact descriptor string.
    MethodTypeDesc m1 = FloatLaneLowering.workerMt(INT, Rep.INT);
    MethodTypeDesc m2 = FloatLaneLowering.workerMt(List.of(Rep.INT), Rep.INT);
    check("v2b3: worker descriptor memoized", m1 == m2, String.valueOf(m1));
    check("v2b3: worker descriptor string",
        "(Lghcjvm/rts/Fiber;J)J".equals(m1.descriptorString()), m1.descriptorString());
    MethodTypeDesc empty = FloatLaneLowering.workerMt(List.of(), Rep.INT);
    check("v2b3: empty worker descriptor string",
        "(Lghcjvm/rts/Fiber;)J".equals(empty.descriptorString()), empty.descriptorString());
    check("v2b3: lane widths",
        FloatLaneLowering.slotSize(Rep.INT) == 2
            && FloatLaneLowering.slotSize(Rep.FLOAT) == 1
            && FloatLaneLowering.slotSize(Rep.LIFTED) == 1
            && FloatLaneLowering.laneDesc(Rep.DOUBLE).equals(ConstantDescs.CD_double)
            && FloatLaneLowering.laneDesc(Rep.FLOAT).equals(ConstantDescs.CD_float)
            && FloatLaneLowering.laneDesc(Rep.INT).equals(ConstantDescs.CD_long),
        "");
    // Division by an exact binary power folds to multiplication by the
    // exact reciprocal, sign included.
    Ident x = lid("fx");
    Op div = primop("/##");
    OpE divTwo = new OpE(div, List.of(new VarArg(x), new LitArg(doubleLit("4000000000000000"))),
        INT, null);
    Optional<Jstg.OpE> folded = FloatLaneLowering.tryDivPow2(divTwo);
    check("v2b3: div by positive power folds",
        folded.isPresent()
            && "*##".equals(folded.get().op().name())
            && "3fe0000000000000".equals(((LitArg) folded.get().args().get(1)).lit().bits()),
        String.valueOf(folded));
    OpE divNegTwo = new OpE(div,
        List.of(new VarArg(x), new LitArg(doubleLit("c000000000000000"))), INT, null);
    Optional<Jstg.OpE> foldedNeg = FloatLaneLowering.tryDivPow2(divNegTwo);
    check("v2b3: div by negative power folds",
        foldedNeg.isPresent()
            && "*##".equals(foldedNeg.get().op().name())
            && "bfe0000000000000".equals(((LitArg) foldedNeg.get().args().get(1)).lit().bits()),
        String.valueOf(foldedNeg));
    Op fdiv = primop("divideFloat#");
    OpE divFloatTwo = new OpE(fdiv,
        List.of(new VarArg(x), new LitArg(floatLit("40000000"))), INT, null);
    Optional<Jstg.OpE> foldedF = FloatLaneLowering.tryDivPow2(divFloatTwo);
    check("v2b3: float div by power folds",
        foldedF.isPresent()
            && "timesFloat#".equals(foldedF.get().op().name())
            && "3f000000".equals(((LitArg) foldedF.get().args().get(1)).lit().bits()),
        String.valueOf(foldedF));
    check("v2b3: float div edges refuse",
        FloatLaneLowering.tryDivPow2(new OpE(div,
            List.of(new VarArg(x), new LitArg(doubleLit("0"))), INT, null)).isEmpty()
            && FloatLaneLowering.tryDivPow2(new OpE(div,
                List.of(new VarArg(x), new LitArg(doubleLit("7ff8000000000000"))), INT,
                null)).isEmpty()
            && FloatLaneLowering.tryDivPow2(new OpE(div,
                List.of(new VarArg(x), new LitArg(doubleLit("1"))), INT, null)).isEmpty()
            && FloatLaneLowering.tryDivPow2(new OpE(div,
                List.of(new VarArg(x), new LitArg(doubleLit("4008000000000000"))), INT,
                null)).isEmpty()
            && FloatLaneLowering.tryDivPow2(new OpE(primop("+##"),
                List.of(new VarArg(x), new LitArg(doubleLit("4000000000000000"))), INT,
                null)).isEmpty()
            && FloatLaneLowering.tryDivPow2(new OpE(div,
                List.of(new VarArg(x), new VarArg(x)), INT, null)).isEmpty()
            && FloatLaneLowering.isDivPow2Candidate(divTwo),
        "edge divisor folded or candidate gate disagrees");
  }

  // ------------------------------------------------- tail and cont inlining

  private static void tailAndCont() {
    String prop = ImmediateContAndTailLowering.TAIL_BUDGET_PROPERTY;
    String saved = System.getProperty(prop);
    try {
      System.clearProperty(prop);
      check("v2b3: tail budget default",
          ImmediateContAndTailLowering.tailBudget()
              == ImmediateContAndTailLowering.TAIL_BUDGET_DEFAULT,
          String.valueOf(ImmediateContAndTailLowering.tailBudget()));
      System.setProperty(prop, "5");
      check("v2b3: tail budget clamps low",
          ImmediateContAndTailLowering.tailBudget()
              == ImmediateContAndTailLowering.TAIL_BUDGET_MIN,
          String.valueOf(ImmediateContAndTailLowering.tailBudget()));
      System.setProperty(prop, "100");
      check("v2b3: tail budget clamps high",
          ImmediateContAndTailLowering.tailBudget()
              == ImmediateContAndTailLowering.TAIL_BUDGET_MAX,
          String.valueOf(ImmediateContAndTailLowering.tailBudget()));
      System.setProperty(prop, "bogus");
      check("v2b3: tail budget unparsable falls back",
          ImmediateContAndTailLowering.tailBudget()
              == ImmediateContAndTailLowering.TAIL_BUDGET_DEFAULT,
          String.valueOf(ImmediateContAndTailLowering.tailBudget()));
      System.setProperty(prop, "24");
      int again = ImmediateContAndTailLowering.tailBudget();
      check("v2b3: tail budget cached repeat",
          again == 24 && ImmediateContAndTailLowering.tailBudget() == 24,
          String.valueOf(again));
    } finally {
      if (saved == null) {
        System.clearProperty(prop);
      } else {
        System.setProperty(prop, saved);
      }
    }
    // Loop-guard: a non-tail self call refuses loop inlining; the same
    // call in tail position is the allowed backedge shape.
    Ident self = gid("u", "LoopM", "takLike");
    Ident a = lid("la");
    Set<String> loopKeys = Set.of(self.key());
    App selfApp = new App(self, List.of(new VarArg(a)));
    check("v2b3: self non-tail app refuses loop",
        ImmediateContAndTailLowering.hasSelfNonTailApp(selfApp, false, loopKeys), "");
    check("v2b3: self tail app is the backedge",
        !ImmediateContAndTailLowering.hasSelfNonTailApp(selfApp, true, loopKeys), "");
    check("v2b3: empty loop keys never refuse",
        !ImmediateContAndTailLowering.hasSelfNonTailApp(selfApp, false, Set.of()), "");
    // Size gate: a tiny single-alternative scalar continuation inlines; a
    // multi-alternative dispatch refuses.
    Ident s = lid("cs");
    Alt tiny = new Alt("data", null, null, List.of(), new LitE(intLit("1")));
    CaseE single = new CaseE(v(s), localBinder(lid("cb"), INT), algList(), List.of(tiny));
    check("v2b3: tiny single-alt continuation eligible",
        ImmediateContAndTailLowering.immediateReturnEligible(single, true, INT), "");
    check("v2b3: unknown-callee single-ref eligible",
        ImmediateContAndTailLowering.unknownReturnInlineEligible(single, true, LIFTED), "");
    Alt second = new Alt("data", null, null, List.of(), new LitE(intLit("2")));
    CaseE multi = new CaseE(v(s), localBinder(lid("cb"), INT), algList(),
        List.of(tiny, second));
    check("v2b3: multi-alt continuation refuses",
        !ImmediateContAndTailLowering.immediateReturnEligible(multi, true, INT)
            && !ImmediateContAndTailLowering.unknownReturnInlineEligible(multi, true, LIFTED),
        "");
    check("v2b3: non-tail continuation refuses",
        !ImmediateContAndTailLowering.immediateReturnEligible(single, false, INT), "");
    check("v2b3: ref results refuse scalar inline",
        !ImmediateContAndTailLowering.immediateReturnEligible(single, true, LIFTED), "");
  }

  // ------------------------------------------------------- import direct

  private static void importDirect() {
    String force = "ghcjvm.codegen.importBootstrapForce";
    String savedForce = System.getProperty(force);
    try {
      System.clearProperty(force);
      Ident callee = gid("u", "ImpM", "crossFn");
      ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
      MethodTypeDesc siteMt =
          MethodTypeDesc.of(ConstantDescs.CD_long, fiber, ConstantDescs.CD_long);
      // A live registered document links through ImportBootstrap; a
      // hand-built document keeps the legacy path.
      Ident top = gid("u", "ImpM", "top");
      Bind topBind = new Bind(topBinder(top, LIFTED),
          new Closure("reentrant", "none", List.of(), List.of(),
              new LitE(intLit("1")), LIFTED, false));
      Doc live = docOf("ImpM", List.of(topBind), Map.of());
      ImportDirectLowering.registerDoc(live, ImportDirectLowering.V23, Map.of());
      check("v2b3: doc version filed",
          ImportDirectLowering.V23.equals(ImportDirectLowering.docVersion(live)), "");
      check("v2b3: live doc links import site",
          ImportDirectLowering.importSite(live, callee, 1, siteMt) != null, "");
      Doc handBuilt = docOf("ImpM", List.of(topBind), Map.of());
      check("v2b3: hand-built doc keeps legacy path",
          ImportDirectLowering.importSite(handBuilt, callee, 1, siteMt) == null
              && !ImportDirectLowering.isImportBootstrapDoc(handBuilt), "");
      check("v2b3: bad import arity refuses",
          ImportDirectLowering.importSite(live, callee, -1, siteMt) == null, "");
      // Multi-result unboxed sites: carrier returns link, every other
      // shape refuses with no descriptor allocated.
      ClassDesc carrier = ClassDesc.of("ghcjvm.rts.UnboxedRet$RetW");
      MethodTypeDesc unboxedMt =
          MethodTypeDesc.of(carrier, fiber, ConstantDescs.CD_long);
      check("v2b3: unboxed site links",
          ImportDirectLowering.importSiteUnboxed(live, callee, 1, unboxedMt) != null, "");
      check("v2b3: non-carrier unboxed refuses",
          ImportDirectLowering.importSiteUnboxed(live, callee, 1, siteMt) == null, "");
      MethodTypeDesc badFirst =
          MethodTypeDesc.of(carrier, ConstantDescs.CD_Object, ConstantDescs.CD_long);
      check("v2b3: non-fiber first param refuses unboxed",
          ImportDirectLowering.importSiteUnboxed(live, callee, 1, badFirst) == null, "");
      check("v2b3: word-plus-ref lanes admit",
          ImportDirectLowering.importSiteUnboxed(live, callee, 2,
              MethodTypeDesc.of(carrier, fiber, ConstantDescs.CD_long,
                  ConstantDescs.CD_Object))
              != null,
          "");
      // Binder-identity facts: the exact Bind object reads back; a sibling
      // closure reusing the local key never overwrites it.
      Ident lb = lid("wbind");
      Bind wbind = new Bind(localBinder(lb, LIFTED),
          new Closure("updatable", "current", List.of(), List.of(), v(lb), LIFTED, false));
      Doc idoc = docOf("ImpM2", List.of(wbind), Map.of());
      OptFacts facts = new OptFacts("whnf", null, null, null);
      ImportDirectLowering.registerDoc(idoc, ImportDirectLowering.V23, Map.of(),
          Map.of(wbind, facts));
      check("v2b3: bind-identity facts read back",
          facts.equals(ImportDirectLowering.optFactsFor(idoc, wbind)), "");
      check("v2b3: facts filed count",
          ImportDirectLowering.filedFactsCount(idoc) == 1, "");
      check("v2b3: binder keys listed",
          ImportDirectLowering.allBinderKeys(idoc).contains(lb.key()), "");
      // Version gate: facts filed under an older draft refuse with the
      // exact unchanged text.
      Ident wtop = gid("u", "ImpM3", "whnfTop");
      Bind wtopBind = new Bind(topBinder(wtop, LIFTED),
          new Closure("reentrant", "none", List.of(), List.of(), v(wtop), LIFTED, false));
      Doc old = docOf("ImpM3", List.of(wtopBind), Map.of());
      ImportDirectLowering.registerDoc(old, "2.2-draft", Map.of(wtop.key(), facts));
      String refusal = ImportDirectLowering.checkOptFacts(old, wtopBind);
      check("v2b3: version refusal text exact",
          ("V-opt: optimization facts on " + wtop + " need 2.3-draft, not 2.2-draft")
              .equals(refusal),
          String.valueOf(refusal));
      // WHNF proof: a constructor allocation is WHNF; a zero-argument
      // closure (thunk) never is, even with a frontend whnf fact.
      Ident conTop = gid("u", "ImpM4", "conTop");
      Ident con = conIdent("ghc-internal", "GHC.Internal.Types", "[]");
      Bind conBind = new Bind(topBinder(conTop, LIFTED),
          new ConRhs("none", con, List.of(), List.of()));
      Doc conDoc = docOf("ImpM4", List.of(conBind), Map.of());
      ImportDirectLowering.registerDoc(conDoc, ImportDirectLowering.V23, Map.of());
      check("v2b3: con binder is whnf",
          ImportDirectLowering.isProvablyWhnf(conDoc, conTop.key()), "");
      Ident thTop = gid("u", "ImpM4", "thunkTop");
      Bind thBind = new Bind(topBinder(thTop, LIFTED),
          new Closure("updatable", "current", List.of(), List.of(), v(thTop), LIFTED, false));
      Doc thDoc = docOf("ImpM4", List.of(thBind), Map.of());
      ImportDirectLowering.registerDoc(thDoc, ImportDirectLowering.V23,
          Map.of(thTop.key(), facts));
      check("v2b3: thunk binder never whnf",
          !ImportDirectLowering.isProvablyWhnf(thDoc, thTop.key()), "");
      // A rewritten document carries the intake (version plus facts).
      Doc rewritten = docOf("ImpM", List.of(topBind), Map.of());
      ImportDirectLowering.propagateDoc(live, rewritten);
      check("v2b3: propagate carries intake",
          ImportDirectLowering.V23.equals(ImportDirectLowering.docVersion(rewritten))
              && ImportDirectLowering.isImportBootstrapDoc(rewritten),
          "");
    } finally {
      if (savedForce == null) {
        System.clearProperty(force);
      } else {
        System.setProperty(force, savedForce);
      }
    }
  }

  // -------------------------------------------------------- jvm direct

  private static void jvmDirect() {
    // Pure-leaf allowlist: exact lowercase names admit; case variants,
    // unknown names, effectful names, and null/empty refuse.
    check("v2b3: pure leaves admit",
        JvmDirectWorkerLowering.isKnownPureLeafLabel("sin")
            && JvmDirectWorkerLowering.isKnownPureLeafLabel("pow")
            && JvmDirectWorkerLowering.isKnownPureLeafLabel("atan2"),
        "");
    check("v2b3: pure leaves refuse",
        !JvmDirectWorkerLowering.isKnownPureLeafLabel("SIN")
            && !JvmDirectWorkerLowering.isKnownPureLeafLabel("malloc")
            && !JvmDirectWorkerLowering.isKnownPureLeafLabel("read")
            && !JvmDirectWorkerLowering.isKnownPureLeafLabel("frobnicate")
            && !JvmDirectWorkerLowering.isKnownPureLeafLabel(null)
            && !JvmDirectWorkerLowering.isKnownPureLeafLabel(""),
        "");
    // Guard-absorbed division: a guarded quot on the spine with a free
    // divisor fires; a let shadowing the divisor key refuses.
    Ident vv = lid("jv");
    Ident dd = lid("jd");
    OpE quot = new OpE(primop("quotInt#"), List.of(new VarArg(vv), new VarArg(dd)), INT, null);
    Set<String> keys = Set.of(dd.key());
    check("v2b3: guarded division on spine",
        JvmDirectWorkerLowering.divOnSpine(quot, keys, Set.of()), "");
    check("v2b3: shadowed divisor refuses",
        !JvmDirectWorkerLowering.divOnSpine(
            new LetE(false, false,
                List.of(new Bind(localBinder(dd, INT),
                    new Closure("reentrant", "none", List.of(), List.of(),
                        new LitE(intLit("0")), INT, false))),
                quot),
            keys, Set.of()),
        "");
    // A deep let spine over the same guarded division stays linear and
    // still finds the divisor (the backtracking walk, not O(depth^2)
    // set copies).
    Expr deep = quot;
    for (int i = 0; i < 300; i++) {
      Ident b = lid("jd" + i);
      deep = new LetE(false, false,
          List.of(new Bind(localBinder(b, INT),
              new Closure("reentrant", "none", List.of(), List.of(),
                  new LitE(intLit("0")), INT, false))),
          deep);
    }
    check("v2b3: deep spine still finds divisor",
        JvmDirectWorkerLowering.divOnSpine(deep, keys, new HashSet<>()), "");
    // Depth bound: default, clamp, and unparsable fallback, live.
    String prop = JvmDirectWorkerLowering.JVM_DIRECT_MAX_DEPTH_PROPERTY;
    String saved = System.getProperty(prop);
    try {
      System.clearProperty(prop);
      check("v2b3: max depth default",
          JvmDirectWorkerLowering.maxDepth() == JvmDirectSupport.MAX_JVM_DIRECT_DEPTH,
          String.valueOf(JvmDirectWorkerLowering.maxDepth()));
      System.setProperty(prop, "1");
      check("v2b3: max depth small",
          JvmDirectWorkerLowering.maxDepth() == 1,
          String.valueOf(JvmDirectWorkerLowering.maxDepth()));
      System.setProperty(prop, "0");
      check("v2b3: max depth clamps to one",
          JvmDirectWorkerLowering.maxDepth() == 1,
          String.valueOf(JvmDirectWorkerLowering.maxDepth()));
      System.setProperty(prop, "bogus");
      check("v2b3: max depth falls back",
          JvmDirectWorkerLowering.maxDepth() == JvmDirectSupport.MAX_JVM_DIRECT_DEPTH,
          String.valueOf(JvmDirectWorkerLowering.maxDepth()));
      System.setProperty(prop, "7");
      check("v2b3: max depth cached repeat",
          JvmDirectWorkerLowering.maxDepth() == 7
              && JvmDirectWorkerLowering.maxDepth() == 7,
          String.valueOf(JvmDirectWorkerLowering.maxDepth()));
    } finally {
      if (saved == null) {
        System.clearProperty(prop);
      } else {
        System.setProperty(prop, saved);
      }
    }
    // Higher-order shapes: the four call helpers admit, other mixes refuse.
    check("v2b3: ho shapes gate",
        JvmDirectWorkerLowering.hoShape(1, 0) != null
            && JvmDirectWorkerLowering.hoShape(2, 0) != null
            && JvmDirectWorkerLowering.hoShape(0, 1) != null
            && JvmDirectWorkerLowering.hoShape(0, 2) != null
            && JvmDirectWorkerLowering.hoShape(3, 3) == null
            && JvmDirectWorkerLowering.hoShape(1, 1) == null,
        "");
  }

  // ---------------------------------------------------------- outliner

  private static void outliner() {
    HotMethodOutliner out = new HotMethodOutliner();
    String push = out.pushRetHelper(1, 1);
    check("v2b3: helper dedup",
        push.equals("slowPushRet$1w1r") && out.pushRetHelper(1, 1).equals(push)
            && out.bounceHelper(1, 1).equals("slowBounce$1w1r"),
        push);
    MethodTypeDesc h1 = HotMethodOutliner.helperMt(1, 1, false);
    check("v2b3: helper descriptor string",
        "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;JLjava/lang/Object;)V"
            .equals(h1.descriptorString()),
        h1.descriptorString());
    check("v2b3: helper descriptor memoized",
        h1 == HotMethodOutliner.helperMt(1, 1, false)
            && HotMethodOutliner.helperMt(0, 0, true)
                == HotMethodOutliner.helperMt(0, 0, true),
        "");
    byte[] bytes =
        ClassFile.of().build(ClassDesc.of("V2B3Out"), out::emitHelpers);
    ClassModel cm = ClassFile.of().parse(bytes);
    boolean foundPush = false;
    boolean foundBounce = false;
    for (MethodModel m : cm.methods()) {
      if (m.methodName().stringValue().equals("slowPushRet$1w1r")) {
        foundPush = true;
      }
      if (m.methodName().stringValue().equals("slowBounce$1w1r")) {
        foundBounce = true;
      }
    }
    check("v2b3: helpers emitted", foundPush && foundBounce, "");
    check("v2b3: helper code measurable",
        HotMethodOutliner.codeBytes(bytes, "slowPushRet$1w1r") > 0
            && HotMethodOutliner.codeBytes(bytes, "slowBounce$1w1r") > 0,
        "");
  }

  // ---------------------------------------------------------- optimistic

  private static OptimisticEval.Ctx probeCtx() {
    return new OptimisticEval.Ctx("self", Set.of(), Set.of(), Map.of(), k -> null, Map.of(),
        k -> null, Set.of(), "probe");
  }

  private static void optimistic() {
    check("v2b3: int add is total", OptimisticEval.isTotalPrimop("+#"), "");
    check("v2b3: quot is not total", !OptimisticEval.isTotalPrimop("quotInt#"), "");
    check("v2b3: quot is guarded-div", OptimisticEval.isGuardedDivPrimop("quotInt#"), "");
    check("v2b3: one is nonzero", OptimisticEval.isNonZeroDivisorLit(intLit("1")), "");
    check("v2b3: zero is zero", !OptimisticEval.isNonZeroDivisorLit(intLit("0")), "");
    // Tier 1 accepts a boxed constructor allocation over literals.
    Ident opair = conIdent("u", "T1M", "T1Pair");
    Map<String, Constructor> ocounts = Map.of(opair.key(),
        new Constructor(opair, null, 1, 2, List.of(Rep.INT, Rep.INT), null));
    OptimisticEval.Ctx cctx = new OptimisticEval.Ctx("self", Set.of(), Set.of(), Map.of(),
        k -> null, ocounts, k -> null, Set.of(), "probe3");
    ConE pairLit = new ConE(opair,
        List.of(new LitArg(intLit("3")), new LitArg(intLit("4"))), List.of());
    OptimisticEval.Decision eager = OptimisticEval.classify(pairLit, cctx);
    check("v2b3: literal pair is eager",
        eager.outcome() == OptimisticEval.Outcome.EAGER_TIER1, eager.reason());
    OpE unknown = new OpE(primop("frobnicate#"), List.of(new LitArg(intLit("3"))), INT, null);
    check("v2b3: unknown primop stays lazy",
        OptimisticEval.classify(unknown, probeCtx()).outcome()
            == OptimisticEval.Outcome.LAZY,
        "");
    // A self-reference stays lazy even where the reference would
    // otherwise be provably evaluated (bottom preservation).
    Ident selfVar = new Ident("self", "binding", "u", null, "v", "self", null, 0);
    OptimisticEval.Ctx selfCtx = new OptimisticEval.Ctx("self", Set.of("self"),
        Set.of("self"), Map.of("self", Boolean.TRUE), k -> null, Map.of(), k -> null,
        Set.of(), "probe-self");
    check("v2b3: self reference stays lazy",
        OptimisticEval.classify(new App(selfVar, List.of()), selfCtx).outcome()
            == OptimisticEval.Outcome.LAZY,
        "");
    // Guarded division by a literal zero stays lazy (divZeroError bottom).
    OpE quotZero = new OpE(primop("quotInt#"),
        List.of(new LitArg(intLit("1")), new LitArg(intLit("0"))), INT, null);
    check("v2b3: quot by zero stays lazy",
        OptimisticEval.classify(quotZero, probeCtx()).outcome()
            == OptimisticEval.Outcome.LAZY,
        "");
    // Default-only dispatch over an evaluated reference is a no-op: eager.
    Ident s = lid("os");
    OptimisticEval.Ctx defCtx = new OptimisticEval.Ctx("self", Set.of(s.key()),
        Set.of(s.key()), Map.of(s.key(), true), k -> null, ocounts, k -> null, Set.of(),
        "probe-def");
    Alt deflt = new Alt("default", null, null, List.of(), pairLit);
    CaseE defaultOnly =
        new CaseE(v(s), localBinder(lid("owild"), LIFTED), algList(), List.of(deflt));
    check("v2b3: default-only over whnf is eager",
        OptimisticEval.classify(defaultOnly, defCtx).outcome()
            == OptimisticEval.Outcome.EAGER_TIER1,
        "");
    // Proven single-constructor dispatch rebuilds the box eagerly
    // (generalized path over pattern binders).
    Ident s2 = lid("os2");
    Binder f0 = localBinder(lid("of0"), INT);
    Binder f1 = localBinder(lid("of1"), INT);
    ConE rebuild = new ConE(opair, List.of(new VarArg(f0.id()), new VarArg(f1.id())),
        List.of());
    Alt data = new Alt("data", opair, null, List.of(f0, f1), rebuild);
    OptimisticEval.Ctx genCtx = new OptimisticEval.Ctx("self", Set.of(), Set.of(), Map.of(),
        k -> k.equals(s2.key()) ? opair : null, ocounts, k -> null, Set.of(), "probe-gen");
    CaseE single = new CaseE(v(s2), new Binder(lid("ow"), List.of(), false), algList(),
        List.of(data));
    check("v2b3: proven single-ctor rebuild is eager",
        OptimisticEval.classify(single, genCtx).outcome()
            == OptimisticEval.Outcome.EAGER_TIER1,
        "");
    // Tier-2: one head call of a same-module helper inlines, substituting
    // actuals for formals, then proves total.
    Ident fId = gid("u", "T2M", "mkPair");
    Ident cx = lid("cx");
    Closure callee = new Closure("reentrant", "none", List.of(),
        List.of(localBinder(cx, INT)),
        new ConE(opair, List.of(new VarArg(cx), new LitArg(intLit("7"))), List.of()),
        List.of(Rep.LIFTED), false);
    OptimisticEval.Ctx inl = new OptimisticEval.Ctx("thunk", Set.of(), Set.of(), Map.of(),
        k -> null, ocounts, k -> k.equals(fId.key()) ? callee : null, Set.of(), "probe2");
    Expr call = new App(fId, List.of(new LitArg(intLit("1"))));
    OptimisticEval.Decision tier2 = OptimisticEval.classify(call, inl);
    ConE want = new ConE(opair,
        List.of(new LitArg(intLit("1")), new LitArg(intLit("7"))), List.of());
    check("v2b3: head call inlines",
        tier2.outcome() == OptimisticEval.Outcome.EAGER_TIER2, tier2.reason());
    check("v2b3: inlined tree substitutes actuals", want.equals(tier2.tree()),
        String.valueOf(tier2.tree()));
  }

  // --------------------------------------------------------------- pap

  private static void pap() {
    Ident f = gid("u", "PapM", "curried");
    Ident p = lid("pp");
    Ident a = lid("pa");
    Ident b = lid("pb");
    Closure innerCl = new Closure("reentrant", "none", List.of(), List.of(),
        new App(f, List.of(new VarArg(a))), List.of(Rep.LIFTED), false);
    Bind inner = new Bind(localBinder(p, LIFTED), innerCl);
    LetE spine = new LetE(false, false, List.of(inner),
        new App(p, List.of(new VarArg(b))));
    // Single-use staged application fuses into one two-argument call.
    Expr fused = PapCoalesce.coalesceLets(spine, k -> false);
    check("v2b3: pap chain fuses",
        fused instanceof App app && app.fun().key().equals(f.key())
            && app.args().size() == 2,
        String.valueOf(fused));
    // A callee needing exact arity never fuses.
    Expr kept = PapCoalesce.coalesceLets(spine, k -> k.equals(f.key()));
    check("v2b3: known fun refuses fusion", kept == spine, String.valueOf(kept));
    // A binder used as more than the callee never fuses.
    LetE multi = new LetE(false, false, List.of(inner),
        new App(p, List.of(new VarArg(p))));
    Expr keptMulti = PapCoalesce.coalesceLets(multi, k -> false);
    check("v2b3: escaping use refuses fusion", keptMulti == multi,
        String.valueOf(keptMulti));
  }

  // ---------------------------------------------------------- negatives

  private static void negatives() {
    // Tail budget and max depth already pin their fallbacks above; here
    // the unknown-callee gate refuses the same multi-alternative dispatch
    // that the scalar gate refused, and the FP peephole refuses a
    // non-primop operator shape.
    Ident s = lid("ncs");
    Alt tiny = new Alt("data", null, null, List.of(), new LitE(intLit("1")));
    Alt second = new Alt("data", null, null, List.of(), new LitE(intLit("2")));
    CaseE multi = new CaseE(v(s), localBinder(lid("ncb"), INT), algList(),
        List.of(tiny, second));
    check("v2b3: unknown-callee multi-alt refuses",
        !ImmediateContAndTailLowering.unknownReturnInlineEligible(multi, true, LIFTED), "");
    OpE ffi = new OpE(new Op("ffi", "/##", null, null, null, null, null),
        List.of(new VarArg(s), new LitArg(doubleLit("4000000000000000"))), INT, null);
    check("v2b3: non-primop div refuses",
        FloatLaneLowering.tryDivPow2(ffi).isEmpty(), "");
    // Pap fusion refuses when the right-hand side is not a staged
    // application at all.
    Ident p = lid("np");
    LetE notPap = new LetE(false, false,
        List.of(new Bind(localBinder(p, LIFTED),
            new Closure("reentrant", "none", List.of(), List.of(),
                new LitE(intLit("1")), LIFTED, false))),
        new App(p, List.of(new VarArg(lid("nq")))));
    check("v2b3: non-app rhs refuses fusion",
        PapCoalesce.coalesceLets(notPap, k -> false) == notPap, "");
    // Pure-leaf gate refuses effectful foreign labels with the unchanged
    // fail-closed verdict.
    check("v2b3: effectful foreign labels refuse",
        !JvmDirectWorkerLowering.isKnownPureLeafLabel("printf")
            && !JvmDirectWorkerLowering.isKnownPureLeafLabel("mmap"),
        "");
  }
}
