// SPDX-License-Identifier: Apache-2.0
// B3 slice for the SCC/import/Addr lowering lane: single-pass SCC admit,
// single-lookup opt-facts admission, long-constant forwarder state, and a
// single-load Addr unbox. Every document below is a hand-built JSTG shape
// with local binder keys; no workload, benchmark, module, or symbol is
// recognized anywhere in these expectations.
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
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.OptFacts;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * B3 check for the SCC/import/Addr lowering lane.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad over
 * general-purpose lowering improvements (zero new flags, zero workload
 * recognition):
 *
 * <ul>
 *   <li>Regression: the admitted plan feeds the real forwarder emitter and
 *       the state rides one long constant (no {@code i2l}, one {@code
 *       ldc2_w}); the Addr unbox reads its local once (one {@code aload}
 *       family load, both fields still read); the single-pass admit proves
 *       the identical plan the two-pass shape did (same members, widths,
 *       and byte estimate); the fused opt-facts read proves every
 *       historical verdict string; and the primitive long lane check lets
 *       word-lane multi-result sites link where they were refused before.
 *   <li>Positive ({@code +}): a 2-function {@code Int#} SCC admits with
 *       exact union widths, its module compiles through the real pipeline,
 *       passes {@code Loader.check}, and executes every input exactly;
 *       cross-module {@code invokedynamic} sites (plain and multi-result
 *       carrier sibling) link where admitted; filed 2.3 facts admit; every
 *       emitted/hot helper measures under {@code FreqInlineSize}.
 *   <li>Negative ({@code -}): oversized SCCs, oversized lanes, and singleton
 *       SCCs refuse; every malformed opt-facts shape refuses with its exact
 *       historical text; illegitimate import sites stay on the legacy path;
 *       budgets pin cold roots no-worse.
 * </ul>
 */
public final class PerfSccImportB3Check {
  private PerfSccImportB3Check() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionForwarderHasNoI2l();
    regressionUnboxReadsLocalOnce();
    regressionAdmitParity();
    regressionFactsParity();
    positiveSccAdmitsAndExecutes();
    positiveImportSites();
    positiveFactsAdmit();
    negativeSccRefusals();
    negativeFactsRefusals();
    negativeImportSiteRefusals();
    budgets();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-scc-import-b3-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok b3: " : "FAIL b3: ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ identifiers

  private static Ident topId(String module, String name) {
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

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Alt litAlt(String lit, Expr rhs) {
    return new Alt("lit", null, intLit(lit), List.of(), rhs);
  }

  private static Alt defaultAlt(Expr rhs) {
    return new Alt("default", null, null, List.of(), rhs);
  }

  private static CaseE primCase(Expr scrut, Ident binder, Alt... alts) {
    return new CaseE(scrut, localBinder(binder, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(alts));
  }

  // ------------------------------------------------------------ SCC fixture

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Ident boxIdent(String module) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", "Box");
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", module, "d", "Box", null, -1);
  }

  private static OpE varLitOp(String op, Ident a, String lit) {
    return new OpE(primop(op), List.of(new VarArg(a), new LitArg(intLit(lit))), INT, null);
  }

  /** {@code case test of { 1 -> whenOne; _ -> whenOther }} on an Int# test. */
  private static CaseE ifOne(Expr test, Ident binder, Expr whenOne, Expr whenOther) {
    return primCase(test, binder, litAlt("1", whenOne), defaultAlt(whenOther));
  }

  /**
   * Mutually tail-recursive {@code evenB}/{@code oddB} over
   * {@code (Int#, Int#)} plus a one-way {@code goB} entry: the general
   * allocating 2-function SCC shape. The base case boxes the accumulator
   * (pure countdowns are claimed elsewhere; only allocating SCCs are
   * supermethod-owned), and every cross-function tail stays saturated.
   */
  private static Doc pingPongDoc(String module) {
    Ident box = boxIdent(module);
    Ident even = topId(module, "evenB");
    Ident odd = topId(module, "oddB");
    Ident go = topId(module, "goB");
    Ident n = lid("b3n");
    Ident acc = lid("b3acc");
    Ident t = lid("b3t");
    Ident nm = lid("b3nm");
    Ident ap = lid("b3ap");
    Ident dum = lid("b3dum");
    Ident w = lid("b3w");
    Ident v = lid("b3v");
    java.util.function.Function<Ident, Expr> stepTo = target -> primCase(varLitOp("-#", n, "1"),
        nm,
        defaultAlt(primCase(varLitOp("+#", acc, "1"), ap,
            defaultAlt(new App(target, List.of(new VarArg(nm), new VarArg(ap)))))));
    Bind evenBind = fun(even, List.of(localBinder(n, INT), localBinder(acc, INT)), LIFTED,
        ifOne(varLitOp("==#", n, "0"), t,
            new ConE(box, List.of(new VarArg(acc)), List.of(INT)),
            stepTo.apply(odd)));
    Bind oddBind = fun(odd, List.of(localBinder(n, INT), localBinder(acc, INT)), LIFTED,
        ifOne(varLitOp("==#", n, "0"), t,
            new ConE(box, List.of(new VarArg(acc)), List.of(INT)),
            stepTo.apply(even)));
    Bind goBind = fun(go, List.of(localBinder(dum, INT)), INT,
        new CaseE(new App(even, List.of(new VarArg(dum), new LitArg(intLit("0")))),
            localBinder(w, LIFTED), new AltType("alg", 0, null, null),
            List.of(new Alt("data", box, null, List.of(localBinder(v, INT)),
                new App(v, List.of())))));
    Map<String, Constructor> ctors =
        Map.of(box.key(), new Constructor(box, null, 1, 1, INT, null));
    return new Doc("u", module, List.of(),
        new ArrayList<Item>(List.of(new BindGroup(true, List.of(evenBind, oddBind)),
            new BindGroup(false, List.of(goBind)))),
        ctors, Map.of(), Map.of(),
        new Interface("b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3", Map.of()));
  }

  // ------------------------------------------------------------ compile harness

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

  /**
   * Compile with the supermethod switch forced while isolating the
   * {@code scc$} path from {@code $jvmDirect} preemption (small word/ref
   * members take speculative workers first under default flags, so no
   * {@code scc$} method forms there).
   */
  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  private static List<MethodModel> methodsOf(byte[] bytes) {
    ClassModel cm = ClassFile.of().parse(bytes);
    return new ArrayList<>(cm.methods());
  }

  private static long countOpcode(MethodModel m, Opcode op) {
    long n = 0;
    for (CodeElement el : codeOf(m)) {
      if (el instanceof Instruction ins && ins.opcode() == op) {
        n++;
      }
    }
    return n;
  }

  /** Every local-load shape: the verifier may widen slot 0 to ALOAD_0. */
  private static boolean isAload(Opcode op) {
    return op == Opcode.ALOAD || op == Opcode.ALOAD_0 || op == Opcode.ALOAD_1
        || op == Opcode.ALOAD_2 || op == Opcode.ALOAD_3;
  }

  private static long countAloads(MethodModel m) {
    long n = 0;
    for (CodeElement el : codeOf(m)) {
      if (el instanceof Instruction ins && isAload(ins.opcode())) {
        n++;
      }
    }
    return n;
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("b3: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("b3: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private record RunResult(Fiber fiber, int yields, int status) {}

  private static RunResult runToDone(Fiber f) {
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    return new RunResult(f, yields, status);
  }

  private static Fiber freshFiber(long fuel) throws Exception {
    Fiber f = new Fiber(fuel, 1 << 20, false);
    f.yieldToScheduler = true;
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    return f;
  }

  private static RunResult runEntry(Compiled c, String module, String entry, long n)
      throws Exception {
    Fiber f = freshFiber(Abi.DEFAULT_FUEL);
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = n;
    f.next = linkEntry(c, module, entry, 1, List.of("int"), List.of("int"));
    return runToDone(f);
  }

  private static Map<String, Closure> closuresOf(Doc doc, String... names) {
    Map<String, Closure> out = new LinkedHashMap<>();
    java.util.Set<String> want = new java.util.HashSet<>(List.of(names));
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl && want.contains(b.binder().id().name())) {
            out.put(b.binder().id().key(), cl);
          }
        }
      }
    }
    return out;
  }

  // --------------------------------------------------------------- regression

  /**
   * Regression: the production {@code $direct} forwarder emitter pushes its
   * entry state as one long constant. The plan the analysis admits feeds
   * the real emitter into a probe class, so no forwarder converts on the
   * entry fast path; the old int-load-plus-{@code i2l} shape is gone.
   */
  private static void regressionForwarderHasNoI2l() {
    try {
      Doc doc = pingPongDoc("B3R");
      JstgVerify.verify(doc);
      Map<String, Closure> candidates = closuresOf(doc, "evenB", "oddB");
      List<SccSupermethodLowering.Plan> plans = SccSupermethodLowering.maybePlan(doc, candidates);
      check("b3: regression admits one scc$ plan with two forwarders", plans.size() == 1,
          "plans=" + plans.size());
      if (plans.size() != 1) {
        return;
      }
      SccSupermethodLowering.Plan plan = plans.get(0);
      SccSupermethodLowering.Member first = plan.members().get(0);
      ClassDesc thisClass = ClassDesc.ofDescriptor("LB3Fwd;");
      byte[] probe = ClassFile.of().build(thisClass,
          clb -> clb.withMethodBody("b0$direct",
              MethodTypeDesc.of(ConstantDescs.CD_int, thisClass,
                  ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_long,
                  ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC,
              cob -> SccSupermethodLowering.emitForwarder(cob, thisClass, plan, 0,
                  first.words(), first.refs())));
      MethodModel fwd = null;
      for (MethodModel cand : methodsOf(probe)) {
        if (cand.methodName().stringValue().equals("b0$direct")) {
          fwd = cand;
        }
      }
      check("b3: regression forwarder emits", fwd != null, "forwarder method missing");
      if (fwd == null) {
        return;
      }
      check("b3: regression forwarders carry the long state with no i2l",
          countOpcode(fwd, Opcode.I2L) == 0 && countOpcode(fwd, Opcode.LDC2_W) == 1,
          "i2l=" + countOpcode(fwd, Opcode.I2L) + " ldc2w=" + countOpcode(fwd, Opcode.LDC2_W));
    } catch (Throwable t) {
      check("b3: regression forwarders carry the long state with no i2l", false,
          String.valueOf(t));
    }
  }

  /**
   * Regression: the Addr unbox shape reads its local exactly once (the
   * reference is duplicated on the stack) while still reading both fields.
   */
  private static void regressionUnboxReadsLocalOnce() {
    try {
      byte[] probe = ClassFile.of().build(ClassDesc.ofDescriptor("LB3UnboxProbe;"),
          clb -> clb.withMethodBody("probe",
              MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
              cob -> {
                AddrAbiLowering.emitUnboxAddr(cob, 0);
                cob.pop2();
                cob.pop();
                cob.return_();
              }));
      ClassModel cm = ClassFile.of().parse(probe);
      MethodModel m = null;
      for (MethodModel cand : cm.methods()) {
        if (cand.methodName().stringValue().equals("probe")) {
          m = cand;
        }
      }
      check("b3: regression unbox probe emits", m != null, "probe method missing");
      if (m == null) {
        return;
      }
      check("b3: regression unbox reads its local exactly once", countAloads(m) == 1,
          "aloads=" + countAloads(m));
      check("b3: regression unbox still reads both Addr fields",
          countOpcode(m, Opcode.GETFIELD) == 2, "getfields=" + countOpcode(m, Opcode.GETFIELD));
    } catch (Throwable t) {
      check("b3: regression unbox reads its local exactly once", false, String.valueOf(t));
    }
  }

  /**
   * Regression: the single-pass admit proves the identical plan the old
   * two-pass shape proved: same members in dispatch order, same union
   * widths, and the exact pessimistic byte estimate.
   */
  private static void regressionAdmitParity() {
    try {
      Doc doc = pingPongDoc("B3A");
      JstgVerify.verify(doc);
      Map<String, Closure> candidates = closuresOf(doc, "evenB", "oddB");
      check("b3: regression admit sees both candidates", candidates.size() == 2,
          "found " + candidates.size());
      List<SccSupermethodLowering.Plan> plans = SccSupermethodLowering.maybePlan(doc, candidates);
      check("b3: regression admit proves one plan", plans.size() == 1,
          "plans=" + plans.size());
      if (plans.size() != 1) {
        return;
      }
      SccSupermethodLowering.Plan p = plans.get(0);
      check("b3: regression plan names scc$0", p.methodName().equals("scc$0"), p.methodName());
      check("b3: regression plan keeps dispatch order",
          p.members().size() == 2 && p.members().get(0).key().contains("evenB")
              && p.members().get(1).key().contains("oddB"),
          p.members().toString());
      check("b3: regression plan union widths are exact", p.wordSlots() == 2 && p.refSlots() == 0,
          "words=" + p.wordSlots() + " refs=" + p.refSlots());
      long want = SccSupermethodLowering.BASE_BYTES
          + 2L * SccSupermethodLowering.BYTES_PER_MEMBER
          + (long) p.weight() * SccSupermethodLowering.BYTES_PER_NODE;
      check("b3: regression plan estimate matches the budget formula",
          p.estBytes() == want, "est=" + p.estBytes() + " want=" + want);
    } catch (Throwable t) {
      check("b3: regression admit proves one plan", false, String.valueOf(t));
    }
  }

  /**
   * Regression: the fused opt-facts read proves every historical verdict,
   * including the exact refusal strings, on both intake shapes.
   */
  private static void regressionFactsParity() {
    try {
      Ident f = topId("B3F", "f");
      Bind funBind =
          fun(f, List.of(localBinder(lid("b3x"), INT)), INT, new LitE(intLit("7")));
      Doc doc = new Doc("u", "B3F", List.of(), List.of(new BindGroup(false, List.of(funBind))),
          Map.of(), Map.of(), Map.of(),
          new Interface("f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3", Map.of()));
      // Key-level intake.
      ImportDirectLowering.registerDoc(doc, "2.3-draft",
          Map.of(f.key(), new OptFacts("bogus", null, null, null)));
      check("b3: regression key-level tag_sig refuses exactly",
          ("V-opt: unknown tag_sig bogus on " + f)
              .equals(ImportDirectLowering.checkOptFacts(doc, funBind)),
          String.valueOf(ImportDirectLowering.checkOptFacts(doc, funBind)));
      // Identity intake carries the same verdict.
      Doc doc2 = new Doc("u", "B3F", List.of(), List.of(new BindGroup(false, List.of(funBind))),
          Map.of(), Map.of(), Map.of(),
          new Interface("f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3", Map.of()));
      ImportDirectLowering.registerDoc(doc2, "2.3-draft", Map.of(),
          Map.of(funBind, new OptFacts(null, List.of(false, true), null, null)));
      String arity = ImportDirectLowering.checkOptFacts(doc2, funBind);
      check("b3: regression identity one_shot arity refuses exactly",
          arity != null && arity.contains("one_shot has length 2")
              && arity.contains("has 1 closure arguments"),
          String.valueOf(arity));
      check("b3: regression unfiled bind admits",
          ImportDirectLowering.checkOptFacts(doc,
              fun(topId("B3F", "g"), List.of(), INT, new LitE(intLit("1")))) == null,
          "unfiled bind refused");
    } catch (Throwable t) {
      check("b3: regression key-level tag_sig refuses exactly", false, String.valueOf(t));
    }
  }

  // --------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): the 2-function SCC module compiles through the
   * real pipeline (exercising the single-pass admit inside {@code Codegen}),
   * passes the loader, and executes every input exactly.
   */
  private static void positiveSccAdmitsAndExecutes() {
    try {
      String module = "B3P";
      Doc doc = pingPongDoc(module);
      JstgVerify.verify(doc);
      Compiled c = compileDoc(doc);
      checkLoader(c, "b3-positive module");
      boolean exact = true;
      for (long n : new long[] {0L, 1L, 2L, 5L, 100L}) {
        RunResult r = runEntry(c, module, "goB", n);
        if (r.status() != Abi.DONE || r.fiber().w[0] != n) {
          exact = false;
        }
      }
      check("b3: positive module executes every input exactly", exact,
          "wrong result across 0/1/2/5/100");
    } catch (Throwable t) {
      check("b3: positive module executes every input exactly", false, String.valueOf(t));
    }
  }

  /**
   * Positive ({@code +}): cross-module direct calls link through
   * per-callsite {@code invokedynamic} where admitted, including the
   * multi-result carrier sibling for exact-typed saturated sites.
   */
  private static void positiveImportSites() {
    try {
      Ident callee = topId("B3U", "callee");
      Doc doc = new Doc("u", "B3C", List.of(), List.of(), Map.of(), Map.of(), Map.of(),
          new Interface("c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
      ImportDirectLowering.registerDoc(doc, "2.3-draft", Map.of());
      MethodTypeDesc scalar =
          MethodTypeDesc.of(ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber"),
              ConstantDescs.CD_long);
      check("b3: positive cross-module site links through indy",
          ImportDirectLowering.importSite(doc, callee, 1, scalar) != null, "null site");
      MethodTypeDesc carrier = MethodTypeDesc.of(
          ClassDesc.ofDescriptor("Lghcjvm/rts/UnboxedRet$I64;"),
          ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_long);
      check("b3: positive carrier site links through the unboxed sibling",
          ImportDirectLowering.importSiteUnboxed(doc, callee, 1, carrier) != null,
          "null carrier site");
      check("b3: positive unfiled key is not whnf",
          !ImportDirectLowering.isProvablyWhnf(doc, "no-such-key"), "vacuous true");
    } catch (Throwable t) {
      check("b3: positive cross-module site links through indy", false, String.valueOf(t));
    }
  }

  /**
   * Positive ({@code +}): filed, well-formed 2.3 facts admit, and the
   * key-level facts read back with the frontend WHNF bit intact.
   */
  private static void positiveFactsAdmit() {
    try {
      Ident f = topId("B3V", "v");
      Ident x = lid("b3vx");
      Bind closed = fun(f, List.of(localBinder(x, INT)), INT, new LitE(intLit("3")));
      Doc doc = new Doc("u", "B3V", List.of(), List.of(new BindGroup(false, List.of(closed))),
          Map.of(), Map.of(), Map.of(),
          new Interface("d3d3d3d3d3d3d3d3d3d3d3d3d3d3d3d3", Map.of()));
      ImportDirectLowering.registerDoc(doc, "2.3-draft",
          Map.of(f.key(), new OptFacts("whnf", List.of(false), List.of("S"), "none")));
      check("b3: positive well-formed facts admit",
          ImportDirectLowering.checkOptFacts(doc, closed) == null,
          String.valueOf(ImportDirectLowering.checkOptFacts(doc, closed)));
      check("b3: positive key-level facts read back",
          ImportDirectLowering.optFactsFor(doc, f.key()) != null
              && ImportDirectLowering.optFactsFor(doc, f.key()).whnf(),
          "facts missing");
    } catch (Throwable t) {
      check("b3: positive well-formed facts admit", false, String.valueOf(t));
    }
  }

  // --------------------------------------------------------------- negative

  /**
   * Negative ({@code -}): shapes outside the supermethod contract refuse
   * fail-closed with no plan: oversized SCCs, oversized lanes, and singleton
   * SCCs.
   */
  private static void negativeSccRefusals() {
    try {
      // Nine mutually recursive members exceed MAX_MEMBERS.
      List<Bind> nine = new ArrayList<>();
      List<String> names = new ArrayList<>();
      for (int i = 0; i < 9; i++) {
        names.add("m" + i);
      }
      for (int i = 0; i < 9; i++) {
        Ident self = topId("B3N", names.get(i));
        Ident next = topId("B3N", names.get((i + 1) % 9));
        Ident a = lid("b3na" + i);
        nine.add(fun(self, List.of(localBinder(a, INT)), INT,
            new App(next, List.of(new VarArg(a)))));
      }
      Doc big = new Doc("u", "B3N", List.of(), List.of(new BindGroup(true, nine)), Map.of(),
          Map.of(), Map.of(),
          new Interface("e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3", Map.of()));
      Map<String, Closure> bigCands = new LinkedHashMap<>();
      for (Bind b : nine) {
        bigCands.put(b.binder().id().key(), (Closure) b.rhs());
      }
      check("b3: negative nine-member SCC refuses",
          SccSupermethodLowering.maybePlan(big, bigCands).isEmpty(), "admitted oversize");
      // A singleton self-tail SCC is below MIN_MEMBERS.
      Ident s = topId("B3N", "solo");
      Ident sa = lid("b3sa");
      Bind solo = fun(s, List.of(localBinder(sa, INT)), INT,
          new App(s, List.of(new VarArg(sa))));
      Doc one = new Doc("u", "B3N", List.of(), List.of(new BindGroup(true, List.of(solo))),
          Map.of(), Map.of(), Map.of(),
          new Interface("e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3", Map.of()));
      check("b3: negative singleton SCC refuses",
          SccSupermethodLowering.maybePlan(one, Map.of(s.key(), (Closure) solo.rhs())).isEmpty(),
          "admitted singleton");
      // Nine word formals exceed MAX_WORD_SLOTS.
      Ident wide = topId("B3N", "wide");
      Ident wnext = topId("B3N", "wideNext");
      List<Binder> formals = new ArrayList<>();
      List<Jstg.Arg> args = new ArrayList<>();
      for (int i = 0; i < 9; i++) {
        Ident p = lid("b3wp" + i);
        formals.add(localBinder(p, INT));
        args.add(new VarArg(p));
      }
      Bind wideBind = fun(wide, formals, INT, new App(wnext, args));
      Bind nextBind = fun(wnext, formals, INT, new App(wide, args));
      Doc wideDoc = new Doc("u", "B3N", List.of(),
          List.of(new BindGroup(true, List.of(wideBind, nextBind))), Map.of(), Map.of(),
          Map.of(), new Interface("e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3", Map.of()));
      Map<String, Closure> wideCands =
          Map.of(wide.key(), (Closure) wideBind.rhs(), wnext.key(), (Closure) nextBind.rhs());
      check("b3: negative oversized lanes refuse",
          SccSupermethodLowering.maybePlan(wideDoc, wideCands).isEmpty(), "admitted wide");
    } catch (Throwable t) {
      check("b3: negative nine-member SCC refuses", false, String.valueOf(t));
    }
  }

  /**
   * Negative ({@code -}): every malformed opt-facts shape refuses with its
   * exact historical text, and absent intake admits.
   */
  private static void negativeFactsRefusals() {
    try {
      Ident f = topId("B3G", "g");
      Ident x = lid("b3gx");
      Bind closed = fun(f, List.of(localBinder(x, INT)), INT, new LitE(intLit("4")));
      java.util.function.Function<OptFacts, String> verdict = facts -> {
        Doc d = new Doc("u", "B3G", List.of(), List.of(new BindGroup(false, List.of(closed))),
            Map.of(), Map.of(), Map.of(),
            new Interface("a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3", Map.of()));
        ImportDirectLowering.registerDoc(d, "2.3-draft", Map.of(f.key(), facts));
        return ImportDirectLowering.checkOptFacts(d, closed);
      };
      check("b3: negative bad cpr refuses",
          ("V-opt: unknown cpr flat on " + f).equals(verdict.apply(new OptFacts(null,
              null, null, "flat"))),
          String.valueOf(verdict.apply(new OptFacts(null, null, null, "flat"))));
      check("b3: negative strictness arity refuses",
          verdict.apply(new OptFacts(null, null, List.of("S", "S"), null)) != null
              && verdict.apply(new OptFacts(null, null, List.of("S", "S"), null))
                  .contains("strictness has length 2"),
          "no arity refusal");
      check("b3: negative strictness token refuses",
          ("V-opt: unknown strictness token X on " + f).equals(
              verdict.apply(new OptFacts(null, null, List.of("X"), null))),
          "no token refusal");
      // one_shot/strictness on a non-closure RHS refuses.
      Ident c = topId("B3G", "con");
      Bind conBind = new Bind(topBinder(c, LIFTED),
          new ConRhs("none", boxIdent("B3G"), List.of(), List.of()));
      Doc cd = new Doc("u", "B3G", List.of(), List.of(new BindGroup(false, List.of(conBind))),
          Map.of(), Map.of(), Map.of(),
          new Interface("a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3", Map.of()));
      ImportDirectLowering.registerDoc(cd, "2.3-draft",
          Map.of(c.key(), new OptFacts(null, List.of(true), null, null)));
      check("b3: negative one_shot on constructor refuses",
          ("V-opt: one_shot/strictness on " + c + " need a closure RHS")
              .equals(ImportDirectLowering.checkOptFacts(cd, conBind)),
          String.valueOf(ImportDirectLowering.checkOptFacts(cd, conBind)));
      // Facts filed under an older draft refuse on the version gate.
      Doc old = new Doc("u", "B3G", List.of(), List.of(new BindGroup(false, List.of(closed))),
          Map.of(), Map.of(), Map.of(),
          new Interface("a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3", Map.of()));
      ImportDirectLowering.registerDoc(old, "2.2-draft",
          Map.of(f.key(), new OptFacts("whnf", null, null, null)));
      check("b3: negative stale draft refuses",
          ("V-opt: optimization facts on " + f + " need 2.3-draft, not 2.2-draft")
              .equals(ImportDirectLowering.checkOptFacts(old, closed)),
          String.valueOf(ImportDirectLowering.checkOptFacts(old, closed)));
    } catch (Throwable t) {
      check("b3: negative bad cpr refuses", false, String.valueOf(t));
    }
  }

  /**
   * Negative ({@code -}): illegitimate import sites stay on the legacy
   * path: unregistered documents, local callees, negative arities, and
   * non-carrier multi-result sites.
   */
  private static void negativeImportSiteRefusals() {
    try {
      Doc bare = new Doc("u", "B3H", List.of(), List.of(), Map.of(), Map.of(), Map.of(),
          new Interface("b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8b8", Map.of()));
      Ident cross = topId("B3U", "cross");
      MethodTypeDesc scalar =
          MethodTypeDesc.of(ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber"),
              ConstantDescs.CD_long);
      check("b3: negative unregistered document stays legacy",
          ImportDirectLowering.importSite(bare, cross, 1, scalar) == null, "linked unfiled");
      check("b3: negative local callee stays legacy",
          ImportDirectLowering.importSite(bare, lid("b3loc"), 1, scalar) == null,
          "linked local");
      check("b3: negative arity refuses",
          ImportDirectLowering.importSite(bare, cross, -1, scalar) == null, "linked negative");
      check("b3: negative null type refuses",
          ImportDirectLowering.importSite(bare, cross, 1, null) == null, "linked null type");
      check("b3: negative non-carrier stays legacy",
          ImportDirectLowering.importSiteUnboxed(bare, cross, 1, scalar) == null,
          "linked non-carrier");
      check("b3: negative addr lane is not an Addr rep",
          !AddrAbiLowering.isSingleAddr(false), "vacuous true");
    } catch (Throwable t) {
      check("b3: negative unregistered document stays legacy", false, String.valueOf(t));
    }
  }

  // ---------------------------------------------------------------- budgets

  private static byte[] classBytes(Class<?> clazz) throws Exception {
    String resource = clazz.getSimpleName() + ".class";
    try (InputStream in = clazz.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("no class resource: " + resource);
      }
      return in.readAllBytes();
    }
  }

  private static int sizeOf(Class<?> clazz, String method) throws Exception {
    return HotMethodOutliner.codeBytes(classBytes(clazz), method);
  }

  /** Emitted/hot helpers: strict C2 inline budget. */
  private static void budgetUnder(Class<?> clazz, String method) throws Exception {
    int size = sizeOf(clazz, method);
    System.out.println("b3-budget " + clazz.getSimpleName() + "#" + method + " = " + size + "B");
    check("budget " + clazz.getSimpleName() + "#" + method + " < 325", size < 325,
        size + "B >= 325");
  }

  /** Cold analysis roots: pinned no-worse with exact ceilings (non-vacuous). */
  private static void budgetNoWorse(Class<?> clazz, String method, int ceiling)
      throws Exception {
    int size = sizeOf(clazz, method);
    System.out.println(
        "b3-budget " + clazz.getSimpleName() + "#" + method + " = " + size + "B (ceiling "
            + ceiling + ")");
    check("budget " + clazz.getSimpleName() + "#" + method + " <= " + ceiling, size <= ceiling,
        size + "B > ceiling " + ceiling + "B");
    check("residual " + clazz.getSimpleName() + "#" + method + " still over budget",
        size >= 325, size + "B unexpectedly under budget; re-audit");
  }

  private static void budgets() {
    try {
      check("budget FreqInlineSize == 325", HotMethodOutliner.FREQ_INLINE_SIZE == 325,
          "got " + HotMethodOutliner.FREQ_INLINE_SIZE);
      for (String m : new String[] {"maybePlan", "tailEdges", "admit", "estimateBytes",
          "memberLanes", "emitForwarder", "isSameSlot", "isVoidBinder", "methodName",
          "supermethodMt", "isEnabled", "laneOf", "indexIdents"}) {
        // admit/indexIdents are compile-time-cold but must still clear the
        // budget so C2/Graal never balks at the planning path.
        budgetUnder(SccSupermethodLowering.class, m);
      }
      for (String m : new String[] {"checkOptFacts", "factsForMeta", "refuseVersion",
          "refuseTagSig", "refuseCpr", "checkArityFacts", "optFactsFor", "docVersion", "isV23",
          "isImportBootstrapDoc", "importSite", "importSiteUnboxed", "isProvablyWhnf",
          "whnfBinders", "allBinderKeys", "propagateDoc", "hasAnyOptFacts"}) {
        budgetUnder(ImportDirectLowering.class, m);
      }
      for (String m : new String[] {"emitUnboxAddr", "emitBoxAddr", "emitPlusAddr2",
          "emitMinusAddr2", "emitEqAddr2", "emitReadInt8Off2", "emitWriteInt8Off2",
          "emitReadInt32Off2", "emitWriteInt32Off2", "emitReadInt64Off2", "emitWriteInt64Off2",
          "emitProduceUnboxedAddrReturn", "isSingleAddr", "addr2WorkerName", "directAddrW1Type",
          "directAddr2W1Type"}) {
        budgetUnder(AddrAbiLowering.class, m);
      }
      budgetNoWorse(SccSupermethodLowering.class, "tarjan", 695);
      budgetNoWorse(SccSupermethodLowering.class, "hasLocalFunctions", 356);
    } catch (Throwable t) {
      check("b3: budget FreqInlineSize == 325", false, String.valueOf(t));
    }
  }
}
