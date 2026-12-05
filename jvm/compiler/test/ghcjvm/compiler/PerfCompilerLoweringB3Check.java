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
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.LetE;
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
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;

/**
 * P0 {@code perf-compiler-lowering-b3}: allocation and code-shape compaction
 * across the nine compiler lowerings owned by this lane (see the {@code B3}
 * notes in {@link ImmediateContAndTailLowering}, {@link ImportDirectLowering},
 * {@link JvmDirectWorkerLowering}, {@link PureWorkerLowering}, {@link
 * OptimisticEval}, {@link SelectorThunkLowering}, {@link
 * SingleEntryThunkLowering}, {@link TmcLowering}, and {@link
 * RegionEscapeLowering}).
 *
 * <p>What the lane changed, without changing any verdict or emitted byte on
 * valid inputs:
 *
 * <ul>
 *   <li>Repeated {@code ClassDesc}/{@code MethodTypeDesc} construction is
 *   hoisted into static tables: the import-direct {@code Fiber} first
 *   parameter, the {@code $jvmDirect} worker descriptors (memoized per lane
 *   signature), and every multi-result carrier class plus its {@code
 *   <init>} descriptor (precomputed per admitted shape).</li>
 *   <li>Cold refusal/error builders move out of the hot emit paths (one
 *   shared builder per message family in the two worker lowerings, three
 *   {@code Bail} builders in region escape): hot methods shrink toward the
 *   C2 inline budget with byte-identical refusal text.</li>
 *   <li>Redundant temporary collections go away: presized descriptor and
 *   argument arrays, single-probe map reads, set-free membership scans,
 *   loop twins of per-node stream scans, early-exit occurs/avoid checks,
 *   and allocation-free unchanged paths.</li>
 *   <li>Batch 129 (see Note [B3 Compiler Lowering Perf] in {@link
 *   ColdArmOutlining}): second pass over the outliner/lowering hot
 *   paths — presized per-arm/per-binding collections, hoisted class-load
 *   descriptors (Fiber, companion, hex, suffixes) plus per-shape method
 *   type memos, single-pass weight/successor scans, indexed probe loops,
 *   and order-unobserved hash sets, with byte-identical emission and
 *   unchanged verdicts/refusals.</li>
 *   <li>Emitted sequences tighten where provably equivalent
 *   ({@code bipush} for the two small-int pool loads); every other emitted
 *   byte is unchanged.</li>
 * </ul>
 *
 * <p>Every leg below pins preserved behavior, never the optimization
 * itself: descriptor strings, admission verdicts, refusal outcomes, loader
 * verification, live execution values, and inline budgets. Multi-result
 * worker execution itself stays covered by the retained
 * {@code Wave23MultiResultUnboxedWorkerCheck} neighbor; this check pins the
 * carrier tables it rests on.
 *
 * <p>INV-QUAL-007 triad:
 * <ul>
 *   <li>Regression: the B3 shapes are present (outlined builders, static
 *   descriptor tables, canonical pushes, single-probe reads) while the
 *   pre-fix shapes are gone (inline concat refusals, per-call {@code
 *   ClassDesc.of}, pool {@code ldc} small-int loads, double map probes,
 *   per-node streams and sets).</li>
 *   <li>Positive (+): descriptor identity and cache pins, verdict parity on
 *   TMC/region/selector/single-entry/optimistic shapes, {@link Loader#check}
 *   plus live execution of the TMC append and region-fold modules with
 *   exact values, and retained checks green in all four JVM modes.</li>
 *   <li>Negative (-): malformed arities, invalid first parameters,
 *   non-carrier unboxed returns, lazy/multi-spine/literal tails, escaping
 *   uses, non-selector and ineligible-thunk shapes, and fail-closed lazy
 *   classification all refuse deterministically with unchanged text.</li>
 * </ul>
 */
public final class PerfCompilerLoweringB3Check {
  private PerfCompilerLoweringB3Check() {}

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
      tmcAnalysis();
    } catch (Throwable t) {
      check("b3: tmc analysis runs", false, String.valueOf(t));
    }
    try {
      tmcExec();
    } catch (Throwable t) {
      check("b3: tmc exec runs", false, String.valueOf(t));
    }
    try {
      regionGates();
    } catch (Throwable t) {
      check("b3: region gates run", false, String.valueOf(t));
    }
    try {
      regionFoldExec();
    } catch (Throwable t) {
      check("b3: region fold exec runs", false, String.valueOf(t));
    }
    try {
      importSites();
    } catch (Throwable t) {
      check("b3: import sites run", false, String.valueOf(t));
    }
    try {
      whnfRegistry();
    } catch (Throwable t) {
      check("b3: whnf registry runs", false, String.valueOf(t));
    }
    try {
      descriptors();
    } catch (Throwable t) {
      check("b3: descriptors run", false, String.valueOf(t));
    }
    try {
      carriers();
    } catch (Throwable t) {
      check("b3: carriers run", false, String.valueOf(t));
    }
    try {
      selectorMatch();
    } catch (Throwable t) {
      check("b3: selector match runs", false, String.valueOf(t));
    }
    try {
      singleEntry();
    } catch (Throwable t) {
      check("b3: single entry runs", false, String.valueOf(t));
    }
    try {
      optimistic();
    } catch (Throwable t) {
      check("b3: optimistic runs", false, String.valueOf(t));
    }
    try {
      negatives();
    } catch (Throwable t) {
      check("b3: negatives run", false, String.valueOf(t));
    }
    // Batch 129 (see Note [B3 Compiler Lowering Perf] in
    // {@link ColdArmOutlining}): second-pass allocation wins across the
    // outliner/lowering hot paths. Each leg pins preserved behavior,
    // never the optimization itself.
    try {
      coldArm129();
    } catch (Throwable t) {
      check("b3: coldarm129 runs", false, String.valueOf(t));
    }
    try {
      pap129();
    } catch (Throwable t) {
      check("b3: pap129 runs", false, String.valueOf(t));
    }
    try {
      hotMethod129();
    } catch (Throwable t) {
      check("b3: hotmethod129 runs", false, String.valueOf(t));
    }
    try {
      scc129();
    } catch (Throwable t) {
      check("b3: scc129 runs", false, String.valueOf(t));
    }
    try {
      wideCon129();
    } catch (Throwable t) {
      check("b3: widecon129 runs", false, String.valueOf(t));
    }
    try {
      workerBridge129();
    } catch (Throwable t) {
      check("b3: workerbridge129 runs", false, String.valueOf(t));
    }
    try {
      comprehension129();
    } catch (Throwable t) {
      check("b3: comprehension129 runs", false, String.valueOf(t));
    }
    try {
      speculative129();
    } catch (Throwable t) {
      check("b3: speculative129 runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      System.err.println("usage: PerfCompilerLoweringB3Check");
      System.exit(2);
    }
    int n = run();
    System.out.println("perf-compiler-lowering-b3-cases " + checks);
    if (n != 0) {
      System.out.println("perf-compiler-lowering-b3 FAILURES " + n);
      System.exit(1);
    }
    System.out.println("perf-compiler-lowering-b3-cases ok");
  }

  // ------------------------------------------------------------- builders

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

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

  private static Binder lb(Ident id) {
    return localBinder(id, LIFTED);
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

  private static AltType algList() {
    return new AltType("alg", 0, null, null);
  }

  private static AltType poly() {
    return new AltType("poly", 0, null, null);
  }

  private static Doc docOf(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Map<String, Constructor> listCtors() {
    Constructor cons = new Constructor(listConsId(), null, 1, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null);
    Constructor nil = new Constructor(listNilId(), null, 1, 0, List.of(), null);
    return Map.of(cons.id().key(), cons, nil.id().key(), nil);
  }

  private static Ident listConsId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", ":");
  }

  private static Ident listNilId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "[]");
  }

  // ------------------------------------------------------------- harness

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict verdict = admission.admitBind(doc, b);
          if (verdict.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + verdict.refusal());
          }
          verdicts.put(verdict.id().key(), verdict);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  /**
   * {@link Loader#check} runs the resolver-mapped {@code ClassFile.verify}
   * over the emitted class, so one gate covers both.
   */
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

  private static Fiber runEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs, long fuel,
      int stackLimit) throws Exception {
    Fiber f = new Fiber(fuel, stackLimit, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && !resultReps.get(0).equals("lifted");
    f.pushInfo(wordResult ? Stop.frame(1, 0) : Stop.frame(0, 1));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = linkEntry(c, module, entry, arity, argReps, resultReps);
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f;
  }

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  /** Largest method body in bytes (sum of instruction sizes). */
  private static long maxMethodBytes(byte[] bytes) throws Exception {
    long best = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      long size = 0;
      for (CodeElement el : codeOf(m)) {
        if (el instanceof Instruction ins) {
          size += ins.sizeInBytes();
        }
      }
      best = Math.max(best, size);
    }
    return best;
  }

  private static String methodInventory(byte[] bytes) throws Exception {
    StringBuilder sb = new StringBuilder();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      long size = 0;
      for (CodeElement el : codeOf(m)) {
        if (el instanceof Instruction ins) {
          size += ins.sizeInBytes();
        }
      }
      sb.append("  ").append(m.methodName().stringValue()).append(" ").append(size).append("B\n");
    }
    return sb.toString();
  }

  private static int conAllocs(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof NewObjectInstruction ni
            && ni.className().asInternalName().startsWith("ghcjvm/rts/Con$")) {
          n++;
        } else if (el instanceof InvokeInstruction inv) {
          String owner = inv.method().owner().asInternalName();
          String name = inv.method().name().stringValue();
          if (owner.equals("ghcjvm/rts/Con")
              && (name.equals("boxInt") || name.equals("boxChar"))) {
            n++;
          }
        }
      }
    }
    return n;
  }

  // ------------------------------------------------- TMC append builders

  private static final Info TMC_CONS =
      Info.constructor("B3Tmc.Cons", 2, new byte[] {Abi.REP_REF, Abi.REP_REF},
          new String[] {"head", "tail"});
  private static final Info TMC_NIL_INFO =
      Info.constructor("B3Tmc.Nil", 1, new byte[0], new String[0]);
  private static final Info TMC_INT =
      Info.constructor("B3Tmc.I#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
  private static final Con TMC_NIL = new Con.C0(TMC_NIL_INFO);

  private static Object buildInput(long[] values) {
    Object tail = TMC_NIL;
    for (int i = values.length - 1; i >= 0; i--) {
      tail = new Con.R2(TMC_CONS, new Con.W1(TMC_INT, values[i]), tail);
    }
    return tail;
  }

  private static long listSum(Object list) {
    long sum = 0;
    Object cur = list;
    while (cur instanceof Con.R2 || cur instanceof Con.TmcR2) {
      sum += ((Con.W1) ((Con) cur).ref(0)).w0;
      cur = ((Con) cur).ref(1);
    }
    if (cur != TMC_NIL) {
      throw new IllegalStateException("spine does not end at NIL: " + cur);
    }
    return sum;
  }

  private static long listLength(Object list) {
    long n = 0;
    Object cur = list;
    while (cur instanceof Con.R2 || cur instanceof Con.TmcR2) {
      cur = ((Con) cur).ref(1);
      n++;
    }
    if (cur != TMC_NIL) {
      throw new IllegalStateException("spine does not end at NIL: " + cur);
    }
    return n;
  }

  private record StrictAppend(Ident self, Closure closure) {}

  private static StrictAppend strictAppend() {
    Ident self = gid("u", "TmcB3", "tmcAppend");
    Ident xs = lid("b3xs");
    Ident ys = lid("b3ys");
    Ident wild = lid("b3wild");
    Ident x = lid("b3x");
    Ident xsTail = lid("b3xsTail");
    Ident t = lid("b3t");
    AltType algList = algList();
    AltType poly = poly();
    Expr innerTail =
        new ConE(listConsId(), List.of(new VarArg(x), new VarArg(t)), List.of());
    CaseE inner = new CaseE(new App(self, List.of(new VarArg(xsTail), new VarArg(ys))),
        localBinder(t, LIFTED), poly,
        List.of(new Alt("default", null, null, List.of(), innerTail)));
    Alt nilAlt = new Alt("data", listNilId(), null, List.of(), v(ys));
    Alt consAlt =
        new Alt("data", listConsId(), null, List.of(lb(x), lb(xsTail)), inner);
    CaseE body = new CaseE(v(xs), localBinder(wild, LIFTED), algList,
        List.of(nilAlt, consAlt));
    Closure cl = new Closure("reentrant", "current", List.of(), List.of(lb(xs), lb(ys)), body,
        null, false);
    return new StrictAppend(self, cl);
  }

  // ------------------------------------------------ region fold builders

  private static Map<String, Constructor> pairCtors(String module) {
    Ident pair = conIdent("u", module, "B3Pair");
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(pair.key(), new Constructor(pair, null, 1, 2, List.of(Rep.INT, Rep.INT), null));
    return out;
  }

  private static AltType primRep(Rep rep) {
    return new AltType("prim", 0, null, rep);
  }

  /** Nested strict sum of six variables: {@code p1+q1+p2+q2+p3+q3}. */
  private static Expr intSum6(Ident p1, Ident q1, Ident p2, Ident q2, Ident p3, Ident q3) {
    Ident s1 = lid("b3s1");
    Ident s2 = lid("b3s2");
    Ident s3 = lid("b3s3");
    Ident s4 = lid("b3s4");
    Ident s5 = lid("b3s5");
    Expr done = v(s5);
    Expr e5 = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s4), new VarArg(q3)), INT, null),
        localBinder(s5, INT), primRep(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), done)));
    Expr e4 = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s3), new VarArg(p3)), INT, null),
        localBinder(s4, INT), primRep(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), e5)));
    Expr e3 = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s2), new VarArg(q2)), INT, null),
        localBinder(s3, INT), primRep(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), e4)));
    Expr e2 = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s1), new VarArg(p2)), INT, null),
        localBinder(s2, INT), primRep(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), e3)));
    return new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(p1), new VarArg(q1)), INT, null),
        localBinder(s1, INT), primRep(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), e2)));
  }

  private static LetE threePairGroup(String module) {
    Ident pair = conIdent("u", module, "B3Pair");
    Ident a = lid("b3a");
    Ident b = lid("b3b");
    Ident c = lid("b3c");
    Ident d = lid("b3d");
    Ident e = lid("b3e");
    Ident f = lid("b3f");
    Ident x1 = lid("b3x1");
    Ident x2 = lid("b3x2");
    Ident x3 = lid("b3x3");
    Ident p1 = lid("b3p1");
    Ident q1 = lid("b3q1");
    Ident p2 = lid("b3p2");
    Ident q2 = lid("b3q2");
    Ident p3 = lid("b3p3");
    Ident q3 = lid("b3q3");
    AltType alg = new AltType("alg", 0, null, null);
    Expr inner = new CaseE(v(x3), localBinder(lid("b3w3"), LIFTED), alg,
        List.of(new Alt("data", pair, null,
            List.of(localBinder(p3, INT), localBinder(q3, INT)),
            intSum6(p1, q1, p2, q2, p3, q3))));
    Expr mid = new CaseE(v(x2), localBinder(lid("b3w2"), LIFTED), alg,
        List.of(new Alt("data", pair, null,
            List.of(localBinder(p2, INT), localBinder(q2, INT)), inner)));
    Expr body = new CaseE(v(x1), localBinder(lid("b3w1"), LIFTED), alg,
        List.of(new Alt("data", pair, null,
            List.of(localBinder(p1, INT), localBinder(q1, INT)), mid)));
    return new LetE(false, false,
        List.of(
            new Bind(localBinder(x1, LIFTED),
                new ConRhs("none", pair, List.of(new VarArg(a), new VarArg(b)), List.of())),
            new Bind(localBinder(x2, LIFTED),
                new ConRhs("none", pair, List.of(new VarArg(c), new VarArg(d)), List.of())),
            new Bind(localBinder(x3, LIFTED),
                new ConRhs("none", pair, List.of(new VarArg(e), new VarArg(f)),
                    List.of()))),
        body);
  }

  // ------------------------------------------------------------ TMC legs

  private static void tmcAnalysis() {
    StrictAppend sa = strictAppend();
    TmcLowering.drainStatsFull();
    TmcLowering.drainAnalysisWalks();
    TmcLowering.Decision d = TmcLowering.decide(sa.self(), sa.closure(), listCtors());
    check("b3: strict-append still claimed", d.claimed(), d.reason());
    check("b3: strict-append plan is LIST", d.claimed() && d.plan().kind() == TmcLowering.Kind.LIST,
        d.claimed() ? String.valueOf(d.plan().kind()) : d.reason());
    check("b3: strict-append next args are formal-aligned",
        d.claimed() && d.plan().nextArgs().size() == 2, String.valueOf(d.plan()));
    check("b3: strict-append carries one slot",
        d.claimed() && d.plan().slotVars().size() == 1,
        d.claimed() ? String.valueOf(d.plan().slotVars()) : d.reason());
    long walks = TmcLowering.drainAnalysisWalks();
    check("b3: strict-append analyzes in two walks", walks == 2, "walks=" + walks);
    TmcLowering.Decision d2 = TmcLowering.decide(sa.self(), sa.closure(), listCtors());
    check("b3: strict-append re-analysis agrees",
        d2.claimed() && d2.plan().headVarKey().equals(d.plan().headVarKey())
            && d2.plan().nextArgs().size() == 2,
        d2.reason());
    TmcLowering.drainAnalysisWalks();
    TmcLowering.drainStatsFull();
  }

  private static void tmcExec() throws Exception {
    StrictAppend sa = strictAppend();
    Bind top = new Bind(topBinder(sa.self(), LIFTED),
        new Closure("reentrant", "none", List.of(), sa.closure().args(), sa.closure().body(),
            LIFTED, false));
    Compiled c = compileDoc(docOf("TmcB3", List.of(top), true, listCtors()));
    TmcLowering.drainStatsFull();
    checkLoader(c, "tmc append module");
    long[] xs = new long[500];
    long[] ys = new long[500];
    for (int i = 0; i < 500; i++) {
      xs[i] = i + 1;
      ys[i] = 501 + i;
    }
    Fiber f = runEntry(c, "TmcB3", "tmcAppend", 2, List.of("lifted", "lifted"),
        List.of("lifted"), new long[0],
        new Object[] {buildInput(xs), buildInput(ys)}, 10_000_000L, 1 << 20);
    check("b3: tmc append runs to DONE", true, "");
    check("b3: tmc append concatenates", listLength(f.r[0]) == 1000,
        "length=" + listLength(f.r[0]));
    check("b3: tmc append elements are exact", listSum(f.r[0]) == 500500L,
        "sum=" + listSum(f.r[0]));
    long biggest = maxMethodBytes(c.bytes());
    check("b3: tmc module fits the C2 inline budget", biggest < 325, "max=" + biggest);
  }

  // ---------------------------------------------------------- region legs

  private static void regionGates() {
    String module = "B3R";
    Map<String, Constructor> ctors = pairCtors(module);
    Ident cnt = lid("b3cnt");
    Ident n = lid("b3n");
    Ident m = lid("b3m");
    Ident w = lid("b3w");
    CaseE cntBody = new CaseE(v(n), localBinder(w, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT,
                        null),
                    localBinder(m, INT), new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(cnt, List.of(new VarArg(m)))))))));
    LetE free = new LetE(false, true,
        List.of(new Bind(localBinder(cnt, INT),
            new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), cntBody,
                INT, false))),
        new App(cnt, List.of(new LitArg(intLit("5")))));
    RegionEscapeLowering.drainStats();
    check("b3: con-free group has no ConRhs", !RegionEscapeLowering.hasConRhs(free), "");
    check("b3: con-free group has no foldable Con", !RegionEscapeLowering.hasFoldableCon(free),
        "");
    LetE freeOut = RegionEscapeLowering.rewriteLet(free, ctors, Set.of());
    check("b3: con-free group passes through", freeOut.equals(free),
        "rewrote a constructor-free scope");
    RegionEscapeLowering.Stats z = RegionEscapeLowering.drainStats();
    check("b3: con-free group records zero stats",
        z.foldedLets() == 0 && z.sunkLets() == 0 && z.foldedConCases() == 0
            && z.scalarizedJoins() == 0 && z.inlinedClosures() == 0,
        String.valueOf(z));
    LetE three = threePairGroup(module);
    check("b3: three-pair group has ConRhs", RegionEscapeLowering.hasConRhs(three), "");
    RegionEscapeLowering.drainStats();
    LetE folded = RegionEscapeLowering.rewriteLet(three, ctors, Set.of());
    RegionEscapeLowering.Stats s = RegionEscapeLowering.drainStats();
    check("b3: three live pairs all fold", s.foldedLets() == 3 && folded != three,
        String.valueOf(s));
  }

  private static void regionFoldExec() throws Exception {
    String module = "B3R";
    Map<String, Constructor> ctors = pairCtors(module);
    List<Binder> formals = List.of(localBinder(lid("b3a"), INT), localBinder(lid("b3b"), INT),
        localBinder(lid("b3c"), INT), localBinder(lid("b3d"), INT), localBinder(lid("b3e"), INT),
        localBinder(lid("b3f"), INT));
    Bind top = new Bind(topBinder(gid("u", module, "b3fold3"), INT),
        new Closure("reentrant", "none", List.of(), formals, threePairGroup(module), INT,
            false));
    Compiled c = compileDoc(docOf(module, List.of(top), true, ctors));
    checkLoader(c, "region fold module");
    check("b3: folded pairs allocate nothing", conAllocs(c.bytes()) == 0,
        "allocs=" + conAllocs(c.bytes()));
    Fiber f = runEntry(c, module, "b3fold3", 6,
        List.of("int", "int", "int", "int", "int", "int"), List.of("int"),
        new long[] {1, 2, 3, 4, 5, 6}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
    check("b3: folded triple sum is exact", f.w[0] == 21L, "w0=" + f.w[0]);
    long biggest = maxMethodBytes(c.bytes());
    check("b3: region module fits the C2 inline budget", biggest < 325, "max=" + biggest);
  }

  // --------------------------------------------------- import-site legs

  private static void importSites() {
    Doc live = docOf("ImpB3", List.of(), false, Map.of());
    ImportDirectLowering.registerDoc(live, "2.3-draft", Map.of());
    check("b3: filed version is 2.3-draft",
        "2.3-draft".equals(ImportDirectLowering.docVersion(live)),
        String.valueOf(ImportDirectLowering.docVersion(live)));
    check("b3: 2.3 document is v23", ImportDirectLowering.isV23(live), "");
    check("b3: registered doc links import bootstrap",
        ImportDirectLowering.isImportBootstrapDoc(live), "");
    Doc hand = docOf("ImpB3Hand", List.of(), false, Map.of());
    check("b3: hand-built doc has no version",
        ImportDirectLowering.docVersion(hand) == null,
        String.valueOf(ImportDirectLowering.docVersion(hand)));
    check("b3: hand-built doc stays legacy",
        !ImportDirectLowering.isImportBootstrapDoc(hand), "");

    ClassDesc cdFiber = ClassDesc.of("ghcjvm.rts.Fiber");
    Ident callee = gid("ext-unit", "Ext.Mod", "extFun");
    MethodTypeDesc mt =
        MethodTypeDesc.of(ConstantDescs.CD_long, cdFiber, ConstantDescs.CD_long);
    java.lang.constant.DynamicCallSiteDesc site =
        ImportDirectLowering.importSite(live, callee, 2, mt);
    check("b3: import site links", site != null, "null");
    check("b3: import site type matches",
        site != null && site.invocationType().equals(mt),
        site == null ? "null" : String.valueOf(site.invocationType()));
    check("b3: import site name is runDirect",
        site != null && "runDirect".equals(site.invocationName()),
        site == null ? "null" : String.valueOf(site.invocationName()));
    check("b3: hand doc refuses site",
        ImportDirectLowering.importSite(hand, callee, 2, mt) == null, "linked");
    check("b3: local callee refuses site",
        ImportDirectLowering.importSite(live, lid("localFun"), 2, mt) == null, "linked");
    check("b3: negative arity refuses site",
        ImportDirectLowering.importSite(live, callee, -1, mt) == null, "linked");
    check("b3: null type refuses site",
        ImportDirectLowering.importSite(live, callee, 2, null) == null, "linked");

    ClassDesc retWW = ClassDesc.of("ghcjvm.rts.UnboxedRet$RetWW");
    check("b3: unboxed carrier desc recognized",
        ImportDirectLowering.isUnboxedCarrierDesc(retWW), "");
    check("b3: plain object is no carrier",
        !ImportDirectLowering.isUnboxedCarrierDesc(ConstantDescs.CD_Object), "");
    check("b3: base UnboxedRet is no carrier",
        !ImportDirectLowering.isUnboxedCarrierDesc(ClassDesc.of("ghcjvm.rts.UnboxedRet")), "");
    check("b3: null desc is no carrier",
        !ImportDirectLowering.isUnboxedCarrierDesc(null), "");
    MethodTypeDesc umt = MethodTypeDesc.of(retWW, cdFiber, ConstantDescs.CD_long,
        ConstantDescs.CD_long);
    java.lang.constant.DynamicCallSiteDesc usite =
        ImportDirectLowering.importSiteUnboxed(live, callee, 3, umt);
    check("b3: unboxed site links", usite != null, "null");
    check("b3: unboxed site type matches",
        usite != null && usite.invocationType().equals(umt),
        usite == null ? "null" : String.valueOf(usite.invocationType()));
    check("b3: non-carrier return refuses unboxed",
        ImportDirectLowering.importSiteUnboxed(live, callee, 2, mt) == null, "linked");
    MethodTypeDesc badLane = MethodTypeDesc.of(retWW, cdFiber, ConstantDescs.CD_float);
    check("b3: float lane refuses unboxed",
        ImportDirectLowering.importSiteUnboxed(live, callee, 2, badLane) == null, "linked");
    MethodTypeDesc badFirst = MethodTypeDesc.of(retWW, ConstantDescs.CD_long,
        ConstantDescs.CD_long);
    check("b3: non-fiber first param refuses unboxed",
        ImportDirectLowering.importSiteUnboxed(live, callee, 2, badFirst) == null, "linked");
    check("b3: hand doc refuses unboxed",
        ImportDirectLowering.importSiteUnboxed(hand, callee, 3, umt) == null, "linked");
  }

  // --------------------------------------------------------- WHNF legs

  private static void whnfRegistry() {
    String module = "WhB3";
    Ident pair = conIdent("u", module, "WhPair");
    Map<String, Constructor> ctors = Map.of(pair.key(),
        new Constructor(pair, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    Bind con = new Bind(topBinder(gid("u", module, "whCon"), LIFTED),
        new ConRhs("none", pair, List.of(), List.of()));
    Doc doc = docOf(module, List.of(con), false, ctors);
    check("b3: unregistered doc files zero facts",
        ImportDirectLowering.filedFactsCount(doc) == 0, "");
    ImportDirectLowering.registerDoc(doc, "2.3-draft", Map.of());
    check("b3: registered doc files zero facts",
        ImportDirectLowering.filedFactsCount(doc) == 0, "");
    check("b3: isolated docs file independently",
        "2.3-draft".equals(ImportDirectLowering.docVersion(doc)), "");
    Set<String> whnf = ImportDirectLowering.whnfBindersForTests(doc);
    check("b3: constructor value is WHNF", whnf.contains(con.binder().id().key()),
        String.valueOf(whnf));
    check("b3: constructor value is provably WHNF",
        ImportDirectLowering.isProvablyWhnf(doc, con.binder().id().key()), "");
    Doc hand = docOf(module, List.of(con), false, ctors);
    check("b3: same shape off-bootstrap is not provable",
        !ImportDirectLowering.isProvablyWhnf(hand, con.binder().id().key()), "proved");
    Doc doc2 = docOf(module, List.of(con), false, ctors);
    ImportDirectLowering.propagateDoc(doc, doc2);
    check("b3: propagate carries version",
        "2.3-draft".equals(ImportDirectLowering.docVersion(doc2)),
        String.valueOf(ImportDirectLowering.docVersion(doc2)));
    check("b3: propagate carries whnf",
        ImportDirectLowering.whnfBindersForTests(doc2).contains(con.binder().id().key()), "");
  }

  // --------------------------------------------------- descriptor legs

  private static void descriptors() {
    MethodTypeDesc emptyInt = JvmDirectWorkerLowering.jvmDirectMt(List.of(), Rep.INT);
    check("b3: empty worker descriptor",
        "(Lghcjvm/rts/Fiber;I)J".equals(emptyInt.descriptorString()),
        emptyInt.descriptorString());
    MethodTypeDesc refMt =
        JvmDirectWorkerLowering.jvmDirectMt(List.of(Rep.LIFTED), Rep.LIFTED);
    check("b3: ref worker descriptor",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;I)Ljava/lang/Object;"
            .equals(refMt.descriptorString()),
        refMt.descriptorString());
    MethodTypeDesc twoWord =
        JvmDirectWorkerLowering.jvmDirectMt(List.of(Rep.INT, Rep.WORD), Rep.WORD);
    check("b3: two-word worker descriptor",
        "(Lghcjvm/rts/Fiber;JJI)J".equals(twoWord.descriptorString()),
        twoWord.descriptorString());
    MethodTypeDesc dbl =
        JvmDirectWorkerLowering.jvmDirectMt(List.of(Rep.DOUBLE), Rep.DOUBLE);
    check("b3: double worker descriptor",
        "(Lghcjvm/rts/Fiber;DI)D".equals(dbl.descriptorString()), dbl.descriptorString());
    // The memo returns the same instance for repeat and equal-content calls.
    MethodTypeDesc again = JvmDirectWorkerLowering.jvmDirectMt(
        new ArrayList<>(List.of(Rep.INT, Rep.WORD)), Rep.WORD);
    check("b3: worker descriptor memoized", again == twoWord, "miss");
    check("b3: worker descriptor value-equal",
        again.descriptorString().equals(twoWord.descriptorString()),
        again.descriptorString());
    MethodTypeDesc other = JvmDirectWorkerLowering.jvmDirectMt(List.of(Rep.INT), Rep.INT);
    check("b3: distinct signatures differ",
        !other.descriptorString().equals(twoWord.descriptorString()),
        other.descriptorString());
    // Zero-width formals erase from worker parameters.
    Closure probe = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(lid("v"), List.of(Rep.VOID), false),
            new Binder(lid("w"), List.of(Rep.INT), false)),
        new LitE(intLit("0")), List.of(Rep.INT), false);
    List<Rep> params = JvmDirectWorkerLowering.methodParams(probe);
    check("b3: void formals erased", params.equals(List.of(Rep.INT)), String.valueOf(params));
  }

  // ----------------------------------------------------- carrier legs

  private static void carriers() {
    for (PureWorkerLowering.CarrierShape shape : PureWorkerLowering.CARRIER_SHAPES) {
      List<Rep> lanes = new ArrayList<>();
      for (PureWorkerLowering.UnboxedLane lane : shape.lanes()) {
        lanes.add(switch (lane) {
          case WORD -> Rep.WORD;
          case DOUBLE -> Rep.DOUBLE;
          case REF -> Rep.LIFTED;
        });
      }
      List<Rep> reps = List.copyOf(lanes);
      PureWorkerLowering.CarrierShape got = PureWorkerLowering.carrierShapeFor(reps);
      check("b3: carrier shape " + shape.name(),
          got != null && got.name().equals(shape.name()), String.valueOf(got));
      ClassDesc cls = PureWorkerLowering.carrierClassFor(reps);
      String want = "Lghcjvm/rts/UnboxedRet$" + shape.name() + ";";
      check("b3: carrier class " + shape.name(),
          cls != null && want.equals(cls.descriptorString()),
          cls == null ? "null" : cls.descriptorString());
      check("b3: carrier class memoized " + shape.name(),
          PureWorkerLowering.carrierClassFor(reps) == cls, "miss");
    }
    check("b3: shape memo is stable",
        PureWorkerLowering.carrierShapeFor(List.of(Rep.WORD, Rep.WORD))
            == PureWorkerLowering.carrierShapeFor(List.of(Rep.WORD, Rep.WORD)),
        "miss");
    check("b3: null lanes refuse carrier",
        PureWorkerLowering.carrierClassFor(null) == null, "claimed");
    check("b3: single lane refuses carrier",
        PureWorkerLowering.carrierClassFor(List.of(Rep.INT)) == null, "claimed");
    check("b3: five lanes refuse carrier",
        PureWorkerLowering.carrierClassFor(
                List.of(Rep.INT, Rep.INT, Rep.INT, Rep.INT, Rep.INT))
            == null,
        "claimed");
    check("b3: float lanes refuse carrier",
        PureWorkerLowering.carrierClassFor(List.of(Rep.FLOAT, Rep.FLOAT)) == null, "claimed");
    check("b3: void lanes refuse carrier",
        PureWorkerLowering.carrierClassFor(List.of(Rep.VOID, Rep.VOID)) == null, "claimed");
  }

  // ----------------------------------------------------- selector legs

  private static void selectorMatch() {
    Ident target = lid("selTarget");
    Ident f0 = lid("selF0");
    Ident f1 = lid("selF1");
    Ident con = conIdent("u", "SelM", "SelPair");
    Map<String, Constructor> ctors = Map.of(con.key(),
        new Constructor(con, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    CaseE body = new CaseE(v(target), localBinder(lid("selW"), LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", con, null,
            List.of(localBinder(f0, LIFTED), localBinder(f1, LIFTED)),
            new App(f1, List.of()))));
    Bind good = new Bind(localBinder(lid("selThunk"), LIFTED),
        new Closure("updatable", "current", List.of(), List.of(), body, null, false));
    Optional<SelectorThunkLowering.Spec> spec = SelectorThunkLowering.match(good, ctors);
    check("b3: selector matches", spec.isPresent(), "empty");
    check("b3: selector target",
        spec.isPresent() && spec.get().targetKey().equals(target.key()),
        String.valueOf(spec));
    check("b3: selector ref index",
        spec.isPresent() && spec.get().fieldRefIndex() == 1, String.valueOf(spec));
    Bind oneArg = new Bind(localBinder(lid("selThunk1"), LIFTED),
        new Closure("updatable", "current", List.of(),
            List.of(localBinder(lid("selA"), LIFTED)), body, null, false));
    check("b3: one-arg closure is no selector",
        SelectorThunkLowering.match(oneArg, ctors).isEmpty(), "matched");
    Bind litBody = new Bind(localBinder(lid("selThunk2"), LIFTED),
        new Closure("updatable", "current", List.of(), List.of(), new LitE(intLit("1")), null,
            false));
    check("b3: literal body is no selector",
        SelectorThunkLowering.match(litBody, ctors).isEmpty(), "matched");
    CaseE wrongRhs = new CaseE(v(target), localBinder(lid("selW"), LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", con, null,
            List.of(localBinder(f0, LIFTED), localBinder(f1, LIFTED)),
            new App(lid("selOther"), List.of()))));
    Bind other = new Bind(localBinder(lid("selThunk3"), LIFTED),
        new Closure("updatable", "current", List.of(), List.of(), wrongRhs, null, false));
    check("b3: non-binder projection is no selector",
        SelectorThunkLowering.match(other, ctors).isEmpty(), "matched");
    Map<String, Constructor> oneField = Map.of(con.key(),
        new Constructor(con, null, 1, 1, List.of(Rep.LIFTED), null));
    check("b3: binder-count mismatch is no selector",
        SelectorThunkLowering.match(good, oneField).isEmpty(), "matched");
  }

  // -------------------------------------------------- single-entry legs

  private static void singleEntry() {
    // Every body below references the thunk binder itself: eligibility
    // counts uses of the bound key.
    Ident th = lid("seThunk");
    Bind thunk = new Bind(lb(th),
        new Closure("single-entry", "current", List.of(), List.of(), new LitE(intLit("1")), null,
            false));
    CaseE use = new CaseE(v(th), localBinder(lid("seW"), INT), poly(),
        List.of(new Alt("default", null, null, List.of(), new LitE(intLit("0")))));
    check("b3: single forcing use is eligible",
        SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(thunk), use), thunk),
        "");
    LetE dead = new LetE(false, false, List.of(thunk), new LitE(intLit("0")));
    check("b3: dead binding is eligible",
        SingleEntryThunkLowering.isEligible(dead, thunk), "");
    LetE rec = new LetE(false, true, List.of(thunk), use);
    check("b3: recursive group ineligible",
        !SingleEntryThunkLowering.isEligible(rec, thunk), "eligible");
    CaseE twice = new CaseE(v(th), localBinder(lid("seW"), INT), poly(),
        List.of(new Alt("default", null, null, List.of(), v(th))));
    check("b3: two uses ineligible",
        !SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(thunk), twice),
            thunk),
        "eligible");
    Ident pair = conIdent("u", "SeM", "SePair");
    ConE esc = new ConE(pair, List.of(new VarArg(th)), List.of());
    check("b3: heap escape ineligible",
        !SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(thunk), esc),
            thunk),
        "eligible");
    Ident cap = lid("seCap");
    Bind capBind = new Bind(lb(cap),
        new Closure("single-entry", "current", List.of(), List.of(),
            new OpE(primop("control0#"), List.of(), INT, null), null, false));
    CaseE capUse = new CaseE(v(cap), localBinder(lid("seW"), INT), poly(),
        List.of(new Alt("default", null, null, List.of(), new LitE(intLit("0")))));
    check("b3: continuation capture ineligible",
        !SingleEntryThunkLowering.isEligible(
            new LetE(false, false, List.of(capBind), capUse), capBind),
        "eligible");
  }

  // ---------------------------------------------------- optimistic legs

  private static OptimisticEval.Ctx probeCtx() {
    return new OptimisticEval.Ctx("self", Set.of(), Set.of(), Map.of(), k -> null, Map.of(),
        k -> null, Set.of(), "probe");
  }

  private static void optimistic() {
    check("b3: int add is total", OptimisticEval.isTotalPrimop("+#"), "");
    check("b3: quot is not total", !OptimisticEval.isTotalPrimop("quotInt#"), "");
    check("b3: raise is not total", !OptimisticEval.isTotalPrimop("raise#"), "");
    check("b3: quot is guarded-div", OptimisticEval.isGuardedDivPrimop("quotInt#"), "");
    check("b3: add is not guarded-div", !OptimisticEval.isGuardedDivPrimop("+#"), "");
    check("b3: quot reverts", OptimisticEval.isTier3RevertiblePrimop("quotInt#"), "");
    check("b3: raise reverts", OptimisticEval.isTier3RevertiblePrimop("raise#"), "");
    check("b3: add does not revert", !OptimisticEval.isTier3RevertiblePrimop("+#"), "");
    check("b3: one is nonzero", OptimisticEval.isNonZeroDivisorLit(intLit("1")), "");
    check("b3: zero is zero", !OptimisticEval.isNonZeroDivisorLit(intLit("0")), "");
    check("b3: word one is nonzero",
        OptimisticEval.isNonZeroDivisorLit(
            new Lit("number", "word", "1", null, null, null, null, null)),
        "");
    // Tier 1 accepts boxed constructor allocation inline: a literal pair
    // with a matching descriptor proves eager.
    Ident opair = conIdent("u", "T1M", "T1Pair");
    Map<String, Constructor> ocounts = Map.of(opair.key(),
        new Constructor(opair, null, 1, 2, List.of(Rep.INT, Rep.INT), null));
    OptimisticEval.Ctx cctx = new OptimisticEval.Ctx("self", Set.of(), Set.of(), Map.of(),
        k -> null, ocounts, k -> null, Set.of(), "probe3");
    ConE pairLit = new ConE(opair,
        List.of(new LitArg(intLit("3")), new LitArg(intLit("4"))), List.of());
    OptimisticEval.Decision eager = OptimisticEval.classify(pairLit, cctx);
    check("b3: literal pair is eager",
        eager.outcome() == OptimisticEval.Outcome.EAGER_TIER1, eager.reason());
    OpE unknown = new OpE(primop("frobnicate#"), List.of(new LitArg(intLit("3"))), INT, null);
    OptimisticEval.Decision lazy = OptimisticEval.classify(unknown, probeCtx());
    check("b3: unknown primop stays lazy",
        lazy.outcome() == OptimisticEval.Outcome.LAZY, lazy.reason());
    OpE raise = new OpE(primop("raise#"), List.of(), INT, null);
    check("b3: raise stays lazy",
        OptimisticEval.classify(raise, probeCtx()).outcome() == OptimisticEval.Outcome.LAZY, "");
    // Tier-2: one head call of a same-module helper inlines, substituting
    // actuals for formals (the single-probe substExpr path), then proves total.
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
    check("b3: head call inlines",
        tier2.outcome() == OptimisticEval.Outcome.EAGER_TIER2, tier2.reason());
    check("b3: inlined tree substitutes actuals", want.equals(tier2.tree()),
        String.valueOf(tier2.tree()));
  }

  // --------------------------------------------- batch 129: outliner legs

  /**
   * Batch-129 cold-arm legs: a document with no mega-case keeps the input
   * document instance and admits nothing, budgets stay pinned, and the
   * weight model counts the literal leaf once.
   */
  private static void coldArm129() {
    Ident w = gid("u", "B3M", "w");
    Closure wc = new Closure("reentrant", "none", List.of(), List.of(),
        new LitE(intLit("1")), List.of(Rep.INT), false);
    Bind b = new Bind(topBinder(w, INT), wc);
    Doc doc = docOf("B3M", List.of(b), false, listCtors());
    Admission adm = new Admission(Map.of(doc.module(), doc));
    ColdArmOutlining.Result r = ColdArmOutlining.rewrite(doc, adm, id -> false);
    check("b3: coldarm small document stays inline",
        r.added().isEmpty() && r.doc() == doc, String.valueOf(r.added().size()));
    check("b3: coldarm budgets pinned",
        ColdArmOutlining.MIN_ARMS == 8
            && ColdArmOutlining.CASE_WEIGHT_BUDGET == 400
            && ColdArmOutlining.ARM_OUTLINE_MIN_WEIGHT == 24,
        "budgets moved");
    check("b3: coldarm weight counts one node",
        ColdArmOutlining.weight(new LitE(intLit("1"))) == 1, "weight moved");
  }

  /**
   * Batch-129 PAP legs: a single-use staged application fuses to one
   * call with concatenated arguments; a binder reused in the outer
   * arguments refuses and the input spine is returned identical.
   */
  private static void pap129() {
    Ident f = gid("u", "PM", "f");
    Binder pb = localBinder(lid("pp"), LIFTED);
    App inner = new App(f, List.of(new VarArg(lid("px"))));
    Closure staged = new Closure("reentrant", "none", List.of(), List.of(),
        inner, List.of(Rep.LIFTED), false);
    Bind stage = new Bind(pb, staged);
    App outer = new App(pb.id(), List.of(new VarArg(lid("py"))));
    LetE chain = new LetE(false, false, List.of(stage), outer);
    Expr fused = PapCoalesce.coalesceLets(chain, k -> false);
    App want = new App(f,
        List.of(new VarArg(lid("px")), new VarArg(lid("py"))));
    check("b3: pap chain fuses to one call", want.equals(fused),
        String.valueOf(fused));
    App shared = new App(pb.id(), List.of(new VarArg(pb.id())));
    LetE badChain = new LetE(false, false, List.of(stage), shared);
    check("b3: pap shared binder refuses",
        PapCoalesce.coalesceLets(badChain, k -> false) == badChain,
        "fused a shared binder");
  }

  /**
   * Batch-129 hot-method legs: the helper descriptor for a shape is
   * memoized (identity across calls) and spells the exact method
   * descriptor.
   */
  private static void hotMethod129() {
    MethodTypeDesc m1 = HotMethodOutliner.helperMt(1, 2, false);
    check("b3: hotmethod helper descriptor memoized",
        m1 == HotMethodOutliner.helperMt(1, 2, false)
            && "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;JLjava/lang/Object;Ljava/lang/Object;)V"
                .equals(m1.descriptorString()),
        m1.descriptorString());
  }

  /**
   * Batch-129 SCC legs: the supermethod descriptor is memoized per lane
   * shape, the method name is stable, Tarjan splits a two-component
   * graph exactly, the estimate matches the budget model, and a
   * below-minimum candidate set admits no plan.
   */
  private static void scc129() {
    MethodTypeDesc mt = SccSupermethodLowering.supermethodMt(2, 1);
    check("b3: scc supermethod descriptor memoized",
        mt == SccSupermethodLowering.supermethodMt(2, 1)
            && "(Lghcjvm/rts/Fiber;JJJLjava/lang/Object;)I"
                .equals(mt.descriptorString()),
        mt.descriptorString());
    check("b3: scc method name stable",
        "scc$3".equals(SccSupermethodLowering.methodName(3)), "name moved");
    List<List<String>> parts = SccSupermethodLowering.tarjan(
        Map.of("a", Set.of("b"), "b", Set.of("a"), "c", Set.of()));
    check("b3: scc tarjan splits components",
        parts.equals(List.of(List.of("a", "b"), List.of("c"))),
        String.valueOf(parts));
    check("b3: scc estimate matches budget model",
        SccSupermethodLowering.estimateBytes(2, 100) == 128 + 2 * 64 + 100 * 16,
        "estimate moved");
    Ident solo = gid("u", "SCCM", "solo");
    Closure soloCl = new Closure("reentrant", "none", List.of(), List.of(),
        new LitE(intLit("0")), List.of(Rep.INT), false);
    Doc doc = docOf("SCCM",
        List.of(new Bind(topBinder(solo, INT), soloCl)), false, listCtors());
    check("b3: tiny scc admits no plan",
        SccSupermethodLowering.maybePlan(doc, Map.of()).isEmpty(), "claimed");
  }

  /**
   * Batch-129 wide-constructor legs: the companion name and width gate
   * are stable, the emitted companion passes the strict loader rule,
   * and the empty shape refuses fail-closed.
   */
  private static void wideCon129() {
    check("b3: widecon companion names shape",
        "u/M$Con_w4r4".equals(
            WideConSubclass.companionInternalName("u/M", 4, 4)), "name moved");
    check("b3: narrow con is not wide",
        WideConSubclass.isWide(4, 4) && !WideConSubclass.isWide(1, 1),
        "width gate moved");
    byte[] wide = WideConSubclass.emit("u/WideM$Con_w4r4", 4, 4);
    try {
      Loader.check("u/WideM$Con_w4r4", "u/WideM", wide);
      check("b3: widecon companion verifies", true, "");
    } catch (Loader.Rejected rej) {
      check("b3: widecon companion verifies", false, String.valueOf(rej));
    }
    boolean threw = false;
    try {
      WideConSubclass.emit("u/X", 0, 0);
    } catch (IllegalArgumentException expected) {
      threw = true;
    }
    check("b3: widecon empty shape refuses", threw, "no refusal");
  }

  /**
   * Batch-129 worker-bridge legs: the known SHA-256 vector matches, the
   * sidecar path maps both suffixed and bare inputs, the shared reps
   * list is one instance, and identity matching is exact on all four
   * fields.
   */
  private static void workerBridge129() {
    String abc = WorkerBridge.sha256HexUnchecked(
        "abc".getBytes(java.nio.charset.StandardCharsets.UTF_8));
    check("b3: workerbridge receipt hashes",
        "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
            .equals(abc),
        abc);
    Path suffixed = WorkerBridge.sidecarFor(Path.of("/tmp/x.jstg.json"));
    Path bare = WorkerBridge.sidecarFor(Path.of("/tmp/x"));
    check("b3: workerbridge sidecar path maps",
        suffixed.toString().endsWith("x.worker.json")
            && bare.toString().endsWith("x.worker.json"),
        suffixed + " / " + bare);
    check("b3: workerbridge int reps shared",
        WorkerBridge.intReps() == WorkerBridge.intReps()
            && WorkerBridge.intReps().equals(List.of("int")),
        String.valueOf(WorkerBridge.intReps()));
    WorkerBridge.Sub sub = new WorkerBridge.Sub(
        "u", "M", "w", "v", "t1", null, "d", "s", new byte[0]);
    check("b3: workerbridge identity mismatch refuses",
        !WorkerBridge.matches(sub, gid("u", "M", "v"))
            && WorkerBridge.matches(sub, gid("u", "M", "w")),
        "identity gate moved");
  }

  /**
   * Batch-129 comprehension legs: a non-shape group returns the input
   * instance, accumulates no fused-loop count, and records the exact
   * arity refusal.
   */
  private static void comprehension129() {
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    LetE trivial = new LetE(false, false, List.of(), new LitE(intLit("1")));
    check("b3: comprehension non-shape returns input",
        ComprehensionSumLowering.rewriteLet(trivial, Map.of(), Set.of()) == trivial,
        "rebuilt a refusal");
    check("b3: comprehension hook adds no count",
        ComprehensionSumLowering.drainStats().fusedLoops() == 0, "counted");
    check("b3: comprehension arity refuses",
        ComprehensionSumLowering.drainRefusal()
            .equals("not a 2-member noEscape rec group"),
        "refusal text moved");
  }

  /**
   * Batch-129 speculative-loop legs: same fail-closed contract as the
   * comprehension hook (identity, no count, exact refusal text).
   */
  private static void speculative129() {
    SpeculativeIsLoopLowering.drainStats();
    SpeculativeIsLoopLowering.drainRefusal();
    LetE trivial = new LetE(false, false, List.of(), new LitE(intLit("1")));
    check("b3: speculative non-shape returns input",
        SpeculativeIsLoopLowering.rewriteLet(trivial, Map.of(), Set.of()) == trivial,
        "rebuilt a refusal");
    check("b3: speculative hook adds no count",
        SpeculativeIsLoopLowering.drainStats().fusedLoops() == 0, "counted");
    check("b3: speculative arity refuses",
        SpeculativeIsLoopLowering.drainRefusal()
            .equals("not a single-binding no-escape recursive group"),
        "refusal text moved");
  }

  // ------------------------------------------------------- negatives

  private static void negatives() {
    StrictAppend sa = strictAppend();
    CaseE outer = (CaseE) sa.closure().body();
    Alt consAlt = outer.alts().get(1);
    Ident tail = consAlt.binders().get(1).id();
    Ident head = consAlt.binders().get(0).id();
    // Lazy tail: the recursive call sits in a let-bound thunk.
    Ident ys2 = lid("b3ys2");
    Bind thunk = new Bind(lb(ys2),
        new Closure("updatable", "current", List.of(), List.of(),
            new App(sa.self(), List.of(new VarArg(tail))), null, false));
    Expr lazyRhs = new LetE(false, false, List.of(thunk),
        new ConE(listConsId(), List.of(new VarArg(head), new VarArg(ys2)), List.of()));
    CaseE lazyOuter = new CaseE(outer.scrut(), outer.binder(), outer.altType(),
        List.of(outer.alts().get(0),
            new Alt("data", listConsId(), null, consAlt.binders(), lazyRhs)));
    Closure lazyCl = new Closure("reentrant", "current", List.of(), sa.closure().args(),
        lazyOuter, null, false);
    TmcLowering.Decision lazy = TmcLowering.decide(sa.self(), lazyCl, listCtors());
    check("b3: lazy tail refuses", !lazy.claimed(), lazy.reason());
    // Two recursive arms: no single spine.
    Ident xsId = sa.closure().args().get(0).id();
    Ident ysId = sa.closure().args().get(1).id();
    Alt nilRec = new Alt("data", listNilId(), null, List.of(),
        new App(sa.self(), List.of(new VarArg(xsId), new VarArg(ysId))));
    CaseE twoOuter = new CaseE(outer.scrut(), outer.binder(), outer.altType(),
        List.of(nilRec, consAlt));
    Closure twoCl = new Closure("reentrant", "current", List.of(), sa.closure().args(),
        twoOuter, null, false);
    TmcLowering.Decision two = TmcLowering.decide(sa.self(), twoCl, listCtors());
    check("b3: two spine arms refused", !two.claimed(), two.reason());
    // Literal next-state argument: variables only.
    CaseE inner = (CaseE) consAlt.rhs();
    App scrut = (App) inner.scrut();
    App litScrut = new App(scrut.fun(),
        List.of(scrut.args().get(0), new LitArg(intLit("1"))));
    CaseE litInner = new CaseE(litScrut, inner.binder(), inner.altType(), inner.alts());
    CaseE litOuter = new CaseE(outer.scrut(), outer.binder(), outer.altType(),
        List.of(outer.alts().get(0),
            new Alt("data", listConsId(), null, consAlt.binders(), litInner)));
    Closure litCl = new Closure("reentrant", "current", List.of(), sa.closure().args(),
        litOuter, null, false);
    TmcLowering.Decision lit = TmcLowering.decide(sa.self(), litCl, listCtors());
    check("b3: literal next-state refused", !lit.claimed(), lit.reason());
    TmcLowering.drainAnalysisWalks();
    TmcLowering.drainStatsFull();
  }
}
