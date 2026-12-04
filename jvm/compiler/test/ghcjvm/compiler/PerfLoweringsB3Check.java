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
import ghcjvm.compiler.Jstg.TickE;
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
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.OptionalLong;
import java.util.Set;

/**
 * P0 {@code perf-lowerings-b3}: missed-opportunity compaction across the
 * four B3 lowerings (see Note [B3 TMC single-pass census] in
 * {@link TmcLowering}, Note [B3 region-escape fold gates] in
 * {@link RegionEscapeLowering}, Note [B3 comprehension FLOAT lane] in
 * {@link ComprehensionSumLowering}, and Note [B3 FP division by negative
 * powers] in {@link FloatLaneLowering}).
 *
 * <p>Covers the general shapes behind strict-spine {@code append}
 * destination-passing loops, multi-pair constructor folding scopes,
 * strict accumulator list-comprehension sums on the {@code Float#} lane,
 * and exact-reciprocal FP division by negative powers of two — without
 * naming any workload in the compiler: only syntactic operand positions,
 * primop table names, lane agreement, and IEEE bit patterns shape the
 * rewrites, and no new flags exist. The TMC loop and folded-pair modules
 * stay within the C2 {@code FreqInlineSize} (325-byte) budget, the FLOAT
 * comprehension holds code-size parity with the established INT lane,
 * every module verifies ({@link Loader#check}, which runs the
 * resolver-mapped {@code ClassFile.verify}; launched with
 * {@code -Xverify:all}), and every loop runs to DONE with byte-identical
 * results to independent plain-Java oracles
 * ({@code Double.doubleToRawLongBits}/{@code Float.floatToRawIntBits}
 * comparisons, including {@code NaN} payloads and {@code -0.0}).
 *
 * <p>INV-QUAL-007 triad:
 * <ul>
 *   <li>Regression: previously claimed shapes still claim with identical
 *   plans (strict {@code append}, the INT comprehension pair, positive
 *   div-by-pow2 reciprocals), and constructor-free scopes rewrite to
 *   themselves with zero stats while live multi-pair scopes still fold
 *   every pair.</li>
 *   <li>Positive (+): a 48-arm outer case analyzes in one walk per arm, a
 *   FLOAT-lane filter/map pair fuses and executes bit-exactly with zero
 *   intermediate boxes, and negative-power division folds to exact
 *   reciprocal multiplication with differential bit-identity over the
 *   full IEEE edge matrix.</li>
 *   <li>Negative (-): lazy tails, multi-recursion arms, literal
 *   next-states, escaping constructor uses, escaping/nonzero-seed/unknown
 *   comprehension shapes, and non-power (or non-normal-reciprocal)
 *   divisors refuse fail-closed with exact legacy output.</li>
 * </ul>
 */
public final class PerfLoweringsB3Check {
  private PerfLoweringsB3Check() {}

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
      tmcRegression();
    } catch (Throwable t) {
      check("b3: tmc regression runs", false, String.valueOf(t));
    }
    try {
      tmcWideSinglePass();
    } catch (Throwable t) {
      check("b3: tmc wide case runs", false, String.valueOf(t));
    }
    try {
      regionGates();
    } catch (Throwable t) {
      check("b3: region gates run", false, String.valueOf(t));
    }
    try {
      csumIntRegression();
    } catch (Throwable t) {
      check("b3: int comprehension runs", false, String.valueOf(t));
    }
    try {
      csumFloatFuse();
    } catch (Throwable t) {
      check("b3: float comprehension runs", false, String.valueOf(t));
    }
    try {
      divNegFuse();
    } catch (Throwable t) {
      check("b3: negative div runs", false, String.valueOf(t));
    }
    try {
      divBitIdentity();
    } catch (Throwable t) {
      check("b3: div identity runs", false, String.valueOf(t));
    }
    try {
      tmcExec();
    } catch (Throwable t) {
      check("b3: tmc exec runs", false, String.valueOf(t));
    }
    try {
      csumIntExec();
    } catch (Throwable t) {
      check("b3: int exec runs", false, String.valueOf(t));
    }
    try {
      csumFloatExec();
    } catch (Throwable t) {
      check("b3: float exec runs", false, String.valueOf(t));
    }
    try {
      regionFoldExec();
    } catch (Throwable t) {
      check("b3: region fold exec runs", false, String.valueOf(t));
    }
    try {
      negatives();
    } catch (Throwable t) {
      check("b3: negatives run", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("perf-lowerings-b3-checks " + checks);
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------- builders

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> FLOAT = List.of(Rep.FLOAT);
  private static final List<Rep> DOUBLE = List.of(Rep.DOUBLE);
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

  private static Lit doubleLit(double value) {
    return new Lit("double", null, null,
        String.format("%016x", Double.doubleToRawLongBits(value)), null, null, null, null);
  }

  private static Lit floatLit(float value) {
    return new Lit("float", null, null,
        String.format("%08x", Float.floatToRawIntBits(value) & 0xFFFF_FFFFL), null, null, null,
        null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType algList() {
    return new AltType("alg", 0, null, null);
  }

  private static AltType primRep(Rep rep) {
    return new AltType("prim", 0, null, rep);
  }

  private static Doc docOf(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Ident listConsId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", ":");
  }

  private static Ident listNilId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "[]");
  }

  private static Map<String, Constructor> listCtors() {
    Constructor cons = new Constructor(listConsId(), null, 2, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null);
    Constructor nil = new Constructor(listNilId(), null, 1, 0, List.of(), null);
    return Map.of(cons.id().key(), cons, nil.id().key(), nil);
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

  /** Per-method inventory: name, code bytes (info line for the C2 budget). */
  private static String methodInventory(byte[] bytes) throws Exception {
    StringBuilder sb = new StringBuilder();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      long size = 0;
      for (CodeElement el : codeOf(m)) {
        if (el instanceof Instruction ins) {
          size += ins.sizeInBytes();
        }
      }
      sb.append("    ").append(m.methodName().stringValue()).append(" bytes=").append(size)
          .append('\n');
    }
    return sb.toString();
  }

  /**
   * Heap {@code Con} materializations in the whole class (one {@code new}
   * per allocation site; {@code boxInt}/{@code boxChar} helpers count too).
   */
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

  /** TMC protocol calls ({@code Con.tmc*}) and seals in one class. */
  private static long[] tmcCalls(byte[] bytes) throws Exception {
    long tmc = 0;
    long seals = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction i && i.opcode() == Opcode.INVOKESTATIC
            && i.method().owner().asInternalName().equals("ghcjvm/rts/Con")
            && i.method().name().stringValue().startsWith("tmc")) {
          tmc++;
          if (i.method().name().stringValue().equals("tmcSeal")) {
            seals++;
          }
        }
      }
    }
    return new long[] {tmc, seals};
  }

  /** Every {@code OpE} primop name under a subtree, in encounter order. */
  private static List<String> primopNames(Expr e) {
    List<String> out = new ArrayList<>();
    collectPrimops(e, out);
    return out;
  }

  private static void collectPrimops(Expr e, List<String> out) {
    if (e instanceof OpE op) {
      out.add(op.op().name());
      for (Arg a : op.args()) {
        if (a instanceof VarArg || a instanceof LitArg) {
          // Arguments carry no nested expressions.
        }
      }
    } else if (e instanceof CaseE c) {
      collectPrimops(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectPrimops(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectPrimops(cl.body(), out);
        }
      }
      collectPrimops(l.body(), out);
    } else if (e instanceof TickE t) {
      collectPrimops(t.body(), out);
    }
  }

  // ------------------------------------------------------- TMC regression

  /** Canonical evaluated tail-modulo-cons: {@code append xs ys}. */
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
    AltType poly = new AltType("poly", 0, null, null);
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

  private static void tmcRegression() {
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
    // See Note [B3 TMC single-pass census]: exactly one walk per outer
    // arm (the nil arm plus the cons spine arm), no spine re-walk.
    long walks = TmcLowering.drainAnalysisWalks();
    check("b3: strict-append analyzes in two walks", walks == 2, "walks=" + walks);
    // Re-running the same shape claims identically (idempotent analysis).
    TmcLowering.Decision d2 = TmcLowering.decide(sa.self(), sa.closure(), listCtors());
    check("b3: strict-append re-analysis agrees",
        d2.claimed() && d2.plan().headVarKey().equals(d.plan().headVarKey())
            && d2.plan().nextArgs().size() == 2,
        d2.reason());
    TmcLowering.drainAnalysisWalks();
  }

  /**
   * The append spine under a 48-arm outer case: the census walks each arm
   * once (48 walks) and claims; the removed second pass would have added a
   * 49th walk over the largest (spine) arm.
   */
  private static void tmcWideSinglePass() {
    StrictAppend sa = strictAppend();
    CaseE outer = (CaseE) sa.closure().body();
    List<Alt> arms = new ArrayList<>(outer.alts());
    for (int i = 0; i < 46; i++) {
      Ident dummy = conIdent("u", "TmcB3", "B3Dummy" + i);
      arms.add(new Alt("data", dummy, null, List.of(), v(sa.closure().args().get(1).id())));
    }
    CaseE wide = new CaseE(outer.scrut(), outer.binder(), outer.altType(), List.copyOf(arms));
    Closure cl = new Closure("reentrant", "current", List.of(), sa.closure().args(), wide, null,
        false);
    TmcLowering.drainStatsFull();
    TmcLowering.drainAnalysisWalks();
    TmcLowering.Decision d = TmcLowering.decide(sa.self(), cl, listCtors());
    long walks = TmcLowering.drainAnalysisWalks();
    check("b3: 48-arm outer case still claimed", d.claimed(), d.reason());
    check("b3: 48-arm census costs one walk per arm", walks == 48, "walks=" + walks);
    TmcLowering.drainStatsFull();
  }

  // --------------------------------------------------- region-escape legs

  private static Map<String, Constructor> pairCtors(String module) {
    Ident pair = conIdent("u", module, "B3Pair");
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(pair.key(), new Constructor(pair, null, 1, 2, List.of(Rep.INT, Rep.INT), null));
    return out;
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

  /**
   * Three live pairs, each scrutinized exactly once: every binding is
   * VIRTUAL, so the group folds completely.
   */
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

  private static void regionGates() {
    String module = "B3R";
    Map<String, Constructor> ctors = pairCtors(module);
    Ident pair = conIdent("u", module, "B3Pair");
    // Constructor-free recursive group: every fold gate stays shut, every
    // pass is a no-op, statistics stay at zero.
    Ident cnt = lid("b3cnt");
    Ident n = lid("b3n");
    Ident m = lid("b3m");
    Ident w = lid("b3w");
    CaseE cntBody = new CaseE(v(n), localBinder(w, INT), primRep(Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT,
                        null),
                    localBinder(m, INT), primRep(Rep.INT),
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
    // Three live pairs fold completely: the gates do not disable firing.
    LetE three = threePairGroup(module);
    check("b3: three-pair group has ConRhs", RegionEscapeLowering.hasConRhs(three), "");
    RegionEscapeLowering.drainStats();
    LetE folded = RegionEscapeLowering.rewriteLet(three, ctors, Set.of());
    RegionEscapeLowering.Stats s = RegionEscapeLowering.drainStats();
    check("b3: three live pairs all fold", s.foldedLets() == 3 && folded != three,
        String.valueOf(s));
    // Unit-level classification still holds on the small shapes.
    Ident x = lid("b3ux");
    Ident av = lid("b3av");
    Ident bv = lid("b3bv");
    Bind virt = new Bind(localBinder(x, LIFTED),
        new ConRhs("none", pair, List.of(new VarArg(av), new VarArg(bv)), List.of()));
    Expr virtBody = new CaseE(v(x), localBinder(lid("b3uw"), LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", pair, null,
            List.of(localBinder(lid("b3up"), INT), localBinder(lid("b3uq"), INT)),
            v(lid("b3up")))));
    RegionEscapeLowering.Decision dVirt =
        RegionEscapeLowering.classifyLetCon(virt, List.of(), virtBody, ctors);
    check("b3: case-only binding is VIRTUAL",
        dVirt.outcome() == RegionEscapeLowering.Outcome.VIRTUAL, String.valueOf(dVirt));
  }

  // ------------------------------------------ INT comprehension regression

  private static Map<String, Constructor> b3ListCtors(String module) {
    Ident nil = conIdent("u", module, "B3Nil");
    Ident cons = conIdent("u", module, "B3Cons");
    Ident ibox = conIdent("u", module, "B3IBox");
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(nil.key(), new Constructor(nil, null, 1, 0, List.of(), null));
    out.put(cons.key(),
        new Constructor(cons, null, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    out.put(ibox.key(), new Constructor(ibox, null, 1, 1, List.of(Rep.INT), null));
    return out;
  }

  /** INT map producer: boxes {@code yv + 1} into a strict spine build. */
  private static Bind intMapProd(String module, Ident prod) {
    Ident xs = lid("b3ixs");
    Ident y = lid("b3iy");
    Ident ys = lid("b3iys");
    Ident yv = lid("b3iyv");
    Ident w = lid("b3iw");
    Ident h = lid("b3ih");
    Ident t = lid("b3it");
    Ident nil = conIdent("u", module, "B3Nil");
    Ident cons = conIdent("u", module, "B3Cons");
    Ident ibox = conIdent("u", module, "B3IBox");
    AltType alg = new AltType("alg", 0, null, null);
    Expr build = new CaseE(new App(prod, List.of(new VarArg(ys))),
        localBinder(t, LIFTED), alg,
        List.of(new Alt("default", null, null, List.of(),
            new ConE(cons, List.of(new VarArg(h), new VarArg(t)), List.of()))));
    Expr boxLet = new LetE(false, false,
        List.of(new Bind(localBinder(h, LIFTED),
            new ConRhs("none", ibox, List.of(new VarArg(w)), List.of()))),
        build);
    Expr plus = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(yv), new LitArg(intLit("1"))), INT, null),
        localBinder(w, INT), primRep(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), boxLet)));
    Expr unbox = new CaseE(v(y), localBinder(lid("b3iu"), LIFTED), alg,
        List.of(new Alt("data", ibox, null, List.of(localBinder(yv, INT)), plus)));
    Expr body = new CaseE(v(xs), localBinder(lid("b3iw0"), LIFTED), alg,
        List.of(
            new Alt("data", nil, null, List.of(), new ConE(nil, List.of(), List.of())),
            new Alt("data", cons, null, List.of(localBinder(y, LIFTED), localBinder(ys, LIFTED)),
                unbox)));
    return new Bind(localBinder(prod, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(xs, LIFTED)), body,
            LIFTED, false));
  }

  /** Strict INT {@code foldl' (+#)} consumer without an element default. */
  private static Bind intSumCons(String module, Ident sum) {
    Ident acc = lid("b3iacc");
    Ident zs = lid("b3izs");
    Ident wId = lid("b3iw2");
    Ident ws = lid("b3iws");
    Ident vId = lid("b3iv");
    Ident accNext = lid("b3iaccN");
    Ident nil = conIdent("u", module, "B3Nil");
    Ident cons = conIdent("u", module, "B3Cons");
    Ident ibox = conIdent("u", module, "B3IBox");
    AltType alg = new AltType("alg", 0, null, null);
    Expr step = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(vId)), INT, null),
        localBinder(accNext, INT), primRep(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(sum, List.of(new VarArg(accNext), new VarArg(ws))))));
    Expr elem = new CaseE(v(wId), localBinder(lid("b3ie"), LIFTED), alg,
        List.of(new Alt("data", ibox, null, List.of(localBinder(vId, INT)), step)));
    Expr body = new CaseE(v(zs), localBinder(lid("b3ic"), LIFTED), alg,
        List.of(
            new Alt("data", nil, null, List.of(), v(acc)),
            new Alt("data", cons, null,
                List.of(localBinder(wId, LIFTED), localBinder(ws, LIFTED)), elem)));
    return new Bind(localBinder(sum, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(acc, INT), localBinder(zs, LIFTED)), body, INT, false));
  }

  private static Expr csumBody(Ident prod, Ident sum, Ident xs0, LitArg seed, Rep lane) {
    Ident l = lid("b3fl" + prod.name() + sum.name());
    Ident r = lid("b3fr" + prod.name() + sum.name());
    Expr inner = new CaseE(new App(sum, List.of(seed, new VarArg(l))),
        localBinder(r, List.of(lane)), primRep(lane),
        List.of(new Alt("default", null, null, List.of(), v(r))));
    return new CaseE(new App(prod, List.of(new VarArg(xs0))),
        localBinder(l, LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), inner)));
  }

  private static void csumIntRegression() {
    String module = "B3I";
    Map<String, Constructor> ctors = b3ListCtors(module);
    Ident prod = lid("b3iprod");
    Ident sum = lid("b3isum");
    LetE group = new LetE(true, true, List.of(intMapProd(module, prod), intSumCons(module, sum)),
        csumBody(prod, sum, lid("b3ixs0"), new LitArg(intLit("0")), Rep.INT));
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    LetE out = ComprehensionSumLowering.rewriteLet(group, ctors, Set.of());
    ComprehensionSumLowering.Stats stats = ComprehensionSumLowering.drainStats();
    check("b3: INT map pair still fuses", out != group && stats.fusedLoops() == 1,
        "refusal=" + ComprehensionSumLowering.drainRefusal());
  }

  // -------------------------------------------- FLOAT comprehension (B3 lane)

  private static Map<String, Constructor> b3FloatCtors(String module) {
    Ident nil = conIdent("u", module, "B3FNil");
    Ident cons = conIdent("u", module, "B3FCons");
    Ident fbox = conIdent("u", module, "B3FBox");
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(nil.key(), new Constructor(nil, null, 1, 0, List.of(), null));
    out.put(cons.key(),
        new Constructor(cons, null, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    out.put(fbox.key(), new Constructor(fbox, null, 1, 1, List.of(Rep.FLOAT), null));
    return out;
  }

  /** FLOAT map producer: boxes {@code yv + 1.0f} into a strict spine build. */
  private static Bind floatMapProd(String module, Ident prod) {
    Ident xs = lid("b3fxs");
    Ident y = lid("b3fy");
    Ident ys = lid("b3fys");
    Ident yv = lid("b3fyv");
    Ident w = lid("b3fw");
    Ident h = lid("b3fh");
    Ident t = lid("b3ft");
    Ident nil = conIdent("u", module, "B3FNil");
    Ident cons = conIdent("u", module, "B3FCons");
    Ident fbox = conIdent("u", module, "B3FBox");
    AltType alg = new AltType("alg", 0, null, null);
    Expr build = new CaseE(new App(prod, List.of(new VarArg(ys))),
        localBinder(t, LIFTED), alg,
        List.of(new Alt("default", null, null, List.of(),
            new ConE(cons, List.of(new VarArg(h), new VarArg(t)), List.of()))));
    Expr boxLet = new LetE(false, false,
        List.of(new Bind(localBinder(h, LIFTED),
            new ConRhs("none", fbox, List.of(new VarArg(w)), List.of()))),
        build);
    Expr plus = new CaseE(
        new OpE(primop("plusFloat#"),
            List.of(new VarArg(yv), new LitArg(floatLit(1.0f))), FLOAT, null),
        localBinder(w, FLOAT), primRep(Rep.FLOAT),
        List.of(new Alt("default", null, null, List.of(), boxLet)));
    Expr unbox = new CaseE(v(y), localBinder(lid("b3fu"), LIFTED), alg,
        List.of(new Alt("data", fbox, null, List.of(localBinder(yv, FLOAT)), plus)));
    Expr body = new CaseE(v(xs), localBinder(lid("b3fw0"), LIFTED), alg,
        List.of(
            new Alt("data", nil, null, List.of(), new ConE(nil, List.of(), List.of())),
            new Alt("data", cons, null, List.of(localBinder(y, LIFTED), localBinder(ys, LIFTED)),
                unbox)));
    return new Bind(localBinder(prod, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(xs, LIFTED)), body,
            LIFTED, false));
  }

  /** Strict FLOAT {@code foldl' (plusFloat#)} consumer. */
  private static Bind floatSumCons(String module, Ident sum) {
    Ident acc = lid("b3facc");
    Ident zs = lid("b3fzs");
    Ident wId = lid("b3fw2");
    Ident ws = lid("b3fws");
    Ident vId = lid("b3fv");
    Ident accNext = lid("b3faccN");
    Ident nil = conIdent("u", module, "B3FNil");
    Ident cons = conIdent("u", module, "B3FCons");
    Ident fbox = conIdent("u", module, "B3FBox");
    AltType alg = new AltType("alg", 0, null, null);
    Expr step = new CaseE(
        new OpE(primop("plusFloat#"), List.of(new VarArg(acc), new VarArg(vId)), FLOAT, null),
        localBinder(accNext, FLOAT), primRep(Rep.FLOAT),
        List.of(new Alt("default", null, null, List.of(),
            new App(sum, List.of(new VarArg(accNext), new VarArg(ws))))));
    Expr elem = new CaseE(v(wId), localBinder(lid("b3fe"), LIFTED), alg,
        List.of(new Alt("data", fbox, null, List.of(localBinder(vId, FLOAT)), step)));
    Expr body = new CaseE(v(zs), localBinder(lid("b3fc"), LIFTED), alg,
        List.of(
            new Alt("data", nil, null, List.of(), v(acc)),
            new Alt("data", cons, null,
                List.of(localBinder(wId, LIFTED), localBinder(ws, LIFTED)), elem)));
    return new Bind(localBinder(sum, FLOAT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(acc, FLOAT), localBinder(zs, LIFTED)), body, FLOAT, false));
  }

  private static LetE floatPairGroup(String module, Ident prod, Ident sum, Ident xs0) {
    return new LetE(true, true,
        List.of(floatMapProd(module, prod), floatSumCons(module, sum)),
        csumBody(prod, sum, xs0, new LitArg(floatLit(0.0f)), Rep.FLOAT));
  }

  /** Any {@code ConE} under a subtree (fused loops build none). */
  private static boolean treeHasCon(Expr e) {
    if (e instanceof ConE) {
      return true;
    }
    if (e instanceof CaseE c) {
      if (treeHasCon(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (treeHasCon(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && treeHasCon(cl.body())) {
          return true;
        }
      }
      return treeHasCon(l.body());
    }
    if (e instanceof TickE t) {
      return treeHasCon(t.body());
    }
    return false;
  }

  private static void csumFloatFuse() {
    String module = "B3F";
    Map<String, Constructor> ctors = b3FloatCtors(module);
    Ident prod = lid("b3fprod");
    Ident sum = lid("b3fsum");
    LetE group = floatPairGroup(module, prod, sum, lid("b3fxs0"));
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    LetE out = ComprehensionSumLowering.rewriteLet(group, ctors, Set.of());
    ComprehensionSumLowering.Stats stats = ComprehensionSumLowering.drainStats();
    check("b3: FLOAT map pair fuses", out != group && stats.fusedLoops() == 1,
        "refusal=" + ComprehensionSumLowering.drainRefusal());
    if (out == group) {
      return;
    }
    check("b3: fused group has one loop", out.binds().size() == 1,
        "binds=" + out.binds().size());
    Bind fused = out.binds().get(0);
    boolean floatLoop = fused.rhs() instanceof Closure cl
        && cl.typeReps().equals(FLOAT)
        && cl.args().size() == 2
        && cl.args().get(0).reps().equals(FLOAT)
        && cl.args().get(1).reps().equals(LIFTED);
    check("b3: fused loop rides the FLOAT lane", floatLoop,
        fused.rhs() instanceof Closure cl ? String.valueOf(cl.typeReps()) : "not-a-closure");
    Closure fusedCl = (Closure) fused.rhs();
    check("b3: fused step uses plusFloat#",
        primopNames(fusedCl.body()).contains("plusFloat#"),
        String.valueOf(primopNames(fusedCl.body())));
    check("b3: fused loop builds no constructors", !treeHasCon(fusedCl.body()),
        "fused loop materializes");
  }

  // --------------------------------------- negative-power division (B3 lane)

  private static Ident divVar() {
    return lid("b3dx");
  }

  private static OpE divOp(String name, Lit divisor, Rep lane) {
    List<Rep> reps = lane.equals(Rep.FLOAT) ? FLOAT : DOUBLE;
    return new OpE(primop(name), List.of(new VarArg(divVar()), new LitArg(divisor)), reps, null);
  }

  private static void divNegFuse() {
    Optional<OpE> negD = FloatLaneLowering.tryDivPow2(
        divOp("/##", doubleLit(-2.0), Rep.DOUBLE));
    check("b3: /## -2.0 folds", negD.isPresent(), "refused");
    if (negD.isPresent()) {
      check("b3: /## -2.0 becomes *##", negD.get().op().name().equals("*##"),
          negD.get().op().name());
      long recip = Long.parseUnsignedLong(
          ((LitArg) negD.get().args().get(1)).lit().bits(), 16);
      check("b3: /## -2.0 reciprocal is -0.5",
          recip == Double.doubleToRawLongBits(-0.5), Long.toHexString(recip));
    }
    Optional<OpE> negF = FloatLaneLowering.tryDivPow2(
        divOp("divideFloat#", floatLit(-4.0f), Rep.FLOAT));
    check("b3: divideFloat# -4.0f folds", negF.isPresent(), "refused");
    if (negF.isPresent()) {
      check("b3: divideFloat# -4.0f becomes timesFloat#",
          negF.get().op().name().equals("timesFloat#"), negF.get().op().name());
      long recip = Long.parseUnsignedLong(
          ((LitArg) negF.get().args().get(1)).lit().bits(), 16);
      check("b3: divideFloat# -4.0f reciprocal is -0.25f",
          (int) recip == Float.floatToRawIntBits(-0.25f), Long.toHexString(recip));
    }
    check("b3: negative divisors are div-pow2 candidates",
        FloatLaneLowering.isDivPow2Candidate(divOp("/##", doubleLit(-0.5), Rep.DOUBLE))
            && FloatLaneLowering.isDivPow2Candidate(
                divOp("divideFloat#", floatLit(-0.5f), Rep.FLOAT)),
        "candidate gate disagrees");
    // Pre-existing positives are untouched by the sign generalization.
    Optional<OpE> posD = FloatLaneLowering.tryDivPow2(divOp("/##", doubleLit(2.0), Rep.DOUBLE));
    check("b3: /## 2.0 still folds to *## 0.5",
        posD.isPresent() && posD.get().op().name().equals("*##")
            && Long.parseUnsignedLong(
                ((LitArg) posD.get().args().get(1)).lit().bits(), 16)
                == Double.doubleToRawLongBits(0.5),
        posD.isPresent() ? String.valueOf(posD.get().args()) : "refused");
    Optional<OpE> posF = FloatLaneLowering.tryDivPow2(
        divOp("divideFloat#", floatLit(0.5f), Rep.FLOAT));
    check("b3: divideFloat# 0.5f still folds to timesFloat# 2.0f",
        posF.isPresent() && posF.get().op().name().equals("timesFloat#")
            && (int) Long.parseUnsignedLong(
                ((LitArg) posF.get().args().get(1)).lit().bits(), 16)
                == Float.floatToRawIntBits(2.0f),
        posF.isPresent() ? String.valueOf(posF.get().args()) : "refused");
  }

  /**
   * Differential bit-identity: {@code x/P == x*R} for every IEEE edge input
   * and every admitted divisor, checked in plain Java against the exact
   * reciprocal the lowering computed (not a re-derived one).
   */
  private static void divBitIdentity() {
    long[] dEdges = {0x0000000000000000L, 0x8000000000000000L, 0x0000000000000001L,
        0x000FFFFFFFFFFFFFL, 0x0010000000000000L, 0x7FEFFFFFFFFFFFFFL,
        0x7FF0000000000000L, 0xFFF0000000000000L, 0x7FF8000000000000L,
        0x7FF8000000000001L, 0x7FFC000000000001L, 0xFFF8000000000001L,
        0x7FF0000000000001L, 0x3FF0000000000000L, 0xBFF0000000000000L,
        0x4000000000000000L, 0xC00921FB54442D18L, 0x0000000000000002L,
        0x8000000000000001L, 0x7FF7FFFFFFFFFFFFL};
    double[] dPows = {-2.0, -0.5, 0.5, 2.0};
    boolean dIdent = true;
    for (long xb : dEdges) {
      double x = Double.longBitsToDouble(xb);
      for (double p : dPows) {
        OptionalLong r = FloatLaneLowering.reciprocalPow2Double(Double.doubleToRawLongBits(p));
        if (r.isEmpty()) {
          dIdent = false;
          continue;
        }
        double recip = Double.longBitsToDouble(r.getAsLong());
        if (Double.doubleToRawLongBits(x / p) != Double.doubleToRawLongBits(x * recip)) {
          dIdent = false;
        }
      }
    }
    check("b3: double /P equals *R on all edges", dIdent, "mismatch");
    int[] fEdges = {0x00000000, 0x80000000, 0x00000001, 0x007FFFFF, 0x00800000,
        0x7F7FFFFF, 0x7F800000, 0xFF800000, 0x7FC00000, 0x7FC00001, 0xFFC00001,
        0x7F800001, 0x3F800000, 0xBF800000, 0x40000000, 0xC49A4000, 0x00000002,
        0x80000001, 0x7F7FFFFF};
    float[] fPows = {-2.0f, -0.5f, 0.5f, 2.0f};
    boolean fIdent = true;
    for (int xb : fEdges) {
      float x = Float.intBitsToFloat(xb);
      for (float p : fPows) {
        OptionalLong r =
            FloatLaneLowering.reciprocalPow2Float(Float.floatToRawIntBits(p));
        if (r.isEmpty()) {
          fIdent = false;
          continue;
        }
        float recip = Float.intBitsToFloat((int) r.getAsLong());
        if (Float.floatToRawIntBits(x / p) != Float.floatToRawIntBits(x * recip)) {
          fIdent = false;
        }
      }
    }
    check("b3: float /P equals *R on all edges", fIdent, "mismatch");
  }

  // ---------------------------------------------------------- TMC execution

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

  private static void tmcExec() throws Exception {
    StrictAppend sa = strictAppend();
    Bind top = new Bind(topBinder(sa.self(), LIFTED),
        new Closure("reentrant", "none", List.of(), sa.closure().args(), sa.closure().body(),
            LIFTED, false));
    Compiled c = compileDoc(docOf("TmcB3", List.of(top), true, listCtors()));
    TmcLowering.drainStatsFull();
    checkLoader(c, "tmc append module");
    long[] calls = tmcCalls(c.bytes());
    System.out.println("b3: tmc protocol calls=" + calls[0] + " seals=" + calls[1]);
    check("b3: tmc loop protocol emitted", calls[0] >= 1 && calls[1] >= 1,
        "tmc=" + calls[0] + " seals=" + calls[1]);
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
    System.out.println("b3: tmc module inventory:\n" + methodInventory(c.bytes()));
    check("b3: tmc module fits the C2 inline budget", biggest < 325, "max=" + biggest);
  }

  // ------------------------------------------------- FLOAT execution

  /** Float list builder: {@code build n = case n of 0 -> []; _ -> F#(n) : build (n-1)}. */
  private static Bind floatListBuild(String module) {
    Ident build = gid("u", module, "b3fbuild");
    Ident n = lid("b3fn");
    Ident m = lid("b3fm");
    Ident fv = lid("b3ff");
    Ident h = lid("b3fh");
    Ident t = lid("b3ft");
    Ident nil = conIdent("u", module, "B3FNil");
    Ident cons = conIdent("u", module, "B3FCons");
    Ident fbox = conIdent("u", module, "B3FBox");
    AltType alg = new AltType("alg", 0, null, null);
    Expr tail = new CaseE(new App(build, List.of(new VarArg(m))),
        localBinder(t, LIFTED), alg,
        List.of(new Alt("default", null, null, List.of(),
            new ConE(cons, List.of(new VarArg(h), new VarArg(t)), List.of()))));
    Expr box = new LetE(false, false,
        List.of(new Bind(localBinder(h, LIFTED),
            new ConRhs("none", fbox, List.of(new VarArg(fv)), List.of()))),
        tail);
    Expr conv = new CaseE(
        new OpE(primop("int2Float#"), List.of(new VarArg(n)), FLOAT, null),
        localBinder(fv, FLOAT), primRep(Rep.FLOAT),
        List.of(new Alt("default", null, null, List.of(), box)));
    Expr dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(m, INT), primRep(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), conv)));
    Expr body = new CaseE(v(n), localBinder(lid("b3fnw"), INT), primRep(Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new ConE(nil, List.of(), List.of())),
            new Alt("default", null, null, List.of(), dec)));
    return new Bind(topBinder(build, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), body, LIFTED,
            false));
  }

  /** Largest method body of the last compiled INT comprehension module (parity bar). */
  private static long intComprehensionMaxBytes = -1;

  /** INT list builder: {@code build n = case n of 0 -> []; _ -> I#(n) : build (n-1)}. */
  private static Bind intListBuild(String module) {
    Ident build = gid("u", module, "b3ibuild");
    Ident n = lid("b3in");
    Ident m = lid("b3im");
    Ident h = lid("b3ih");
    Ident t = lid("b3it");
    Ident nil = conIdent("u", module, "B3Nil");
    Ident cons = conIdent("u", module, "B3Cons");
    Ident ibox = conIdent("u", module, "B3IBox");
    AltType alg = new AltType("alg", 0, null, null);
    Expr tail = new CaseE(new App(build, List.of(new VarArg(m))),
        localBinder(t, LIFTED), alg,
        List.of(new Alt("default", null, null, List.of(),
            new ConE(cons, List.of(new VarArg(h), new VarArg(t)), List.of()))));
    Expr box = new LetE(false, false,
        List.of(new Bind(localBinder(h, LIFTED),
            new ConRhs("none", ibox, List.of(new VarArg(n)), List.of()))),
        tail);
    Expr dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(m, INT), primRep(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), box)));
    Expr body = new CaseE(v(n), localBinder(lid("b3inw"), INT), primRep(Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new ConE(nil, List.of(), List.of())),
            new Alt("default", null, null, List.of(), dec)));
    return new Bind(topBinder(build, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), body, LIFTED,
            false));
  }

  private static void csumIntExec() throws Exception {
    String module = "B3I";
    Map<String, Constructor> ctors = b3ListCtors(module);
    Ident prod = lid("b3iprodE");
    Ident sum = lid("b3isumE");
    Ident xs0 = lid("b3ixs0E");
    Bind entry = new Bind(topBinder(gid("u", module, "b3isum"), INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(xs0, LIFTED)),
            new LetE(true, true, List.of(intMapProd(module, prod), intSumCons(module, sum)),
                csumBody(prod, sum, xs0, new LitArg(intLit("0")), Rep.INT)),
            INT, false));
    Compiled c = compileDoc(docOf(module, List.of(intListBuild(module), entry), true, ctors));
    checkLoader(c, "int baseline module");
    intComprehensionMaxBytes = maxMethodBytes(c.bytes());
    System.out.println("b3: int module inventory:\n" + methodInventory(c.bytes()));
    long n = 2000L;
    Fiber built = runEntry(c, module, "b3ibuild", 1, List.of("int"), List.of("lifted"),
        new long[] {n}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
    check("b3: int builder produces a list", built.r[0] != null, "null list");
    Fiber f = runEntry(c, module, "b3isum", 1, List.of("lifted"), List.of("int"), new long[0],
        new Object[] {built.r[0]}, Abi.DEFAULT_FUEL, 1 << 20);
    long expect = 0L;
    for (long i = n; i >= 1; i--) {
      expect += i + 1;
    }
    check("b3: fused INT sum is exact", f.w[0] == expect,
        "w0=" + f.w[0] + " expect=" + expect);
  }

  private static void csumFloatExec() throws Exception {
    String module = "B3F";
    Map<String, Constructor> ctors = b3FloatCtors(module);
    Ident prod = lid("b3fprodE");
    Ident sum = lid("b3fsumE");
    Ident xs0 = lid("b3fxs0E");
    Bind entry = new Bind(topBinder(gid("u", module, "b3fsum"), FLOAT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(xs0, LIFTED)),
            floatPairGroup(module, prod, sum, xs0), FLOAT, false));
    Compiled c = compileDoc(docOf(module, List.of(floatListBuild(module), entry), true, ctors));
    ComprehensionSumLowering.drainStats();
    checkLoader(c, "float fusion module");
    long biggest = maxMethodBytes(c.bytes());
    System.out.println("b3: float module inventory:\n" + methodInventory(c.bytes()));
    // The FLOAT lane must not cost more code than the established INT lane:
    // same loop shape, same block structure, only the lane immediates ride
    // native float slots. A small constant slack covers the wider lane
    // descriptors, never a new block or spill.
    check("b3: FLOAT worker within INT code-size parity",
        intComprehensionMaxBytes >= 0 && biggest <= intComprehensionMaxBytes + 16,
        "float max=" + biggest + " int max=" + intComprehensionMaxBytes);
    long n = 2000L;
    Fiber built = runEntry(c, module, "b3fbuild", 1, List.of("int"), List.of("lifted"),
        new long[] {n}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
    check("b3: float builder produces a list", built.r[0] != null, "null list");
    Fiber f = runEntry(c, module, "b3fsum", 1, List.of("lifted"), List.of("float"),
        new long[0], new Object[] {built.r[0]}, Abi.DEFAULT_FUEL, 1 << 20);
    float expect = 0.0f;
    for (long i = n; i >= 1; i--) {
      expect += (float) i + 1.0f;
    }
    check("b3: fused FLOAT sum is bit-exact",
        (int) f.w[0] == Float.floatToRawIntBits(expect),
        "w0=" + Long.toHexString(f.w[0]) + " expect="
            + Integer.toHexString(Float.floatToRawIntBits(expect)));
  }

  // ------------------------------------------------- region fold execution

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
    long biggest = maxMethodBytes(c.bytes());
    System.out.println("b3: region module inventory:\n" + methodInventory(c.bytes()));
    check("b3: region module fits the C2 inline budget", biggest < 325, "max=" + biggest);
    Fiber f = runEntry(c, module, "b3fold3", 6,
        List.of("int", "int", "int", "int", "int", "int"), List.of("int"),
        new long[] {1, 2, 3, 4, 5, 6}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
    check("b3: folded triple sum is exact", f.w[0] == 21L, "w0=" + f.w[0]);
  }

  // ------------------------------------------------------------- negatives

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
    // Region: escaping call-argument use and the kill switch.
    String rModule = "B3R";
    Map<String, Constructor> rCtors = pairCtors(rModule);
    Ident rPair = conIdent("u", rModule, "B3Pair");
    Ident ex = lid("b3ex");
    Ident ef = lid("b3ef");
    Bind esc = new Bind(localBinder(ex, LIFTED),
        new ConRhs("none", rPair,
            List.of(new VarArg(lid("b3ea")), new VarArg(lid("b3eb"))), List.of()));
    Expr escBody = new App(ef, List.of(new VarArg(ex)));
    RegionEscapeLowering.Decision dEsc =
        RegionEscapeLowering.classifyLetCon(esc, List.of(), escBody, rCtors);
    check("b3: call-argument use is ESCAPING",
        dEsc.outcome() == RegionEscapeLowering.Outcome.ESCAPING, String.valueOf(dEsc));
    String saved = System.getProperty("ghcjvm.regionEscape");
    System.setProperty("ghcjvm.regionEscape", "false");
    try {
      LetE three = threePairGroup(rModule);
      check("b3: region kill-switch returns input unchanged",
          RegionEscapeLowering.rewriteLet(three, rCtors, Set.of()) == three, "rewrote");
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.regionEscape");
      } else {
        System.setProperty("ghcjvm.regionEscape", saved);
      }
    }
    // Comprehension: escaping group, nonzero seed, and unknown constructor.
    String iModule = "B3I";
    Map<String, Constructor> iCtors = b3ListCtors(iModule);
    Ident iprod = lid("b3ineg");
    Ident isum = lid("b3jneg");
    LetE escaping = new LetE(false, true,
        List.of(intMapProd(iModule, iprod), intSumCons(iModule, isum)),
        csumBody(iprod, isum, lid("b3ixsN"), new LitArg(intLit("0")), Rep.INT));
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    check("b3: escaping comprehension refuses",
        ComprehensionSumLowering.rewriteLet(escaping, iCtors, Set.of()) == escaping,
        "refusal=" + ComprehensionSumLowering.drainRefusal());
    LetE badSeed = new LetE(true, true,
        List.of(intMapProd(iModule, iprod), intSumCons(iModule, isum)),
        csumBody(iprod, isum, lid("b3ixsS"), new LitArg(intLit("1")), Rep.INT));
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    check("b3: nonzero seed refuses",
        ComprehensionSumLowering.rewriteLet(badSeed, iCtors, Set.of()) == badSeed,
        "refusal=" + ComprehensionSumLowering.drainRefusal());
    Map<String, Constructor> noCons = new LinkedHashMap<>(iCtors);
    noCons.remove(conIdent("u", iModule, "B3Cons").key());
    LetE noConGroup = new LetE(true, true,
        List.of(intMapProd(iModule, iprod), intSumCons(iModule, isum)),
        csumBody(iprod, isum, lid("b3ixsC"), new LitArg(intLit("0")), Rep.INT));
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    check("b3: unknown constructor refuses",
        ComprehensionSumLowering.rewriteLet(noConGroup, noCons, Set.of()) == noConGroup,
        "refusal=" + ComprehensionSumLowering.drainRefusal());
    // Division: non-powers and degenerate divisors refuse on both lanes.
    Lit nanD = new Lit("double", null, null, "7ff8000000000000", null, null, null, null);
    Lit infD = new Lit("double", null, null, "7ff0000000000000", null, null, null, null);
    Lit subD = new Lit("double", null, null, "0000000000000001", null, null, null, null);
    check("b3: /## 3.0 refuses", FloatLaneLowering.tryDivPow2(
        divOp("/##", doubleLit(3.0), Rep.DOUBLE)).isEmpty(), "folded");
    check("b3: /## -3.0 refuses", FloatLaneLowering.tryDivPow2(
        divOp("/##", doubleLit(-3.0), Rep.DOUBLE)).isEmpty(), "folded");
    check("b3: /## NaN refuses", FloatLaneLowering.tryDivPow2(
        divOp("/##", nanD, Rep.DOUBLE)).isEmpty(), "folded");
    check("b3: /## zeros refuse",
        FloatLaneLowering.tryDivPow2(divOp("/##", doubleLit(0.0), Rep.DOUBLE)).isEmpty()
            && FloatLaneLowering.tryDivPow2(
                divOp("/##", doubleLit(-0.0), Rep.DOUBLE)).isEmpty(),
        "folded");
    check("b3: /## inf and subnormal refuse",
        FloatLaneLowering.tryDivPow2(divOp("/##", infD, Rep.DOUBLE)).isEmpty()
            && FloatLaneLowering.tryDivPow2(divOp("/##", subD, Rep.DOUBLE)).isEmpty(),
        "folded");
    OpE plusOp = new OpE(primop("+#"),
        List.of(new VarArg(divVar()), new LitArg(intLit("1"))), INT, null);
    check("b3: non-division never folds", FloatLaneLowering.tryDivPow2(plusOp).isEmpty(),
        "folded");
    check("b3: 3.0 is not a div-pow2 candidate",
        !FloatLaneLowering.isDivPow2Candidate(divOp("/##", doubleLit(3.0), Rep.DOUBLE)),
        "candidate");
    Lit nanF = new Lit("float", null, null, "7fc00000", null, null, null, null);
    Lit subF = new Lit("float", null, null, "00000001", null, null, null, null);
    check("b3: float non-powers refuse",
        FloatLaneLowering.tryDivPow2(divOp("divideFloat#", floatLit(3.0f), Rep.FLOAT)).isEmpty()
            && FloatLaneLowering.tryDivPow2(
                divOp("divideFloat#", floatLit(-3.0f), Rep.FLOAT)).isEmpty()
            && FloatLaneLowering.tryDivPow2(
                divOp("divideFloat#", nanF, Rep.FLOAT)).isEmpty(),
        "folded");
    check("b3: float zeros and subnormal refuse",
        FloatLaneLowering.tryDivPow2(
            divOp("divideFloat#", floatLit(0.0f), Rep.FLOAT)).isEmpty()
            && FloatLaneLowering.tryDivPow2(
                divOp("divideFloat#", floatLit(-0.0f), Rep.FLOAT)).isEmpty()
            && FloatLaneLowering.tryDivPow2(
                divOp("divideFloat#", subF, Rep.FLOAT)).isEmpty(),
        "folded");
  }
}
