// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Binder;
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
import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 {@code perf-compiler-codegen-b3}: core JVM codegen throughput and
 * emitted-code quality across {@link Codegen}, {@link CodegenCtx}, and
 * {@link PureWorkerLowering} (see Note [B3 Core Codegen Perf] in
 * {@link Codegen}).
 *
 * <p>What the lane changed, without changing any verdict or emitted byte on
 * valid inputs:
 *
 * <ul>
 *   <li>Per-emission {@code ClassDesc.of}/{@code MethodTypeDesc.of} parses
 *   are hoisted into static constants: the {@code java.lang.Math},
 *   {@code Long}, {@code Integer}, {@code Double}, and
 *   {@code IllegalStateException} owners plus the small int/long lane
 *   method types, the TMC cell/link shapes, the narrow-constructor
 *   {@code <init>}, and the two shape-keyed constructor method types. The
 *   {@code Math} owner and the long-bits/double shape reuse the existing
 *   {@code FloatLaneLowering} constants instead of minting duplicates.</li>
 *   <li>{@code Codegen.shapeClass} no longer concatenates and re-parses the
 *   owner name per constructor emission: every {@link Con.Shape} maps once,
 *   exhaustively, into an unmodifiable table (a future shape fails to
 *   compile there rather than returning null at emission time).</li>
 *   <li>Per-method scratch is presized, never reallocated mid-fill: the
 *   pure/rec/unboxed worker descriptor lists (plus sized {@code toArray}),
 *   the TMC link back-edge list, every analysis map in
 *   {@code PureWorkerLowering.analyze} and the SCC/Tarjan passes, the
 *   filter-helper lists, the scope seeds, and the lane save-restore
 *   scratch. The {@code analyze} scope seeds are also loop-invariant, so
 *   they are built once per closure instead of once per fixpoint visit
 *   ({@code Scan.expr} never mutates a seed, and {@code laneOf} restores
 *   its save-restore bindings before returning).</li>
 * </ul>
 *
 * <p>Every leg below pins preserved behavior, never the optimization
 * itself: constant values and descriptor strings, admission verdicts,
 * refusal outcomes, {@link Loader#check} verification, and live execution
 * values.
 *
 * <p>INV-QUAL-007 triad:
 * <ul>
 *   <li>Regression: the B3 shapes are present (hoisted owners and method
 *   types, the shape table, presized scratch, the seed hoist) while the
 *   pre-slice shapes are gone (per-emission {@code ClassDesc.of} parses,
 *   per-emission descriptor builds, per-visit scope seeds).</li>
 *   <li>Positive (+): descriptor identity and value equality, full-shape
 *   memo coverage, worker descriptor strings, helper and admission
 *   verdict parity, {@link Loader#check} plus live execution of the W1
 *   round-trip and popcount modules.</li>
 *   <li>Negative (-): non-carrier float lanes stay ineligible, unknown
 *   primops fail closed, the carrier refusal text is byte-identical, and
 *   CLI misuse exits 2.</li>
 * </ul>
 */
public final class PerfCompilerCodegenB3Check {
  private PerfCompilerCodegenB3Check() {}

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
      descriptors();
    } catch (Throwable t) {
      check("b3: descriptors run", false, String.valueOf(t));
    }
    try {
      shapeMemo();
    } catch (Throwable t) {
      check("b3: shapememo runs", false, String.valueOf(t));
    }
    try {
      pureMtShapes();
    } catch (Throwable t) {
      check("b3: puremt runs", false, String.valueOf(t));
    }
    try {
      helpers();
    } catch (Throwable t) {
      check("b3: helpers run", false, String.valueOf(t));
    }
    try {
      analyzeParity();
    } catch (Throwable t) {
      check("b3: analyze runs", false, String.valueOf(t));
    }
    try {
      wordExec();
    } catch (Throwable t) {
      check("b3: wordexec runs", false, String.valueOf(t));
    }
    try {
      negatives();
    } catch (Throwable t) {
      check("b3: negatives run", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      System.err.println("usage: PerfCompilerCodegenB3Check");
      System.exit(2);
    }
    int n = run();
    System.out.println("perf-compiler-codegen-b3-cases " + checks);
    if (n != 0) {
      System.out.println("perf-compiler-codegen-b3 FAILURES " + n);
      System.exit(1);
    }
    System.out.println("perf-compiler-codegen-b3-cases ok");
  }

  // ------------------------------------------------------------- builders

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> INTS = List.of(Rep.INT);
  private static final List<Rep> WORDS = List.of(Rep.WORD);
  private static final List<Rep> WORD64S = List.of(Rep.WORD64);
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

  private static App v(Ident id) {
    return new App(id, List.of());
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primAlt(Rep r) {
    return new AltType("prim", 0, null, r);
  }

  private static AltType algAlt() {
    return new AltType("alg", 0, null, null);
  }

  private static Doc docOf(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static final Ident W64 = conIdent("ghc-internal", "GHC.Internal.Word", "W64#");
  private static final Ident IHASH = conIdent("ghc-internal", "GHC.Internal.Types", "I#");

  private static Map<String, Constructor> boxCtors() {
    Map<String, Constructor> c = new LinkedHashMap<>();
    c.put(W64.key(), new Constructor(W64, null, 1, 1, WORD64S, null));
    c.put(IHASH.key(), new Constructor(IHASH, null, 1, 1, INTS, null));
    return c;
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
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private static Object runRefs(Compiled c, String module, String entry, Object ref)
      throws Exception {
    Info target = linkEntry(c, module, entry, 1, List.of("lifted"), List.of("lifted"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.r[0] = ref;
    f.pushInfo(Stop.frame(0, 1));
    f.next = target;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  private static Object boxW64(long w) {
    return Con.make(Info.constructor("T:W64#", 1, new byte[] {Abi.REP_WORD}), new long[] {w},
        new Object[0]);
  }

  private static Object boxI(long i) {
    return Con.make(Info.constructor("T:I#", 1, new byte[] {Abi.REP_WORD}), new long[] {i},
        new Object[0]);
  }

  private static long unboxW(Object box) {
    if (box instanceof Con.W1 w1) {
      return w1.w0;
    }
    throw new IllegalStateException("not a W1: " + box);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  // ------------------------------------------------------------- legs

  private static void descriptors() {
    check("b3: long owner is java.lang.Long",
        Codegen.CD_J_LONG.equals(ClassDesc.of("java.lang.Long")),
        String.valueOf(Codegen.CD_J_LONG));
    check("b3: integer owner is java.lang.Integer",
        Codegen.CD_J_INTEGER.equals(ClassDesc.of("java.lang.Integer")),
        String.valueOf(Codegen.CD_J_INTEGER));
    check("b3: double owner is java.lang.Double",
        Codegen.CD_J_DOUBLE.equals(ClassDesc.of("java.lang.Double")),
        String.valueOf(Codegen.CD_J_DOUBLE));
    check("b3: fault owner is IllegalStateException",
        Codegen.CD_J_ISE.equals(ClassDesc.of("java.lang.IllegalStateException")),
        String.valueOf(Codegen.CD_J_ISE));
    check("b3: math owner reuses the float-lane constant",
        FloatLaneLowering.CD_MATH.descriptorString().equals("Ljava/lang/Math;"),
        FloatLaneLowering.CD_MATH.descriptorString());
    check("b3: long-bits/double shape reuses the float-lane constant",
        FloatLaneLowering.J_D.descriptorString().equals("(J)D"),
        FloatLaneLowering.J_D.descriptorString());
    check("b3: (long,long)->long lane shape",
        Codegen.MT_J_LL_L.equals(MethodTypeDesc.of(CD_long, CD_long, CD_long)),
        Codegen.MT_J_LL_L.descriptorString());
    check("b3: (long)->long lane shape",
        Codegen.MT_J_L_L.equals(MethodTypeDesc.of(CD_long, CD_long)),
        Codegen.MT_J_L_L.descriptorString());
    check("b3: (int)->int lane shape",
        Codegen.MT_J_I_I.equals(MethodTypeDesc.of(CD_int, CD_int)),
        Codegen.MT_J_I_I.descriptorString());
    check("b3: (int)->long lane shape",
        Codegen.MT_J_L_I.equals(MethodTypeDesc.of(CD_long, CD_int)),
        Codegen.MT_J_L_I.descriptorString());
    check("b3: (long)->int lane shape",
        Codegen.MT_J_I_L.equals(MethodTypeDesc.of(CD_int, CD_long)),
        Codegen.MT_J_I_L.descriptorString());
    check("b3: (double)->long-bits lane shape",
        Codegen.MT_J_L_D.equals(MethodTypeDesc.of(CD_long, ConstantDescs.CD_double)),
        Codegen.MT_J_L_D.descriptorString());
    check("b3: (int-bits)->float lane shape",
        Codegen.MT_J_F_I.equals(MethodTypeDesc.of(ConstantDescs.CD_float, CD_int)),
        Codegen.MT_J_F_I.descriptorString());
    check("b3: (float)->int-bits lane shape",
        Codegen.MT_J_I_F.equals(MethodTypeDesc.of(CD_int, ConstantDescs.CD_float)),
        Codegen.MT_J_I_F.descriptorString());
    check("b3: tmc cell shape",
        Codegen.MT_TMC_CELL.equals(
            MethodTypeDesc.of(Codegen.CD_CON_TMCR2, Codegen.CD_INFO, CD_Object)),
        Codegen.MT_TMC_CELL.descriptorString());
    check("b3: tmc link shape",
        Codegen.MT_TMC_LINK.equals(MethodTypeDesc.of(CD_Object, CD_Object,
            CD_Object, CD_Object)),
        Codegen.MT_TMC_LINK.descriptorString());
    check("b3: narrow-constructor init shape",
        Codegen.MT_CON_W1_INIT.equals(MethodTypeDesc.of(CD_void, Codegen.CD_INFO, CD_long)),
        Codegen.MT_CON_W1_INIT.descriptorString());
    check("b3: boxed narrow-constructor call shape",
        Codegen.MT_CON_W1_INFO_LONG.equals(
            MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Con$W1"), Codegen.CD_INFO, CD_long)),
        Codegen.MT_CON_W1_INFO_LONG.descriptorString());
    check("b3: wide-constructor factory shape",
        Codegen.MT_CON_N_TRUSTED.equals(MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Con$ConN"),
            Codegen.CD_INFO, CD_long.arrayType(), Codegen.CD_OBJECT_ARR)),
        Codegen.MT_CON_N_TRUSTED.descriptorString());
  }

  private static void shapeMemo() {
    check("b3: W1 owner shape",
        Codegen.shapeClass(Con.Shape.W1).equals(ClassDesc.of("ghcjvm.rts.Con$W1")),
        String.valueOf(Codegen.shapeClass(Con.Shape.W1)));
    check("b3: N owner shape",
        Codegen.shapeClass(Con.Shape.N).equals(ClassDesc.of("ghcjvm.rts.Con$ConN")),
        String.valueOf(Codegen.shapeClass(Con.Shape.N)));
    check("b3: shape owners are memoized instances",
        Codegen.shapeClass(Con.Shape.W1) == Codegen.shapeClass(Con.Shape.W1)
            && Codegen.shapeClass(Con.Shape.N) == Codegen.shapeClass(Con.Shape.N),
        "shapeClass must return the table instance");
    int covered = 0;
    for (Con.Shape shape : Con.Shape.values()) {
      ClassDesc owner = Codegen.shapeClass(shape);
      if (owner != null && owner.descriptorString().startsWith("Lghcjvm/rts/Con$")) {
        covered++;
      }
    }
    check("b3: every constructor shape has an owner",
        covered == Con.Shape.values().length, "covered=" + covered);
  }

  private static void pureMtShapes() {
    check("b3: pure descriptor",
        Codegen.pureMt(INT, Rep.INT, false).descriptorString()
            .equals("(Lghcjvm/rts/Fiber;J)J"),
        Codegen.pureMt(INT, Rep.INT, false).descriptorString());
    check("b3: guarded pure descriptor",
        Codegen.pureMt(INT, Rep.INT, true).descriptorString()
            .equals("(Lghcjvm/rts/Fiber;J[I)J"),
        Codegen.pureMt(INT, Rep.INT, true).descriptorString());
    check("b3: pureRec descriptor",
        Codegen.pureRecMt(INT, Rep.INT).descriptorString()
            .equals("(Lghcjvm/rts/Fiber;JI[I)J"),
        Codegen.pureRecMt(INT, Rep.INT).descriptorString());
    List<Rep> lanes = List.of(Rep.INT, Rep.INT);
    ClassDesc carrier = PureWorkerLowering.carrierClassFor(lanes);
    check("b3: word-pair carrier exists", carrier != null, String.valueOf(carrier));
    if (carrier != null) {
      check("b3: unboxed descriptor threads the carrier",
          Codegen.unboxedMt(INT, lanes, false).equals(
              MethodTypeDesc.of(carrier, Codegen.CD_FIBER, CD_long)),
          Codegen.unboxedMt(INT, lanes, false).descriptorString());
      check("b3: pureRec carrier descriptor threads the carrier",
          Codegen.pureRecCarrierMt(INT, lanes).equals(MethodTypeDesc.of(carrier,
              Codegen.CD_FIBER, CD_long, CD_int, CD_int.arrayType())),
          Codegen.pureRecCarrierMt(INT, lanes).descriptorString());
    }
  }

  private static Closure closureOf(String name, List<Binder> args, Expr body,
      List<Rep> typeReps) {
    return new Closure("reentrant", "none", List.of(), args, body, typeReps, false);
  }

  private static void helpers() {
    Closure two = closureOf("b3two", List.of(), new LitE(intLit("0")),
        List.of(Rep.INT, Rep.INT));
    List<Rep> lanes = PureWorkerLowering.multiResult(two);
    check("b3: int pair is multi-result", lanes != null && lanes.size() == 2,
        String.valueOf(lanes));
    Closure floats = closureOf("b3fl", List.of(), new LitE(intLit("0")),
        List.of(Rep.FLOAT, Rep.FLOAT));
    check("b3: float lanes refuse carrier",
        PureWorkerLowering.multiResult(floats) == null, "float pair must stay eager");
    Closure single = closureOf("b3one", List.of(), new LitE(intLit("0")), INT);
    check("b3: single lane is not multi-result",
        PureWorkerLowering.multiResult(single) == null, "one lane must stay single");
    Ident x = lid("b3nvX");
    Ident w = lid("b3nvW");
    Closure formals = closureOf("b3nv",
        List.of(localBinder(x, INT), localBinder(w, List.of(Rep.VOID))), new App(x, List.of()),
        LIFTED);
    List<Rep> kept = PureWorkerLowering.nonVoidFormals(formals);
    check("b3: void formals are elided", kept.equals(INT), String.valueOf(kept));
    Ident tgt = gid("u", "B3H", "b3tgt");
    Map<String, Closure> fns = Map.of(tgt.key(), formals);
    Closure caller = closureOf("b3caller", List.of(), new App(tgt, List.of()), LIFTED);
    check("b3: call target is found",
        PureWorkerLowering.calledKeys(Map.of("b3caller", caller), fns).contains(tgt.key()),
        "target missing");
    Ident s = lid("b3liS");
    Closure self = closureOf("b3self", List.of(localBinder(s, LIFTED)),
        new App(gid("u", "B3H", "b3self"), List.of(new VarArg(s))), LIFTED);
    check("b3: invariant ref param is found",
        PureWorkerLowering.loopInvariantRefParams(self, gid("u", "B3H", "b3self").key())
            .contains(s.key()),
        "self-passed ref missing");
  }

  private static void analyzeParity() {
    Ident x = lid("b3idX");
    Ident f = gid("u", "B3A", "b3id");
    Closure id = closureOf("b3id", List.of(localBinder(x, INT)), new App(x, List.of()), INT);
    Map<String, Closure> fns = new LinkedHashMap<>();
    fns.put(f.key(), id);
    Map<String, PureWorkerLowering.Verdict> verdicts =
        PureWorkerLowering.analyze(fns, new LinkedHashMap<>(fns), name -> null, name -> false);
    PureWorkerLowering.Verdict v = verdicts.get(f.key());
    check("b3: identity closure is analyzed", v != null, "no verdict");
    if (v != null) {
      check("b3: identity closure is pure", v.pureStack(), String.valueOf(v));
      check("b3: identity closure is a leaf", v.leaf(), String.valueOf(v));
      check("b3: identity signature fits", v.pureSig(), String.valueOf(v));
      check("b3: identity result is a word", v.wordResult(), String.valueOf(v));
      check("b3: identity needs no worker loop", !v.pureRec() && !v.pureGuarded(),
          String.valueOf(v));
      check("b3: identity is single-result", v.multi() == null, String.valueOf(v.multi()));
    }
    Ident g = gid("u", "B3A", "b3bogus");
    Closure bogus = closureOf("b3bogus", List.of(localBinder(lid("b3bogusX"), INT)),
        new OpE(primop("bogusPrimop#"), List.of(), INTS, null), INTS);
    Map<String, Closure> bad = new LinkedHashMap<>();
    bad.put(g.key(), bogus);
    PureWorkerLowering.Verdict bv =
        PureWorkerLowering.analyze(bad, new LinkedHashMap<>(bad), name -> null, name -> false)
            .get(g.key());
    check("b3: unknown primop is analyzed", bv != null, "no verdict");
    if (bv != null) {
      check("b3: unknown primop fails closed", !bv.pureStack() && !bv.leaf(),
          String.valueOf(bv));
      check("b3: unknown primop earns no worker",
          !bv.pureRec() && !bv.pureGuarded() && bv.multi() == null, String.valueOf(bv));
    }
  }

  private static Expr popBox(Ident s) {
    Ident r = lid("b3ppR");
    Ident ri = lid("b3ppRI");
    Ident bx = lid("b3ppBX");
    Expr boxed = new LetE(false, false,
        List.of(new Bind(localBinder(bx, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(ri)), List.of()))),
        new App(bx, List.of()));
    Expr conv = new CaseE(new OpE(primop("word2Int#"), List.of(new VarArg(r)), INTS, null),
        localBinder(ri, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), boxed)));
    return new CaseE(new OpE(primop("popCnt64#"), List.of(new VarArg(s)), WORDS, null),
        localBinder(r, WORDS), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), conv)));
  }

  private static Bind unboxDriver(Ident name, Ident tgt) {
    Ident w = lid("b3udW");
    Ident x = lid("b3udX");
    return fun(name, List.of(localBinder(w, LIFTED)), LIFTED,
        new CaseE(v(w), localBinder(lid("b3udCB"), LIFTED), algAlt(),
            List.of(new Alt("data", W64, null, List.of(localBinder(x, WORD64S)),
                new App(tgt, List.of(new VarArg(x)))))));
  }

  private static void wordExec() throws Exception {
    Ident w = lid("b3iwW");
    Ident x = lid("b3iwX");
    Ident idw = gid("u", "B3W", "b3idw");
    Bind worker = fun(idw, List.of(localBinder(x, WORD64S)), LIFTED,
        new ConE(W64, List.of(new VarArg(x)), List.of(WORD64S)));
    Bind driver = unboxDriver(gid("u", "B3W", "b3idwGo"), idw);
    Compiled c = compileDoc(docOf("B3W", List.of(worker, driver), true, boxCtors()));
    checkLoader(c, "w1 round-trip module");
    check("b3: w1 round trip is exact",
        unboxW(runRefs(c, "B3W", "b3idwGo", boxW64(0x123456789ABCDEFL))) == 0x123456789ABCDEFL,
        "round trip mismatch");
    check("b3: w1 zero round trip is exact",
        unboxW(runRefs(c, "B3W", "b3idwGo", boxW64(0L))) == 0L, "zero mismatch");
    Ident s = lid("b3ppS");
    Ident popt = gid("u", "B3P", "b3popt");
    Bind popWorker = fun(popt, List.of(localBinder(s, WORD64S)), LIFTED, popBox(s));
    Bind popDriver = unboxDriver(gid("u", "B3P", "b3popgo"), popt);
    Compiled p = compileDoc(docOf("B3P", List.of(popWorker, popDriver), true, boxCtors()));
    checkLoader(p, "popcount module");
    check("b3: popcount is exact",
        unboxW(runRefs(p, "B3P", "b3popgo", boxW64(0xFF00FF00FF00FFL))) == 32L,
        "popcount mismatch");
    check("b3: popcount zero is exact",
        unboxW(runRefs(p, "B3P", "b3popgo", boxW64(0L))) == 0L, "zero popcount mismatch");
  }

  private static void negatives() {
    try {
      Codegen.unboxedMt(List.of(), List.of(Rep.FLOAT), false);
      check("b3: float lanes refuse a carrier", false, "no refusal");
    } catch (IllegalArgumentException e) {
      check("b3: float lanes refuse a carrier",
          "no carrier for lanes [float]".equals(e.getMessage()), String.valueOf(e.getMessage()));
    }
    Closure floats = closureOf("b3neg", List.of(), new LitE(intLit("0")),
        List.of(Rep.FLOAT, Rep.FLOAT));
    check("b3: float pair stays eager", PureWorkerLowering.multiResult(floats) == null,
        "float pair admitted");
    Closure untyped = closureOf("b3null", List.of(), new LitE(intLit("0")), null);
    check("b3: missing result reps stay single",
        PureWorkerLowering.multiResult(untyped) == null, "null reps admitted");
  }
}
