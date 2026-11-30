// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HeapClosureOps;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.math.BigInteger;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 6-1 checks for the lifted {@code Integer}/{@code Natural}/Show fast
 * paths ({@code WT-W6-INTEGER-SHOW-INTRINSICS}).
 *
 * <p>Every intrinsified worker below was verified against the pinned frontend
 * JSTG ({@code .build/boot-archive/docs/GHC.Internal.Bignum.Integer.jstg.json},
 * {@code ...Natural...}, {@code ...BigNat...}, {@code GHC.Internal.Show...}):
 * exact JSTG function name (no {@code #} stripping outside the pre-existing
 * {@code BigNat} table), exact lifted argument lanes, exact result lanes, and
 * edge-case semantics from the opcode bodies.
 *
 * <p>RTS method naming: a trailing JSTG {@code #} is dropped where valid Java
 * allows it (so {@code integerEq#} is served by {@code BigNatOps.integerEq});
 * the six boxed-{@code Bool} workers that collide with their primop keep the
 * exact JSTG name with a {@code Boxed} suffix (so {@code integerEq} is served
 * by {@code BigNatOps.integerEqBoxed}).
 */
public final class Wave6IntegerShowIntrinsicCheck {
  private Wave6IntegerShowIntrinsicCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    checks = 0;
    emissionShapes();
    methodResolution();
    fastPathFiresThroughRealEntryBlock();
    fastPathEndToEnd();
    pinnedJstgCoverage();
    realDocsCompile();
    negativeSignatureRejection();
    negativeMissingConstructors();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("Wave6IntegerShowIntrinsicCheck: " + checks + " checks passed");
  }

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      System.out.println("FAIL " + name + ": " + detail);
      FAILURES.add(name);
    } else {
      checks++;
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  // ---------------------------------------------------------------- harness

  private static final String UNIT = "ghc-internal";
  private static final String INT_MOD = "GHC.Internal.Bignum.Integer";
  private static final String NAT_MOD = "GHC.Internal.Bignum.Natural";
  private static final String SHOW_MOD = "GHC.Internal.Show";
  private static final String BIGNAT_MOD = "GHC.Internal.Bignum.BigNat";
  private static final String TYPES_MOD = "GHC.Internal.Types";

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "binding", UNIT, null, "v", name, null, 0);
  }

  private static Ident conIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "constructor", UNIT, module, "d", name, null, -1);
  }

  private static String conKey(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", UNIT);
    return Json.render(m);
  }

  private static Constructor conDesc(String module, String name, int tag, List<Rep> fields) {
    return new Constructor(conIdent(module, name), null, tag, fields.size(), fields, null);
  }

  private static Map<String, Constructor> intCons() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(conKey(INT_MOD, "IS"), conDesc(INT_MOD, "IS", 1, List.of(Rep.INT)));
    out.put(conKey(INT_MOD, "IP"), conDesc(INT_MOD, "IP", 2, List.of(Rep.UNLIFTED)));
    out.put(conKey(INT_MOD, "IN"), conDesc(INT_MOD, "IN", 3, List.of(Rep.UNLIFTED)));
    return out;
  }

  private static Map<String, Constructor> natCons() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(conKey(NAT_MOD, "NS"), conDesc(NAT_MOD, "NS", 1, List.of(Rep.WORD)));
    out.put(conKey(NAT_MOD, "NB"), conDesc(NAT_MOD, "NB", 2, List.of(Rep.UNLIFTED)));
    return out;
  }

  private static Map<String, Constructor> showCons() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(conKey(TYPES_MOD, ":"),
        conDesc(TYPES_MOD, ":", 2, List.of(Rep.LIFTED, Rep.LIFTED)));
    out.put(conKey(TYPES_MOD, "C#"), conDesc(TYPES_MOD, "C#", 1, List.of(Rep.WORD)));
    return out;
  }

  private static Map<String, Constructor> boolCons() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(conKey(TYPES_MOD, "False"), conDesc(TYPES_MOD, "False", 1, List.of()));
    out.put(conKey(TYPES_MOD, "True"), conDesc(TYPES_MOD, "True", 2, List.of()));
    return out;
  }

  private static Map<String, Constructor> ordCons() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(conKey(TYPES_MOD, "LT"), conDesc(TYPES_MOD, "LT", 1, List.of()));
    out.put(conKey(TYPES_MOD, "EQ"), conDesc(TYPES_MOD, "EQ", 2, List.of()));
    out.put(conKey(TYPES_MOD, "GT"), conDesc(TYPES_MOD, "GT", 3, List.of()));
    return out;
  }

  private static Map<String, Constructor> tupleCons() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Ident id = conIdent(TYPES_MOD, "(#,#)");
    out.put(id.key(),
        new Constructor(id, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), "tuple"));
    return out;
  }

  private static Map<String, Constructor> union(
      Map<String, Constructor> a, Map<String, Constructor> b) {
    Map<String, Constructor> out = new LinkedHashMap<>(a);
    out.putAll(b);
    return out;
  }

  // Test-local synthetic Infos (no HeapInfo: the standalone no-charge path).
  private static final Info T_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info T_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info T_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  private static final Info T_NS = Info.constructor("NS", 1, new byte[] {Abi.REP_WORD});
  private static final Info T_NB = Info.constructor("NB", 2, new byte[] {Abi.REP_REF});

  private static ByteArray bn(BigInteger v) {
    return BigNatOps.fromBigInteger(v);
  }

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(T_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(T_IP, bn(v));
    }
    return new Con.R1(T_IN, bn(v.negate()));
  }

  private static Object conNatural(BigInteger v) {
    if (v.bitLength() <= 64) {
      return new Con.W1(T_NS, v.longValue());
    }
    return new Con.R1(T_NB, bn(v));
  }

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "w61-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("Wave6IntegerShowIntrinsicCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("Wave6IntegerShowIntrinsicCheck: thunk info read");
    }
  }

  private static Thunk unevaluatedThunk() {
    return new Thunk(new NeverRun().entry());
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Verdict> order) {}

  private record Linked(Linker linker, Info entry) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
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

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  /** Counts any BigNatOps fast-path emission in a class. */
  private static long countAnyBigNatInvoke(ClassModel cm) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKESTATIC
            && inv.owner().asInternalName().equals("ghcjvm/rts/BigNatOps")) {
          n++;
        }
      }
    }
    return n;
  }

  private static Linked linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    Linker linker = new Linker(files);
    return new Linked(linker, linker.link(module, entry, arity, argReps, resultReps));
  }

  private static int runToDone(Fiber f) {
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return yields;
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  /**
   * Builds a one-function worker document: entry-block parameters per
   * {@code argReps}, the given fallback body, the verified result lanes, and
   * the constructor descriptors the fast path needs.
   */
  private static Doc workerDoc(String unit, String module, String jstgName, List<Rep> argReps,
      List<Rep> resReps, Map<String, Constructor> cons,
      java.util.function.Function<List<Binder>, Expr> fallbackOf) {
    Ident fn = new Ident(
        Json.render(Map.of("entity", "binding", "module", module, "name", jstgName,
            "ns", "v", "unit", unit)),
        "binding", unit, module, "v", jstgName, null, -1);
    List<Binder> formals = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      formals.add(new Binder(lid("a" + i), List.of(argReps.get(i)), false));
    }
    Bind b = new Bind(new Binder(fn, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), formals, fallbackOf.apply(formals), resReps,
            false));
    return new Doc(unit, module, List.of(), List.of(new BindGroup(false, List.of(b))),
        cons, Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /** Fallback returning the {@code index}-th lifted formal (observably not the fast path). */
  private static java.util.function.Function<List<Binder>, Expr> refFallback(int index) {
    return formals -> new App(formals.get(index).id(), List.of());
  }

  private static Expr wordFallback() {
    return new LitE(new Lit("number", "word", "999999", null, null, null, null, null));
  }

  private static Expr intFallback() {
    return new LitE(new Lit("number", "int", "999999", null, null, null, null, null));
  }

  /**
   * Fallback for two-lifted-result workers: the unboxed {@code (#,#)} tuple
   * of the two formals (register-only, observably not the fast path).
   */
  private static java.util.function.Function<List<Binder>, Expr> pairFallback() {
    return formals -> new ConE(conIdent(TYPES_MOD, "(#,#)"),
        List.of(new VarArg(formals.get(0).id()), new VarArg(formals.get(1).id())), List.of());
  }

  private static String repName(Rep r) {
    if (r == Rep.LIFTED) {
      return "lifted";
    }
    if (r == Rep.UNLIFTED) {
      return "unlifted";
    }
    if (r == Rep.WORD) {
      return "word";
    }
    if (r == Rep.INT) {
      return "int";
    }
    throw new IllegalArgumentException("no lane: " + r);
  }

  private static List<String> repNames(List<Rep> reps) {
    List<String> out = new ArrayList<>();
    for (Rep r : reps) {
      out.add(repName(r));
    }
    return out;
  }

  /**
   * Runs one linked worker on the given fiber: reference args into
   * {@code f.r}, word/int args into {@code f.w}.
   */
  private static void runOn(Fiber f, Linked linked, List<Rep> argReps, List<Rep> resReps,
      Object[] refs, long[] words) {
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    int wn = 0;
    int rn = 0;
    for (Rep r : resReps) {
      if (r.isRef()) {
        rn++;
      } else {
        wn++;
      }
    }
    f.pushInfo(Stop.frame(wn, rn));
    int wi = 0;
    int ri = 0;
    for (Rep r : argReps) {
      if (r.isRef()) {
        f.r[ri++] = refs[ri - 1];
      } else {
        f.w[wi++] = words[wi - 1];
      }
    }
    f.next = linked.entry();
    runToDone(f);
  }

  private static Fiber runWorker(Linked linked, List<Rep> argReps, List<Rep> resReps,
      Object[] refs, long[] words) {
    Fiber f = freshFiber();
    runOn(f, linked, argReps, resReps, refs, words);
    return f;
  }

  // --------------------------------- + direct emission shapes
  //
  // These tests drive BigNatIntrinsic.emitWith directly with a real Codegen,
  // Doc and synthetic Method: they prove the exact emitted fast-path shape
  // (cons[]/statics[] loads, invokestatic descriptor, ifeq fallback) and the
  // cons/statics registration for every worker in every table. End-to-end
  // firing through Codegen.entryBlock is proved by
  // fastPathFiresThroughRealEntryBlock and fastPathEndToEnd below, and the
  // runtime semantics are proved by BigNatBridgePerfCheck.

  /**
   * W16-4/W29B rationale: workers routed through
   * {@code BigNatIntrinsic.emitIntegerWithISSpec} (every {@code ISSpec}
   * member) or {@code emitFromWordSpec} ({@code integerFromWord#}) emit an
   * inline IS-speculation prelude ahead of the shared slow call. The
   * direct-emit shape therefore carries prelude loads on top of the
   * slow-call extras: two IS {@code cons[]} loads per guarded lifted
   * argument ({@code emitISCheck} unboxes {@code w0} only for evaluated
   * {@code Con.W1} cells with the exact IS {@code Info}), one IS
   * {@code cons[]} load per {@code boxIS} answer, and one
   * {@code statics[]} load per boxed-answer store (both comparison
   * branches are emitted, so both {@code emitStoreStatic} sites count).
   * Membership is read reflectively from production
   * ({@code ISSpec.of}); only the per-kind load numbers below are pinned,
   * and an unknown kind fails loudly instead of passing silently.
   */
  private static String isSpecKind(String jstg) {
    try {
      Class<?> spec = Class.forName("ghcjvm.compiler.BigNatIntrinsic$ISSpec");
      java.lang.reflect.Method of = spec.getDeclaredMethod("of", String.class);
      of.setAccessible(true);
      Object kind = of.invoke(null, (Object) jstg);
      return kind == null ? null : ((Enum<?>) kind).name();
    } catch (ReflectiveOperationException e) {
      throw new IllegalStateException("w61: ISSpec reflection: " + e, e);
    }
  }

  /**
   * Prelude {@code (cons loads, statics loads, boxIS invokes)} for one
   * direct emission: the IS-speculation prelude shape per {@code ISSpec}
   * kind ({@code emitArithSpec} answers one {@code boxIS}; the
   * two-result {@code QREM}/{@code DMOD} pair answers two;
   * {@code emitCmpISpec} answers {@code f.w} with no call; the boxed and
   * ordering comparisons answer shared statics with no call), plus the
   * single-answer {@code emitFromWordSpec} prelude. Plain
   * {@code emitLifted} workers carry no prelude.
   */
  private static long[] preludeLoads(String jstg, String rtsMethod) {
    String kind = isSpecKind(jstg);
    if (kind == null) {
      if ("integerFromWord".equals(rtsMethod)) {
        return new long[] {1, 0, 1};
      }
      return new long[] {0, 0, 0};
    }
    return switch (kind) {
      case "ADD", "SUB", "MUL", "XOR", "AND", "OR", "MOD", "REM", "QUOT", "DIV" ->
          new long[] {3, 0, 1};
      case "QREM", "DMOD" -> new long[] {4, 0, 2};
      case "NEG", "ABS" -> new long[] {2, 0, 1};
      case "EQ_I", "NE_I", "LT_I", "LE_I", "GT_I", "GE_I" -> new long[] {2, 0, 0};
      case "EQ_B", "NE_B", "LT_B", "LE_B", "GT_B", "GE_B" -> new long[] {2, 2, 0};
      case "CMP_ORD" -> new long[] {2, 3, 0};
      default -> null;
    };
  }

  private record DirectEmit(boolean fired, List<CodeElement> elements, Codegen cg, Doc doc) {}

  private static DirectEmit emitDirect(String unit, String module, String jstg, List<Rep> args,
      List<Rep> res, Map<String, Constructor> cons,
      java.util.function.Function<List<Binder>, Expr> fallback) throws Exception {
    Doc doc = workerDoc(unit, module, jstg, args, res, cons, fallback);
    Bind bind = null;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        bind = g.binds().get(0);
      }
    }
    if (bind == null || !(bind.rhs() instanceof Closure cl)) {
      throw new IllegalStateException("no closure for " + jstg);
    }
    Ident fn = bind.binder().id();
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    Verdict v = admission.admitBind(doc, bind);
    if (v.refusal() != null) {
      throw new IllegalStateException("refused " + jstg + ": " + v.refusal());
    }
    verdicts.put(v.id().key(), v);
    Codegen cg = new Codegen(admission, doc, verdicts);
    final boolean[] firedOut = new boolean[1];
    byte[] bytes = ClassFile.of().build(ClassDesc.of("W61Emit"), clb -> {
      clb.withMethodBody("run",
          MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_int,
              ClassDesc.of("java.lang.Object"), ClassDesc.of("java.lang.Object"),
              java.lang.constant.ConstantDescs.CD_long),
          0,
          cob -> {
            try {
              Codegen.Method m =
                  cg.new Method(cob, Map.of(), Map.of(), LocalFunctions.of(cl.body()));
              for (Binder f : cl.args()) {
                m.bind(f);
              }
              firedOut[0] = BigNatIntrinsic.emitWith(cg, doc, doc.unit(), doc.module(), fn, cl, m);
            } catch (Codegen.Failure e) {
              throw new IllegalStateException(e);
            }
            cob.iconst_0();
            cob.ireturn();
          });
    });
    ClassModel cm = ClassFile.of().parse(bytes);
    List<CodeElement> elements = new ArrayList<>();
    for (MethodModel mm : cm.methods()) {
      if (mm.methodName().stringValue().equals("run") && mm.code().isPresent()) {
        elements.addAll(mm.code().get().elementList());
      }
    }
    return new DirectEmit(firedOut[0], elements, cg, doc);
  }

  private static List<Rep> laneReps(List<String> lanes) {
    List<Rep> out = new ArrayList<>();
    for (String lane : lanes) {
      out.add(switch (lane) {
        case "REF" -> Rep.UNLIFTED;
        case "LREF" -> Rep.LIFTED;
        case "WORD" -> Rep.WORD;
        case "INT" -> Rep.INT;
        default -> throw new IllegalArgumentException("no rep: " + lane);
      });
    }
    return out;
  }

  /** Canonical constructor key for one intrinsic extra load. */
  private static String conKeyOfExtra(String extra) {
    return switch (extra) {
      case "IS" -> conKey(INT_MOD, "IS");
      case "IP" -> conKey(INT_MOD, "IP");
      case "IN" -> conKey(INT_MOD, "IN");
      case "NS" -> conKey(NAT_MOD, "NS");
      case "NB" -> conKey(NAT_MOD, "NB");
      case "CONS" -> conKey(TYPES_MOD, ":");
      case "CHAR" -> conKey(TYPES_MOD, "C#");
      case "FALSE" -> conKey(TYPES_MOD, "False");
      case "TRUE" -> conKey(TYPES_MOD, "True");
      case "LT" -> conKey(TYPES_MOD, "LT");
      case "EQ" -> conKey(TYPES_MOD, "EQ");
      case "GT" -> conKey(TYPES_MOD, "GT");
      default -> throw new IllegalArgumentException("no key: " + extra);
    };
  }

  private static Map<String, Constructor> consForExtras(List<String> extras) {
    Map<String, Constructor> out = new LinkedHashMap<>();
    for (String e : extras) {
      switch (e) {
        case "IS", "IP", "IN" -> out.putAll(intCons());
        case "NS", "NB" -> out.putAll(natCons());
        case "CONS", "CHAR" -> out.putAll(showCons());
        case "FALSE", "TRUE" -> out.putAll(boolCons());
        case "LT", "EQ", "GT" -> out.putAll(ordCons());
        default -> throw new IllegalArgumentException("no cons: " + e);
      }
    }
    return out;
  }

  private static java.util.function.Function<List<Binder>, Expr> fallbackFor(
      String module, List<Rep> args, List<Rep> res, Map<String, Constructor> cons) {
    if (res.size() == 2) {
      return pairFallback();
    }
    if (res.size() == 1 && res.get(0) == Rep.LIFTED) {
      for (int i = 0; i < args.size(); i++) {
        if (args.get(i) == Rep.LIFTED) {
          return refFallback(i);
        }
      }
      // No lifted formal (fromWord-style, boxed BigNat comparisons): wrap the
      // word formal in the small constructor, else answer a nullary one.
      if (!args.isEmpty() && args.get(0) == Rep.WORD
          && (module.equals(INT_MOD) || module.equals(NAT_MOD))) {
        String name = module.equals(NAT_MOD) ? "NS" : "IS";
        Ident con = conIdent(module.equals(NAT_MOD) ? NAT_MOD : INT_MOD, name);
        return formals -> new ConE(con, List.of(new VarArg(formals.get(0).id())), List.of());
      }
      for (Constructor c : cons.values()) {
        if (c.fieldReps().isEmpty()) {
          Ident con = c.id();
          return formals -> new ConE(con, List.of(), List.of());
        }
      }
    }
    return formals -> wordFallback();
  }

  private static void emissionShapes() {
    record Fam(String module, String table) {}
    List<Fam> fams = List.of(
        new Fam(INT_MOD, "INT_OPS"),
        new Fam(NAT_MOD, "NAT_OPS"),
        new Fam(SHOW_MOD, "SHOW_OPS"),
        new Fam(BIGNAT_MOD, "BIGNAT_EXTRA"));
    for (Fam fam : fams) {
      try {
        java.lang.reflect.Field tableField =
            BigNatIntrinsic.class.getDeclaredField(fam.table());
        tableField.setAccessible(true);
        Object tableObj = tableField.get(null);
        if (!(tableObj instanceof Map<?, ?> ops)) {
          check("w61: emission reads table " + fam.table(), false, "not a map");
          continue;
        }
        check("w61: emission table " + fam.table() + " non-empty", !ops.isEmpty(), "empty");
        for (Map.Entry<?, ?> entry : ops.entrySet()) {
          String jstg = (String) entry.getKey();
          Object spec = entry.getValue();
          java.lang.reflect.Method mMethod = spec.getClass().getMethod("method");
          java.lang.reflect.Method mParams = spec.getClass().getMethod("params");
          java.lang.reflect.Method mResults = spec.getClass().getMethod("results");
          java.lang.reflect.Method mExtras = spec.getClass().getMethod("extras");
          mMethod.setAccessible(true);
          mParams.setAccessible(true);
          mResults.setAccessible(true);
          mExtras.setAccessible(true);
          String rtsMethod = (String) mMethod.invoke(spec);
          List<String> paramLanes = new ArrayList<>();
          for (Object lane : (Object[]) mParams.invoke(spec)) {
            paramLanes.add(String.valueOf(lane));
          }
          List<String> resLanes = new ArrayList<>();
          for (Object lane : (Object[]) mResults.invoke(spec)) {
            resLanes.add(String.valueOf(lane));
          }
          List<String> extraLanes = new ArrayList<>();
          for (Object lane : (Object[]) mExtras.invoke(spec)) {
            extraLanes.add(String.valueOf(lane));
          }
          List<Rep> args = laneReps(paramLanes);
          List<Rep> res = laneReps(resLanes);
          Map<String, Constructor> cons = consForExtras(extraLanes);
          // The IS-speculation prelude validates the IS constructor key
          // explicitly, even for primop comparisons whose slow-call specs
          // carry no extras: without IS in the synthetic doc those workers
          // fail closed (previous "no fast path" drift). The union is
          // idempotent for workers whose extras already include INT_INFOS.
          if (isSpecKind(jstg) != null) {
            cons = union(cons, intCons());
          }
          if (res.size() == 2) {
            cons = union(cons, tupleCons());
          }
          if (args.isEmpty() && res.size() == 1 && res.get(0) == Rep.LIFTED) {
            // fromWord-style: word formal wrapped by the small constructor.
            cons = union(cons, consForExtras(
                fam.module().equals(NAT_MOD) ? List.of("NS") : List.of("IS")));
          }
          try {
            DirectEmit emit = emitDirect(UNIT, fam.module(), jstg, args, res, cons,
                fallbackFor(fam.module(), args, res, cons));
            check("w61: emit " + jstg + " fires", emit.fired(), "no fast path");
            if (!emit.fired()) {
              continue;
            }
            long invokes = 0;
            String descriptor = null;
            for (CodeElement el : emit.elements()) {
              if (el instanceof InvokeInstruction inv
                  && inv.opcode() == Opcode.INVOKESTATIC
                  && inv.owner().asInternalName().equals("ghcjvm/rts/BigNatOps")
                  && inv.name().stringValue().equals(rtsMethod)) {
                invokes++;
                descriptor = inv.type().stringValue();
              }
            }
            check("w61: emit " + jstg + " invokes " + rtsMethod, invokes == 1,
                "invokes=" + invokes);
            // Expected descriptor: (Fiber, params..., extras...) -> boolean.
            // Unlifted BigNat lanes travel as ByteArray (P2-4), lifted lanes
            // as Object, words/ints as long.
            List<String> argv = new ArrayList<>();
            argv.add("Lghcjvm/rts/Fiber;");
            for (String lane : paramLanes) {
              argv.add(switch (lane) {
                case "WORD", "INT" -> "J";
                case "REF" -> "Lghcjvm/rts/ByteArray;";
                default -> "Ljava/lang/Object;";
              });
            }
            for (String extra : extraLanes) {
              argv.add(switch (extra) {
                case "FALSE", "TRUE", "LT", "EQ", "GT" -> "Ljava/lang/Object;";
                default -> "Lghcjvm/rts/Info;";
              });
            }
            String wantDesc = "(" + String.join("", argv) + ")Z";
            check("w61: emit " + jstg + " descriptor", wantDesc.equals(descriptor),
                "got=" + descriptor + " want=" + wantDesc);
            long consLoads = 0;
            long staticsLoads = 0;
            boolean hasIfeq = false;
            for (CodeElement el : emit.elements()) {
              // The synthetic host class differs from the module class name the
              // loads address, so match the field names, not the owner.
              if (el instanceof java.lang.classfile.instruction.FieldInstruction fi) {
                if (fi.opcode() == Opcode.GETFIELD) {
                  if (fi.name().stringValue().equals("cons")) {
                    consLoads++;
                  } else if (fi.name().stringValue().equals("statics")) {
                    staticsLoads++;
                  }
                }
              } else if (el instanceof java.lang.classfile.instruction.BranchInstruction br) {
                if (br.opcode() == Opcode.IFEQ) {
                  hasIfeq = true;
                }
              }
            }
            long slowCons = extraLanes.stream()
                .filter(e -> !(e.equals("FALSE") || e.equals("TRUE") || e.equals("LT")
                    || e.equals("EQ") || e.equals("GT")))
                .count();
            long slowStatics = extraLanes.size() - slowCons;
            // Total shape = slow-call extras + IS-speculation prelude (see
            // preludeLoads): previous pins counted the slow call alone,
            // hence the doubled "got=6 want=3" drift on every speculated
            // worker and "got=3 want=2" on integerFromWord#.
            long[] pre = preludeLoads(jstg, rtsMethod);
            if (pre == null) {
              check("w61: emit " + jstg + " prelude kind known", false,
                  "unknown ISSpec kind for " + jstg);
              continue;
            }
            long wantCons = slowCons + pre[0];
            long wantStatics = slowStatics + pre[1];
            check("w61: emit " + jstg + " cons loads", consLoads == wantCons,
                "got=" + consLoads + " want=" + wantCons);
            check("w61: emit " + jstg + " statics loads", staticsLoads == wantStatics,
                "got=" + staticsLoads + " want=" + wantStatics);
            long boxInvokes = 0;
            for (CodeElement el : emit.elements()) {
              if (el instanceof InvokeInstruction inv
                  && inv.opcode() == Opcode.INVOKESTATIC
                  && inv.owner().asInternalName().equals("ghcjvm/rts/BigNatOps")
                  && inv.name().stringValue().equals("boxIS")) {
                boxInvokes++;
              }
            }
            check("w61: emit " + jstg + " prelude boxIS", boxInvokes == pre[2],
                "boxIS=" + boxInvokes + " want=" + pre[2]);
            check("w61: emit " + jstg + " ifeq fallback", hasIfeq, "no ifeq");
            // Registration: every required key present, statics marked constructor.
            boolean registered = true;
            for (String extra : extraLanes) {
              if (!emit.cg().cons.containsKey(conKeyOfExtra(extra))) {
                registered = false;
              }
            }
            check("w61: emit " + jstg + " cons registered", registered,
                "cons=" + emit.cg().cons.keySet());
            for (String extra : extraLanes) {
              if (extra.equals("FALSE") || extra.equals("TRUE") || extra.equals("LT")
                  || extra.equals("EQ") || extra.equals("GT")) {
                String key = conKeyOfExtra(extra);
                check("w61: emit " + jstg + " static " + extra,
                    emit.cg().statics.containsKey(key)
                        && "constructor".equals(emit.cg().staticKinds.get(key)),
                    "statics=" + emit.cg().statics.keySet());
              }
            }
          } catch (Throwable t) {
            check("w61: emit " + jstg + " shape", false, String.valueOf(t));
          }
        }
      } catch (Throwable t) {
        check("w61: emission shapes read table " + fam.table(), false, String.valueOf(t));
      }
    }
  }

  // --------------------------------- + reflective method resolution
  //
  // P2-3/P2-4 guard: every OpSpec in every table (legacy OPS, BIGNAT_EXTRA,
  // INT_OPS, NAT_OPS, SHOW_OPS) resolves to a public static BigNatOps method
  // returning boolean for exactly the descriptor the emitter produces. A
  // missing overload (NoSuchMethodError at link time) or a lane mismatch
  // (VerifyError from a wrong checkcast/descriptor) fails here first.

  /** Whether an intrinsic extra load is an {@code Info} (else a shared static). */
  private static boolean extraIsInfo(String extra) {
    return switch (extra) {
      case "IS", "IP", "IN", "NS", "NB", "CONS", "CHAR" -> true;
      default -> false;
    };
  }

  private static void methodResolution() {
    List<String> tables = List.of("OPS", "BIGNAT_EXTRA", "INT_OPS", "NAT_OPS", "SHOW_OPS");
    for (String table : tables) {
      try {
        java.lang.reflect.Field tableField = BigNatIntrinsic.class.getDeclaredField(table);
        tableField.setAccessible(true);
        Object tableObj = tableField.get(null);
        if (!(tableObj instanceof Map<?, ?> ops)) {
          check("w61: resolution reads table " + table, false, "not a map");
          continue;
        }
        check("w61: resolution table " + table + " non-empty", !ops.isEmpty(), "empty");
        for (Map.Entry<?, ?> entry : ops.entrySet()) {
          String jstg = (String) entry.getKey();
          Object spec = entry.getValue();
          java.lang.reflect.Method mMethod = spec.getClass().getMethod("method");
          java.lang.reflect.Method mParams = spec.getClass().getMethod("params");
          java.lang.reflect.Method mResults = spec.getClass().getMethod("results");
          java.lang.reflect.Method mExtras = spec.getClass().getMethod("extras");
          mMethod.setAccessible(true);
          mParams.setAccessible(true);
          mResults.setAccessible(true);
          mExtras.setAccessible(true);
          String rtsMethod = (String) mMethod.invoke(spec);
          List<Class<?>> argv = new ArrayList<>();
          argv.add(Fiber.class);
          for (Object lane : (Object[]) mParams.invoke(spec)) {
            argv.add(switch (String.valueOf(lane)) {
              case "WORD", "INT" -> long.class;
              case "REF" -> ByteArray.class;
              default -> Object.class;
            });
          }
          for (Object extra : (Object[]) mExtras.invoke(spec)) {
            argv.add(extraIsInfo(String.valueOf(extra)) ? Info.class : Object.class);
          }
          Class<?>[] params = argv.toArray(new Class<?>[0]);
          java.lang.reflect.Method resolved;
          try {
            resolved = BigNatOps.class.getDeclaredMethod(rtsMethod, params);
          } catch (NoSuchMethodException e) {
            check("w61: resolve " + table + "." + jstg + " -> " + rtsMethod, false,
                "no such method for " + argv);
            continue;
          }
          int mods = resolved.getModifiers();
          check("w61: resolve " + table + "." + jstg + " is public static boolean",
              java.lang.reflect.Modifier.isPublic(mods)
                  && java.lang.reflect.Modifier.isStatic(mods)
                  && resolved.getReturnType() == boolean.class,
              "mods=" + mods + " returns=" + resolved.getReturnType());
        }
      } catch (Throwable t) {
        check("w61: resolution reads table " + table, false, String.valueOf(t));
      }
    }
  }

  // ------------------------- + fast path through the real entry block

  /**
   * Compiles and links a worker through the real {@code Codegen.entryBlock}
   * path (P2-5: the enclosing instance is passed explicitly) and asserts the
   * expected number of {@code BigNatOps} fast-path invokes in the emitted
   * class: plain {@code emitLifted} workers carry exactly one (the slow
   * call), while IS-speculated workers carry two (the prelude {@code boxIS}
   * plus the slow call) and the two-result pair prelude carries three (two
   * {@code boxIS} plus the slow call).
   */
  private static Linked linkThroughEntry(String module, String jstg, List<Rep> args, List<Rep> res,
      Map<String, Constructor> cons,
      java.util.function.Function<List<Binder>, Expr> fallback, long wantInvokes)
      throws Exception {
    Compiled cc = compileDoc(workerDoc(UNIT, module, jstg, args, res, cons, fallback));
    ClassModel cm = ClassFile.of().parse(cc.bytes());
    check("w61: entry " + jstg + " emits fast path through entryBlock",
        countAnyBigNatInvoke(cm) == wantInvokes, "invokes=" + countAnyBigNatInvoke(cm));
    return linkEntry(cc, module, jstg, args.size(), repNames(args), repNames(res));
  }

  private static void fastPathFiresThroughRealEntryBlock() {
    try {
      // QUOT carries the IS prelude: boxIS plus the slow call is 2 invokes.
      Linked quot = linkThroughEntry(INT_MOD, "integerQuot",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          intCons(), refFallback(1), 2);
      Object num = conInteger(BigInteger.valueOf(12345));
      Object den = conInteger(BigInteger.ZERO);
      Fiber f = runWorker(quot, List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          new Object[] {num, den}, new long[0]);
      // The RTS op refuses divisor zero, so the ifeq lane falls through to
      // the STG body, which answers the denominator untouched.
      check("w61: quot-zero falls back", f.r[0] == den, "r0=" + f.r[0]);
      Linked subT = linkThroughEntry(NAT_MOD, "naturalSubThrow",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          natCons(), refFallback(0), 1);
      Object small = conNatural(BigInteger.valueOf(3));
      Object bigN = conNatural(BigInteger.valueOf(4));
      f = runWorker(subT, List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          new Object[] {small, bigN}, new long[0]);
      check("w61: nsubthrow-under falls back", f.r[0] == small, "r0=" + f.r[0]);
      Linked toStr = linkThroughEntry(SHOW_MOD, "$fShowInteger_integerToString'",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          showCons(), refFallback(1), 1);
      Object neg = conInteger(BigInteger.valueOf(-42));
      // An INDIRECTION tail: entering it runs no user code, and the fallback
      // answers it untouched. (Strict never-forced proofs for the fast path
      // live in BigNatBridgePerfCheck, where the op is invoked directly.)
      Thunk tail = new Thunk(new NeverRun().entry());
      Object seven = conInteger(BigInteger.valueOf(7));
      tail.publish(seven);
      f = runWorker(toStr, List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          new Object[] {neg, tail}, new long[0]);
      // Indirections are transparent to the machine: the fallback answers the
      // published value itself.
      check("w61: tostr-negative falls back", f.r[0] == seven, "r0=" + f.r[0]);
      Linked qr = linkThroughEntry(NAT_MOD, "naturalQuotRem#",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED, Rep.LIFTED),
          union(natCons(), tupleCons()), pairFallback(), 1);
      Object some = conNatural(BigInteger.valueOf(99));
      Object zero = conNatural(BigInteger.ZERO);
      f = runWorker(qr, List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED, Rep.LIFTED),
          new Object[] {some, zero}, new long[0]);
      check("w61: nquotrem-zero falls back", f.r[0] == some && f.r[1] == zero,
          "r0=" + f.r[0] + " r1=" + f.r[1]);
      // A valid arithmetic input answers through the fast path itself.
      // ADD carries the IS prelude: boxIS plus the slow call is 2 invokes.
      Linked add = linkThroughEntry(INT_MOD, "integerAdd",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          intCons(), refFallback(0), 2);
      f = runWorker(add, List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          new Object[] {conInteger(BigInteger.valueOf(40)), conInteger(BigInteger.valueOf(2))},
          new long[0]);
      Con sum = BigNatOps.unwrapEvaluatedCon(f.r[0]);
      check("w61: add fast path answers 42",
          sum instanceof Con.W1 && sum.info.tag == 1 && ((Con.W1) sum).w0 == 42L,
          "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w61: fast paths fire through the real entry block", false, String.valueOf(t));
    }
  }

  // --------------------------------- + end-to-end bytecode execution
  //
  // P2-5: compile synthetic workers through the real Codegen/Loader
  // pipeline, link the generated class, and execute the emitted invokestatic
  // instructions on a Fiber, so the actual W6-1 descriptors are linked and
  // run by the JVM (not merely emitted).

  /** Read a linked `(:)`/`C#` spine until the tail sentinel (cap 100000). */
  private static String readEmittedChars(Object list, Object tail) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    for (int i = 0; i < 100000; i++) {
      if (cur == tail) {
        return sb.toString();
      }
      Con cell = BigNatOps.unwrapEvaluatedCon(cur);
      if (!(cell instanceof Con.R2) || cell.info.tag != 2) {
        throw new AssertionError("w61: not a linked (:) cell: " + cur);
      }
      Con ch = BigNatOps.unwrapEvaluatedCon(cell.ref(0));
      if (!(ch instanceof Con.W1) || ch.info.tag != 1) {
        throw new AssertionError("w61: not a linked C# cell: " + cell.ref(0));
      }
      sb.append((char) ch.word(0));
      cur = cell.ref(1);
    }
    throw new AssertionError("w61: char spine too long");
  }

  private static void fastPathEndToEnd() {
    try {
      // integerFromWord#: the emitted 2-Info descriptor links (P2-3) and the
      // unsigned word packs canonically (IS below 2^63, IP above).
      // integerFromWord# carries its own boxIS prelude: 2 invokes.
      Linked fromWord = linkThroughEntry(INT_MOD, "integerFromWord#",
          List.of(Rep.WORD), List.of(Rep.LIFTED), intCons(),
          fallbackFor(INT_MOD, List.of(Rep.WORD), List.of(Rep.LIFTED), intCons()), 2);
      Fiber f = runWorker(fromWord, List.of(Rep.WORD), List.of(Rep.LIFTED),
          new Object[0], new long[] {5L});
      Con small = BigNatOps.unwrapEvaluatedCon(f.r[0]);
      check("w61: e2e fromword 5 is IS(5)",
          small instanceof Con.W1 && small.info.tag == 1 && ((Con.W1) small).w0 == 5L,
          "r0=" + f.r[0]);
      f = runWorker(fromWord, List.of(Rep.WORD), List.of(Rep.LIFTED),
          new Object[0], new long[] {-1L});
      Con big = BigNatOps.unwrapEvaluatedCon(f.r[0]);
      boolean ipShape = big instanceof Con.R1 && big.info.tag == 2
          && big.ref(0) instanceof ByteArray ba && ba.length() == 8 && ba.readInt64(0) == -1L;
      check("w61: e2e fromword -1 is IP(2^64-1)", ipShape, "r0=" + f.r[0]);
      // bigNatCompare: the ByteArray descriptor links (P2-4) and orders.
      Linked cmp = linkThroughEntry(BIGNAT_MOD, "bigNatCompare",
          List.of(Rep.UNLIFTED, Rep.UNLIFTED), List.of(Rep.LIFTED), ordCons(),
          fallbackFor(BIGNAT_MOD, List.of(Rep.UNLIFTED, Rep.UNLIFTED), List.of(Rep.LIFTED),
              ordCons()), 1);
      ByteArray five = bn(BigInteger.valueOf(5));
      ByteArray seven = bn(BigInteger.valueOf(7));
      Object lt = runWorker(cmp, List.of(Rep.UNLIFTED, Rep.UNLIFTED), List.of(Rep.LIFTED),
          new Object[] {five, seven}, new long[0]).r[0];
      Object eq = runWorker(cmp, List.of(Rep.UNLIFTED, Rep.UNLIFTED), List.of(Rep.LIFTED),
          new Object[] {seven, seven}, new long[0]).r[0];
      Object gt = runWorker(cmp, List.of(Rep.UNLIFTED, Rep.UNLIFTED), List.of(Rep.LIFTED),
          new Object[] {seven, five}, new long[0]).r[0];
      check("w61: e2e cmp LT/EQ/GT distinct", lt != eq && eq != gt && lt != gt, "");
      check("w61: e2e cmp tags 1/2/3",
          ((Con) lt).info.tag == 1 && ((Con) eq).info.tag == 2 && ((Con) gt).info.tag == 3,
          "lt=" + lt + " eq=" + eq + " gt=" + gt);
      // bigNatCompareWord#: P2-2 through emitted code; (empty, 0L) answers
      // the very same EQ static as (1, 1L), distinct from LT and GT.
      Linked cmpW = linkThroughEntry(BIGNAT_MOD, "bigNatCompareWord#",
          List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.LIFTED), ordCons(),
          fallbackFor(BIGNAT_MOD, List.of(Rep.UNLIFTED, Rep.WORD), List.of(Rep.LIFTED),
              ordCons()), 1);
      ByteArray empty = bn(BigInteger.ZERO);
      ByteArray one = bn(BigInteger.ONE);
      List<Rep> cmpWArgs = List.of(Rep.UNLIFTED, Rep.WORD);
      List<Rep> cmpWRes = List.of(Rep.LIFTED);
      Object eqZero = runWorker(cmpW, cmpWArgs, cmpWRes,
          new Object[] {empty}, new long[] {0L}).r[0];
      Object eqOne = runWorker(cmpW, cmpWArgs, cmpWRes,
          new Object[] {one}, new long[] {1L}).r[0];
      Object ltOne = runWorker(cmpW, cmpWArgs, cmpWRes,
          new Object[] {empty}, new long[] {1L}).r[0];
      Object gtZero = runWorker(cmpW, cmpWArgs, cmpWRes,
          new Object[] {one}, new long[] {0L}).r[0];
      check("w61: e2e cmpw (empty,0L) is EQ", eqZero == eqOne, eqZero + " vs " + eqOne);
      check("w61: e2e cmpw EQ tag", ((Con) eqZero).info.tag == 2, String.valueOf(eqZero));
      check("w61: e2e cmpw outcomes distinct",
          eqZero != ltOne && eqZero != gtZero && ltOne != gtZero, "");
      // naturalAdd over a multi-limb magnitude answers NB through the fast path.
      Linked nadd = linkThroughEntry(NAT_MOD, "naturalAdd",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          natCons(), refFallback(0), 1);
      f = runWorker(nadd, List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          new Object[] {conNatural(BigInteger.ONE.shiftLeft(70)),
              conNatural(BigInteger.valueOf(5))},
          new long[0]);
      Con nbSum = BigNatOps.unwrapEvaluatedCon(f.r[0]);
      boolean nbShape = nbSum instanceof Con.R1 && nbSum.info.tag == 2
          && BigNatOps.toBigInteger((ByteArray) nbSum.ref(0))
              .equals(BigInteger.ONE.shiftLeft(70).add(BigInteger.valueOf(5)));
      check("w61: e2e nadd answers NB(2^70+5)", nbShape, "r0=" + f.r[0]);
      // Show workers prepend digits onto the tail through the fast path.
      Linked toStr = linkThroughEntry(SHOW_MOD, "$fShowInteger_integerToString'",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          showCons(), refFallback(1), 1);
      Thunk tail = unevaluatedThunk();
      f = runWorker(toStr, List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          new Object[] {conInteger(BigInteger.valueOf(42)), tail}, new long[0]);
      check("w61: e2e tostr renders 42", readEmittedChars(f.r[0], tail).equals("42"), "");
      Linked shows = linkThroughEntry(SHOW_MOD, "$w$cshowsPrec2",
          List.of(Rep.INT, Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          showCons(), refFallback(2), 1);
      Thunk tail2 = unevaluatedThunk();
      f = runWorker(shows, List.of(Rep.INT, Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          new Object[] {conInteger(BigInteger.valueOf(-42)), tail2}, new long[] {7L});
      check("w61: e2e shows renders (-42)", readEmittedChars(f.r[0], tail2).equals("(-42)"), "");
    } catch (Throwable t) {
      check("w61: end-to-end bytecode execution", false, String.valueOf(t));
    }
  }

  // --------------------------------- + pinned JSTG coverage (P2)

  /**
   * Verifies every intrinsified function in {@link BigNatIntrinsic} against
   * the real pinned frontend JSTG documents: the exact worker name must name
   * a binding whose parameter and result lanes exactly match the
   * intrinsic's lanes.
   */
  private static void pinnedJstgCoverage() {
    record Table(String module, String file, String table) {}
    List<Table> tables = List.of(
        new Table(INT_MOD, "GHC.Internal.Bignum.Integer.jstg.json", "INT_OPS"),
        new Table(NAT_MOD, "GHC.Internal.Bignum.Natural.jstg.json", "NAT_OPS"),
        new Table(SHOW_MOD, "GHC.Internal.Show.jstg.json", "SHOW_OPS"),
        new Table(BIGNAT_MOD, "GHC.Internal.Bignum.BigNat.jstg.json", "BIGNAT_EXTRA"));
    for (Table t : tables) {
      java.nio.file.Path doc = locatePinnedJstg(t.file());
      if (doc == null) {
        System.out.println("SKIP w61: pinned JSTG coverage (doc absent: " + t.file() + ")");
        continue;
      }
      try {
        Object parsed = Json.parse(Files.readAllBytes(doc));
        if (!(parsed instanceof Map<?, ?> root)) {
          check("w61: pinned JSTG is a document", false, "top=" + parsed);
          continue;
        }
        Object bindingsObj = root.get("bindings");
        if (!(bindingsObj instanceof List<?> bindings)) {
          check("w61: pinned JSTG has bindings", false, "doc=" + doc);
          continue;
        }
        record Sig(List<String> args, List<String> res) {}
        Map<String, List<Sig>> byExact = new LinkedHashMap<>();
        for (Object item : bindings) {
          if (!(item instanceof Map<?, ?> m) || !"bind".equals(m.get("kind"))) {
            continue;
          }
          if (!(m.get("binds") instanceof List<?> binds)) {
            continue;
          }
          for (Object bindObj : binds) {
            if (!(bindObj instanceof Map<?, ?> b)) {
              continue;
            }
            if (!(b.get("binder") instanceof Map<?, ?> binder)
                || !(binder.get("id") instanceof Map<?, ?> id)
                || !(id.get("name") instanceof String name)
                || !(b.get("rhs") instanceof Map<?, ?> rhs)
                || !(rhs.get("args") instanceof List<?> formals)
                || !(rhs.get("type_reps") instanceof List<?> resReps)) {
              continue;
            }
            List<String> argReps = new ArrayList<>();
            boolean bad = false;
            for (Object formal : formals) {
              if (!(formal instanceof Map<?, ?> fm)
                  || !(fm.get("reps") instanceof List<?> reps)
                  || reps.size() != 1
                  || !(reps.get(0) instanceof String r)) {
                bad = true;
                break;
              }
              argReps.add(r);
            }
            List<String> resList = new ArrayList<>();
            for (Object r : resReps) {
              if (!(r instanceof String s)) {
                bad = true;
                break;
              }
              resList.add(s);
            }
            if (bad) {
              continue;
            }
            byExact.computeIfAbsent(name, k -> new ArrayList<>())
                .add(new Sig(List.copyOf(argReps), List.copyOf(resList)));
          }
        }
        check("w61: pinned JSTG parses with bindings " + t.file(), !byExact.isEmpty(),
            "doc=" + doc);
        java.lang.reflect.Field opsField = BigNatIntrinsic.class.getDeclaredField(t.table());
        opsField.setAccessible(true);
        if (!(opsField.get(null) instanceof Map<?, ?> ops)) {
          check("w61: pinned JSTG reads intrinsic table " + t.table(), false, "OPS");
          continue;
        }
        java.lang.reflect.Method mMethod = null;
        java.lang.reflect.Method mParams = null;
        java.lang.reflect.Method mResults = null;
        for (Map.Entry<?, ?> e : ops.entrySet()) {
          if (!(e.getKey() instanceof String method)) {
            check("w61: pinned JSTG OPS key is a name", false, String.valueOf(e.getKey()));
            continue;
          }
          Object spec = e.getValue();
          if (mMethod == null) {
            mMethod = spec.getClass().getMethod("method");
            mMethod.setAccessible(true);
            mParams = spec.getClass().getMethod("params");
            mParams.setAccessible(true);
            mResults = spec.getClass().getMethod("results");
            mResults.setAccessible(true);
          }
          String rtsMethod = (String) mMethod.invoke(spec);
          // The table key is the exact JSTG name; the RTS method drops a
          // trailing '#' (invalid in Java) or, for the twelve boxed-Bool
          // workers that collide with their primop, keeps the JSTG name with
          // a 'Boxed' suffix.
          boolean nameRule = method.equals(rtsMethod)
              || rtsMethod.equals(method + "Boxed")
              || (method.endsWith("#")
                  && rtsMethod.equals(method.substring(0, method.length() - 1)))
              || rtsMethod.equals(showCore(method));
          check("w61: pinned JSTG OPS key matches method", nameRule,
              "key=" + method + " method=" + rtsMethod);
          if (!nameRule) {
            continue;
          }
          List<String> wantArgs = new ArrayList<>();
          for (Object lane : (Object[]) mParams.invoke(spec)) {
            wantArgs.add(laneName(String.valueOf(lane)));
          }
          List<String> wantRes = new ArrayList<>();
          for (Object lane : (Object[]) mResults.invoke(spec)) {
            wantRes.add(laneName(String.valueOf(lane)));
          }
          List<Sig> cands = byExact.getOrDefault(method, List.of());
          boolean match = false;
          for (Sig s : cands) {
            if (s.args().equals(wantArgs) && s.res().equals(wantRes)) {
              match = true;
              break;
            }
          }
          check("w61: pinned JSTG has " + t.module() + "." + method + " "
              + wantArgs + "->" + wantRes, match, "candidates=" + cands);
        }
      } catch (Throwable th) {
        check("w61: pinned JSTG coverage loads and matches " + t.file(), false,
            String.valueOf(th));
      }
    }
  }

  /**
   * The worker core of a wrapper-encoded JSTG name: the substring after the
   * last {@code $} or {@code _} (dropping the {@code $w$} wrapper and
   * {@code $f} instance prefixes), trimmed to a Java identifier.
   */
  private static String showCore(String key) {
    int cut = Math.max(key.lastIndexOf('$'), key.lastIndexOf('_'));
    String core = cut < 0 ? key : key.substring(cut + 1);
    int s = 0;
    while (s < core.length() && !Character.isJavaIdentifierStart(core.charAt(s))) {
      s++;
    }
    int e = core.length();
    while (e > s && !Character.isJavaIdentifierPart(core.charAt(e - 1))) {
      e--;
    }
    return core.substring(s, e);
  }

  /** Maps an intrinsic lane name to the pinned JSTG representation name. */
  private static String laneName(String lane) {
    return switch (lane) {
      case "REF" -> "unlifted";
      case "LREF" -> "lifted";
      case "WORD" -> "word";
      case "INT" -> "int";
      default -> throw new IllegalArgumentException("no JSTG rep: " + lane);
    };
  }

  /** Locates a real pinned JSTG document, or {@code null}. */
  private static java.nio.file.Path locatePinnedJstg(String file) {
    String prop = System.getProperty("ghcjvm.pinnedJstgDir");
    if (prop != null && !prop.isEmpty()) {
      java.nio.file.Path p = java.nio.file.Paths.get(prop, file);
      if (Files.isRegularFile(p)) {
        return p;
      }
    }
    java.nio.file.Path rel =
        java.nio.file.Paths.get(".build/boot-archive/docs", file);
    if (Files.isRegularFile(rel)) {
      return rel;
    }
    return null;
  }

  // ------------------------------------------------- + real-doc compilation

  /**
   * Compiles the real pinned {@code Integer}/{@code Natural}/{@code Show}/
   * {@code BigNat} documents through {@link Main#compile}: every class parses,
   * verifies with the loader's resolver and passes {@link Loader#verify}.
   * P2-5 wires the enclosing {@code Codegen} instance explicitly, so a
   * combined compile of all four documents (the production shape, where
   * cross-module callees are in the program) must emit a positive number of
   * W6-1 fast-path invokes for every module (not 0). Per-worker emission
   * shape is asserted by {@link #emissionShapes}.
   */
  private static void realDocsCompile() {
    record Doc(String module, String file) {}
    List<Doc> docs = List.of(
        new Doc(INT_MOD, "GHC.Internal.Bignum.Integer.jstg.json"),
        new Doc(NAT_MOD, "GHC.Internal.Bignum.Natural.jstg.json"),
        new Doc(SHOW_MOD, "GHC.Internal.Show.jstg.json"),
        new Doc(BIGNAT_MOD, "GHC.Internal.Bignum.BigNat.jstg.json"));
    java.util.Set<String> w61Methods = w61MethodNames();
    List<java.nio.file.Path> present = new ArrayList<>();
    for (Doc d : docs) {
      java.nio.file.Path path = locatePinnedJstg(d.file());
      if (path == null) {
        System.out.println("SKIP w61: real-doc compile (doc absent: " + d.file() + ")");
        continue;
      }
      present.add(path);
      try {
        Map<String, byte[]> entries = Main.compile(List.of(path));
        for (Map.Entry<String, byte[]> e : entries.entrySet()) {
          if (!e.getKey().endsWith(".class")) {
            continue;
          }
          byte[] bytes = e.getValue();
          ClassModel cm = ClassFile.of().parse(bytes);
          ClassDesc self = cm.thisClass().asSymbol();
          ClassDesc superclass = cm.superclass().orElseThrow().asSymbol();
          ClassHierarchyResolver resolver = ClassHierarchyResolver
              .of(List.of(), Map.of(self, superclass))
              .orElse(ClassHierarchyResolver.defaultResolver());
          List<?> errors =
              ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(resolver)).verify(cm);
          check("w61: real " + d.module() + " verifies", errors.isEmpty(),
              String.valueOf(errors));
          String internalName = e.getKey().substring(0, e.getKey().length() - 6);
          try {
            new Loader(Map.of(internalName, bytes)).verify(internalName, internalName);
            check("w61: real " + d.module() + " loader-verifies", true);
          } catch (Loader.Rejected r) {
            check("w61: real " + d.module() + " loader-verifies", false, String.valueOf(r));
          }
        }
      } catch (Throwable t) {
        check("w61: real " + d.module() + " compiles", false, String.valueOf(t));
      }
    }
    // Combined program compile: cross-module callees are present, so the
    // Show workers (refused standalone) are admitted and every module must
    // carry W6-1 fast-path invokes.
    if (present.size() != docs.size()) {
      System.out.println("SKIP w61: real-doc combined fast-path counts (docs absent)");
      return;
    }
    try {
      Map<String, byte[]> entries = Main.compile(present);
      Map<String, Long> perModule = new LinkedHashMap<>();
      for (Doc d : docs) {
        perModule.put(d.module(), 0L);
      }
      for (Map.Entry<String, byte[]> e : entries.entrySet()) {
        if (!e.getKey().endsWith(".class")) {
          continue;
        }
        ClassModel cm = ClassFile.of().parse(e.getValue());
        long invokes = countW61BigNatInvoke(cm, w61Methods);
        if (invokes == 0) {
          continue;
        }
        String key = e.getKey().replace('\\', '/');
        for (Doc d : docs) {
          if (key.endsWith(d.module().replace('.', '/') + ".class")) {
            perModule.put(d.module(), perModule.get(d.module()) + invokes);
          }
        }
      }
      for (Doc d : docs) {
        check("w61: real " + d.module() + " emits W6-1 fast paths",
            perModule.get(d.module()) > 0, "invokes=" + perModule.get(d.module()));
      }
    } catch (Throwable t) {
      check("w61: real docs combined compile", false, String.valueOf(t));
    }
  }

  /** RTS method names owned by the four lifted W6-1 tables. */
  private static java.util.Set<String> w61MethodNames() {
    java.util.Set<String> out = new java.util.HashSet<>();
    for (String table : List.of("BIGNAT_EXTRA", "INT_OPS", "NAT_OPS", "SHOW_OPS")) {
      try {
        java.lang.reflect.Field tableField = BigNatIntrinsic.class.getDeclaredField(table);
        tableField.setAccessible(true);
        if (!(tableField.get(null) instanceof Map<?, ?> ops)) {
          continue;
        }
        java.lang.reflect.Method mMethod = null;
        for (Object spec : ops.values()) {
          if (mMethod == null) {
            mMethod = spec.getClass().getMethod("method");
            mMethod.setAccessible(true);
          }
          out.add((String) mMethod.invoke(spec));
        }
      } catch (Throwable t) {
        check("w61: real-doc reads table " + table, false, String.valueOf(t));
      }
    }
    return out;
  }

  /** Counts fast-path invokes of W6-1 worker methods in a class. */
  private static long countW61BigNatInvoke(ClassModel cm, java.util.Set<String> w61Methods) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKESTATIC
            && inv.owner().asInternalName().equals("ghcjvm/rts/BigNatOps")
            && w61Methods.contains(inv.name().stringValue())) {
          n++;
        }
      }
    }
    return n;
  }

  // -------------------------------------------- - signature rejection

  private static void negativeSignatureRejection() {
    record C(String label, String unit, String module, String jstg, List<Rep> args,
        List<Rep> res, Map<String, Constructor> cons,
        java.util.function.Function<List<Binder>, Expr> fallback) {}
    List<C> cases = List.of(
        new C("wrong-unit", "ghc-prim", INT_MOD, "integerAdd",
            List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED), intCons(), refFallback(0)),
        new C("wrong-module", UNIT, "GHC.Internal.Bignum.Backend", "integerAdd",
            List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED), intCons(), refFallback(0)),
        new C("unknown-worker", UNIT, INT_MOD, "integerFrobnicator",
            List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED), intCons(), refFallback(0)),
        new C("wrong-arity", UNIT, INT_MOD, "integerAdd",
            List.of(Rep.LIFTED), List.of(Rep.LIFTED), intCons(), refFallback(0)),
        new C("wrong-lane-word-for-lifted", UNIT, INT_MOD, "integerAdd",
            List.of(Rep.WORD, Rep.LIFTED), List.of(Rep.LIFTED), intCons(), refFallback(1)),
        new C("wrong-lane-int-result", UNIT, INT_MOD, "integerAdd",
            List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.INT), intCons(), f -> intFallback()),
        new C("primop-arity", UNIT, INT_MOD, "integerEq#",
            List.of(Rep.LIFTED), List.of(Rep.INT), intCons(), f -> intFallback()),
        new C("word-where-int-param", UNIT, SHOW_MOD, "$w$cshowsPrec2",
            List.of(Rep.WORD, Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED), showCons(),
            refFallback(2)),
        new C("boxed-needs-lifted-result", UNIT, INT_MOD, "integerEq",
            List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.INT), union(intCons(), boolCons()),
            f -> intFallback()),
        new C("nat-wrong-module", UNIT, INT_MOD, "naturalAdd",
            List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED), natCons(), refFallback(0)),
        new C("shiftl-unlifted-size", UNIT, INT_MOD, "integerShiftL#",
            List.of(Rep.LIFTED, Rep.UNLIFTED), List.of(Rep.LIFTED), intCons(), refFallback(0)),
        // Regression pin for the removed dead INT_OPS "integerFromInt"
        // entry: the pinned frontend binds the boxed wrapper as
        // [lifted]->[lifted] (casing on I#), so no [int]-lane intrinsic
        // may claim it. The wrapper must refuse and run its STG body.
        new C("boxed-fromint-lifted-lane", UNIT, INT_MOD, "integerFromInt",
            List.of(Rep.LIFTED), List.of(Rep.LIFTED), intCons(), refFallback(0)));
    for (C c : cases) {
      try {
        DirectEmit emit = emitDirect(c.unit(), c.module(), c.jstg(), c.args(), c.res(),
            c.cons(), c.fallback());
        check("w61: -" + c.label() + " emits nothing", !emit.fired(), "fast path emitted");
        check("w61: -" + c.label() + " no pollution", emit.cg().cons.isEmpty(),
            "cons=" + emit.cg().cons);
      } catch (Throwable t) {
        check("w61: -" + c.label() + " compiles", false, String.valueOf(t));
      }
    }
  }

  // --------------------------------------- - missing constructor descriptors

  /**
   * A synthetic document whose {@code doc.constructors()} lacks the required
   * descriptors: emission returns {@code false} (no {@code cons[]} pollution)
   * and the module still links and runs its fallback through {@link Main}.
   */
  private static void negativeMissingConstructors() {
    // Direct emission: a Doc without constructor descriptors returns false
    // and leaves cons/statics untouched.
    try {
      DirectEmit emit = emitDirect(UNIT, INT_MOD, "integerAdd",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED), Map.of(), refFallback(0));
      check("w61: -missing-cons emits nothing", !emit.fired(), "fast path emitted");
      check("w61: -missing-cons no cons pollution",
          emit.cg().cons.isEmpty() && emit.cg().statics.isEmpty(),
          "cons=" + emit.cg().cons + " statics=" + emit.cg().statics);
    } catch (Throwable t) {
      check("w61: -missing-cons direct emission refuses", false, String.valueOf(t));
    }
    // In-memory pipeline: the module still compiles, links and runs its
    // fallback with a clean manifest (no constructors).
    try {
      Compiled cc = compileDoc(workerDoc(UNIT, INT_MOD, "integerAdd",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED), Map.of(), refFallback(0)));
      ClassModel cm = ClassFile.of().parse(cc.bytes());
      check("w61: -missing-cons entry emits nothing", countAnyBigNatInvoke(cm) == 0,
          "fast path emitted");
      String manifest = cc.cg().manifest(cc.order());
      Object parsed = Json.parse(manifest.getBytes(java.nio.charset.StandardCharsets.UTF_8));
      Object consObj = ((Map<?, ?>) parsed).get("constructors");
      check("w61: -missing-cons manifest clean",
          consObj instanceof List<?> l && l.isEmpty(), "constructors=" + consObj);
      Linked linked = linkEntry(cc, INT_MOD, "integerAdd", 2,
          List.of("lifted", "lifted"), List.of("lifted"));
      Object a = conInteger(BigInteger.valueOf(3));
      Fiber f = runWorker(linked, List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          new Object[] {a, conInteger(BigInteger.valueOf(4))}, new long[0]);
      check("w61: -missing-cons fallback runs", f.r[0] == a, "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w61: -missing-cons compiles and falls back", false, String.valueOf(t));
    }
    // Through Main.compile: prune the real Integer doc to one admitted
    // integerAdd with an identity body and no constructor descriptors.
    try {
      java.nio.file.Path real = locatePinnedJstg("GHC.Internal.Bignum.Integer.jstg.json");
      if (real == null) {
        System.out.println("SKIP w61: -missing-cons Main.compile (doc absent)");
        return;
      }
      Object parsed = Json.parse(Files.readAllBytes(real));
      @SuppressWarnings("unchecked")
      Map<String, Object> parsedRoot = (Map<String, Object>) parsed;
      @SuppressWarnings("unchecked")
      List<Object> bindings = (List<Object>) parsedRoot.get("bindings");
      Map<String, Object> kept = null;
      for (Object item : bindings) {
        if (!(item instanceof Map<?, ?> m) || !"bind".equals(m.get("kind"))) {
          continue;
        }
        @SuppressWarnings("unchecked")
        List<Object> binds = (List<Object>) m.get("binds");
        for (Object b : binds) {
          @SuppressWarnings("unchecked")
          Map<String, Object> bm = (Map<String, Object>) b;
          @SuppressWarnings("unchecked")
          Map<String, Object> binder = (Map<String, Object>) bm.get("binder");
          @SuppressWarnings("unchecked")
          Map<String, Object> id = (Map<String, Object>) binder.get("id");
          if ("integerAdd".equals(id.get("name"))) {
            @SuppressWarnings("unchecked")
            Map<String, Object> rhs = (Map<String, Object>) bm.get("rhs");
            @SuppressWarnings("unchecked")
            List<Object> formals = (List<Object>) rhs.get("args");
            @SuppressWarnings("unchecked")
            Map<String, Object> first = (Map<String, Object>) formals.get(0);
            Map<String, Object> app = new LinkedHashMap<>();
            app.put("args", List.of());
            app.put("e", "app");
            app.put("fun", first.get("id"));
            // Copy-on-write: the parsed maps may be unmodifiable.
            Map<String, Object> rhsCopy = new LinkedHashMap<>(rhs);
            rhsCopy.put("body", app);
            rhsCopy.put("free", List.of());
            Map<String, Object> bmCopy = new LinkedHashMap<>(bm);
            bmCopy.put("rhs", rhsCopy);
            @SuppressWarnings("unchecked")
            Map<String, Object> keptCopy = new LinkedHashMap<>((Map<String, Object>) m);
            kept = keptCopy;
            kept.put("binds", List.of(bmCopy));
            break;
          }
        }
        if (kept != null) {
          break;
        }
      }
      check("w61: -missing-cons pruned", kept != null, "no integerAdd bind");
      if (kept == null) {
        return;
      }
      Map<String, Object> root = new LinkedHashMap<>(parsedRoot);
      root.put("bindings", List.of(kept));
      root.put("constructors", List.of());
      java.nio.file.Path tmp =
          Files.createTempFile("w61-nocons-", ".jstg.json");
      try {
        Files.write(tmp, Json.render(root).getBytes(java.nio.charset.StandardCharsets.UTF_8));
        Map<String, byte[]> entries = Main.compile(List.of(tmp));
        long invokes = 0;
        for (Map.Entry<String, byte[]> e : entries.entrySet()) {
          if (e.getKey().endsWith(".class")) {
            invokes += countAnyBigNatInvoke(ClassFile.of().parse(e.getValue()));
          }
        }
        check("w61: -missing-cons Main.compile emits nothing", invokes == 0,
            "invokes=" + invokes);
      } finally {
        Files.deleteIfExists(tmp);
      }
    } catch (Throwable t) {
      check("w61: -missing-cons Main.compile compiles", false, String.valueOf(t));
    }
  }

}

