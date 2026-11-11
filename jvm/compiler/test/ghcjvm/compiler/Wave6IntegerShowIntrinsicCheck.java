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
    fallbackRunsThroughRealEntryBlock();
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
  // firing through Codegen.entryBlock additionally needs the enclosing
  // instance made reachable (Codegen.java worktree); until then entryBlock
  // fails closed to the STG body (proved by fallbackRunsThroughRealEntryBlock
  // below) and the runtime semantics are proved by BigNatBridgePerfCheck.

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
            List<String> argv = new ArrayList<>();
            argv.add("Lghcjvm/rts/Fiber;");
            for (String lane : paramLanes) {
              argv.add(lane.equals("WORD") || lane.equals("INT") ? "J" : "Ljava/lang/Object;");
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
            long wantCons = extraLanes.stream()
                .filter(e -> !(e.equals("FALSE") || e.equals("TRUE") || e.equals("LT")
                    || e.equals("EQ") || e.equals("GT")))
                .count();
            long wantStatics = extraLanes.size() - wantCons;
            check("w61: emit " + jstg + " cons loads", consLoads == wantCons,
                "got=" + consLoads + " want=" + wantCons);
            check("w61: emit " + jstg + " statics loads", staticsLoads == wantStatics,
                "got=" + staticsLoads + " want=" + wantStatics);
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

  // ------------------------- + fallbacks through the real entry block

  /**
   * Compiles and links a worker through the real {@code Codegen.entryBlock}
   * path (which fails closed to the STG body until the enclosing instance is
   * made reachable) and asserts the fallback executes end to end.
   */
  private static Linked linkFallback(String module, String jstg, List<Rep> args, List<Rep> res,
      Map<String, Constructor> cons,
      java.util.function.Function<List<Binder>, Expr> fallback) throws Exception {
    Compiled cc = compileDoc(workerDoc(UNIT, module, jstg, args, res, cons, fallback));
    ClassModel cm = ClassFile.of().parse(cc.bytes());
    check("w61: fallback " + jstg + " emits nothing through entryBlock",
        countAnyBigNatInvoke(cm) == 0, "fast path emitted");
    return linkEntry(cc, module, jstg, args.size(), repNames(args), repNames(res));
  }

  private static void fallbackRunsThroughRealEntryBlock() {
    try {
      Linked quot = linkFallback(INT_MOD, "integerQuot",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          intCons(), refFallback(1));
      Object num = conInteger(BigInteger.valueOf(12345));
      Object den = conInteger(BigInteger.ZERO);
      Fiber f = runWorker(quot, List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          new Object[] {num, den}, new long[0]);
      check("w61: quot-zero falls back", f.r[0] == den, "r0=" + f.r[0]);
      Linked subT = linkFallback(NAT_MOD, "naturalSubThrow",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          natCons(), refFallback(0));
      Object small = conNatural(BigInteger.valueOf(3));
      Object bigN = conNatural(BigInteger.valueOf(4));
      f = runWorker(subT, List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          new Object[] {small, bigN}, new long[0]);
      check("w61: nsubthrow-under falls back", f.r[0] == small, "r0=" + f.r[0]);
      Linked toStr = linkFallback(SHOW_MOD, "$fShowInteger_integerToString'",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          showCons(), refFallback(1));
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
      Linked qr = linkFallback(NAT_MOD, "naturalQuotRem#",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED, Rep.LIFTED),
          union(natCons(), tupleCons()), pairFallback());
      Object some = conNatural(BigInteger.valueOf(99));
      Object zero = conNatural(BigInteger.ZERO);
      f = runWorker(qr, List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED, Rep.LIFTED),
          new Object[] {some, zero}, new long[0]);
      check("w61: nquotrem-zero falls back", f.r[0] == some && f.r[1] == zero,
          "r0=" + f.r[0] + " r1=" + f.r[1]);
      // A valid arithmetic input also falls back today (fail-closed): the
      // pipeline stays correct, just slow.
      Linked add = linkFallback(INT_MOD, "integerAdd",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          intCons(), refFallback(0));
      Object a = conInteger(BigInteger.valueOf(40));
      f = runWorker(add, List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          new Object[] {a, conInteger(BigInteger.valueOf(2))}, new long[0]);
      check("w61: add fail-closed fallback", f.r[0] == a, "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w61: fallbacks run through the real entry block", false, String.valueOf(t));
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
   * Fast-path emission inside real modules additionally needs the enclosing
   * {@code Codegen} instance made reachable (owned by the {@code Codegen.java}
   * worktree); the invoke counts below are recorded, not asserted, until that
   * wiring lands. Per-worker emission shape is asserted by
   * {@link #emissionShapes}.
   */
  private static void realDocsCompile() {
    record Doc(String module, String file) {}
    List<Doc> docs = List.of(
        new Doc(INT_MOD, "GHC.Internal.Bignum.Integer.jstg.json"),
        new Doc(NAT_MOD, "GHC.Internal.Bignum.Natural.jstg.json"),
        new Doc(SHOW_MOD, "GHC.Internal.Show.jstg.json"),
        new Doc(BIGNAT_MOD, "GHC.Internal.Bignum.BigNat.jstg.json"));
    for (Doc d : docs) {
      java.nio.file.Path path = locatePinnedJstg(d.file());
      if (path == null) {
        System.out.println("SKIP w61: real-doc compile (doc absent: " + d.file() + ")");
        continue;
      }
      try {
        Map<String, byte[]> entries = Main.compile(List.of(path));
        long invokes = 0;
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
          invokes += countAnyBigNatInvoke(cm);
        }
        System.out.println(
            "NOTE w61: real " + d.module() + " BigNatOps invokes=" + invokes
                + " (0 until the Codegen.java worktree wires the enclosing instance)");
      } catch (Throwable t) {
        check("w61: real " + d.module() + " compiles", false, String.valueOf(t));
      }
    }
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
            List.of(Rep.LIFTED, Rep.UNLIFTED), List.of(Rep.LIFTED), intCons(), refFallback(0)));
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

