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
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 9-1 checks for the {@code bignum-arith-show} fast-path coverage in
 * {@link BigNatIntrinsic}: every JSTG worker the benchmark's
 * {@code arith} and {@code show} kernels execute must still resolve and emit
 * the {@link BigNatOps} fast path with the exact lanes, plus a direct
 * RTS-level replay of both kernels against a {@link BigInteger} oracle.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.compiler.Wave9BigNatIntrinsicCheck}.
 */
public final class Wave9BigNatIntrinsicCheck {
  private Wave9BigNatIntrinsicCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    checks = 0;
    benchmarkWorkers();
    negativeLanes();
    kernelReplay();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("Wave9BigNatIntrinsicCheck: " + checks + " checks passed");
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

  private static final Info T_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info T_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info T_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  private static final Info T_NS = Info.constructor("NS", 1, new byte[] {Abi.REP_WORD});
  private static final Info T_NB = Info.constructor("NB", 2, new byte[] {Abi.REP_REF});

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

  /** Fallback returning the {@code index}-th lifted formal (never the fast path). */
  private static java.util.function.Function<List<Binder>, Expr> refFallback(int index) {
    return formals -> new App(formals.get(index).id(), List.of());
  }

  private static Expr wordFallback() {
    return new LitE(new Lit("number", "word", "999999", null, null, null, null, null));
  }

  private static java.util.function.Function<List<Binder>, Expr> pairFallback() {
    return formals -> new ConE(conIdent(TYPES_MOD, "(#,#)"),
        List.of(new VarArg(formals.get(0).id()), new VarArg(formals.get(1).id())), List.of());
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
    byte[] bytes = ClassFile.of().build(ClassDesc.of("W91Emit"), clb -> {
      clb.withMethodBody("run",
          MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_int,
              ClassDesc.of("java.lang.Object"), ClassDesc.of("java.lang.Object"),
              java.lang.constant.ConstantDescs.CD_long),
          0,
          cob -> {
            try {
              Codegen.Method m =
                  cg.new Method(cob, Map.of(), Map.of(), LocalFunctions.of(cl.body()));
              for (Binder fx : cl.args()) {
                m.bind(fx);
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

  private record Worker(String table, String module, String jstg) {}

  /** The exact worker set the {@code bignum-arith-show} kernels execute. */
  private static List<Worker> benchmarkWorkerList() {
    List<Worker> out = new ArrayList<>();
    for (String w : new String[] {"integerAdd", "integerSub", "integerMul", "integerQuot",
        "integerRem", "integerDiv", "integerMod", "integerQuotRem#", "integerDivMod#",
        "integerShiftL#"}) {
      out.add(new Worker("INT_OPS", INT_MOD, w));
    }
    for (String w : new String[] {"naturalAdd", "naturalMul", "naturalQuot", "naturalRem",
        "naturalQuotRem#"}) {
      out.add(new Worker("NAT_OPS", NAT_MOD, w));
    }
    out.add(new Worker("SHOW_OPS", SHOW_MOD, "$fShowInteger_integerToString'"));
    out.add(new Worker("SHOW_OPS", SHOW_MOD, "$w$cshowsPrec2"));
    out.add(new Worker("BIGNAT_EXTRA", BIGNAT_MOD, "bigNatCompare"));
    out.add(new Worker("BIGNAT_EXTRA", BIGNAT_MOD, "bigNatCompareWord#"));
    return out;
  }

  private record Spec(String rtsMethod, List<String> params, List<String> results, List<String> extras) {}

  private static Spec readSpec(String table, String jstg) throws Exception {
    java.lang.reflect.Field tableField = BigNatIntrinsic.class.getDeclaredField(table);
    tableField.setAccessible(true);
    Object tableObj = tableField.get(null);
    if (!(tableObj instanceof Map<?, ?> ops)) {
      throw new IllegalStateException(table + " is not a map");
    }
    Object spec = ops.get(jstg);
    if (spec == null) {
      throw new IllegalStateException(table + " has no " + jstg);
    }
    java.lang.reflect.Method mMethod = spec.getClass().getMethod("method");
    java.lang.reflect.Method mParams = spec.getClass().getMethod("params");
    java.lang.reflect.Method mResults = spec.getClass().getMethod("results");
    java.lang.reflect.Method mExtras = spec.getClass().getMethod("extras");
    mMethod.setAccessible(true);
    mParams.setAccessible(true);
    mResults.setAccessible(true);
    mExtras.setAccessible(true);
    List<String> params = new ArrayList<>();
    for (Object lane : (Object[]) mParams.invoke(spec)) {
      params.add(String.valueOf(lane));
    }
    List<String> results = new ArrayList<>();
    for (Object lane : (Object[]) mResults.invoke(spec)) {
      results.add(String.valueOf(lane));
    }
    List<String> extras = new ArrayList<>();
    for (Object lane : (Object[]) mExtras.invoke(spec)) {
      extras.add(String.valueOf(lane));
    }
    return new Spec((String) mMethod.invoke(spec), params, results, extras);
  }

  private static java.util.function.Function<List<Binder>, Expr> fallbackFor(
      List<Rep> args, List<Rep> res, Map<String, Constructor> cons) {
    if (res.size() == 2) {
      return pairFallback();
    }
    if (res.size() == 1 && res.get(0) == Rep.LIFTED) {
      for (int i = 0; i < args.size(); i++) {
        if (args.get(i) == Rep.LIFTED) {
          return refFallback(i);
        }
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

  // --------------------------------- + benchmark worker emission coverage

  private static void benchmarkWorkers() {
    for (Worker w : benchmarkWorkerList()) {
      try {
        Spec spec = readSpec(w.table(), w.jstg());
        List<Rep> args = laneReps(spec.params());
        List<Rep> res = laneReps(spec.results());
        Map<String, Constructor> cons = consForExtras(spec.extras());
        if (res.size() == 2) {
          cons = union(cons, tupleCons());
        }
        DirectEmit emit = emitDirect(UNIT, w.module(), w.jstg(), args, res, cons,
            fallbackFor(args, res, cons));
        check("w91: emit " + w.jstg() + " fires", emit.fired(), "no fast path");
        if (!emit.fired()) {
          continue;
        }
        long invokes = 0;
        for (CodeElement el : emit.elements()) {
          if (el instanceof InvokeInstruction inv
              && inv.opcode() == Opcode.INVOKESTATIC
              && inv.owner().asInternalName().equals("ghcjvm/rts/BigNatOps")
              && inv.name().stringValue().equals(spec.rtsMethod())) {
            invokes++;
          }
        }
        check("w91: emit " + w.jstg() + " invokes " + spec.rtsMethod(), invokes == 1,
            "invokes=" + invokes);
        boolean hasIfeq = false;
        for (CodeElement el : emit.elements()) {
          if (el instanceof java.lang.classfile.instruction.BranchInstruction br
              && br.opcode() == Opcode.IFEQ) {
            hasIfeq = true;
          }
        }
        check("w91: emit " + w.jstg() + " ifeq fallback", hasIfeq, "no ifeq");
      } catch (Throwable t) {
        check("w91: emit " + w.jstg() + " shape", false, String.valueOf(t));
      }
    }
  }

  // --------------------------------- + negative lane/constructor rejection

  private static void negativeLanes() {
    // A lifted worker fed an unlifted lane must decline.
    try {
      Spec spec = readSpec("INT_OPS", "integerMod");
      List<Rep> args = List.of(Rep.UNLIFTED, Rep.LIFTED);
      List<Rep> res = laneReps(spec.results());
      DirectEmit emit = emitDirect(UNIT, INT_MOD, "integerMod", args, res,
          consForExtras(spec.extras()), fallbackFor(args, res, consForExtras(spec.extras())));
      check("w91: integerMod unlifted-lane declines", !emit.fired(), "fired");
    } catch (Throwable t) {
      check("w91: integerMod unlifted-lane shape", false, String.valueOf(t));
    }
    // A word-count worker fed an int count must decline.
    try {
      Spec spec = readSpec("INT_OPS", "integerShiftL#");
      List<Rep> args = List.of(Rep.LIFTED, Rep.INT);
      List<Rep> res = laneReps(spec.results());
      DirectEmit emit = emitDirect(UNIT, INT_MOD, "integerShiftL#", args, res,
          consForExtras(spec.extras()), fallbackFor(args, res, consForExtras(spec.extras())));
      check("w91: integerShiftL# int-count declines", !emit.fired(), "fired");
    } catch (Throwable t) {
      check("w91: integerShiftL# int-count shape", false, String.valueOf(t));
    }
    // A missing constructor descriptor must decline without touching cons.
    try {
      Spec spec = readSpec("SHOW_OPS", "$w$cshowsPrec2");
      List<Rep> args = laneReps(spec.params());
      List<Rep> res = laneReps(spec.results());
      Map<String, Constructor> partial = new LinkedHashMap<>(showCons());
      partial.remove(conKey(TYPES_MOD, "C#"));
      DirectEmit emit = emitDirect(UNIT, SHOW_MOD, "$w$cshowsPrec2", args, res, partial,
          fallbackFor(args, res, partial));
      check("w91: cshowsPrec2 missing-C# declines", !emit.fired(), "fired");
    } catch (Throwable t) {
      check("w91: cshowsPrec2 missing-C# shape", false, String.valueOf(t));
    }
    // The boxed Ordering worker answers a lifted lane; a word lane declines.
    try {
      Spec spec = readSpec("BIGNAT_EXTRA", "bigNatCompare");
      List<Rep> args = laneReps(spec.params());
      List<Rep> res = List.of(Rep.WORD);
      DirectEmit emit = emitDirect(UNIT, BIGNAT_MOD, "bigNatCompare", args, res,
          consForExtras(spec.extras()), fallbackFor(args, res, consForExtras(spec.extras())));
      check("w91: bigNatCompare word-result declines", !emit.fired(), "fired");
    } catch (Throwable t) {
      check("w91: bigNatCompare word-result shape", false, String.valueOf(t));
    }
  }

  // --------------------------------- + benchmark kernel replay

  private static final Info INFO_CONS =
      Info.constructor(":", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info INFO_CHAR = Info.constructor("C#", 1, new byte[] {Abi.REP_WORD});

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(T_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(T_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(T_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static BigInteger decodeInteger(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1 w && c.info.tag == 1) {
      return BigInteger.valueOf(w.w0);
    }
    if (c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      if (c.info.tag == 2) {
        return mag;
      }
      if (c.info.tag == 3) {
        return mag.negate();
      }
    }
    throw new AssertionError("Wave9BigNatIntrinsicCheck: not an Integer: " + o);
  }

  private static String readChars(Object list, Object tail) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    for (int i = 0; i < 100000; i++) {
      if (cur == tail) {
        return sb.toString();
      }
      Con cell = BigNatOps.unwrapEvaluatedCon(cur);
      if (!(cell instanceof Con.R2 pair)) {
        throw new AssertionError("Wave9BigNatIntrinsicCheck: not a (:) cell");
      }
      Con c = BigNatOps.unwrapEvaluatedCon(pair.ref(0));
      if (!(c instanceof Con.W1)) {
        throw new AssertionError("Wave9BigNatIntrinsicCheck: not a C# cell");
      }
      sb.append((char) c.word(0));
      cur = pair.ref(1);
    }
    throw new AssertionError("Wave9BigNatIntrinsicCheck: char spine too long");
  }

  /** Direct replay of the Main.hs arith/show kernels through BigNatOps. */
  private static void kernelReplay() {
    // arithKernel(4096, 4, seed): one Integer add/mul/mod chain per round.
    for (long seed : new long[] {0L, 1L, 42L}) {
      BigInteger modulus = BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159));
      BigInteger accOracle = BigInteger.ZERO;
      Object acc = conInteger(BigInteger.ZERO);
      for (int r = 0; r < 4; r++) {
        // limb values mirror Main.hs (small multi-limb Integers).
        BigInteger xv = BigInteger.valueOf(Math.abs(seed) + 1)
            .multiply(BigInteger.valueOf(6364136223846793005L))
            .add(BigInteger.valueOf(r).multiply(BigInteger.valueOf(1442695040888963407L)))
            .add(new BigInteger("9E3779B97F4A7C15", 16));
        BigInteger yv = BigInteger.valueOf(Math.abs(seed + 104729) + 1)
            .multiply(BigInteger.valueOf(6364136223846793005L))
            .add(BigInteger.valueOf(r + 1).multiply(BigInteger.valueOf(1442695040888963407L)))
            .add(new BigInteger("9E3779B97F4A7C15", 16));
        accOracle = accOracle.add(xv.mod(modulus).multiply(yv.mod(modulus))).mod(modulus);
        Fiber f = new Fiber(1000, 1000, false);
        Object x = conInteger(xv);
        Object y = conInteger(yv);
        Object m = conInteger(modulus);
        check("w91: arith-x-" + seed + "-" + r,
            BigNatOps.integerMod(f, x, m, T_IS, T_IP, T_IN));
        Object xm = f.r[0];
        f = new Fiber(1000, 1000, false);
        check("w91: arith-y-" + seed + "-" + r,
            BigNatOps.integerMod(f, y, m, T_IS, T_IP, T_IN));
        Object ym = f.r[0];
        f = new Fiber(1000, 1000, false);
        check("w91: arith-mul-" + seed + "-" + r,
            BigNatOps.integerMul(f, xm, ym, T_IS, T_IP, T_IN));
        Object prod = f.r[0];
        f = new Fiber(1000, 1000, false);
        check("w91: arith-add-" + seed + "-" + r,
            BigNatOps.integerAdd(f, acc, prod, T_IS, T_IP, T_IN));
        Object sum = f.r[0];
        f = new Fiber(1000, 1000, false);
        check("w91: arith-mod-" + seed + "-" + r,
            BigNatOps.integerMod(f, sum, m, T_IS, T_IP, T_IN));
        acc = f.r[0];
        check("w91: arith-acc-" + seed + "-" + r, decodeInteger(acc).equals(accOracle));
      }
      // showKernel(4096, seed): rendering plus the folded digit sum.
      BigInteger v = BigInteger.TWO.pow(4096).add(BigInteger.valueOf(seed));
      Object n = conInteger(v);
      Object tail = new Object();
      Fiber f = new Fiber(1000, 1000, false);
      check("w91: show-" + seed, BigNatOps.cshowsPrec2(f, 0L, n, tail, INFO_CONS, INFO_CHAR));
      String rendered = readChars(f.r[0], tail);
      check("w91: show-digits-" + seed, rendered.equals(v.toString()));
      long want = 0;
      for (int i = 0; i < v.toString().length(); i++) {
        want += v.toString().charAt(i) - '0';
      }
      long got = 0;
      for (int i = 0; i < rendered.length(); i++) {
        got += rendered.charAt(i) - '0';
      }
      check("w91: show-sum-" + seed, got == want);
    }
  }
}
