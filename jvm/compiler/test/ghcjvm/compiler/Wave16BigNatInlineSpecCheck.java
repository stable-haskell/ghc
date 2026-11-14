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
import java.lang.classfile.Instruction;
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
 * Wave 16-4 checks for {@link BigNatIntrinsic}: the inline {@code IS}
 * bytecode speculation on the hot {@code Integer} workers (exact pinned
 * {@code ghc-internal} JSTG symbol names, module names, parameter lanes,
 * and return conventions), the {@code GHC.Internal.Real}
 * ({@code Data.Ratio}) {@code reduce} / {@code (%)} / {@code $wreduce} /
 * {@code $w%} intrinsics, and a direct RTS replay of the mapped entry
 * points against a {@link BigInteger} oracle.
 *
 * <p>For every covered worker the check asserts the intrinsic fires with
 * the exact lanes, the emitted entry block carries the {@code Con.W1}
 * + {@code Info}-identity speculation prelude (an {@code instanceof}
 * against {@code ghcjvm/rts/Con$W1} plus the {@code boxIS} seam for
 * arithmetic, {@code lcmp} for comparisons), the {@code BigNatOps} cold
 * path still emits exactly once with its {@code ifeq} fallback, and the
 * whole worker stays compact. Any deviation fails closed.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.compiler.Wave16BigNatInlineSpecCheck}.
 */
public final class Wave16BigNatInlineSpecCheck {
  private Wave16BigNatInlineSpecCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    checks = 0;
    inlineSpeculation();
    ratioIntrinsics();
    negativeShapes();
    rtsReplay();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("Wave16BigNatInlineSpecCheck: " + checks + " checks passed");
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
  private static final String REAL_MOD = "GHC.Internal.Real";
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

  private static Map<String, Constructor> ratioCons() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(conKey(REAL_MOD, ":%"),
        conDesc(REAL_MOD, ":%", 1, List.of(Rep.LIFTED, Rep.LIFTED)));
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
    byte[] bytes = ClassFile.of().build(ClassDesc.of("W16Emit"), clb -> {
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

  private record Spec(String rtsMethod, List<String> params, List<String> results,
      List<String> extras) {}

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

  private static boolean hasOpcode(List<CodeElement> els, Opcode op) {
    for (CodeElement el : els) {
      if (el instanceof Instruction ins && ins.opcode() == op) {
        return true;
      }
    }
    return false;
  }

  private static int countInvokes(List<CodeElement> els, String owner, String name) {
    int n = 0;
    for (CodeElement el : els) {
      if (el instanceof InvokeInstruction inv
          && inv.opcode() == Opcode.INVOKESTATIC
          && inv.owner().asInternalName().equals(owner)
          && inv.name().stringValue().equals(name)) {
        n++;
      }
    }
    return n;
  }

  // --------------------------------- + inline IS speculation emission

  private record IntWorker(String jstg, List<Rep> args, List<Rep> res, String cold) {}

  private static List<IntWorker> intWorkers() {
    List<Rep> ll = List.of(Rep.LIFTED, Rep.LIFTED);
    List<Rep> l = List.of(Rep.LIFTED);
    List<Rep> i = List.of(Rep.INT);
    List<IntWorker> out = new ArrayList<>();
    out.add(new IntWorker("integerAdd", ll, l, "integerAdd"));
    out.add(new IntWorker("integerSub", ll, l, "integerSub"));
    out.add(new IntWorker("integerMul", ll, l, "integerMul"));
    out.add(new IntWorker("integerNegate", l, l, "integerNegate"));
    out.add(new IntWorker("integerAbs", l, l, "integerAbs"));
    out.add(new IntWorker("integerEq#", ll, i, "integerEq"));
    out.add(new IntWorker("integerNe#", ll, i, "integerNe"));
    out.add(new IntWorker("integerLt#", ll, i, "integerLt"));
    out.add(new IntWorker("integerLe#", ll, i, "integerLe"));
    out.add(new IntWorker("integerGt#", ll, i, "integerGt"));
    out.add(new IntWorker("integerGe#", ll, i, "integerGe"));
    out.add(new IntWorker("integerEq", ll, l, "integerEqBoxed"));
    out.add(new IntWorker("integerNe", ll, l, "integerNeBoxed"));
    out.add(new IntWorker("integerLt", ll, l, "integerLtBoxed"));
    out.add(new IntWorker("integerLe", ll, l, "integerLeBoxed"));
    out.add(new IntWorker("integerGt", ll, l, "integerGtBoxed"));
    out.add(new IntWorker("integerGe", ll, l, "integerGeBoxed"));
    out.add(new IntWorker("integerCompare", ll, l, "integerCompare"));
    return out;
  }

  private static void inlineSpeculation() {
    Map<String, Constructor> cons = union(union(intCons(), boolCons()), ordCons());
    for (IntWorker w : intWorkers()) {
      try {
        Spec spec = readSpec("INT_OPS", w.jstg());
        List<String> wantParams = new ArrayList<>();
        for (Rep r : w.args()) {
          wantParams.add(r == Rep.LIFTED ? "LREF" : r == Rep.INT ? "INT" : "?");
        }
        List<String> wantRes = new ArrayList<>();
        for (Rep r : w.res()) {
          wantRes.add(r == Rep.LIFTED ? "LREF" : r == Rep.INT ? "INT" : "?");
        }
        check("w16: spec " + w.jstg() + " lanes",
            spec.params().equals(wantParams)
                && spec.results().equals(wantRes)
                && spec.rtsMethod().equals(w.cold()),
            spec.toString());
        DirectEmit emit = emitDirect(UNIT, INT_MOD, w.jstg(), w.args(), w.res(), cons,
            w.res().size() == 1 && w.res().get(0) == Rep.LIFTED
                ? refFallback(0) : formals -> new LitE(new Lit("number", "word", "999999",
                    null, null, null, null, null)));
        check("w16: emit " + w.jstg() + " fires", emit.fired(), "no fast path");
        if (!emit.fired()) {
          continue;
        }
        // The speculation prelude: a Con.W1 instanceof plus Info-identity
        // check feeding unboxed longs.
        check("w16: emit " + w.jstg() + " instanceof", hasOpcode(emit.elements(),
            Opcode.INSTANCEOF), "no instanceof");
        boolean arith = w.jstg().equals("integerAdd") || w.jstg().equals("integerSub")
            || w.jstg().equals("integerMul") || w.jstg().equals("integerNegate")
            || w.jstg().equals("integerAbs");
        boolean primCmp = w.jstg().endsWith("#");
        if (arith) {
          check("w16: emit " + w.jstg() + " boxIS seam",
              countInvokes(emit.elements(), "ghcjvm/rts/BigNatOps", "boxIS") == 1,
              "boxIS count");
        } else {
          check("w16: emit " + w.jstg() + " lcmp",
              hasOpcode(emit.elements(), Opcode.LCMP), "no lcmp");
        }
        if (w.jstg().equals("integerMul")) {
          check("w16: emit integerMul multiplyHigh",
              hasOpcode(emit.elements(), Opcode.INVOKESTATIC)
                  && countInvokes(emit.elements(), "java/lang/Math", "multiplyHigh") == 1,
              "no multiplyHigh");
        }
        // The BigNatOps cold path still emits exactly once with its ifeq
        // fallback into the normal STG body.
        check("w16: emit " + w.jstg() + " cold " + w.cold(),
            countInvokes(emit.elements(), "ghcjvm/rts/BigNatOps", w.cold()) == 1,
            "cold count");
        check("w16: emit " + w.jstg() + " ifeq fallback",
            hasOpcode(emit.elements(), Opcode.IFEQ), "no ifeq");
        // Compact under every ClassLimits method bound.
        check("w16: emit " + w.jstg() + " compact", emit.elements().size() < 600,
            "elements=" + emit.elements().size());
        if (primCmp) {
          // Int# answers land in the word register, never the ref register.
          check("w16: emit " + w.jstg() + " word result",
              hasOpcode(emit.elements(), Opcode.LASTORE), "no lastore");
        }
      } catch (Throwable t) {
        check("w16: emit " + w.jstg() + " shape", false, String.valueOf(t));
      }
    }
  }

  // --------------------------------- + Ratio intrinsic emission

  private static void ratioIntrinsics() {
    Map<String, Constructor> cons = union(intCons(), ratioCons());
    record RatioWorker(String jstg, List<Rep> args, List<Rep> res, String cold) {}
    List<RatioWorker> workers = List.of(
        new RatioWorker("reduce", List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED),
            List.of(Rep.LIFTED), "rationalReduce"),
        new RatioWorker("%", List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED),
            List.of(Rep.LIFTED), "rationalReduce"),
        new RatioWorker("$wreduce", List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED),
            List.of(Rep.LIFTED, Rep.LIFTED), "rationalReducePair"),
        new RatioWorker("$w%", List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED),
            List.of(Rep.LIFTED, Rep.LIFTED), "rationalReducePair"));
    for (RatioWorker w : workers) {
      try {
        Spec spec = readSpec("RATIO_OPS", w.jstg());
        check("w16: ratio spec " + w.jstg() + " lanes",
            spec.params().size() == 3 && spec.results().size() == w.res().size()
                && spec.rtsMethod().equals(w.cold()),
            spec.toString());
        Map<String, Constructor> wc = w.res().size() == 2 ? union(cons, tupleCons()) : cons;
        DirectEmit emit = emitDirect(UNIT, REAL_MOD, w.jstg(), w.args(), w.res(), wc,
            w.res().size() == 2 ? pairFallback() : refFallback(0));
        check("w16: ratio emit " + w.jstg() + " fires", emit.fired(), "no fast path");
        if (!emit.fired()) {
          continue;
        }
        check("w16: ratio emit " + w.jstg() + " cold " + w.cold(),
            countInvokes(emit.elements(), "ghcjvm/rts/BigNatOps", w.cold()) == 1,
            "cold count");
        check("w16: ratio emit " + w.jstg() + " ifeq fallback",
            hasOpcode(emit.elements(), Opcode.IFEQ), "no ifeq");
        check("w16: ratio emit " + w.jstg() + " compact",
            emit.elements().size() < 600, "elements=" + emit.elements().size());
      } catch (Throwable t) {
        check("w16: ratio emit " + w.jstg() + " shape", false, String.valueOf(t));
      }
    }
    // Unknown Real binders still decline.
    try {
      DirectEmit emit = emitDirect(UNIT, REAL_MOD, "reduceSaturating",
          List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED),
          union(intCons(), ratioCons()), refFallback(0));
      check("w16: ratio unknown declines", !emit.fired(), "fired");
    } catch (Throwable t) {
      check("w16: ratio unknown shape", false, String.valueOf(t));
    }
  }

  // --------------------------------- + negative emission shapes

  private static void negativeShapes() {
    Map<String, Constructor> cons = union(union(intCons(), boolCons()), ordCons());
    // An unlifted lane must decline.
    try {
      DirectEmit emit = emitDirect(UNIT, INT_MOD, "integerAdd",
          List.of(Rep.UNLIFTED, Rep.LIFTED), List.of(Rep.LIFTED), cons, refFallback(0));
      check("w16: integerAdd unlifted-lane declines", !emit.fired(), "fired");
    } catch (Throwable t) {
      check("w16: integerAdd unlifted-lane shape", false, String.valueOf(t));
    }
    // A missing IS descriptor must decline without touching cons
    // (the prelude needs the exact Integer IS Info even for primops).
    try {
      Map<String, Constructor> partial = union(boolCons(), ordCons());
      partial.putAll(intCons());
      partial.remove(conKey(INT_MOD, "IS"));
      DirectEmit emit = emitDirect(UNIT, INT_MOD, "integerEq#",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.INT), partial,
          formals -> new LitE(new Lit("number", "word", "999999",
              null, null, null, null, null)));
      check("w16: integerEq# missing-IS declines", !emit.fired(), "fired");
    } catch (Throwable t) {
      check("w16: integerEq# missing-IS shape", false, String.valueOf(t));
    }
    // A missing cold-path descriptor must decline.
    try {
      Map<String, Constructor> partial = new LinkedHashMap<>(intCons());
      partial.remove(conKey(INT_MOD, "IP"));
      DirectEmit emit = emitDirect(UNIT, INT_MOD, "integerAdd",
          List.of(Rep.LIFTED, Rep.LIFTED), List.of(Rep.LIFTED), partial, refFallback(0));
      check("w16: integerAdd missing-IP declines", !emit.fired(), "fired");
    } catch (Throwable t) {
      check("w16: integerAdd missing-IP shape", false, String.valueOf(t));
    }
  }

  // --------------------------------- + RTS replay of the mapped entry points

  private static Info linkedInfo(String name, int tag, byte[] reps, String[] sems) {
    // Plain semantic constructor: BigNatOps paths need only the semantic
    // tags (charge gating and closure-vs-payload meaning), never heap info.
    return Info.constructor(name, tag, reps, sems);
  }

  private static final Info T_IS =
      linkedInfo("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info T_IP =
      linkedInfo("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info T_IN =
      linkedInfo("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info T_RATIO = linkedInfo(":%", 1,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(T_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(T_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(T_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static BigInteger integerOf(Object c) {
    Con k = BigNatOps.unwrapEvaluatedCon(c);
    if (k instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    Con.R1 r = (Con.R1) k;
    BigInteger mag = BigNatOps.toBigInteger((ByteArray) r.r0);
    return k.info == T_IN ? mag.negate() : mag;
  }

  private static void rtsReplay() {
    // The exact RTS methods the new specs map to, replayed against BigInteger.
    BigInteger[][] vectors = {
      {BigInteger.valueOf(6L), BigInteger.valueOf(8L)},
      {BigInteger.valueOf(-6L), BigInteger.valueOf(8L)},
      {BigInteger.TEN.pow(30), BigInteger.TEN.pow(20).add(BigInteger.ONE)},
      {BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(7L)},
    };
    for (BigInteger[] nd : vectors) {
      BigInteger n = nd[0];
      BigInteger d = nd[1];
      BigInteger g = n.gcd(d);
      BigInteger rn = n.divide(g);
      BigInteger rd = d.divide(g);
      if (rd.signum() < 0) {
        rn = rn.negate();
        rd = rd.negate();
      }
      Fiber f = new Fiber(1000, 1000, false);
      String tag = "replay(" + n + "," + d + ")";
      check(tag + "-reduce",
          BigNatOps.rationalReduce(f, null, conInteger(n), conInteger(d),
              T_IS, T_IP, T_IN, T_RATIO));
      check(tag + "-reduce-value",
          f.r[0] instanceof Con.R2 r
              && integerOf(r.r0).equals(rn)
              && integerOf(r.r1).equals(rd));
      Fiber w = new Fiber(1000, 1000, false);
      check(tag + "-wreduce",
          BigNatOps.rationalReducePair(w, null, conInteger(n), conInteger(d),
              T_IS, T_IP, T_IN));
      check(tag + "-wreduce-value",
          integerOf(w.r[0]).equals(rn) && integerOf(w.r[1]).equals(rd));
    }
    // chargeBytes is visible to RTS intrinsics as a single final load
    // (W16-6: 8 * constructorSizeWords: one header word plus payload).
    check("replay-chargeBytes-IS", T_IS.chargeBytes == 16L);
    check("replay-chargeBytes-ratio", T_RATIO.chargeBytes == 24L);
  }
}
