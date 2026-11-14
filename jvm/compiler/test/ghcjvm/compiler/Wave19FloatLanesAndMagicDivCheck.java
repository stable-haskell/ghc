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
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 19 Track 1 check (TODO lines 92 + 98a, Compiler half): native JVM
 * {@code double}/{@code float} register lanes with {@code $pure} FP
 * admission, {@code Math.fma}/peepholes, {@code NativeMath}
 * {@code critical(false)}, constant-divisor magic multiply, and
 * monomorphised numeric conversions.
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>FP leaves (double arithmetic chain, float chain, fma, conversions)
 *   lower to {@code $pure} workers whose descriptors ride native
 *   {@code double}/{@code float} and whose bodies contain zero
 *   {@code longBitsToDouble}/{@code doubleToRawLongBits}/
 *   {@code intBitsToFloat}/{@code floatToRawIntBits} traffic (classfile
 *   scan), while running bit-exact against Java oracles.</li>
 *   <li>A self-recursive FP countdown is admitted to {@code $pureRec} with
 *   the native {@code (Fiber, long, double, int, int[]) -> double} shape,
 *   stays conversion-free, and runs exact shallow (one frame) and deep;
 *   a mutual-tail FP pair provably aborts past the depth bound into the
 *   exact explicit-stack fallback.</li>
 *   <li>{@code /##}/{@code divideFloat#} by exact binary powers rewrites to
 *   multiplication by the exact reciprocal (bit-identity swept over zeros,
 *   subnormals, infinities and NaN payloads); algebraic
 *   {@code *##}/{@code +##} is deliberately <em>not</em> fused (double
 *   rounding differs observably); explicit {@code fmaDouble#} lowers to
 *   {@code Math.fma}.</li>
 *   <li>Constant-divisor {@code quotInt#}/{@code remInt#} (magic multiply)
 *   and {@code quotWord#}/{@code remWord#} (pow2 shift/mask) are verified
 *   end-to-end and through emitted stubs against {@code ldiv}/
 *   {@code Math.floorDiv}/{@code floorMod} and unsigned division over the
 *   mandated edge matrix (0, -0.0 N/A for ints, MIN_VALUE, MAX_VALUE,
 *   negative dividends/divisors, powers of two, primes 3/5/7, 10/100 and
 *   their negations); emitted stubs contain no {@code LDIV}/{@code LREM}.
 *   Flooring helpers are verified the same way.</li>
 *   <li>Conversions ride single JVM instructions with no boxing; narrowing
 *   and {@code int64ToWord64#} stay bitwise identities.</li>
 *   <li>{@code NativeMath} stays fail-closed without the native profile and
 *   binds {@code critical(false)} with a safe fallback where available;
 *   accuracy is checked wherever the profile binds.</li>
 * </ul>
 */
public final class Wave19FloatLanesAndMagicDivCheck {
  private Wave19FloatLanesAndMagicDivCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    emission();
    pureRecFp();
    conversions();
    peepholes();
    magicDiv();
    nativeMath();
    perf();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ JSTG harness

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

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Lit doubleLit(double v) {
    // The Reader requires exactly 16 lowercase hexadecimal digits.
    return new Lit("double", null, null,
        String.format("%016x", Double.doubleToRawLongBits(v)), null, null, null, null);
  }

  private static Lit floatLit(float v) {
    // The Reader requires exactly 8 lowercase hexadecimal digits.
    return new Lit("float", null, null,
        String.format("%08x", Float.floatToRawIntBits(v) & 0xFFFF_FFFFL), null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> DOUBLE = List.of(Rep.DOUBLE);
  private static final List<Rep> FLOAT = List.of(Rep.FLOAT);

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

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

  private static Doc docOf(String module, List<Bind> binds, boolean rec) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), Map.of(),
        Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  private static List<MethodModel> pureMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      String name = m.methodName().stringValue();
      if (name.contains("$pure") && !name.contains("$pureRec")) {
        out.add(m);
      }
    }
    return out;
  }

  private static List<MethodModel> pureRecMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains("$pureRec")) {
        out.add(m);
      }
    }
    return out;
  }

  /** True when a non-worker method invokes a $pureRec worker. */
  private static boolean hasPureRecInvoke(byte[] bytes) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains("$pureRec")) {
        continue;
      }
      for (CodeElement el : codeOf(m)) {
        if (el instanceof java.lang.classfile.instruction.InvokeInstruction inv
            && inv.method().name().stringValue().contains("$pureRec")) {
          return true;
        }
      }
    }
    return false;
  }

  private static List<MethodModel> blockMethods(byte[] bytes, String entry) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().equals(entry)) {
        out.add(m);
      }
    }
    return out;
  }

  /** Opcode names of one method (every instruction element). */
  private static List<String> opcodes(MethodModel m) {
    List<String> out = new ArrayList<>();
    for (CodeElement el : codeOf(m)) {
      if (el instanceof Instruction i) {
        out.add(i.opcode().name());
      }
    }
    return out;
  }

  /** Count invokestatics of one owner class (internal name) in a method. */
  private static int countInvokes(MethodModel m, String ownerInternal, String name) {
    int n = 0;
    for (CodeElement el : codeOf(m)) {
      if (el instanceof InvokeInstruction inv
          && inv.method().owner().asInternalName().equals(ownerInternal)
          && (name == null || inv.method().name().stringValue().equals(name))) {
        n++;
      }
    }
    return n;
  }

  /** True when a method touches explicit-stack banks or calls into Fiber. */
  private static boolean methodTouchesBanks(MethodModel m) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof java.lang.classfile.instruction.FieldInstruction fi
          && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
        String n = fi.field().name().stringValue();
        if (n.equals("w") || n.equals("r") || n.equals("ws") || n.equals("rs")) {
          return true;
        }
      }
      if (el instanceof InvokeInstruction inv
          && inv.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
        return true;
      }
    }
    return false;
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w19: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w19: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  /** Link one compiled module through the production {@link Linker}. */
  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  /** Run to completion across scheduler-quantum yields; returns yield count. */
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

  private static Fiber runEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs,
      long fuel, int stackLimit) throws Exception {
    Fiber f = new Fiber(fuel, stackLimit, false);
    Info info = linkEntry(c, module, entry, arity, argReps, resultReps);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && !resultReps.get(0).equals("lifted");
    f.pushInfo(wordResult ? ghcjvm.rts.Stop.frame(1, 0) : ghcjvm.rts.Stop.frame(0, 1));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    runToDone(f);
    return f;
  }

  // ------------------------------------------------- 1: $pure FP admission

  private static OpE fp2(String name, Arg a, Arg b, List<Rep> res) {
    return new OpE(primop(name), List.of(a, b), res, null);
  }

  private static OpE fp1(String name, Arg a, List<Rep> res) {
    return new OpE(primop(name), List.of(a), res, null);
  }

  /** Double arithmetic leaf over a case-binder chain (lets stay ConRhs-only). */
  private static Bind arithDBind(String module) {
    Ident f = gid("u", module, "arithD");
    Ident x = lid("ax");
    Ident y = lid("ay");
    Ident s = lid("as");
    Ident p = lid("ap");
    Ident m = lid("am");
    Ident q = lid("aq");
    Ident n = lid("an");
    Expr done = new CaseE(fp2("<##", new VarArg(n), new LitArg(doubleLit(0.0)), INT),
        localBinder(lid("aw"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new LitE(doubleLit(1.0))),
            new Alt("default", null, null, List.of(), new App(n, List.of()))));
    Expr neg = new CaseE(fp1("negateDouble#", new VarArg(q), DOUBLE),
        localBinder(n, DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(), done)));
    Expr div = new CaseE(fp2("/##", new VarArg(m), new LitArg(doubleLit(2.0)), DOUBLE),
        localBinder(q, DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(), neg)));
    Expr sub = new CaseE(fp2("-##", new VarArg(p), new VarArg(x), DOUBLE),
        localBinder(m, DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(), div)));
    Expr mul = new CaseE(fp2("*##", new VarArg(s), new VarArg(y), DOUBLE),
        localBinder(p, DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(), sub)));
    Expr add = new CaseE(fp2("+##", new VarArg(x), new VarArg(y), DOUBLE),
        localBinder(s, DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(), mul)));
    return fun(f, List.of(localBinder(x, DOUBLE), localBinder(y, DOUBLE)), DOUBLE, add);
  }

  /** Float arithmetic leaf incl. fabs/sqrt and a comparison dispatch. */
  private static Bind arithFBind(String module) {
    Ident f = gid("u", module, "arithF");
    Ident x = lid("fx");
    Ident y = lid("fy");
    Ident s = lid("fs");
    Ident d = lid("fd");
    Ident p = lid("fp");
    Ident q = lid("fq");
    Ident n = lid("fn");
    Ident a = lid("fa");
    Ident r = lid("fr");
    Expr done = new CaseE(fp2("gtFloat#", new VarArg(r), new LitArg(floatLit(0.0f)), INT),
        localBinder(lid("fw"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(r, List.of())),
            new Alt("default", null, null, List.of(), new LitE(floatLit(0.0f)))));
    Expr sqrt = new CaseE(fp1("sqrtFloat#", new VarArg(a), FLOAT),
        localBinder(r, FLOAT), new AltType("prim", 0, null, Rep.FLOAT),
        List.of(new Alt("default", null, null, List.of(), done)));
    Expr fabs = new CaseE(fp1("fabsFloat#", new VarArg(n), FLOAT),
        localBinder(a, FLOAT), new AltType("prim", 0, null, Rep.FLOAT),
        List.of(new Alt("default", null, null, List.of(), sqrt)));
    Expr neg = new CaseE(fp1("negateFloat#", new VarArg(q), FLOAT),
        localBinder(n, FLOAT), new AltType("prim", 0, null, Rep.FLOAT),
        List.of(new Alt("default", null, null, List.of(), fabs)));
    Expr div = new CaseE(fp2("divideFloat#", new VarArg(p), new LitArg(floatLit(4.0f)), FLOAT),
        localBinder(q, FLOAT), new AltType("prim", 0, null, Rep.FLOAT),
        List.of(new Alt("default", null, null, List.of(), neg)));
    Expr mul = new CaseE(fp2("timesFloat#", new VarArg(d), new VarArg(y), FLOAT),
        localBinder(p, FLOAT), new AltType("prim", 0, null, Rep.FLOAT),
        List.of(new Alt("default", null, null, List.of(), div)));
    Expr sub = new CaseE(fp2("minusFloat#", new VarArg(s), new VarArg(x), FLOAT),
        localBinder(d, FLOAT), new AltType("prim", 0, null, Rep.FLOAT),
        List.of(new Alt("default", null, null, List.of(), mul)));
    Expr add = new CaseE(fp2("plusFloat#", new VarArg(x), new VarArg(y), FLOAT),
        localBinder(s, FLOAT), new AltType("prim", 0, null, Rep.FLOAT),
        List.of(new Alt("default", null, null, List.of(), sub)));
    return fun(f, List.of(localBinder(x, FLOAT), localBinder(y, FLOAT)), FLOAT, add);
  }

  /** Explicit-fma leaf (must stay a single-rounding Math.fma). */
  private static Bind fmaDBind(String module, String leaf, String op) {
    Ident f = gid("u", module, leaf);
    Ident x = lid(leaf + "x");
    Ident y = lid(leaf + "y");
    Ident z = lid(leaf + "z");
    return fun(f,
        List.of(localBinder(x, DOUBLE), localBinder(y, DOUBLE), localBinder(z, DOUBLE)),
        DOUBLE,
        new OpE(primop(op), List.of(new VarArg(x), new VarArg(y), new VarArg(z)), DOUBLE, null));
  }

  /** Driver threading three runtime doubles into an fma leaf. */
  private static Bind goFmaBind(String module, String go, String target) {
    Ident g = gid("u", module, go);
    Ident t = gid("u", module, target);
    Ident x = lid(go + "x");
    Ident y = lid(go + "y");
    Ident z = lid(go + "z");
    return fun(g, List.of(localBinder(x, DOUBLE), localBinder(y, DOUBLE), localBinder(z, DOUBLE)),
        DOUBLE, new App(t, List.of(new VarArg(x), new VarArg(y), new VarArg(z))));
  }

  /** Mainline entry computing the same fma primop (bit-lane reference form). */
  private static Bind entryFmaBind(String module, String entry, String op) {
    Ident f = gid("u", module, entry);
    Ident x = lid(entry + "x");
    Ident y = lid(entry + "y");
    Ident z = lid(entry + "z");
    return fun(f, List.of(localBinder(x, DOUBLE), localBinder(y, DOUBLE), localBinder(z, DOUBLE)),
        DOUBLE,
        new OpE(primop(op), List.of(new VarArg(x), new VarArg(y), new VarArg(z)), DOUBLE, null));
  }

  private static Bind goBind(String module, String go, String target, double a, double b) {
    // Top-level closures need at least one formal (function value, not CAF);
    // the dummy INT is ignored by the callee.
    Ident g = gid("u", module, go);
    Ident t = gid("u", module, target);
    Ident dum = lid("dum" + go);
    return fun(g, List.of(localBinder(dum, INT)), DOUBLE,
        new App(t, List.of(new LitArg(doubleLit(a)), new LitArg(doubleLit(b)))));
  }

  /**
   * A triple where single-rounding differs observably from double rounding,
   * so the fma checks below prove real fused semantics rather than an exact
   * case both spellings agree on.
   */
  private static long[] findFmaDivergent() {
    long[] cands = {0x3FF0000000000001L, 0x3FF0000000000002L, 0x3FF0000000000000L,
        0x4000000000000000L, 0x3FE0000000000000L, 0x3FF8000000000000L, 0xC000000000000000L,
        0x3F9999999999999AL, 0x4010000000000000L, 0x3FD0000000000000L, 0xBFF0000000000000L,
        0xBFF0000000000002L, 0xC00921FB54442D18L};
    for (long ab : cands) {
      for (long bb : cands) {
        for (long cb : cands) {
          double a = Double.longBitsToDouble(ab);
          double b = Double.longBitsToDouble(bb);
          double c = Double.longBitsToDouble(cb);
          if (Double.doubleToRawLongBits(Math.fma(a, b, c))
              != Double.doubleToRawLongBits(a * b + c)) {
            return new long[] {ab, bb, cb};
          }
        }
      }
    }
    throw new IllegalStateException("no divergent fma triple in the grid");
  }

  private static void emission() {
    try {
      String module = "W19E";
      String[] fmaOps = {"fmaddDouble#", "fmsubDouble#", "fnmaddDouble#", "fnmsubDouble#"};
      String[] fmaLeaf = {"fmaD", "fmsubD", "fnmaddD", "fnmsubD"};
      List<Bind> binds = new ArrayList<>();
      binds.add(arithDBind(module));
      binds.add(arithFBind(module));
      for (int i = 0; i < 4; i++) {
        binds.add(fmaDBind(module, fmaLeaf[i], fmaOps[i]));
        binds.add(goFmaBind(module, "go" + fmaLeaf[i], fmaLeaf[i]));
        binds.add(entryFmaBind(module, "e" + fmaLeaf[i], fmaOps[i]));
      }
      binds.add(goBind(module, "goArithD", "arithD", 1.5, 2.5));
      Ident daf = lid("dumgoArithF");
      binds.add(fun(gid("u", module, "goArithF"), List.of(localBinder(daf, INT)), FLOAT,
          new App(gid("u", module, "arithF"),
              List.of(new LitArg(floatLit(1.5f)), new LitArg(floatLit(2.0f))))));
      Compiled c = compileDoc(docOf(module, binds, false));
      checkLoader(c, "FP leaf module");
      List<MethodModel> pures = pureMethods(c.bytes());
      check("w19: six FP $pure workers emitted", pures.size() == 6, "n=" + pures.size());
      // Workers are named by block label, so they are told apart by shape:
      // the 4-arg all-double workers are the fma family, the 3-arg double
      // one arithD, the 3-arg float one arithF.
      for (MethodModel w : pures) {
        String name = w.methodName().stringValue();
        int params = w.methodTypeSymbol().parameterCount();
        String ret = w.methodTypeSymbol().returnType().descriptorString();
        boolean isDoubleWorker = "D".equals(ret);
        java.lang.constant.MethodTypeDesc want;
        if (params == 4 && isDoubleWorker) {
          want = FloatLaneLowering.workerMt(
              List.of(Rep.DOUBLE, Rep.DOUBLE, Rep.DOUBLE), Rep.DOUBLE);
        } else if (params == 3 && isDoubleWorker) {
          want = FloatLaneLowering.workerMt(List.of(Rep.DOUBLE, Rep.DOUBLE), Rep.DOUBLE);
        } else if (params == 3 && "F".equals(ret)) {
          want = FloatLaneLowering.workerMt(List.of(Rep.FLOAT, Rep.FLOAT), Rep.FLOAT);
        } else {
          check("w19: $pure " + name + " has a known worker shape", false,
              "params=" + params + " ret=" + ret);
          continue;
        }
        check("w19: $pure " + name + " descriptor is the native worker shape",
            w.methodTypeSymbol().equals(want),
            "got=" + w.methodTypeSymbol() + " want=" + want);
        check("w19: $pure " + name + " touches no explicit-stack banks",
            !methodTouchesBanks(w), "touches banks");
        int doubleConvs = countInvokes(w, "java/lang/Double", null);
        int floatConvs = countInvokes(w, "java/lang/Float", null);
        check("w19: $pure " + name + " has zero bit-lane conversions",
            doubleConvs == 0 && floatConvs == 0,
            "double=" + doubleConvs + " float=" + floatConvs);
        List<String> ops = opcodes(w);
        // W19-1: end-to-end native lanes means values enter from native
        // locals and leave native, with every op on the lane: chain
        // workers spill case binders (DSTORE/FSTORE), while straight-line
        // explicit-fma leaves keep everything on the stack and lower to
        // the single-rounding Math.fma both paths already verified above.
        boolean laneArith = ops.contains("DADD") || ops.contains("DSUB")
            || ops.contains("DMUL") || ops.contains("DDIV")
            || ops.contains("DNEG") || ops.contains("DCMPG")
            || ops.contains("DCMPL") || ops.contains("FADD")
            || ops.contains("FSUB") || ops.contains("FMUL")
            || ops.contains("FDIV") || ops.contains("FNEG")
            || ops.contains("FCMPG") || ops.contains("FCMPL");
        boolean fmaCall = countInvokes(w, "java/lang/Math", "fma") > 0;
        if (isDoubleWorker) {
          check("w19: $pure " + name + " uses native double locals",
              ops.contains("DLOAD") && ops.contains("DRETURN")
                  && (laneArith || fmaCall),
              String.valueOf(ops));
        } else {
          check("w19: $pure " + name + " uses native float locals",
              ops.contains("FLOAD") && ops.contains("FRETURN")
                  && (laneArith || fmaCall),
              String.valueOf(ops));
        }
      }
      // arithD(1.5, 2.5): s=4.0 p=10.0 m=8.5 q=4.25 n=-4.25 -> 1.0.
      Fiber d = runEntry(c, module, "goArithD", 1, List.of("int"), List.of("double"),
          new long[] {0L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w19: arithD chain is exact",
          d.w[0] == Double.doubleToRawLongBits(1.0), "w0=" + Long.toHexString(d.w[0]));
      // arithF(1.5f, 2.0f): 3.5 2.0 4.0 1.0 -1.0 1.0 1.0 -> gt -> 1.0f.
      Fiber f = runEntry(c, module, "goArithF", 1, List.of("int"), List.of("float"),
          new long[] {0L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w19: arithF chain is exact",
          (int) f.w[0] == Float.floatToRawIntBits(1.0f), "w0=" + Long.toHexString(f.w[0]));
      // Fused semantics, differentially: the divergent triple separates
      // single rounding (worker + mainline) from double rounding (naive).
      long[] tri = findFmaDivergent();
      double tx = Double.longBitsToDouble(tri[0]);
      double ty = Double.longBitsToDouble(tri[1]);
      double tz = Double.longBitsToDouble(tri[2]);
      check("w19: divergent triple really diverges",
          Double.doubleToRawLongBits(Math.fma(tx, ty, tz))
              != Double.doubleToRawLongBits(tx * ty + tz),
          "triple=" + Long.toHexString(tri[0]));
      long[] expect = {Double.doubleToRawLongBits(Math.fma(tx, ty, tz)),
          Double.doubleToRawLongBits(Math.fma(tx, ty, -tz)),
          Double.doubleToRawLongBits(-Math.fma(tx, ty, -tz)),
          Double.doubleToRawLongBits(-Math.fma(tx, ty, tz))};
      boolean fmaExact = true;
      for (int i = 0; i < 4; i++) {
        Fiber w = runEntry(c, module, "go" + fmaLeaf[i], 3,
            List.of("double", "double", "double"), List.of("double"),
            new long[] {tri[0], tri[1], tri[2]}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
        Fiber e = runEntry(c, module, "e" + fmaLeaf[i], 3,
            List.of("double", "double", "double"), List.of("double"),
            new long[] {tri[0], tri[1], tri[2]}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
        // Native-lane $pure and bit-lane mainline agree with each other and
        // with the single-rounding oracle (not with naive double rounding).
        if (w.w[0] != expect[i] || e.w[0] != expect[i]) {
          fmaExact = false;
        }
      }
      check("w19: all four fma rows fuse exactly on the divergent triple", fmaExact,
          "mismatch");
      boolean hasFma = false;
      for (MethodModel w : pures) {
        if (countInvokes(w, "java/lang/Math", "fma") > 0) {
          hasFma = true;
        }
      }
      check("w19: explicit fma lowers to Math.fma", hasFma, "no Math.fma in $pure");
    } catch (Throwable t) {
      check("w19: FP $pure emission", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 2: $pureRec FP countdown

  /** sumD n acc = n==0 ? acc : sumD (n-1) (acc + int2Double# n). */
  private static Bind sumDBind(String module) {
    Ident f = gid("u", module, "sumD");
    Ident n = lid("sn");
    Ident acc = lid("sa");
    Ident n1 = lid("sn1");
    Ident dn = lid("sdn");
    Ident acc1 = lid("sa1");
    Expr rec = new App(f, List.of(new VarArg(n1), new VarArg(acc1)));
    Expr branch = new CaseE(fp2("==#", new VarArg(n), new LitArg(intLit("0")), INT),
        localBinder(lid("sw"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), rec)));
    Expr accStep = new CaseE(fp2("+##", new VarArg(acc), new VarArg(dn), DOUBLE),
        localBinder(acc1, DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(), branch)));
    Expr conv = new CaseE(fp1("int2Double#", new VarArg(n), DOUBLE),
        localBinder(dn, DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(), accStep)));
    Expr dec = new CaseE(fp2("-#", new VarArg(n), new LitArg(intLit("1")), INT),
        localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), conv)));
    return fun(f, List.of(localBinder(n, INT), localBinder(acc, DOUBLE)), DOUBLE, dec);
  }

  private static double sumDRef(long n) {
    double acc = 0.0;
    for (long i = 1; i <= n; i++) {
      acc += (double) i;
    }
    return acc;
  }

  private static void pureRecFp() {
    try {
      String module = "W19R";
      List<Bind> rbinds = new ArrayList<>();
      rbinds.add(sumDBind(module));
      Ident rg = lid("g");
      rbinds.add(fun(gid("u", module, "goSumD"), List.of(localBinder(rg, INT)), DOUBLE,
          new App(gid("u", module, "sumD"),
              List.of(new VarArg(rg), new LitArg(doubleLit(0.0))))));
      Compiled c = compileDoc(docOf(module, rbinds, true));
      checkLoader(c, "FP $pureRec module");
      List<MethodModel> recs = pureRecMethods(c.bytes());
      check("w19: one FP $pureRec worker emitted", recs.size() == 1, "n=" + recs.size());
      if (!recs.isEmpty()) {
        MethodModel w = recs.get(0);
        check("w19: $pureRec sumD returns native double",
            "D".equals(w.methodTypeSymbol().returnType().descriptorString()),
            String.valueOf(w.methodTypeSymbol().returnType()));
        check("w19: $pureRec sumD has (Fiber, long, double, depth, abort) shape",
            w.methodTypeSymbol().parameterCount() == 5
                && "J".equals(w.methodTypeSymbol().parameterType(1).descriptorString())
                && "D".equals(w.methodTypeSymbol().parameterType(2).descriptorString()),
            "params=" + w.methodTypeSymbol());
        check("w19: $pureRec sumD is conversion-free",
            countInvokes(w, "java/lang/Double", null) == 0
                && countInvokes(w, "java/lang/Float", null) == 0,
            "bit conversions present");
        List<String> ops = opcodes(w);
        check("w19: $pureRec sumD uses native double locals",
            ops.contains("DLOAD") && ops.contains("DSTORE"), String.valueOf(ops));
      }
      Fiber s10 = runEntry(c, module, "goSumD", 1, List.of("int"), List.of("double"),
          new long[] {100L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w19: sumD(100) is exact",
          s10.w[0] == Double.doubleToRawLongBits(sumDRef(100)), "w0=" + s10.w[0]);
      check("w19: sumD(100) stays inside $pureRec (one frame)",
          s10.framesPushed == 1, "framesPushed=" + s10.framesPushed);
      Fiber deep = runEntry(c, module, "goSumD", 1, List.of("int"), List.of("double"),
          new long[] {500000L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 22);
      check("w19: sumD(500000) stays exact at depth (self-tail loop-back)",
          deep.w[0] == Double.doubleToRawLongBits(sumDRef(500000)), "w0=" + deep.w[0]);
      // Mutual-tail FP pair: depth exhausts past 64, the abort block runs,
      // and the root callsite falls back to the explicit stack exactly.
      String module2 = "W19M";
      List<Bind> mbinds = new ArrayList<>();
      mbinds.add(evBind(module2, "evA", "evB", 1.0));
      mbinds.add(evBind(module2, "evB", "evA", 2.0));
      // W19-1: the driver wraps the call in a case (mirroring Wave16's
      // goBind) so the callsite is non-tail and the root engages the
      // depth-bounded $pureRec worker; a bare tail App would return to
      // the dispatcher and never touch $pureRec.
      Ident mh = lid("h");
      Ident rh = lid("rh");
      mbinds.add(fun(gid("u", module2, "goEvA"), List.of(localBinder(mh, INT)), DOUBLE,
          new CaseE(new App(gid("u", module2, "evA"), List.of(new VarArg(mh))),
              localBinder(rh, DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE),
              List.of(new Alt("default", null, null, List.of(), new App(rh, List.of()))))));
      Compiled c2 = compileDoc(docOf(module2, mbinds, true));
      checkLoader(c2, "mutual FP $pureRec module");
      check("w19: two FP $pureRec workers emitted (mutual pair)",
          pureRecMethods(c2.bytes()).size() == 2,
          "n=" + pureRecMethods(c2.bytes()).size());
      check("w19: mutual driver invokes $pureRec",
          hasPureRecInvoke(c2.bytes()), "no $pureRec call");
      boolean allMut = true;
      for (long n = 0; n <= 25; n++) {
        Fiber fe = runEntry(c2, module2, "goEvA", 1, List.of("int"), List.of("double"),
            new long[] {n}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
        double want = (n % 2 == 0) ? 1.0 : 2.0;
        if (fe.w[0] != Double.doubleToRawLongBits(want)) {
          allMut = false;
        }
      }
      check("w19: mutual FP pair exact over 0..25", allMut, "mismatch");
      Fiber m200 = runEntry(c2, module2, "goEvA", 1, List.of("int"), List.of("double"),
          new long[] {200L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w19: mutual FP(200) exact past the depth bound",
          m200.w[0] == Double.doubleToRawLongBits(1.0), "w0=" + m200.w[0]);
      check("w19: mutual FP(200) falls back to the explicit stack",
          m200.framesPushed > 1, "framesPushed=" + m200.framesPushed);
    } catch (Throwable t) {
      check("w19: FP $pureRec", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 4: FP peepholes

  private static Bind divEntry(String module, String name, String op, Lit divisor, List<Rep> lane) {
    Ident f = gid("u", module, name);
    Ident x = lid(name + "x");
    return fun(f, List.of(localBinder(x, lane)), lane,
        new OpE(primop(op), List.of(new VarArg(x), new LitArg(divisor)), lane, null));
  }

  // W19-1: $direct entries keep FP literals in the long lane and convert
  // at the ABI boundary, so a rewritten reciprocal also appears as raw
  // bits in an ldc2_w (long) or ldc (int) rather than a Double/Float
  // constant. Both spellings prove the value materialized.
  private static boolean hasConstDouble(List<MethodModel> methods, double v) {
    long bits = Double.doubleToRawLongBits(v);
    for (MethodModel m : methods) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof java.lang.classfile.instruction.ConstantInstruction ci) {
          if (ci.constantValue() instanceof Double d && d == v) {
            return true;
          }
          if (ci.constantValue() instanceof Long l && l == bits) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static boolean hasConstFloat(List<MethodModel> methods, float v) {
    int bits = Float.floatToRawIntBits(v);
    for (MethodModel m : methods) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof java.lang.classfile.instruction.ConstantInstruction ci) {
          if (ci.constantValue() instanceof Float f && f == v) {
            return true;
          }
          if (ci.constantValue() instanceof Integer i && i == bits) {
            return true;
          }
          // W19-1: float literals can also ride the long lane (ldc2_w
          // plus L2I); only the low 32 bits matter to L2I.
          if (ci.constantValue() instanceof Long l
              && (l & 0xFFFF_FFFFL) == (bits & 0xFFFF_FFFFL)) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static boolean anyOp(List<MethodModel> methods, String op) {
    for (MethodModel m : methods) {
      if (opcodes(m).contains(op)) {
        return true;
      }
    }
    return false;
  }

  // W19-1: straight-line leaf bodies live in the b<N>$direct entries
  // (the b<N> blocks only dispatch); scan the entries, not the blocks.
  private static List<MethodModel> entryBlocks(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      String name = m.methodName().stringValue();
      if (name.matches("b\\d+\\$direct")) {
        out.add(m);
      }
    }
    return out;
  }

  private static void peepholes() {
    try {
      String module = "W19P";
      Compiled c = compileDoc(docOf(module,
          List.of(divEntry(module, "halfD", "/##", doubleLit(2.0), DOUBLE),
              divEntry(module, "thirdD", "/##", doubleLit(3.0), DOUBLE),
              divEntry(module, "twiceD", "*##", doubleLit(2.0), DOUBLE),
              divEntry(module, "halfF", "divideFloat#", floatLit(0.5f), FLOAT),
              divEntry(module, "thirdF", "divideFloat#", floatLit(3.0f), FLOAT)),
          false));
      checkLoader(c, "peephole module");
      List<MethodModel> blocks = entryBlocks(c.bytes());
      long ddiv = blocks.stream().filter(b -> opcodes(b).contains("DDIV")).count();
      long dmul = blocks.stream().filter(b -> opcodes(b).contains("DMUL")).count();
      check("w19: exactly one entry keeps DDIV (/## 3.0)", ddiv == 1, "ddiv=" + ddiv);
      check("w19: two entries ride DMUL (/## 2.0 fused, *## 2.0 kept)", dmul == 2,
          "dmul=" + dmul);
      check("w19: /## 2.0 materializes the 0.5 reciprocal", hasConstDouble(blocks, 0.5),
          "no ldc 0.5");
      check("w19: no entry is rewritten to an FP add (conservative *2.0)",
          !anyOp(blocks, "DADD"), "DADD present");
      long fdiv = blocks.stream().filter(b -> opcodes(b).contains("FDIV")).count();
      long fmul = blocks.stream().filter(b -> opcodes(b).contains("FMUL")).count();
      check("w19: divideFloat# 0.5f rewrites to FMUL (fdiv=1, fmul=1)",
          fdiv == 1 && fmul == 1, "fdiv=" + fdiv + " fmul=" + fmul);
      check("w19: divideFloat# 0.5f materializes the 2.0 reciprocal",
          hasConstFloat(blocks, 2.0f), "no ldc 2.0f");
      // Exactness of the rewritten shapes.
      Fiber h = runEntry(c, module, "halfD", 1, List.of("double"), List.of("double"),
          new long[] {Double.doubleToRawLongBits(8.0)}, new Object[0],
          Abi.DEFAULT_FUEL, 1 << 20);
      check("w19: /## 2.0 shape is exact",
          h.w[0] == Double.doubleToRawLongBits(4.0), "w0=" + Long.toHexString(h.w[0]));
      // Bit-identity sweep: x/pow2 == x*(1/pow2) for every edge bit pattern.
      long[] dEdges = {0x0000000000000000L, 0x8000000000000000L, 0x0000000000000001L,
          0x000FFFFFFFFFFFFFL, 0x0010000000000000L, 0x7FEFFFFFFFFFFFFFL,
          0x7FF0000000000000L, 0xFFF0000000000000L, 0x7FF8000000000000L,
          0x7FF8000000000001L, 0x7FFC000000000001L, 0xFFF8000000000001L,
          0x7FF0000000000001L, 0x3FF0000000000000L, 0xBFF0000000000000L,
          0x4000000000000000L, 0xC00921FB54442D18L, 0x0000000000000002L,
          0x8000000000000001L, 0x7FF7FFFFFFFFFFFFL};
      double[] pows = {0.5, 0.25, 2.0, 4.0, 0.125, 1024.0};
      boolean dIdent = true;
      for (long xb : dEdges) {
        double x = Double.longBitsToDouble(xb);
        for (double p : pows) {
          long viaDiv = Double.doubleToRawLongBits(x / p);
          long viaMul = Double.doubleToRawLongBits(x * (1.0 / p));
          if (viaDiv != viaMul) {
            dIdent = false;
          }
        }
      }
      check("w19: /2^k is bit-identical to *2^-k (double edges)", dIdent, "mismatch");
      int[] fEdges = {0x00000000, 0x80000000, 0x00000001, 0x007FFFFF, 0x00800000,
          0x7F7FFFFF, 0x7F800000, 0xFF800000, 0x7FC00000, 0x7FC00001, 0xFFC00001,
          0x7F800001, 0x3F800000, 0xBF800000, 0x40000000, 0xC49A4000, 0x00000002,
          0x80000001, 0x7F7FFFFF};
      float[] fPows = {0.5f, 0.25f, 2.0f, 4.0f, 0.125f, 1024.0f};
      boolean fIdent = true;
      for (int xb : fEdges) {
        float x = Float.intBitsToFloat(xb);
        for (float p : fPows) {
          int viaDiv = Float.floatToRawIntBits(x / p);
          int viaMul = Float.floatToRawIntBits(x * (1.0f / p));
          if (viaDiv != viaMul) {
            fIdent = false;
          }
        }
      }
      check("w19: /2^k is bit-identical to *2^-k (float edges)", fIdent, "mismatch");
    } catch (Throwable t) {
      check("w19: FP peepholes", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 5: magic division

  private static final long[] MAGIC_DIVISORS = {1L, -1L, 2L, -2L, 3L, -3L, 5L, -5L, 7L, -7L,
      10L, -10L, 100L, -100L, 4L, -4L, 8L, -8L, 16L, -16L, 64L, -64L, 6L, 9L, 13L, 17L, 31L,
      33L, 63L, 65L, 127L, 128L, 1000L, 1000003L, -999983L, 2147483647L, -2147483648L,
      Long.MAX_VALUE, Long.MIN_VALUE + 1, -Long.MAX_VALUE, Long.MIN_VALUE, (1L << 40),
      -(1L << 40), (1L << 33) + 3, -((1L << 33) + 3), 4294967295L, 4294967297L, 15L, -15L};

  private static final long[] WORD_POW2_DIVISORS = {1L, 2L, 4L, 8L, 16L, 256L, 1L << 32,
      Long.MIN_VALUE};

  private static long[] dividends() {
    long[] edges = {0L, 1L, -1L, 2L, -2L, Long.MIN_VALUE, Long.MAX_VALUE, Long.MIN_VALUE + 1,
        Long.MAX_VALUE - 1, 3L, -3L, 7L, -7L, 100L, -100L, 255L, -256L, (1L << 32), -(1L << 32),
        (1L << 33) + 3, 999983L * 999983L, -999983L * 999983L};
    long[] out = new long[edges.length + 250];
    System.arraycopy(edges, 0, out, 0, edges.length);
    long lcg = 0x123456789ABCDEFL;
    for (int i = edges.length; i < out.length; i++) {
      lcg = lcg * 6364136223846793005L + 1442695040888963407L;
      out[i] = lcg ^ (lcg >>> 29);
    }
    return out;
  }

  private interface SlotEmitter {
    void emit(CodeBuilder cb, int numSlot, long d, int resSlot);
  }

  private static MethodHandle stubFor(String tag, long d, SlotEmitter emitter) throws Throwable {
    ClassDesc owner = ClassDesc.of("ghcjvm.compiler.W19MagicStub");
    byte[] bytes = ClassFile.of().build(owner, clb -> clb.withMethodBody(tag,
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          // The dividend rides slot 0; scratch lives above the args.
          emitter.emit(cb, 0, d, 2);
          cb.lload(2);
          cb.lreturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("stub " + tag + " fails verification");
    }
    // The transform must not reinvent division: no LDIV/LREM anywhere.
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      List<String> ops = opcodes(m);
      if (ops.contains("LDIV") || ops.contains("LREM")) {
        throw new IllegalStateException("stub " + tag + " still divides: " + ops);
      }
    }
    MethodHandles.Lookup lookup =
        MethodHandles.lookup().defineHiddenClass(bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return lookup.findStatic(lookup.lookupClass(), tag, MethodType.methodType(long.class, long.class));
  }

  private static void magicDiv() {
    try {
      long[] divs = dividends();
      int quotFails = 0;
      int remFails = 0;
      int divFails = 0;
      int modFails = 0;
      List<String> samples = new ArrayList<>();
      for (long d : MAGIC_DIVISORS) {
        final long dd = d;
        MethodHandle q = stubFor("q" + Long.toUnsignedString(d) + "_" + (d < 0 ? "n" : "p"), d,
            (cb, num, div, res) -> EmitterSupport.emitQuotIntConst(cb, num, div, res));
        MethodHandle r = stubFor("r" + Long.toUnsignedString(d) + "_" + (d < 0 ? "n" : "p"), d,
            (cb, num, div, res) -> {
              int tmp = res + 2;
              EmitterSupport.emitRemIntConst(cb, num, div, res, tmp);
            });
        // Flooring needs three scratch slots past the result.
        MethodHandle fd = stubFor("d" + Long.toUnsignedString(d) + "_" + (d < 0 ? "n" : "p"), d,
            (cb, num, div, res) -> EmitterSupport.emitDivIntConst(cb, num, div, res, res + 2,
                res + 4, res + 6));
        MethodHandle fm = stubFor("m" + Long.toUnsignedString(d) + "_" + (d < 0 ? "n" : "p"), d,
            (cb, num, div, res) -> EmitterSupport.emitModIntConst(cb, num, div, res, res + 2,
                res + 4, res + 6));
        long[] specials = {dd, -dd, dd + 1, dd - 1, -dd + 1, -dd - 1, 2 * dd, 2 * dd + 1};
        for (long nn : specials) {
          if ((long) q.invokeExact(nn) != nn / dd) {
            quotFails++;
          }
          if ((long) r.invokeExact(nn) != nn % dd) {
            remFails++;
          }
          if ((long) fd.invokeExact(nn) != Math.floorDiv(nn, dd)) {
            divFails++;
          }
          if ((long) fm.invokeExact(nn) != Math.floorMod(nn, dd)) {
            modFails++;
          }
        }
        long[] probeDivs = divs;
        for (long n : probeDivs) {
          long[] near = {n, -n, n + dd, n - dd};
          for (long nn : near) {
            if ((long) q.invokeExact(nn) != nn / dd) {
              quotFails++;
              if (samples.size() < 8) {
                samples.add("quot d=" + dd + " n=" + nn + " want=" + (nn / dd)
                    + " got=" + (long) q.invokeExact(nn));
              }
            }
            if ((long) r.invokeExact(nn) != nn % dd) {
              remFails++;
            }
            if ((long) fd.invokeExact(nn) != Math.floorDiv(nn, dd)) {
              divFails++;
            }
            if ((long) fm.invokeExact(nn) != Math.floorMod(nn, dd)) {
              modFails++;
            }
            if (quotFails + remFails + divFails + modFails > 20) {
              break;
            }
          }
          if (quotFails + remFails + divFails + modFails > 20) {
            break;
          }
        }
      }
      check("w19: magic quotInt# matches ldiv over the edge matrix", quotFails == 0,
          "fails=" + quotFails + "; e.g. " + String.join(" | ", samples));
      check("w19: magic remInt# matches lrem over the edge matrix", remFails == 0,
          "fails=" + remFails);
      check("w19: magic div matches Math.floorDiv", divFails == 0, "fails=" + divFails);
      check("w19: magic mod matches Math.floorMod", modFails == 0, "fails=" + modFails);
      int wFails = 0;
      for (long d : WORD_POW2_DIVISORS) {
        final long dd = d;
        MethodHandle q = stubFor("wq" + Long.toUnsignedString(d), d,
            (cb, num, div, res) -> EmitterSupport.emitQuotWordPow2(cb, num, div, res));
        MethodHandle r = stubFor("wr" + Long.toUnsignedString(d), d,
            (cb, num, div, res) -> EmitterSupport.emitRemWordPow2(cb, num, div, res));
        for (long n : divs) {
          if ((long) q.invokeExact(n) != Long.divideUnsigned(n, dd)) {
            wFails++;
          }
          if ((long) r.invokeExact(n) != Long.remainderUnsigned(n, dd)) {
            wFails++;
          }
        }
      }
      check("w19: word pow2 quot/rem match unsigned division", wFails == 0, "fails=" + wFails);
      // End to end: the Codegen hook (mainline) and the $pure DIVCONST path.
      String module = "W19D";
      Ident q7 = gid("u", module, "q7");
      Ident x = lid("qx");
      Bind q7Bind = fun(q7, List.of(localBinder(x, INT)), INT,
          new OpE(primop("quotInt#"), List.of(new VarArg(x), new LitArg(intLit("7"))), INT, null));
      Ident r251 = gid("u", module, "r251");
      Ident rx = lid("rx");
      Bind r251Bind = fun(r251, List.of(localBinder(rx, INT)), INT,
          new OpE(primop("remInt#"),
              List.of(new VarArg(rx), new LitArg(intLit("251"))), INT, null));
      List<Bind> dbinds = new ArrayList<>();
      dbinds.add(q7Bind);
      dbinds.add(r251Bind);
      Ident dg7 = lid("g7");
      dbinds.add(fun(gid("u", module, "goQ7"), List.of(localBinder(dg7, INT)), INT,
          new App(q7, List.of(new VarArg(dg7)))));
      Ident dg8 = lid("g8");
      dbinds.add(fun(gid("u", module, "goR251"), List.of(localBinder(dg8, INT)), INT,
          new App(r251, List.of(new VarArg(dg8)))));
      Compiled c = compileDoc(docOf(module, dbinds, false));
      checkLoader(c, "const-div module");
      boolean qe = true;
      for (long n : new long[] {0L, 1L, -1L, 6L, -6L, 7L, -7L, 8L, Long.MAX_VALUE,
          Long.MIN_VALUE, Long.MIN_VALUE + 1, 123456789L, -123456789L}) {
        Fiber fq = runEntry(c, module, "goQ7", 1, List.of("int"), List.of("int"),
            new long[] {n}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
        Fiber fr = runEntry(c, module, "goR251", 1, List.of("int"), List.of("int"),
            new long[] {n}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
        if (fq.w[0] != n / 7L || fr.w[0] != n % 251L) {
          qe = false;
        }
      }
      check("w19: quotInt#/remInt# constants run exact end to end", qe, "mismatch");
      List<MethodModel> pures = pureMethods(c.bytes());
      check("w19: const-divisor leaves stay $pure (DIVCONST is total)", pures.size() == 2,
          "n=" + pures.size());
      boolean noDiv = true;
      for (MethodModel w : pures) {
        List<String> ops = opcodes(w);
        if (ops.contains("LDIV") || ops.contains("LREM")) {
          noDiv = false;
        }
      }
      for (MethodModel b : entryBlocks(c.bytes())) {
        List<String> ops = opcodes(b);
        if (ops.contains("LDIV") || ops.contains("LREM")) {
          noDiv = false;
        }
      }
      check("w19: no emitted const-div path divides", noDiv, "LDIV/LREM present");
    } catch (Throwable t) {
      check("w19: magic division", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 6: NativeMath critical

  /** True when two results agree: exact for NaN/Inf/zero, else within 8 ulps. */
  private static boolean closeEnough(double got, double want) {
    if (Double.isNaN(want)) {
      return Double.isNaN(got);
    }
    if (Double.isInfinite(want) || want == 0.0) {
      return Double.doubleToRawLongBits(got) == Double.doubleToRawLongBits(want);
    }
    return Math.abs(got - want) <= 8.0 * Math.ulp(want);
  }

  private static boolean closeEnoughF(float got, float want) {
    if (Float.isNaN(want)) {
      return Float.isNaN(got);
    }
    if (Float.isInfinite(want) || want == 0.0f) {
      return Float.floatToRawIntBits(got) == Float.floatToRawIntBits(want);
    }
    return Math.abs(got - want) <= 8.0f * Math.ulp(want);
  }

  private static void nativeMath() {
    try {
      Class<?> nm = Class.forName("ghcjvm.rts.NativeMath");
      var tableM = nm.getDeclaredMethod("symbolTable");
      tableM.setAccessible(true);
      @SuppressWarnings("unchecked")
      List<String> table = (List<String>) tableM.invoke(null);
      check("w19: NativeMath table is 34 frozen rows", table.size() == 34, "n=" + table.size());
      check("w19: NativeMath table opens with exp", table.get(0).startsWith("exp:f64:1"),
          String.valueOf(table.get(0)));
      boolean nativeOk;
      try {
        long one = ghcjvm.rts.NativeMath.expDouble(Double.doubleToRawLongBits(0.0));
        nativeOk = true;
        check("w19: native exp(0) is exact",
            one == Double.doubleToRawLongBits(1.0), Long.toHexString(one));
      } catch (IllegalStateException e) {
        nativeOk = false;
        check("w19: pure profile refuses transcendentals loudly",
            e.getMessage() != null && e.getMessage().startsWith("REFUSED"), String.valueOf(e));
      }
      var modeF = nm.getDeclaredField("boundDowncallMode");
      modeF.setAccessible(true);
      String mode = (String) modeF.get(null);
      if (nativeOk) {
        check("w19: native profile links critical(false)", "critical(false)".equals(mode),
            "mode=" + mode);
        // Accuracy sweep against StrictMath wherever the profile binds.
        double[] xs = {-10.0, -1.0, -0.5, 0.0, 0.5, 1.0, 2.0, 10.0, 100.0};
        boolean acc = true;
        for (double x : xs) {
          long xb = Double.doubleToRawLongBits(x);
          if (!closeEnough(Double.longBitsToDouble(ghcjvm.rts.NativeMath.sinDouble(xb)),
              StrictMath.sin(x))) {
            acc = false;
          }
          if (!closeEnough(Double.longBitsToDouble(ghcjvm.rts.NativeMath.cosDouble(xb)),
              StrictMath.cos(x))) {
            acc = false;
          }
          if (!closeEnough(Double.longBitsToDouble(ghcjvm.rts.NativeMath.expDouble(xb)),
              StrictMath.exp(x))) {
            acc = false;
          }
          if (!closeEnough(Double.longBitsToDouble(ghcjvm.rts.NativeMath.logDouble(xb)),
              StrictMath.log(x))) {
            acc = false;
          }
          if (!closeEnough(Double.longBitsToDouble(
              ghcjvm.rts.NativeMath.powerDouble(xb, Double.doubleToRawLongBits(2.5))),
              StrictMath.pow(x, 2.5))) {
            acc = false;
          }
          if (!closeEnough(Double.longBitsToDouble(
              ghcjvm.rts.NativeMath.atanDouble(xb)), StrictMath.atan(x))) {
            acc = false;
          }
        }
        // Specials are exact: ±Inf, NaN, signed zero.
        acc &= Double.doubleToRawLongBits(ghcjvm.rts.NativeMath.expDouble(
            Double.doubleToRawLongBits(Double.POSITIVE_INFINITY)))
            == Double.doubleToRawLongBits(Double.POSITIVE_INFINITY);
        acc &= Double.isNaN(Double.longBitsToDouble(ghcjvm.rts.NativeMath.logDouble(
            Double.doubleToRawLongBits(-1.0))));
        acc &= Double.doubleToRawLongBits(ghcjvm.rts.NativeMath.powerDouble(
            Double.doubleToRawLongBits(4.0), Double.doubleToRawLongBits(0.5)))
            == Double.doubleToRawLongBits(2.0);
        float xf = 0.5f;
        long xfb = Integer.toUnsignedLong(Float.floatToRawIntBits(xf));
        acc &= closeEnoughF(
            Float.intBitsToFloat((int) ghcjvm.rts.NativeMath.sinFloat(xfb)),
            (float) StrictMath.sin(xf));
        acc &= closeEnoughF(
            Float.intBitsToFloat((int) ghcjvm.rts.NativeMath.expFloat(xfb)),
            (float) StrictMath.exp(xf));
        check("w19: native transcendentals match StrictMath", acc, "accuracy drift");
      } else {
        check("w19: unbound profile records no link mode", mode == null, "mode=" + mode);
      }
    } catch (Throwable t) {
      check("w19: NativeMath critical", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 7: microbenchmark

  /** Time {@code iters} runs; every run must stay exact (report only, never gate). */
  private static long timeGo(Compiled c, String module, long n, int iters) throws Exception {
    for (int i = 0; i < 200; i++) {
      runEntry(c, module, "goSumD", 1, List.of("int"), List.of("double"), new long[] {n},
          new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
    }
    long start = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      Fiber f = runEntry(c, module, "goSumD", 1, List.of("int"), List.of("double"),
          new long[] {n}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      if (f.w[0] != Double.doubleToRawLongBits(sumDRef(n))) {
        throw new IllegalStateException("timing run went inexact");
      }
    }
    return System.nanoTime() - start;
  }

  private static void perf() {
    try {
      String module = "W19T";
      List<Bind> tbinds = new ArrayList<>();
      tbinds.add(sumDBind(module));
      Ident tg = lid("tg");
      tbinds.add(fun(gid("u", module, "goSumD"), List.of(localBinder(tg, INT)), DOUBLE,
          new App(gid("u", module, "sumD"),
              List.of(new VarArg(tg), new LitArg(doubleLit(0.0))))));
      Doc doc = docOf(module, tbinds, true);
      String key = "ghcjvm.noPureWorker";
      String prev = System.getProperty(key);
      Compiled pure;
      Compiled eager;
      try {
        System.clearProperty(key);
        pure = compileDoc(doc);
        System.setProperty(key, "true");
        eager = compileDoc(doc);
      } finally {
        if (prev == null) {
          System.clearProperty(key);
        } else {
          System.setProperty(key, prev);
        }
      }
      checkLoader(pure, "timing $pureRec module");
      checkLoader(eager, "timing eager module");
      Fiber p0 = runEntry(pure, module, "goSumD", 1, List.of("int"), List.of("double"),
          new long[] {2000L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      Fiber e0 = runEntry(eager, module, "goSumD", 1, List.of("int"), List.of("double"),
          new long[] {2000L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w19: $pureRec and eager legs agree exactly",
          p0.w[0] == e0.w[0]
              && p0.w[0] == Double.doubleToRawLongBits(sumDRef(2000L)),
          "pure=" + p0.w[0] + " eager=" + e0.w[0]);
      long pureNs = timeGo(pure, module, 2000L, 300);
      long eagerNs = timeGo(eager, module, 2000L, 300);
      System.out.println("w19: sumD(2000) x300 pure=" + pureNs + "ns eager=" + eagerNs + "ns");
    } catch (Throwable t) {
      check("w19: microbenchmark", false, String.valueOf(t));
    }
  }

  /** evThis n = case (n-1) of n1 -> case (n==0) of { 1 -> zed; _ -> evNext n1 }. */
  private static Bind evBind(String module, String me, String next, double zed) {
    Ident f = gid("u", module, me);
    Ident g = gid("u", module, next);
    Ident n = lid(me + "n");
    Ident n1 = lid(me + "n1");
    Expr branch = new CaseE(fp2("==#", new VarArg(n), new LitArg(intLit("0")), INT),
        localBinder(lid(me + "w"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new LitE(doubleLit(zed))),
            new Alt("default", null, null, List.of(), new App(g, List.of(new VarArg(n1))))));
    Expr dec = new CaseE(fp2("-#", new VarArg(n), new LitArg(intLit("1")), INT),
        localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), branch)));
    return fun(f, List.of(localBinder(n, INT)), DOUBLE, dec);
  }

  // ------------------------------------------------- 3: monomorphised conversions

  private static Bind convBind(String module) {
    Ident f = gid("u", module, "conv");
    Ident i = lid("ci");
    Ident w = lid("cw");
    Ident d = lid("cd");
    Ident j = lid("cj");
    Ident fl = lid("cf");
    Ident k = lid("ck");
    Ident g = lid("cg");
    Ident h = lid("ch");
    Ident u = lid("cu");
    Ident v = lid("cv");
    Ident t = lid("ct");
    Expr fin = new CaseE(fp1("float2Double#", new VarArg(v), DOUBLE),
        localBinder(t, DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(),
            fp2("+##", new VarArg(u), new VarArg(t), DOUBLE))));
    Expr w2f = new CaseE(fp1("word2Float#", new VarArg(w), FLOAT),
        localBinder(v, FLOAT), new AltType("prim", 0, null, Rep.FLOAT),
        List.of(new Alt("default", null, null, List.of(), fin)));
    Expr w2d = new CaseE(fp1("word2Double#", new VarArg(w), DOUBLE),
        localBinder(u, DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(), w2f)));
    Expr d2f = new CaseE(fp1("double2Float#", new VarArg(d), FLOAT),
        localBinder(h, FLOAT), new AltType("prim", 0, null, Rep.FLOAT),
        List.of(new Alt("default", null, null, List.of(), w2d)));
    Expr f2d = new CaseE(fp1("float2Double#", new VarArg(fl), DOUBLE),
        localBinder(g, DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(), d2f)));
    Expr f2i = new CaseE(fp1("float2Int#", new VarArg(fl), INT),
        localBinder(k, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), f2d)));
    Expr i2f = new CaseE(fp1("int2Float#", new VarArg(i), FLOAT),
        localBinder(fl, FLOAT), new AltType("prim", 0, null, Rep.FLOAT),
        List.of(new Alt("default", null, null, List.of(), f2i)));
    Expr d2i = new CaseE(fp1("double2Int#", new VarArg(d), INT),
        localBinder(j, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), i2f)));
    Expr i2d = new CaseE(fp1("int2Double#", new VarArg(i), DOUBLE),
        localBinder(d, DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(), d2i)));
    return fun(f, List.of(localBinder(i, INT), localBinder(w, WORD)), DOUBLE, i2d);
  }

  private static void conversions() {
    try {
      String module = "W19C";
      List<Bind> cbinds = new ArrayList<>();
      cbinds.add(convBind(module));
      Ident dconv = lid("dumgoConv");
      cbinds.add(fun(gid("u", module, "goConv"), List.of(localBinder(dconv, INT)), DOUBLE,
          new App(gid("u", module, "conv"),
              List.of(new LitArg(intLit("123")),
                  new LitArg(new Lit("number", "word", "456", null, null, null, null, null))))));
      Compiled c = compileDoc(docOf(module, cbinds, false));
      checkLoader(c, "conversion leaf module");
      List<MethodModel> pures = pureMethods(c.bytes());
      check("w19: one conversion $pure worker emitted", pures.size() == 1, "n=" + pures.size());
      if (!pures.isEmpty()) {
        MethodModel w = pures.get(0);
        List<String> ops = opcodes(w);
        for (String need : List.of("L2D", "D2L", "L2F", "F2L", "F2D", "D2F")) {
          check("w19: conversion uses single " + need, ops.contains(need),
              String.valueOf(ops));
        }
        int boxes = countInvokes(w, "java/lang/Double", null)
            + countInvokes(w, "java/lang/Float", null)
            + countInvokes(w, "java/lang/Long", "valueOf")
            + countInvokes(w, "java/lang/Integer", "valueOf");
        check("w19: conversions are boxing-free", boxes == 0, "boxes=" + boxes);
      }
      // 123 -> 123.0 -> 123 -> 123.0f -> 123 -> 123.0; 456 -> 456.0/456.0f;
      // 456.0 + 456.0 = 912.0.
      Fiber f = runEntry(c, module, "goConv", 1, List.of("int"), List.of("double"),
          new long[] {0L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w19: conversion chain is exact",
          f.w[0] == Double.doubleToRawLongBits(912.0), "w0=" + Long.toHexString(f.w[0]));
    } catch (Throwable t) {
      check("w19: monomorphised conversions", false, String.valueOf(t));
    }
  }

}
