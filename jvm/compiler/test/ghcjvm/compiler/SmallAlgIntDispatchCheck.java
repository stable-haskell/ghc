// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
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
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Json;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.LookupSwitchInstruction;
import java.lang.classfile.instruction.TableSwitchInstruction;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * rem-p2-perf-sub2x check: small algebraic dispatch without 64-bit tag
 * traffic.
 *
 * <p>Two data alternatives with a default (or an otherwise-tail) lower
 * through the same int-tag JVM switch the 3+ case uses; the leftover
 * one-way legacy chain compares int tags directly (no {@code i2l} /
 * {@code lcmp}). The bare two-way split with no default keeps its W21-1
 * single-compare fast path. Everything is keyed only on alternative count
 * and tag distinctness: no module, binder, or constructor recognition.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the two-way-defaulted shape uses exactly one
 *       {@code tableswitch} (dense) / {@code lookupswitch} (sparse) with
 *       no {@code LCMP} / {@code I2L} left in block code; the one-way
 *       chain uses an int compare ({@code IF_ICMPNE}, no switch, no
 *       {@code LCMP} / {@code I2L}). A revert to the long chain or the
 *       two-alternative switch gate fails here.</li>
 *   <li>Positive ({@code +}): every fixture links through the verifying
 *       loader and evaluates exactly (dense {@code 40 -> 40/41}, sparse
 *       {@code 40 -> 40/140}, one-way, and a timed warm dispatch loop),
 *       with {@code Loader.check} green on every module.</li>
 *   <li>Negative ({@code -}): duplicate tags keep the first-match legacy
 *       chain (no switch, first arm wins); a missing constructor
 *       descriptor refuses at compile time; {@code "none"} ({@code -O0})
 *       returns the document identically.</li>
 * </ul>
 *
 * <p>General-purpose only: every document below is a hand-built JSTG shape
 * with local binder keys; no workload, module, symbol, literal, or
 * constant is recognized anywhere in these expectations.
 */
public final class SmallAlgIntDispatchCheck {
  private SmallAlgIntDispatchCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionTwoWayDenseSwitch();
    regressionTwoWaySparseSwitch();
    regressionOneWayIntChain();
    positiveTwoWayParity();
    positiveSparseParity();
    positiveWarmDispatch();
    negativeDuplicateKeepsFirst();
    negativeMissingDescriptorRefuses();
    negativeNoneIsIdentity();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("small-alg-int-dispatch-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ identifiers

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", "M", "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", "M", "d", name, null, -1);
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

  private static AltType algAlt() {
    return new AltType("alg", 0, null, null);
  }

  // -------------------------------------------------------------- fixtures

  private static final Ident A2 = conIdent("s2A");
  private static final Ident B2 = conIdent("s2B");
  private static final Ident S0 = conIdent("s2S0");
  private static final Ident S1 = conIdent("s2S1");
  private static final Ident D0A = conIdent("s2D0a");
  private static final Ident D0B = conIdent("s2D0b");

  private static Map<String, Constructor> denseCtors() {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(A2.key(), new Constructor(A2, null, 0, 1, List.of(Rep.INT), null));
    ctors.put(B2.key(), new Constructor(B2, null, 1, 1, List.of(Rep.INT), null));
    return ctors;
  }

  private static Map<String, Constructor> sparseCtors() {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(S0.key(), new Constructor(S0, null, 0, 1, List.of(Rep.INT), null));
    ctors.put(S1.key(), new Constructor(S1, null, 100, 1, List.of(Rep.INT), null));
    return ctors;
  }

  private static Map<String, Constructor> dupCtors() {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(D0A.key(), new Constructor(D0A, null, 5, 1, List.of(Rep.INT), null));
    ctors.put(D0B.key(), new Constructor(D0B, null, 5, 1, List.of(Rep.INT), null));
    return ctors;
  }

  /** Two data alternatives plus a default over dense tags {0, 1}. */
  private static Bind twoDefBind(Ident entry, Ident c0, Ident c1) {
    Ident x = lid("s2x");
    Ident w = lid("s2w");
    Ident v = lid("s2v");
    return fun(entry, List.of(localBinder(x, List.of(Rep.LIFTED))), List.of(Rep.INT),
        new CaseE(new App(x, List.of()), localBinder(w, List.of(Rep.LIFTED)), algAlt(),
            List.of(
                new Alt("data", c0, null, List.of(localBinder(v, List.of(Rep.INT))),
                    new App(v, List.of())),
                new Alt("data", c1, null, List.of(localBinder(v, List.of(Rep.INT))),
                    new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(intLit("1"))),
                        List.of(Rep.INT), null)),
                new Alt("default", null, null, List.of(), new LitE(intLit("-1"))))));
  }

  /** One data alternative plus a default (stays on the legacy chain). */
  private static Bind oneDefBind(Ident entry, Ident c0) {
    Ident x = lid("s2ox");
    Ident w = lid("s2ow");
    Ident v = lid("s2ov");
    return fun(entry, List.of(localBinder(x, List.of(Rep.LIFTED))), List.of(Rep.INT),
        new CaseE(new App(x, List.of()), localBinder(w, List.of(Rep.LIFTED)), algAlt(),
            List.of(
                new Alt("data", c0, null, List.of(localBinder(v, List.of(Rep.INT))),
                    new App(v, List.of())),
                new Alt("default", null, null, List.of(), new LitE(intLit("-1"))))));
  }

  private static Doc doc(List<Bind> binds, Map<String, Constructor> ctors) {
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, binds)), ctors, Map.of(),
        Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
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
            throw new IllegalStateException("refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static boolean isBlockMethod(String name) {
    return name.length() > 1 && name.charAt(0) == 'b' && Character.isDigit(name.charAt(1));
  }

  private static List<CodeElement> methodCode(ClassModel cm, boolean directOnly) {
    List<CodeElement> out = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      String name = m.methodName().stringValue();
      if (!isBlockMethod(name)) {
        continue;
      }
      if (directOnly && !name.endsWith("$direct")) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      out.addAll(m.code().get().elementList());
    }
    return out;
  }

  private static List<CodeElement> blockCode(byte[] bytes) throws Exception {
    return methodCode(ClassFile.of().parse(bytes), false);
  }

  private static List<CodeElement> directCode(byte[] bytes) throws Exception {
    return methodCode(ClassFile.of().parse(bytes), true);
  }

  private static long countOpcode(List<CodeElement> code, Opcode op) {
    long n = 0;
    for (CodeElement el : code) {
      if (el instanceof java.lang.classfile.Instruction i && i.opcode() == op) {
        n++;
      }
    }
    return n;
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("said: loader " + what, true, "");
    } catch (Loader.Rejected rej) {
      check("said: loader " + what, false, String.valueOf(rej));
    }
  }

  /** Link the compiled module through the production {@link Linker}. */
  private static Info linkEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    return new Linker(files).link("M", entry, arity, argReps, resultReps);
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

  private static Fiber runEntry(Compiled c, String entry, Object refArg) throws Exception {
    Info info = linkEntry(c, entry, 1, List.of("lifted"), List.of("int"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = refArg;
    f.next = info;
    runToDone(f);
    return f;
  }

  private static Con cell(String name, int tag, long payload) {
    return Con.make(Info.constructor("M:" + name, tag, new byte[] {Abi.REP_INT}),
        new long[] {payload}, new Object[0]);
  }

  // ------------------------------------------------------------- regression

  /** Dense two-way-defaulted dispatch uses one tableswitch, no long chain. */
  private static void regressionTwoWayDenseSwitch() {
    try {
      Ident entry = gid("s2twoDef");
      Compiled c = compileDoc(doc(List.of(twoDefBind(entry, A2, B2)), denseCtors()));
      checkLoader(c, "two-way dense");
      List<CodeElement> code = blockCode(c.bytes());
      List<CodeElement> direct = directCode(c.bytes());
      check("said: regression dense two-way uses tableswitch",
          countOpcode(direct, Opcode.TABLESWITCH) == 1,
          "direct tables=" + countOpcode(direct, Opcode.TABLESWITCH));
      check("said: regression dense two-way uses no lookupswitch",
          countOpcode(code, Opcode.LOOKUPSWITCH) == 0,
          "lookups=" + countOpcode(code, Opcode.LOOKUPSWITCH));
      check("said: regression dense two-way has no lcmp",
          countOpcode(code, Opcode.LCMP) == 0, "lcmp remains");
      check("said: regression dense two-way has no i2l",
          countOpcode(code, Opcode.I2L) == 0, "i2l remains");
    } catch (Throwable t) {
      check("said: regression dense two-way compiles", false, String.valueOf(t));
    }
  }

  /** Sparse two-way-defaulted dispatch uses one lookupswitch, no long chain. */
  private static void regressionTwoWaySparseSwitch() {
    try {
      Ident entry = gid("s2sparseDef");
      Compiled c = compileDoc(doc(List.of(twoDefBind(entry, S0, S1)), sparseCtors()));
      checkLoader(c, "two-way sparse");
      List<CodeElement> code = blockCode(c.bytes());
      List<CodeElement> direct = directCode(c.bytes());
      check("said: regression sparse two-way uses lookupswitch",
          countOpcode(direct, Opcode.LOOKUPSWITCH) == 1,
          "direct lookups=" + countOpcode(direct, Opcode.LOOKUPSWITCH));
      check("said: regression sparse two-way uses no tableswitch",
          countOpcode(code, Opcode.TABLESWITCH) == 0,
          "tables=" + countOpcode(code, Opcode.TABLESWITCH));
      check("said: regression sparse two-way has no lcmp",
          countOpcode(code, Opcode.LCMP) == 0, "lcmp remains");
      check("said: regression sparse two-way has no i2l",
          countOpcode(code, Opcode.I2L) == 0, "i2l remains");
    } catch (Throwable t) {
      check("said: regression sparse two-way compiles", false, String.valueOf(t));
    }
  }

  /** One-way dispatch stays a legacy int chain: no switch, no long ops. */
  private static void regressionOneWayIntChain() {
    try {
      Ident entry = gid("s2oneDef");
      Compiled c = compileDoc(doc(List.of(oneDefBind(entry, A2)), denseCtors()));
      checkLoader(c, "one-way");
      List<CodeElement> code = blockCode(c.bytes());
      check("said: regression one-way uses no switch",
          countOpcode(code, Opcode.TABLESWITCH) == 0
              && countOpcode(code, Opcode.LOOKUPSWITCH) == 0,
          "switch emitted for a single arm");
      check("said: regression one-way has no lcmp",
          countOpcode(code, Opcode.LCMP) == 0, "lcmp remains");
      check("said: regression one-way has no i2l",
          countOpcode(code, Opcode.I2L) == 0, "i2l remains");
      check("said: regression one-way compares int tags",
          countOpcode(code, Opcode.IF_ICMPNE) >= 1, "no int tag compare");
    } catch (Throwable t) {
      check("said: regression one-way compiles", false, String.valueOf(t));
    }
  }

  // --------------------------------------------------------------- positive

  /** Dense arms and the default evaluate exactly through the switch. */
  private static void positiveTwoWayParity() {
    try {
      Ident entry = gid("s2twoDef");
      Compiled c = compileDoc(doc(List.of(twoDefBind(entry, A2, B2)), denseCtors()));
      Fiber f = runEntry(c, "s2twoDef", cell("s2A", 0, 40L));
      check("said: positive dense first arm exact", f.w[0] == 40L, "w0=" + f.w[0]);
      f = runEntry(c, "s2twoDef", cell("s2B", 1, 40L));
      check("said: positive dense second arm exact", f.w[0] == 41L, "w0=" + f.w[0]);
      f = runEntry(c, "s2twoDef", cell("s2B", 1, 7L));
      check("said: positive dense payload flows", f.w[0] == 8L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("said: positive dense runs", false, String.valueOf(t));
    }
  }

  /** Sparse arms evaluate exactly; an unknown tag takes the default. */
  private static void positiveSparseParity() {
    try {
      Ident entry = gid("s2sparseDef");
      Compiled c = compileDoc(doc(List.of(twoDefBind(entry, S0, S1)), sparseCtors()));
      Fiber f = runEntry(c, "s2sparseDef", cell("s2S0", 0, 40L));
      check("said: positive sparse first arm exact", f.w[0] == 40L, "w0=" + f.w[0]);
      f = runEntry(c, "s2sparseDef", cell("s2S1", 100, 40L));
      check("said: positive sparse second arm exact", f.w[0] == 41L, "w0=" + f.w[0]);
      Con other = Con.make(Info.constructor("M:s2S1", 7, new byte[] {Abi.REP_INT}),
          new long[] {40L}, new Object[0]);
      f = runEntry(c, "s2sparseDef", other);
      check("said: positive sparse default exact", f.w[0] == -1L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("said: positive sparse runs", false, String.valueOf(t));
    }
  }

  /** Timed warm dispatch loop: exact accumulation under the switch. */
  private static void positiveWarmDispatch() {
    try {
      Ident entry = gid("s2twoDef");
      Compiled c = compileDoc(doc(List.of(twoDefBind(entry, A2, B2)), denseCtors()));
      Info info = linkEntry(c, "s2twoDef", 1, List.of("lifted"), List.of("int"));
      Con a = cell("s2A", 0, 3L);
      Con b = cell("s2B", 1, 3L);
      final int reps = 200;
      long acc = 0;
      long start = System.nanoTime();
      for (int i = 0; i < reps; i++) {
        acc += dispatchOnce(info, (i & 1) == 0 ? a : b);
      }
      long ms = (System.nanoTime() - start) / 1_000_000L;
      // Even reps alternate a/b starting with a: 100x3 + 100x4 = 700.
      check("said: positive warm dispatch exact", acc == 700L, "acc=" + acc);
      System.out.println(
          "ok said: positive warm dispatch ms=" + ms + " for " + reps + " linked runs");
    } catch (Throwable t) {
      check("said: positive warm dispatch runs", false, String.valueOf(t));
    }
  }

  private static long dispatchOnce(Info info, Object refArg) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = refArg;
    f.next = info;
    runToDone(f);
    return f.w[0];
  }

  // --------------------------------------------------------------- negative

  /** Duplicate tags keep the first-match legacy chain: no switch. */
  private static void negativeDuplicateKeepsFirst() {
    try {
      Ident entry = gid("s2dupDef");
      Compiled c = compileDoc(doc(List.of(twoDefBind(entry, D0A, D0B)), dupCtors()));
      checkLoader(c, "duplicate tags");
      List<CodeElement> code = blockCode(c.bytes());
      check("said: negative duplicate tags use no switch",
          countOpcode(code, Opcode.TABLESWITCH) == 0
              && countOpcode(code, Opcode.LOOKUPSWITCH) == 0,
          "switch emitted over duplicate tags");
      Fiber f = runEntry(c, "s2dupDef", cell("s2D0a", 5, 40L));
      check("said: negative duplicate tags take the first arm", f.w[0] == 40L,
          "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("said: negative duplicate tags run", false, String.valueOf(t));
    }
  }

  /**
   * A two-way-defaulted case over a missing constructor descriptor refuses
   * at compile time instead of dispatching: the switch path throws exactly
   * like the legacy chain it replaces.
   */
  private static void negativeMissingDescriptorRefuses() {
    Ident entry = gid("s2missDef");
    Ident x = lid("s2mx");
    Ident w = lid("s2mw");
    Ident v = lid("s2mv");
    Ident ghost = conIdent("s2Ghost");
    Bind bind = fun(entry, List.of(localBinder(x, List.of(Rep.LIFTED))), List.of(Rep.INT),
        new CaseE(new App(x, List.of()), localBinder(w, List.of(Rep.LIFTED)), algAlt(),
            List.of(
                new Alt("data", A2, null, List.of(localBinder(v, List.of(Rep.INT))),
                    new App(v, List.of())),
                new Alt("data", ghost, null, List.of(localBinder(v, List.of(Rep.INT))),
                    new App(v, List.of())),
                new Alt("default", null, null, List.of(), new LitE(intLit("-1"))))));
    try {
      compileDoc(doc(List.of(bind), denseCtors()));
      check("said: negative missing descriptor refuses", false,
          "unknown constructor dispatched silently");
    } catch (Throwable t) {
      String msg = String.valueOf(t.getMessage());
      check("said: negative missing descriptor refuses",
          msg.contains("descriptor") || msg.contains("refused") || msg.contains("Ghost"),
          "unexpected refusal: " + t);
    }
  }

  /** {@code "none"} ({@code -O0}) runs zero passes and returns the input. */
  private static void negativeNoneIsIdentity() {
    try {
      Ident entry = gid("s2twoDef");
      Doc pre = doc(List.of(twoDefBind(entry, A2, B2)), denseCtors());
      OptCtx ctx = new OptCtx(true, 4);
      Doc same = JstgOpt.run(pre, "none", ctx);
      check("said: negative none spec is the identical document", same == pre,
          "O0 must run zero passes");
    } catch (Throwable t) {
      check("said: negative none is identity", false, String.valueOf(t));
    }
  }
}
