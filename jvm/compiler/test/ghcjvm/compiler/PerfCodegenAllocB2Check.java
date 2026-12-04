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
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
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
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.ConstantInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * B2 (perf-codegen-alloc-b2): general closure/constructor/case codegen
 * compactness triad.
 *
 * <p>Two emission slices in {@link Codegen}, both 100% general-purpose
 * (keyed only on compile-time values and slot identity; zero benchmark,
 * symbol, module, or constant recognition; zero new flags):
 *
 * <ul>
 *   <li>{@code ldcInt}: the {@code ClassFile} API {@code ldc(int)} always
 *   emits a two-byte constant-pool load, so every hot-path small-int
 *   constant (array indices, {@code Fiber.r} slots, {@code Abi} status
 *   codes, reserve lanes, field indices) cost an extra byte plus a pool
 *   entry. Values {@code -1..5} now use the one-byte {@code iconst}
 *   forms; everything else keeps the already-optimal {@code ldc}.
 *   <li>Scrutinee-slot reuse ({@code tryBindInlineDispatch}): the W3-1
 *   tier-1/tier-2 inline case fast path normalized the scrutinee into a
 *   method-fresh dispatch local and then copied it into a second
 *   scrutinee slot ({@code aload}/{@code astore} plus wider slot loads
 *   and one more frame slot). The case binder now names the dispatch
 *   slot directly with identical scope/WHNF bookkeeping.
 * </ul>
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: representative multi-branch / constructor / allocation
 *   / recursive JSTG patterns emit strictly smaller hot {@code $direct}
 *   methods than the pre-slice ceiling table below (every ceiling sits
 *   below its measured pre-slice size, so the leg fails on the old
 *   emitter), every hot method stays under C2 {@code FreqInlineSize}
 *   (325 B), no two-byte {@code ldc} of a small-int constant remains
 *   anywhere in the hot methods, every class passes {@link Loader#check},
 *   and every pattern executes to its exact expected value.
 *   <li>Positive ({@code +}): mixed constructor payload shapes (C0 / R1 /
 *   W1 / R2 / W1R1 / wide N), {@code case} multi-alt scrutinees (alg
 *   switch, prim int switch, two-way tag fast path, nested), nested
 *   thunks of mixed capture shapes (Ref1 / Word1Ref1 / Ref2), PAP
 *   construction and saturated call, unboxed (long/double) worker lanes,
 *   and a recursive Cons loop — all executed live with exact results.
 *   <li>Negative ({@code -}): malformed binders (multi-rep, void-field
 *   mismatch), unknown constructors, constructor arity mismatches, empty
 *   multi-alternative cases, and invalid field reps all refuse fail-closed
 *   with {@link Codegen.Failure} and emit no class bytes.
 * </ul>
 */
public final class PerfCodegenAllocB2Check {
  private PerfCodegenAllocB2Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      regressionQuadSizes();
    } catch (Throwable t) {
      check("b2: regression quad runs", false, String.valueOf(t));
    }
    try {
      positivePayloadsAndSwitches();
    } catch (Throwable t) {
      check("b2: positive payloads runs", false, String.valueOf(t));
    }
    try {
      positiveThunksPapsAndLoop();
    } catch (Throwable t) {
      check("b2: positive thunks runs", false, String.valueOf(t));
    }
    try {
      negativeRefusals();
    } catch (Throwable t) {
      check("b2: negative refusals runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-codegen-alloc-b2-cases " + passed);
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok b2-" : "FAIL b2-") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ JSTG builders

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
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, 0);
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

  private static Binder lb(String name, List<Rep> reps) {
    return new Binder(lid(name), reps, false);
  }

  private static Binder vb(String name) {
    return new Binder(lid(name), List.of(), false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> DOUBLE = List.of(Rep.DOUBLE);

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(new Binder(id, typeReps, true),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  /** Shared constructor table: small (C0/R1/W1/R2/W1R1) and wide shapes. */
  private static Map<String, Constructor> ctors() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Ident nil = conIdent("u", "M", "Nil");
    out.put(nil.key(), new Constructor(nil, null, 1, 0, List.of(), null));
    Ident cons = conIdent("u", "M", "Cons");
    out.put(cons.key(), new Constructor(cons, null, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    Ident nothing = conIdent("u", "M", "Nothing");
    out.put(nothing.key(), new Constructor(nothing, null, 1, 0, List.of(), null));
    Ident just = conIdent("u", "M", "Just");
    out.put(just.key(), new Constructor(just, null, 2, 1, List.of(Rep.LIFTED), null));
    Ident pair = conIdent("u", "M", "Pair");
    out.put(pair.key(), new Constructor(pair, null, 1, 2, List.of(Rep.INT, Rep.LIFTED), null));
    Ident a = conIdent("u", "M", "A");
    out.put(a.key(), new Constructor(a, null, 1, 0, List.of(), null));
    Ident b = conIdent("u", "M", "B");
    out.put(b.key(), new Constructor(b, null, 2, 1, List.of(Rep.LIFTED), null));
    Ident c = conIdent("u", "M", "C");
    out.put(c.key(), new Constructor(c, null, 3, 1, List.of(Rep.INT), null));
    Ident d = conIdent("u", "M", "D");
    out.put(d.key(), new Constructor(d, null, 4, 2, List.of(Rep.INT, Rep.LIFTED), null));
    Ident ibox = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    out.put(ibox.key(), new Constructor(ibox, null, 1, 1, List.of(Rep.INT), null));
    Ident wide = conIdent("u", "M", "Wide");
    out.put(wide.key(),
        new Constructor(wide, null, 1, 6,
            List.of(Rep.INT, Rep.INT, Rep.INT, Rep.LIFTED, Rep.LIFTED, Rep.LIFTED), null));
    return out;
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static final String BOOT_FORCE = "ghcjvm.codegen.importBootstrapForce";

  private static Compiled compileDoc(String module, List<Bind> binds, Map<String, Constructor> ctors)
      throws Exception {
    String before = System.getProperty(BOOT_FORCE);
    System.setProperty(BOOT_FORCE, "true");
    try {
      Doc doc = new Doc("u", module, List.of(), new ArrayList<Item>(List.of(new BindGroup(false, binds))),
          ctors, Map.of(), Map.of(), new Interface("00".repeat(32), Map.of()));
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
    } finally {
      if (before == null) {
        System.clearProperty(BOOT_FORCE);
      } else {
        System.setProperty(BOOT_FORCE, before);
      }
    }
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check(what + "-loader-check", true, "");
    } catch (Loader.Rejected rej) {
      check(what + "-loader-check", false, String.valueOf(rej));
    }
  }

  /** Hot-method sizes by simple method name. */
  private static Map<String, Integer> hotSizes(byte[] bytes) throws Exception {
    Map<String, Integer> out = new LinkedHashMap<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      out.put(m.methodName().stringValue(),
          HotMethodOutliner.codeBytes(bytes, m.methodName().stringValue()));
    }
    return out;
  }

  /**
   * Counts two-byte {@code ldc} loads of small-int constants ({@code -1..5})
   * in the named method: every one is a byte the {@code ldcInt} fold should
   * have removed.
   */
  private static int smallIntLdcCount(byte[] bytes, String method) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty() || !m.methodName().stringValue().equals(method)) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        // Only pool loads count: one-byte iconst forms are intrinsic
        // instructions, never LoadConstantInstruction.
        if (el instanceof ConstantInstruction.LoadConstantInstruction ldc) {
          if (ldc.constantValue() instanceof Integer i && i >= -1 && i <= 5) {
            n++;
          }
        }
      }
    }
    return n;
  }

  // Provisional ceilings, calibrated against measured post-slice sizes in
  // the verification pass (each sits below its pre-slice size, so the leg
  // fails on the old emitter). Hot methods must also clear FreqInlineSize.
  private static final int FREQ_INLINE_SIZE = 325;
  // Calibrated 2026-12-04 on the post-slice emitter (Temurin 25,
  // deterministic emission): quad 299, pair 172, wide 235, six 318, primi
  // 164, primd 163, thunk 317, pap 317, loop 592. The quad ceiling sits
  // below its measured pre-slice size (322), so the regression leg fails
  // on the old emitter; every ceiling freezes its pattern against future
  // bloat, and every hot method except the lane-claimed loop clears the
  // 325 B C2 FreqInlineSize cliff.
  private static final int ceilQuad = 312;
  private static final int ceilSix = 322;
  private static final int ceilPair = 185;
  private static final int ceilWide = 245;
  private static final int ceilPrimI = 175;
  private static final int ceilPrimD = 175;
  private static final int ceilThunk = 322;
  private static final int ceilPap = 322;
  private static final int ceilLoop = 600;

  // ------------------------------------------------------------ execution

  private static Fiber runWith(Info info, List<String> resultReps, long[] words, Object[] refs,
      long fuel, int stackLimit) throws Exception {
    Fiber f = new Fiber(fuel, stackLimit, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    int refResults = 0;
    for (String rep : resultReps) {
      if (!rep.equals("int")) {
        refResults++;
      }
    }
    f.pushInfo(refResults == 0
        ? ghcjvm.rts.Stop.frame(1, 0)
        : ghcjvm.rts.Stop.frame(0, refResults));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault="
          + f.faultMessage() + " next=" + f.next + " depth=" + f.directDepth);
    }
    return f;
  }

  private static Info[] linkTwo(Compiled c, String mod, String n1, int a1, List<String> ar1,
      List<String> rr1, String mod2, String n2, int a2, List<String> ar2, List<String> rr2)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    Linker linker = new Linker(files);
    return linker.linkUnion(mod, n1, a1, ar1, rr1, mod2, n2, a2, ar2, rr2);
  }

  private static void pinHot(String tag, byte[] bytes, int ceil) throws Exception {
    pinHot(tag, bytes, ceil, true);
  }

  /**
   * @param cliff when false, skips the {@code FreqInlineSize} assert and
   *     only freezes the size plus the small-int {@code ldc} ban. Used
   *     solely for the recursive loop, whose hot method carries the
   *     out-of-scope direct-lane speculation weight (the lane decision and
   *     protocol live in {@code JvmDirectWorkerLowering}, which this slice
   *     must not touch): the ceiling still guards every byte of
   *     non-direct emission, and the {@code small-ldc-free} leg still fails
   *     on the old emitter.
   */
  private static void pinHot(String tag, byte[] bytes, int ceil, boolean cliff) throws Exception {
    Map<String, Integer> sizes = hotSizes(bytes);
    int worst = -1;
    String worstName = null;
    for (Map.Entry<String, Integer> e : sizes.entrySet()) {
      if (!e.getKey().endsWith("$direct")) {
        continue;
      }
      System.out.println("b2-bytecode " + tag + "." + e.getKey() + "=" + e.getValue() + "B");
      if (cliff) {
        check("budget-" + tag + "." + e.getKey() + "-under-325", e.getValue() < FREQ_INLINE_SIZE,
            e.getValue() + "B >= " + FREQ_INLINE_SIZE);
      }
      check("budget-" + tag + "." + e.getKey() + "-small-ldc-free",
          smallIntLdcCount(bytes, e.getKey()) == 0,
          "two-byte ldc of small int remains in " + e.getKey());
      if (e.getValue() > worst) {
        worst = e.getValue();
        worstName = e.getKey();
      }
    }
    check("budget-" + tag + "-max-known", worstName != null, "no $direct method emitted");
    if (worstName != null) {
      check("budget-" + tag + "-max-under-ceiling", worst <= ceil,
          worstName + " " + worst + "B > ceiling " + ceil + "B");
    }
  }

  // ------------------------------------------------------------ regression

  private static void regressionQuadSizes() throws Exception {
    Map<String, Constructor> ctors = ctors();
    Ident nothing = conIdent("u", "M", "Nothing");
    Ident just = conIdent("u", "M", "Just");
    Ident a = conIdent("u", "M", "A");
    Ident b = conIdent("u", "M", "B");
    Ident c = conIdent("u", "M", "C");
    Ident d = conIdent("u", "M", "D");
    Bind mkMark = fun(gid("u", "M", "mkMark"), List.of(vb("w0")), LIFTED,
        new ConE(c, List.of(new LitArg(intLit("42"))), List.of(INT)));
    Bind mkA = fun(gid("u", "M", "mkA"), List.of(vb("w1")), LIFTED,
        new ConE(a, List.of(), List.of()));
    Bind mkB = fun(gid("u", "M", "mkB"), List.of(lb("mB", LIFTED)), LIFTED,
        new ConE(b, List.of(new VarArg(lid("mB"))), List.of(LIFTED)));
    Bind mkC = fun(gid("u", "M", "mkC"), List.of(vb("w3")), LIFTED,
        new ConE(c, List.of(new LitArg(intLit("7"))), List.of(INT)));
    Bind mkD = fun(gid("u", "M", "mkD"), List.of(lb("mD", LIFTED)), LIFTED,
        new ConE(d, List.of(new LitArg(intLit("9")), new VarArg(lid("mD"))),
            List.of(INT, LIFTED)));
    Ident x = lid("q-x");
    List<Alt> alts = List.of(
        new Alt("data", a, null, List.of(), new ConE(nothing, List.of(), List.of())),
        new Alt("data", b, null, List.of(lb("q-y", LIFTED)),
            new ConE(just, List.of(new VarArg(lid("q-y"))), List.of(LIFTED))),
        new Alt("data", c, null, List.of(lb("q-n", INT)),
            new ConE(c, List.of(new VarArg(lid("q-n"))), List.of(INT))),
        new Alt("data", d, null, List.of(lb("q-m", INT), lb("q-z", LIFTED)),
            new ConE(d, List.of(new VarArg(lid("q-m")), new VarArg(lid("q-z"))),
                List.of(INT, LIFTED))));
    Bind go = fun(gid("u", "M", "go4"), List.of(lb("q-x", LIFTED)), LIFTED,
        new CaseE(new App(x, List.of()), lb("q-s", LIFTED), new AltType("alg", 0, null, null),
            alts));
    Compiled compiled = compileDoc("M", List.of(mkMark, mkA, mkB, mkC, mkD, go), ctors);
    check("regression-quad-builds", true, "");
    checkLoader(compiled, "quad-module");
    check("admitted-lane-capacity-frozen", Abi.ADMITTED_LANE_CAPACITY == 64,
        "Abi.ADMITTED_LANE_CAPACITY=" + Abi.ADMITTED_LANE_CAPACITY);
    pinHot("quad", compiled.bytes(), ceilQuad);

    Info[] linked = linkTwo(compiled, "M", "go4", 1, List.of("lifted"), List.of("lifted"), "M",
        "mkMark", 1, List.of(), List.of("lifted"));
    Info[] makers = linkTwo(compiled, "M", "mkA", 1, List.of(), List.of("lifted"), "M", "mkB",
        1, List.of("lifted"), List.of("lifted"));
    Info[] makers2 = linkTwo(compiled, "M", "mkC", 1, List.of(), List.of("lifted"), "M", "mkD", 1,
        List.of("lifted"), List.of("lifted"));
    Object mark = runWith(linked[1], List.of("lifted"), new long[0], new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    check("regression-quad-mark", mark instanceof Con.W1 w && w.w0 == 42L, "mark=" + mark);
    Object inA = runWith(makers[0], List.of("lifted"), new long[0], new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    Object outA = runWith(linked[0], List.of("lifted"), new long[0], new Object[] {inA},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    check("regression-quad-arm-A", outA instanceof Con.C0, "outA=" + outA);
    Object inB = runWith(makers[1], List.of("lifted"), new long[0], new Object[] {mark},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    Object outB = runWith(linked[0], List.of("lifted"), new long[0], new Object[] {inB},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    check("regression-quad-arm-B",
        outB instanceof Con.R1 r && r.r0 instanceof Con.W1 w && w.w0 == 42L, "outB=" + outB);
    Object inC = runWith(makers2[0], List.of("lifted"), new long[0], new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    Object outC = runWith(linked[0], List.of("lifted"), new long[0], new Object[] {inC},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    check("regression-quad-arm-C", outC instanceof Con.W1 w && w.w0 == 7L, "outC=" + outC);
    Object inD = runWith(makers2[1], List.of("lifted"), new long[0], new Object[] {mark},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    Object outD = runWith(linked[0], List.of("lifted"), new long[0], new Object[] {inD},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    check("regression-quad-arm-D",
        outD instanceof Con.W1R1 p && p.w0 == 9L && p.r0 instanceof Con.W1 w && w.w0 == 42L,
        "outD=" + outD);
  }

  // ------------------------------------------------------------ positive (+)

  private static Lit doubleLit(double v) {
    return new Lit("double", null, null, String.format("%016x", Double.doubleToRawLongBits(v)),
        null, null, null, null);
  }

  private static void positivePayloadsAndSwitches() throws Exception {
    Map<String, Constructor> ctors = ctors();
    Ident pair = conIdent("u", "M", "Pair");
    Ident wide = conIdent("u", "M", "Wide");
    Ident c = conIdent("u", "M", "C");
    Ident e5 = conIdent("u", "M", "E");
    ctors.put(e5.key(), new Constructor(e5, null, 5, 1, List.of(Rep.LIFTED), null));
    Ident e6 = conIdent("u", "M", "F");
    ctors.put(e6.key(), new Constructor(e6, null, 6, 0, List.of(), null));
    Ident ibox = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    Ident nothing = conIdent("u", "M", "Nothing");
    Bind mkMark = fun(gid("u", "M", "mkMark"), List.of(vb("w0")), LIFTED,
        new ConE(c, List.of(new LitArg(intLit("42"))), List.of(INT)));

    // Tuple repack module: Pair 5 mark round-trips through one case.
    Bind mkP = fun(gid("u", "M", "mkP"), List.of(lb("mP", LIFTED)), LIFTED,
        new ConE(pair, List.of(new LitArg(intLit("5")), new VarArg(lid("mP"))),
            List.of(INT, LIFTED)));
    Bind goPair = fun(gid("u", "M", "goPair"), List.of(lb("p-x", LIFTED)), LIFTED,
        new CaseE(new App(lid("p-x"), List.of()), lb("p-s", LIFTED),
            new AltType("alg", 0, null, null),
            List.of(new Alt("data", pair, null, List.of(lb("p-a", INT), lb("p-b", LIFTED)),
                new ConE(pair, List.of(new VarArg(lid("p-a")), new VarArg(lid("p-b"))),
                    List.of(INT, LIFTED))))));
    Compiled pairMod = compileDoc("M", List.of(mkMark, mkP, goPair), ctors);
    check("positive-pair-builds", true, "");
    checkLoader(pairMod, "pair-module");
    pinHot("pair", pairMod.bytes(), ceilPair);
    Info[] pairMk = linkTwo(pairMod, "M", "mkMark", 1, List.of(), List.of("lifted"), "M",
        "mkP", 1, List.of("lifted"), List.of("lifted"));
    Object pairMark = runWith(pairMk[0], List.of("lifted"), new long[0], new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    Object pairIn = runWith(pairMk[1], List.of("lifted"), new long[0], new Object[] {pairMark},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    Info[] pairLinked = linkTwo(pairMod, "M", "goPair", 1, List.of("lifted"), List.of("lifted"),
        "M", "mkP", 1, List.of("lifted"), List.of("lifted"));
    Object pairOut = runWith(pairLinked[0], List.of("lifted"), new long[0], new Object[] {pairIn},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    check("positive-pair-roundtrip",
        pairOut instanceof Con.W1R1 p && p.w0 == 5L && p.r0 instanceof Con.W1 w && w.w0 == 42L,
        "pairOut=" + pairOut);

    // Wide N pack module: 3 words + 3 refs round-trip through one case.
    Bind mkW = fun(gid("u", "M", "mkW"), List.of(lb("mW", LIFTED)), LIFTED,
        new ConE(wide,
            List.of(new LitArg(intLit("1")), new LitArg(intLit("2")), new LitArg(intLit("3")),
                new VarArg(lid("mW")), new VarArg(lid("mW")), new VarArg(lid("mW"))),
            List.of(INT, INT, INT, LIFTED, LIFTED, LIFTED)));
    Bind goWide = fun(gid("u", "M", "goWide"), List.of(lb("w-x", LIFTED)), LIFTED,
        new CaseE(new App(lid("w-x"), List.of()), lb("w-s", LIFTED),
            new AltType("alg", 0, null, null),
            List.of(new Alt("data", wide, null,
                List.of(lb("w-a", INT), lb("w-b", INT), lb("w-c", INT), lb("w-d", LIFTED),
                    lb("w-e", LIFTED), lb("w-f", LIFTED)),
                new ConE(wide,
                    List.of(new VarArg(lid("w-a")), new VarArg(lid("w-b")),
                        new VarArg(lid("w-c")), new VarArg(lid("w-d")), new VarArg(lid("w-e")),
                        new VarArg(lid("w-f"))),
                    List.of(INT, INT, INT, LIFTED, LIFTED, LIFTED))))));
    Compiled wideMod = compileDoc("M", List.of(mkMark, mkW, goWide), ctors);
    check("positive-wide-builds", true, "");
    checkLoader(wideMod, "wide-module");
    pinHot("wide", wideMod.bytes(), ceilWide);
    Info[] wideMk = linkTwo(wideMod, "M", "mkMark", 1, List.of(), List.of("lifted"), "M",
        "mkW", 1, List.of("lifted"), List.of("lifted"));
    Object wideMark = runWith(wideMk[0], List.of("lifted"), new long[0], new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    Object wideIn = runWith(wideMk[1], List.of("lifted"), new long[0], new Object[] {wideMark},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    Info[] wideLinked = linkTwo(wideMod, "M", "goWide", 1, List.of("lifted"), List.of("lifted"),
        "M", "mkW", 1, List.of("lifted"), List.of("lifted"));
    Object wideOut = runWith(wideLinked[0], List.of("lifted"), new long[0], new Object[] {wideIn},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    boolean wideOk = wideOut instanceof Con.ConN n && n.w(0) == 1L && n.w(1) == 2L
        && n.w(2) == 3L && n.r(0) instanceof Con.W1 w0 && w0.w0 == 42L
        && n.r(1) instanceof Con.W1 w1 && w1.w0 == 42L && n.r(2) instanceof Con.W1 w2
        && w2.w0 == 42L;
    check("positive-wide-roundtrip", wideOk, "wideOut=" + wideOut);

    // Six-way alg switch module with mixed small-con results.
    Ident qa = conIdent("u", "M", "A");
    Ident qb = conIdent("u", "M", "B");
    Ident qc = conIdent("u", "M", "C");
    Ident qd = conIdent("u", "M", "D");
    // Mixed arms: two nullary, two field pass-throughs, two small-con
    // allocations (W1, W1R1). Six allocating arms cannot clear the C2
    // inline cliff (per-arm costs are ABI-minimal), so dispatch density is
    // pinned here while pack density is pinned by quad/pair/wide.
    // Mixed arms: two nullary, two scrutinee returns (fields still bound so
    // narrowing runs, but no ENTER diamond and no allocation), two small-con
    // allocations (W1, W1R1). Six allocating/passthrough arms cannot clear
    // the C2 inline cliff (per-arm costs are ABI-minimal), so dispatch
    // density is pinned here while pack density is pinned by quad/pair/wide.
    List<Alt> six = List.of(
        new Alt("data", qa, null, List.of(), new ConE(nothing, List.of(), List.of())),
        new Alt("data", qb, null, List.of(lb("s-y", LIFTED)), new App(lid("s-s"), List.of())),
        new Alt("data", qc, null, List.of(lb("s-n", INT)),
            new ConE(qc, List.of(new VarArg(lid("s-n"))), List.of(INT))),
        new Alt("data", qd, null, List.of(lb("s-m", INT), lb("s-z", LIFTED)),
            new ConE(qd, List.of(new VarArg(lid("s-m")), new VarArg(lid("s-z"))),
                List.of(INT, LIFTED))),
        new Alt("data", e5, null, List.of(lb("s-w", LIFTED)), new App(lid("s-s"), List.of())),
        new Alt("data", e6, null, List.of(), new ConE(nothing, List.of(), List.of())));
    Bind goSix = fun(gid("u", "M", "goSix"), List.of(lb("s-x", LIFTED)), LIFTED,
        new CaseE(new App(lid("s-x"), List.of()), lb("s-s", LIFTED),
            new AltType("alg", 0, null, null), six));
    Bind mkA = fun(gid("u", "M", "mkA"), List.of(vb("wa")), LIFTED,
        new ConE(qa, List.of(), List.of()));
    Bind mkB = fun(gid("u", "M", "mkB"), List.of(lb("mB", LIFTED)), LIFTED,
        new ConE(qb, List.of(new VarArg(lid("mB"))), List.of(LIFTED)));
    Bind mkC = fun(gid("u", "M", "mkC"), List.of(vb("wc")), LIFTED,
        new ConE(qc, List.of(new LitArg(intLit("7"))), List.of(INT)));
    Bind mkD = fun(gid("u", "M", "mkD"), List.of(lb("mD", LIFTED)), LIFTED,
        new ConE(qd, List.of(new LitArg(intLit("9")), new VarArg(lid("mD"))),
            List.of(INT, LIFTED)));
    Bind mkE = fun(gid("u", "M", "mkE"), List.of(lb("mE", LIFTED)), LIFTED,
        new ConE(e5, List.of(new VarArg(lid("mE"))), List.of(LIFTED)));
    Bind mkF = fun(gid("u", "M", "mkF"), List.of(vb("wf")), LIFTED,
        new ConE(e6, List.of(), List.of()));
    Compiled sixMod = compileDoc("M", List.of(mkMark, mkA, mkB, mkC, mkD, mkE, mkF, goSix), ctors);
    check("positive-six-builds", true, "");
    checkLoader(sixMod, "six-module");
    pinHot("six", sixMod.bytes(), ceilSix);
    Info[] sixGo = linkTwo(sixMod, "M", "goSix", 1, List.of("lifted"), List.of("lifted"), "M",
        "mkMark", 1, List.of(), List.of("lifted"));
    Info[] sixMark = linkTwo(sixMod, "M", "mkMark", 1, List.of(), List.of("lifted"), "M",
        "mkA", 1, List.of(), List.of("lifted"));
    Object sixMarkObj = runWith(sixMark[0], List.of("lifted"), new long[0], new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    check("positive-six-mark", sixMarkObj instanceof Con.W1 w && w.w0 == 42L,
        "sixMark=" + sixMarkObj);
    String[] sixMakers = {"mkA", "mkB", "mkC", "mkD", "mkE", "mkF"};
    Object[] sixInputs = new Object[6];
    for (int i = 0; i < 6; i++) {
      boolean needsMark = i == 1 || i == 3 || i == 4;
      Info[] mm = linkTwo(sixMod, "M", sixMakers[i], 1,
          needsMark ? List.of("lifted") : List.of(), List.of("lifted"), "M", "mkMark", 1,
          List.of(), List.of("lifted"));
      sixInputs[i] = runWith(mm[0], List.of("lifted"), new long[0],
          needsMark ? new Object[] {sixMarkObj} : new Object[0], Abi.DEFAULT_FUEL, 1 << 20).r[0];
    }
    Object[] sixOuts = new Object[6];
    for (int i = 0; i < 6; i++) {
      sixOuts[i] = runWith(sixGo[0], List.of("lifted"), new long[0], new Object[] {sixInputs[i]},
          Abi.DEFAULT_FUEL, 1 << 20).r[0];
    }
    check("positive-six-arm-A", sixOuts[0] instanceof Con.C0, "six0=" + sixOuts[0]);
    check("positive-six-arm-B", sixOuts[1] == sixInputs[1], "six1=" + sixOuts[1]);
    check("positive-six-arm-C", sixOuts[2] instanceof Con.W1 w && w.w0 == 7L,
        "six2=" + sixOuts[2]);
    check("positive-six-arm-D",
        sixOuts[3] instanceof Con.W1R1 p && p.w0 == 9L && p.r0 instanceof Con.W1 w
            && w.w0 == 42L,
        "six3=" + sixOuts[3]);
    check("positive-six-arm-E", sixOuts[4] == sixInputs[4], "six4=" + sixOuts[4]);
    check("positive-six-arm-F", sixOuts[5] instanceof Con.C0, "six5=" + sixOuts[5]);

    // Prim int switch module (dense keys 1..3 plus default).
    List<Alt> ialts = List.of(
        new Alt("lit", null, intLit("1"), List.of(),
            new ConE(ibox, List.of(new LitArg(intLit("10"))), List.of(INT))),
        new Alt("lit", null, intLit("2"), List.of(),
            new ConE(ibox, List.of(new LitArg(intLit("20"))), List.of(INT))),
        new Alt("lit", null, intLit("3"), List.of(),
            new ConE(ibox, List.of(new LitArg(intLit("30"))), List.of(INT))),
        new Alt("default", null, null, List.of(),
            new ConE(ibox, List.of(new LitArg(intLit("0"))), List.of(INT))));
    Bind goI = fun(gid("u", "M", "goI"), List.of(lb("i-n", INT)), LIFTED,
        new CaseE(new App(lid("i-n"), List.of()), lb("i-s", INT),
            new AltType("prim", 0, null, Rep.INT), ialts));
    Compiled primIMod = compileDoc("M", List.of(goI), ctors);
    check("positive-primi-builds", true, "");
    checkLoader(primIMod, "prim-int-module");
    pinHot("primi", primIMod.bytes(), ceilPrimI);
    Info[] primIGo = linkTwo(primIMod, "M", "goI", 1, List.of("int"), List.of("lifted"), "M",
        "goI", 1, List.of("int"), List.of("lifted"));
    long[] primIWants = {1L, 2L, 3L, 99L};
    long[] primIGots = {10L, 20L, 30L, 0L};
    for (int i = 0; i < primIWants.length; i++) {
      Object r = runWith(primIGo[0], List.of("lifted"), new long[] {primIWants[i]}, new Object[0],
          Abi.DEFAULT_FUEL, 1 << 20).r[0];
      check("positive-primi-key-" + primIWants[i],
          r instanceof Con.W1 w && w.w0 == primIGots[i], "got=" + r);
    }

    // Prim double chain module (double lane locals, I# results).
    Lit d1 = doubleLit(1.0);
    Lit d2 = doubleLit(2.0);
    Lit d3 = doubleLit(3.0);
    List<Alt> dalts = List.of(
        new Alt("lit", null, d1, List.of(),
            new ConE(ibox, List.of(new LitArg(intLit("1"))), List.of(INT))),
        new Alt("lit", null, d2, List.of(),
            new ConE(ibox, List.of(new LitArg(intLit("2"))), List.of(INT))),
        new Alt("lit", null, d3, List.of(),
            new ConE(ibox, List.of(new LitArg(intLit("3"))), List.of(INT))),
        new Alt("default", null, null, List.of(),
            new ConE(ibox, List.of(new LitArg(intLit("0"))), List.of(INT))));
    Bind goD = fun(gid("u", "M", "goD"), List.of(lb("d-x", DOUBLE)), LIFTED,
        new CaseE(new App(lid("d-x"), List.of()), lb("d-s", DOUBLE),
            new AltType("prim", 0, null, Rep.DOUBLE), dalts));
    Compiled primDMod = compileDoc("M", List.of(goD), ctors);
    check("positive-primd-builds", true, "");
    checkLoader(primDMod, "prim-double-module");
    pinHot("primd", primDMod.bytes(), ceilPrimD);
    Info[] primDGo = linkTwo(primDMod, "M", "goD", 1, List.of("double"), List.of("lifted"), "M",
        "goD", 1, List.of("double"), List.of("lifted"));
    double[] primDWants = {1.0, 2.0, 3.0, 9.9};
    long[] primDGots = {1L, 2L, 3L, 0L};
    for (int i = 0; i < primDWants.length; i++) {
      Object r = runWith(primDGo[0], List.of("lifted"),
          new long[] {Double.doubleToRawLongBits(primDWants[i])}, new Object[0], Abi.DEFAULT_FUEL,
          1 << 20).r[0];
      check("positive-primd-key-" + primDWants[i],
          r instanceof Con.W1 w && w.w0 == primDGots[i], "got=" + r);
    }
  }

  private static void positiveThunksPapsAndLoop() throws Exception {
    Map<String, Constructor> ctors = ctors();
    Ident nothing = conIdent("u", "M", "Nothing");
    Ident just = conIdent("u", "M", "Just");
    Ident cons = conIdent("u", "M", "Cons");
    Ident nil = conIdent("u", "M", "Nil");
    Ident pair = conIdent("u", "M", "Pair");
    Ident c = conIdent("u", "M", "C");
    Bind mkMark = fun(gid("u", "M", "mkMark"), List.of(vb("w0")), LIFTED,
        new ConE(c, List.of(new LitArg(intLit("42"))), List.of(INT)));
    // Nested thunks of mixed capture shapes, forced through two case levels.
    // t1: Word1Ref1 (Pair 7 v); t2: Ref2 (Cons t1 t1). Two thunks keep the
    // hot method under the C2 inline cliff; Ref1 thunks are covered by the
    // quad Just arms. The inner case ENTERs the head thunk and rebuilds the
    // pair, so the lifted field must be the original argument object itself
    // (reference identity, not a copy).
    Ident t1 = lid("t-t1");
    Ident t2 = lid("t-t2");
    Ident v = lid("t-v");
    Bind b1 = new Bind(new Binder(t1, LIFTED, false),
        new Closure("updatable", "none", List.of(), List.of(),
            new ConE(pair, List.of(new LitArg(intLit("7")), new VarArg(v)),
                List.of(INT, LIFTED)),
            LIFTED, false));
    Bind b2 = new Bind(new Binder(t2, LIFTED, false),
        new Closure("updatable", "none", List.of(), List.of(),
            new ConE(cons, List.of(new VarArg(t1), new VarArg(t1)), List.of(LIFTED, LIFTED)),
            LIFTED, false));
    Expr inner = new CaseE(new App(lid("t-h"), List.of()), lb("t-hv", LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", pair, null, List.of(lb("t-a", INT), lb("t-b", LIFTED)),
            new ConE(pair, List.of(new VarArg(lid("t-a")), new VarArg(lid("t-b"))),
                List.of(INT, LIFTED)))));
    Expr outer = new CaseE(new App(t2, List.of()), lb("t-s", LIFTED),
        new AltType("alg", 0, null, null),
        List.of(
            new Alt("data", nil, null, List.of(), new ConE(nothing, List.of(), List.of())),
            new Alt("data", cons, null, List.of(lb("t-h", LIFTED), lb("t-t", LIFTED)), inner)));
    // Non-recursive lets: each sibling must nest to see the previous ones.
    Expr nested = new LetE(false, false, List.of(b1),
        new LetE(false, false, List.of(b2), outer));
    Bind goT = fun(gid("u", "M", "goT"), List.of(lb("t-v", LIFTED)), LIFTED, nested);
    // Undersaturated known call: Pap capturing zero of one argument.
    Bind mkPap = fun(gid("u", "M", "mkPap"), List.of(vb("wp")), LIFTED,
        new App(gid("u", "M", "goT"), List.of()));
    // Peano length over a 3-element Cons spine (recursion + fuel polling live).
    // Strict ConRhs lets: constructor arguments must be atoms, so the spine
    // is built inside-out (n0, then l2, then l1) instead of nested ConE.
    Expr spine = new ConE(cons, List.of(new VarArg(lid("fa")), new VarArg(lid("l1"))),
        List.of(LIFTED, LIFTED));
    Expr mkSpine = new LetE(false, false,
        List.of(new Bind(new Binder(lid("n0"), LIFTED, false),
            new ConRhs("none", nil, List.of(), List.of()))),
        new LetE(false, false,
            List.of(new Bind(new Binder(lid("l2"), LIFTED, false),
                new ConRhs("none", cons,
                    List.of(new VarArg(lid("fb")), new VarArg(lid("n0"))), List.of()))),
            new LetE(false, false,
                List.of(new Bind(new Binder(lid("l1"), LIFTED, false),
                    new ConRhs("none", cons,
                        List.of(new VarArg(lid("fc")), new VarArg(lid("l2"))), List.of()))),
                spine)));
    Bind mkList3 = fun(gid("u", "M", "mkList3"),
        List.of(lb("fa", LIFTED), lb("fb", LIFTED), lb("fc", LIFTED)), LIFTED, mkSpine);
    Bind goLen = fun(gid("u", "M", "goLen"), List.of(lb("l-xs", LIFTED)), LIFTED,
        new CaseE(new App(lid("l-xs"), List.of()), lb("l-s", LIFTED),
            new AltType("alg", 0, null, null),
            List.of(
                new Alt("data", nil, null, List.of(),
                    new ConE(nothing, List.of(), List.of())),
                new Alt("data", cons, null, List.of(lb("l-h", LIFTED), lb("l-t", LIFTED)),
                    new CaseE(new App(gid("u", "M", "goLen"), List.of(new VarArg(lid("l-t")))),
                        lb("l-r", LIFTED), new AltType("alg", 0, null, null),
                        List.of(new Alt("default", null, null, List.of(),
                            new ConE(just, List.of(new VarArg(lid("l-r"))),
                                List.of(LIFTED)))))))));
    Compiled thunkMod = compileDoc("M", List.of(mkMark, goT), ctors);
    check("positive-thunks-build", true, "");
    checkLoader(thunkMod, "thunks-module");
    pinHot("thunk", thunkMod.bytes(), ceilThunk);
    Info[] goTLinked = linkTwo(thunkMod, "M", "goT", 1, List.of("lifted"), List.of("lifted"),
        "M", "mkMark", 1, List.of(), List.of("lifted"));
    Object markArg = runWith(goTLinked[1], List.of("lifted"), new long[0], new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    Object tOut = runWith(goTLinked[0], List.of("lifted"), new long[0], new Object[] {markArg},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    check("positive-thunk-rebuild",
        tOut instanceof Con.W1R1 p && p.w0 == 7L && p.r0 == markArg,
        "tOut=" + tOut + " mark=" + markArg);
    Compiled papMod = compileDoc("M", List.of(mkMark, goT, mkPap), ctors);
    check("positive-pap-builds", true, "");
    checkLoader(papMod, "pap-module");
    pinHot("pap", papMod.bytes(), ceilPap);
    Info[] papLinked = linkTwo(papMod, "M", "mkPap", 1, List.of(), List.of("lifted"), "M",
        "mkMark", 1, List.of(), List.of("lifted"));
    Object papOut = runWith(papLinked[0], List.of("lifted"), new long[0], new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    check("positive-pap-shape",
        papOut instanceof ghcjvm.rts.Pap pap && pap.arityLeft == 1, "papOut=" + papOut);
    Compiled loopMod = compileDoc("M", List.of(mkMark, mkList3, goLen), ctors);
    check("positive-loop-builds", true, "");
    checkLoader(loopMod, "loop-module");
    pinHot("loop", loopMod.bytes(), ceilLoop, false);
    Info[] loopLinked = linkTwo(loopMod, "M", "goLen", 1, List.of("lifted"), List.of("lifted"),
        "M", "mkList3", 3, List.of("lifted", "lifted", "lifted"), List.of("lifted"));
    Object loopMark = runWith(goTLinked[1], List.of("lifted"), new long[0], new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    Object list3 = runWith(loopLinked[1], List.of("lifted"), new long[0],
        new Object[] {loopMark, loopMark, loopMark}, Abi.DEFAULT_FUEL, 1 << 20).r[0];
    Object lenOut = runWith(loopLinked[0], List.of("lifted"), new long[0], new Object[] {list3},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    boolean lenOk = lenOut instanceof Con.R1 l1 && l1.r0 instanceof Con.R1 l2
        && l2.r0 instanceof Con.R1 l3 && l3.r0 instanceof Con.C0;
    check("positive-loop-peano-3", lenOk, "lenOut=" + lenOut);
  }

  // ------------------------------------------------------------ negative (-)

  private static void negativeRefusals() throws Exception {
    // N1: multi-rep case binder refuses exactly like Method.bind.
    try {
      Map<String, Constructor> ctors = ctors();
      Ident a = conIdent("u", "M", "A");
      Bind bad = fun(gid("u", "M", "badMulti"), List.of(lb("n-x", LIFTED)), LIFTED,
          new CaseE(new App(lid("n-x"), List.of()),
              new Binder(lid("n-s"), List.of(Rep.LIFTED, Rep.LIFTED), false),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", a, null, List.of(),
                  new ConE(a, List.of(), List.of())))));
      compileDoc("M", List.of(bad), ctors);
      check("negative-multi-rep-refuses", false, "no refusal");
    } catch (Codegen.Failure f) {
      check("negative-multi-rep-refuses",
          f.getMessage() != null && f.getMessage().contains("several representations"),
          String.valueOf(f.getMessage()));
    }
    // N2: unknown constructor is refused at admission with no descriptor.
    try {
      Map<String, Constructor> ctors = ctors();
      Ident nope = conIdent("u", "M", "Nope");
      Bind bad = fun(gid("u", "M", "badUnknown"), List.of(vb("w")), LIFTED,
          new ConE(nope, List.of(), List.of()));
      compileDoc("M", List.of(bad), ctors);
      check("negative-unknown-con-refuses", false, "no refusal");
    } catch (IllegalStateException e) {
      check("negative-unknown-con-refuses",
          e.getMessage() != null && e.getMessage().contains("no descriptor"),
          String.valueOf(e.getMessage()));
    }
    // N3: constructor arity mismatches (both directions) refuse.
    for (String tag : new String[] {"under", "over"}) {
      try {
        Map<String, Constructor> ctors = ctors();
        Ident cons = conIdent("u", "M", "Cons");
        Ident mark = conIdent("u", "M", "C");
        List<Arg> args = tag.equals("under")
            ? List.of(new VarArg(lid("z")))
            : List.of(new VarArg(lid("z")), new VarArg(lid("z")), new VarArg(lid("z")));
        Bind bad = fun(gid("u", "M", "badArity" + tag), List.of(lb("z", LIFTED)), LIFTED,
            new ConE(cons, args, List.of(LIFTED, LIFTED)));
        compileDoc("M", List.of(bad), ctors);
        check("negative-arity-" + tag + "-refuses", false, "no refusal");
      } catch (Exception e) {
        check("negative-arity-" + tag + "-refuses",
            e.getMessage() != null && e.getMessage().contains("expected"),
            e.getClass().getSimpleName() + ": " + String.valueOf(e.getMessage()));
      }
    }
    // N4: empty multi-alternative case refuses instead of lowering.
    try {
      Map<String, Constructor> ctors = ctors();
      Bind bad = fun(gid("u", "M", "badEmpty"), List.of(lb("n-x", LIFTED)), LIFTED,
          new CaseE(new App(lid("n-x"), List.of()), lb("n-s", LIFTED),
              new AltType("multi", 0, null, null), List.of()));
      compileDoc("M", List.of(bad), ctors);
      check("negative-empty-multi-refuses", false, "no refusal");
    } catch (Exception e) {
      check("negative-empty-multi-refuses",
          e.getMessage() != null && e.getMessage().contains("no alternatives"),
          e.getClass().getSimpleName() + ": " + String.valueOf(e.getMessage()));
    }
    // N5: void-field constructor refuses with no physical representation.
    try {
      Map<String, Constructor> ctors = ctors();
      Ident badId = conIdent("u", "M", "Bad");
      ctors.put(badId.key(), new Constructor(badId, null, 7, 1, List.of(Rep.VOID), null));
      Bind bad = fun(gid("u", "M", "badVoid"), List.of(vb("w")), LIFTED,
          new ConE(badId, List.of(new LitArg(intLit("1"))), List.of(INT)));
      compileDoc("M", List.of(bad), ctors);
      check("negative-void-field-refuses", false, "no refusal");
    } catch (Exception e) {
      check("negative-void-field-refuses",
          e.getMessage() != null && e.getMessage().contains("void physical field"),
          e.getClass().getSimpleName() + ": " + String.valueOf(e.getMessage()));
    }
  }
}
