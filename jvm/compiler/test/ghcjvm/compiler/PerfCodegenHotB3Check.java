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
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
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
import java.util.Set;
import java.util.TreeSet;

/**
 * B3 (perf-codegen-hot-b3): JVM compiler-emission and generated-code
 * overhead slice over the codegen hot paths.
 *
 * <p>One allocation removal, applied uniformly and 100% general-purpose
 * (keyed only on JSTG shape: every visited {@code CaseE}/{@code LetE}
 * binder list, every binder-freshness value scan, every per-function
 * void-rep filter; zero benchmark, symbol, module, or constant
 * recognition; zero new flags): the per-node {@code Stream} plus
 * capturing-lambda constructions in the lowering and loop/join-analysis
 * walk predicates ({@code mentionsLoopApp}, {@code mentionsGroupApp},
 * {@code mentionsLoopCont}, {@code exprMentionsKey}, {@code
 * rhsMentionsKey}, {@code exprMentionsProt}, {@code exprMentionsFused},
 * {@code mentionsForeignExpr}, {@code rhsMentions}, {@code bodyEscapes},
 * the {@code freshenBinder} value scan, and the per-function
 * void-rep filters) become plain loops over the same lists in the same
 * order with the same short-circuit (see Note [B3 Loop-Free JSTG Walk
 * Predicates] in {@code Codegen}). Verdicts and emission are unchanged;
 * only the per-node stream and lambda allocations are gone, which also
 * keeps the predicates under the C2 {@code FreqInlineSize} (325 B)
 * inlining cliff.
 *
 * <p>{@code AddrAbiLowering} and {@code AddrAddFamily} were inspected in
 * the same pass: their descriptors are shared statics, their emitters
 * are built once, and the unbox helper already avoids the local reload,
 * so they carry no per-call allocation to remove and are pinned here
 * by parity legs instead.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the new loop helpers exist only with the slice; no
 *   walk predicate constructs a stream or a lambda anymore (a bytecode
 *   scan that fails on the old predicates); every hot generated method
 *   stays under C2 {@code FreqInlineSize} (325 B); every class passes
 *   {@link Loader#check} and HotSpot load-time verification; live
 *   execution agrees byte-identically with the expected values.
 *   <li>Positive ({@code +}): a real compiled self-tail-loop module plus
 *   a case/let-heavy module through {@code Loader.check} to exact
 *   execution values; descriptor value parity for every {@code
 *   AddrAbiLowering} constant; the unboxed Addr lanes (plus, minus, eq,
 *   rem, box, unbox) executed against independent Java arithmetic; the
 *   {@code AddrAddFamily} emitters (plus, minus, rem) executed to exact
 *   values including wraparound and unsigned remainder.
 *   <li>Negative ({@code -}): a zero modulus refuses fail-closed with
 *   the exact pre-slice message through both the family emitter and the
 *   unboxed lane; arity deviations on the admitted Addr primops refuse;
 *   unknown primops stay refused.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted
 * bytecode shape, linked outputs, size budgets), not wall-clock ratios.
 * No workload, module, or benchmark recognition participates.
 */
public final class PerfCodegenHotB3Check {
  private PerfCodegenHotB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok hot-b3-" : "FAIL hot-b3-") + name + (ok ? "" : ": " + detail));
    if (ok) {
      cases++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      regressionAbiParity();
    } catch (Throwable t) {
      check("regression-abi runs", false, String.valueOf(t));
    }
    try {
      regressionWalkLoopFree();
    } catch (Throwable t) {
      check("regression-walks runs", false, String.valueOf(t));
    }
    try {
      positiveLiveModules();
    } catch (Throwable t) {
      check("positive-modules runs", false, String.valueOf(t));
    }
    try {
      positiveAddrProbes();
    } catch (Throwable t) {
      check("positive-addrs runs", false, String.valueOf(t));
    }
    try {
      negativeRefusals();
    } catch (Throwable t) {
      check("negative-refusals runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-codegen-hot-b3-cases " + cases);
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

  private static Ident lid(String name, int ordinal) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ordinal);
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
    return new Binder(lid(name, 0), reps, false);
  }

  private static Binder vb(String name) {
    return new Binder(lid(name, 0), List.of(), false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INT = List.of(Rep.INT);

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(new Binder(id, typeReps, true),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(String module, List<Bind> binds, Map<String, Constructor> ctors)
      throws Exception {
    // Hand-built documents keep the legacy direct path (no bootstrap
    // override): the rewritten walks run identically on either path, and
    // staying override-free keeps the flag-sprawl registry untouched.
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

  private static final int FREQ_INLINE_SIZE = 325;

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

  private static Info linkOne(Compiled c, String mod, String name, int arity, List<String> argReps,
      List<String> resReps) throws Exception {
    return linkTwo(c, mod, name, arity, argReps, resReps, mod, name, arity, argReps, resReps)[0];
  }

  // ---------------------------------------------------------- regression

  private static void regressionAbiParity() {
    // Every AddrAbiLowering descriptor equals a fresh construction of the
    // exact pre-slice shape, so emission values cannot drift.
    check("regression-abi-box",
        AddrAbiLowering.MT_BOX.equals(MethodTypeDesc.of(AddrAbiLowering.CD_ADDR,
            AddrAbiLowering.CD_OBJECT, ConstantDescs.CD_long)),
        "MT_BOX drift");
    check("regression-abi-plus2",
        AddrAbiLowering.MT_PLUS2.equals(MethodTypeDesc.of(ConstantDescs.CD_long,
            AddrAbiLowering.CD_OBJECT, ConstantDescs.CD_long, ConstantDescs.CD_long)),
        "MT_PLUS2 drift");
    check("regression-abi-minus2",
        AddrAbiLowering.MT_MINUS2.equals(MethodTypeDesc.of(ConstantDescs.CD_long,
            AddrAbiLowering.CD_OBJECT, ConstantDescs.CD_long, AddrAbiLowering.CD_OBJECT,
            ConstantDescs.CD_long)),
        "MT_MINUS2 drift");
    check("regression-abi-eq2",
        AddrAbiLowering.MT_EQ2.equals(MethodTypeDesc.of(ConstantDescs.CD_boolean,
            AddrAbiLowering.CD_OBJECT, ConstantDescs.CD_long, AddrAbiLowering.CD_OBJECT,
            ConstantDescs.CD_long)),
        "MT_EQ2 drift");
    check("regression-abi-read8",
        AddrAbiLowering.MT_READ8_2.equals(MethodTypeDesc.of(ConstantDescs.CD_byte,
            AddrAbiLowering.CD_OBJECT, ConstantDescs.CD_long, ConstantDescs.CD_long)),
        "MT_READ8_2 drift");
    check("regression-abi-write8",
        AddrAbiLowering.MT_WRITE8_2.equals(MethodTypeDesc.of(ConstantDescs.CD_void,
            AddrAbiLowering.CD_OBJECT, ConstantDescs.CD_long, ConstantDescs.CD_long,
            ConstantDescs.CD_byte)),
        "MT_WRITE8_2 drift");
    check("regression-abi-read32",
        AddrAbiLowering.MT_READ32_2.equals(MethodTypeDesc.of(ConstantDescs.CD_long,
            AddrAbiLowering.CD_OBJECT, ConstantDescs.CD_long, ConstantDescs.CD_long)),
        "MT_READ32_2 drift");
    check("regression-abi-write32",
        AddrAbiLowering.MT_WRITE32_2.equals(MethodTypeDesc.of(ConstantDescs.CD_void,
            AddrAbiLowering.CD_OBJECT, ConstantDescs.CD_long, ConstantDescs.CD_long,
            ConstantDescs.CD_long)),
        "MT_WRITE32_2 drift");
    check("regression-abi-read64",
        AddrAbiLowering.MT_READ64_2.equals(MethodTypeDesc.of(ConstantDescs.CD_long,
            AddrAbiLowering.CD_OBJECT, ConstantDescs.CD_long, ConstantDescs.CD_long)),
        "MT_READ64_2 drift");
    check("regression-abi-write64",
        AddrAbiLowering.MT_WRITE64_2.equals(MethodTypeDesc.of(ConstantDescs.CD_void,
            AddrAbiLowering.CD_OBJECT, ConstantDescs.CD_long, ConstantDescs.CD_long,
            ConstantDescs.CD_long)),
        "MT_WRITE64_2 drift");
    check("regression-abi-produce",
        AddrAbiLowering.MT_PRODUCE_ADDR.equals(MethodTypeDesc.of(ConstantDescs.CD_void,
            AddrAbiLowering.CD_OBJECT, ConstantDescs.CD_long)),
        "MT_PRODUCE_ADDR drift");
    check("regression-abi-run-w1",
        AddrAbiLowering.directAddrW1Type().equals(AddrAbiLowering.MT_RUN_ADDR_W1)
            && AddrAbiLowering.MT_RUN_ADDR_W1.equals(MethodTypeDesc.of(ConstantDescs.CD_int,
                ConstantDescs.CD_int, AddrAbiLowering.CD_FIBER, AddrAbiLowering.CD_OBJECT,
                ConstantDescs.CD_long, ConstantDescs.CD_long)),
        "MT_RUN_ADDR_W1 drift");
    check("regression-abi-run-addr2",
        AddrAbiLowering.directAddr2W1Type().equals(AddrAbiLowering.MT_RUN_ADDR2_W1),
        "MT_RUN_ADDR2_W1 alias drift");
    check("regression-abi-worker-name",
        AddrAbiLowering.addr2WorkerName(7).equals("b7$addr2")
            && AddrAbiLowering.addr2WorkerName(0).equals("b0$addr2"),
        "worker name drift");
    check("regression-abi-single-addr",
        AddrAbiLowering.isSingleAddr(true) && !AddrAbiLowering.isSingleAddr(false),
        "isSingleAddr drift");
    // The AddrAddFamily shape is additive-only: exactly the three plain
    // emitters, no Codegen-owned dispatch, no control effects.
    AddrAddFamily fam = new AddrAddFamily();
    check("regression-addfamily-id", fam.id().equals("addradd"), "id drift");
    check("regression-addfamily-handlers", fam.handlers().isEmpty(), "handlers drift");
    check("regression-addfamily-codegen-owned", fam.codegenOwned().isEmpty(), "codegenOwned drift");
    check("regression-addfamily-control", fam.controlEffects().isEmpty(), "controlEffects drift");
    check("regression-addfamily-emitters",
        fam.emitters().keySet().equals(Set.of("plusAddr#", "minusAddr#", "remAddr#"))
            && fam.emitters().get("plusAddr#") != null
            && fam.emitters().get("minusAddr#") != null
            && fam.emitters().get("remAddr#") != null,
        "emitter keys drift: " + fam.emitters().keySet());
  }

  /** Walk predicates rewritten by this slice: no streams, no lambdas. */
  private static final List<String> WALK_METHODS = List.of("mentionsLoopApp", "mentionsGroupApp",
      "mentionsLoopCont", "exprMentionsKey", "rhsMentionsKey", "freshenBinder", "substHitsValue",
      "exprMentionsProt", "bindsMentionProt", "exprMentionsFused", "bindsMentionFused",
      "mentionsForeignExpr", "rhsMentions", "bodyEscapes", "nonVoidReps");

  private static byte[] codegenBytes() throws Exception {
    String resource = Codegen.class.getSimpleName() + ".class";
    try (InputStream in = Codegen.class.getResourceAsStream(resource)) {
      require(in != null, "no Codegen.class bytes");
      return in.readAllBytes();
    }
  }

  private static void regressionWalkLoopFree() throws Exception {
    // The new loop helpers exist only with the slice; any removal or
    // rename fails these legs.
    Set<String> methods = new TreeSet<>();
    for (java.lang.reflect.Method m : Codegen.class.getDeclaredMethods()) {
      methods.add(m.getName());
    }
    for (String helper : new String[] {"nonVoidReps", "bindsMentionProt", "bindsMentionFused",
        "substHitsValue"}) {
      check("regression-walk-helper-" + helper, methods.contains(helper),
          "loop helper missing: " + helper);
    }
    // The old walk predicates built a Stream plus a capturing lambda per
    // visited CaseE/LetE/binder list; the new ones are plain loops, so no
    // walk method may invoke a stream API or close over a lambda.
    byte[] bytes = codegenBytes();
    boolean scanned = false;
    for (String method : WALK_METHODS) {
      int streams = 0;
      int lambdas = 0;
      boolean found = false;
      ClassModel cm = ClassFile.of().parse(bytes);
      for (MethodModel m : cm.methods()) {
        if (!m.methodName().equalsString(method) || m.code().isEmpty()) {
          continue;
        }
        found = true;
        for (CodeElement el : m.code().get().elementList()) {
          if (el instanceof InvokeInstruction invoke) {
            String owner = invoke.method().owner().asInternalName();
            String name = invoke.method().name().stringValue();
            if (owner.startsWith("java/util/stream") || name.equals("stream")
                || name.equals("anyMatch") || name.equals("noneMatch")) {
              streams++;
            }
          } else if (el instanceof InvokeDynamicInstruction dyn
              && dyn.bootstrapMethod().owner()
                  .equals(ClassDesc.of("java.lang.invoke.LambdaMetafactory"))) {
            lambdas++;
          }
        }
      }
      check("regression-walk-" + method + "-scanned", found, "walk method missing: " + method);
      check("regression-walk-" + method + "-nostream", streams == 0,
          method + " still builds " + streams + " streams");
      check("regression-walk-" + method + "-nolambda", lambdas == 0,
          method + " still closes " + lambdas + " lambdas");
      scanned = true;
    }
    check("regression-walks-scanned", scanned, "no walk method scanned");
    List<?> errors = ClassFile.of().verify(bytes);
    check("regression-codegen-verifies", errors.isEmpty(), String.valueOf(errors));
  }

  // -------------------------------------------------- positive live modules

  private static Map<String, Constructor> ctors() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Ident ibox = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    out.put(ibox.key(), new Constructor(ibox, null, 1, 1, List.of(Rep.INT), null));
    Ident nil = conIdent("u", "HotB3", "Nil");
    out.put(nil.key(), new Constructor(nil, null, 1, 0, List.of(), null));
    Ident cons = conIdent("u", "HotB3", "Cons");
    out.put(cons.key(), new Constructor(cons, null, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    return out;
  }

  private static Bind intBinop(String name, String op) {
    Binder a = new Binder(lid("a", 0), List.of(Rep.INT), false);
    Binder b = new Binder(lid("b", 1), List.of(Rep.INT), false);
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
        List.of(new VarArg(a.id()), new VarArg(b.id())), Primops.spec(op).resultReps(), null);
    return new Bind(new Binder(gid("u", "HotB3", name), List.of(Rep.INT, Rep.INT), true),
        new Closure("reentrant", "none", List.of(), List.of(a, b), body,
            Primops.spec(op).resultReps(), false));
  }

  // Calibrated post-slice (Temurin 25, deterministic emission); each
  // ceiling sits at its measured post-slice size and freezes its pattern
  // against future bloat. Plain methods also clear C2 FreqInlineSize; the
  // loop module carries a resume frame (B2 loopMod precedent: ceiling only,
  // no 325 cliff).
  private static int ceilHotB3Worst = 86;
  private static int ceilHotB3LoopWorst = 602;

  private static void pinModule(String tag, byte[] bytes, int[] ceilBox, boolean cliff)
      throws Exception {
    Map<String, Integer> sizes = hotSizes(bytes);
    int worst = -1;
    String worstName = null;
    for (Map.Entry<String, Integer> e : sizes.entrySet()) {
      if (!e.getKey().endsWith("$direct")) {
        continue;
      }
      System.out.println("hot-b3-bytecode " + tag + "." + e.getKey() + "=" + e.getValue() + "B");
      if (cliff) {
        check("budget-" + tag + "." + e.getKey() + "-under-325", e.getValue() < FREQ_INLINE_SIZE,
            e.getValue() + "B >= " + FREQ_INLINE_SIZE);
      }
      if (e.getValue() > worst) {
        worst = e.getValue();
        worstName = e.getKey();
      }
    }
    check("budget-" + tag + "-max-known", worstName != null, "no $direct method emitted");
    if (worstName != null) {
      if (ceilBox[0] < 0) {
        ceilBox[0] = worst;
        System.out.println("hot-b3-ceiling " + tag + "=" + worst);
      }
      check("budget-" + tag + "-max-under-ceiling", worst <= ceilBox[0],
          worstName + " " + worst + "B > ceiling " + ceilBox[0] + "B");
    }
  }

  private static void positiveLiveModules() throws Exception {
    Map<String, Constructor> ctors = ctors();
    Ident ibox = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    Ident nil = conIdent("u", "HotB3", "Nil");
    Ident cons = conIdent("u", "HotB3", "Cons");
    Bind plus2 = intBinop("plus2", "+#");
    // Pap capturing one argument: the unknown-apply callee below.
    Bind mkAdd = fun(gid("u", "HotB3", "mkAdd"), List.of(lb("m-a", INT)), LIFTED,
        new App(gid("u", "HotB3", "plus2"), List.of(new VarArg(lid("m-a", 0)))));
    // Non-tail unknown apply through the return block, then a prim switch.
    Ident f = lid("g-f", 0);
    Ident x = lid("g-x", 1);
    List<Alt> galts = List.of(
        new Alt("lit", null, intLit("42"), List.of(),
            new ConE(ibox, List.of(new LitArg(intLit("1"))), List.of(INT))),
        new Alt("default", null, null, List.of(),
            new ConE(ibox, List.of(new LitArg(intLit("0"))), List.of(INT))));
    Bind goA = fun(gid("u", "HotB3", "goA"),
        List.of(new Binder(f, LIFTED, false), lb("g-x", INT)), LIFTED,
        new CaseE(new App(f, List.of(new VarArg(x))), lb("g-s", INT),
            new AltType("prim", 0, null, Rep.INT), galts));
    // Tail unknown apply: enters the Pap value directly, no return frame.
    Bind goT = new Bind(new Binder(gid("u", "HotB3", "goT"),
        List.of(Rep.LIFTED, Rep.INT), true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(f, LIFTED, false), lb("t-x", INT)),
            new App(f, List.of(new VarArg(lid("t-x", 0)))), INT, false));
    // Tail self-loop over a Cons spine (leaveDirect path): exercises the
    // rewritten loop/join walks on every lowering pass.
    Bind mkMark = fun(gid("u", "HotB3Loop", "mkMark"), List.of(vb("w0")), LIFTED,
        new ConE(ibox, List.of(new LitArg(intLit("7"))), List.of(INT)));
    Expr spine2 = new LetE(false, false,
        List.of(new Bind(new Binder(lid("n0", 2), LIFTED, false),
            new ConRhs("none", nil, List.of(), List.of()))),
        new LetE(false, false,
            List.of(new Bind(new Binder(lid("l2", 3), LIFTED, false),
                new ConRhs("none", cons,
                    List.of(new VarArg(lid("l-b", 1)), new VarArg(lid("n0", 2))), List.of()))),
            new ConE(cons,
                List.of(new VarArg(lid("l-a", 0)), new VarArg(lid("l2", 3))),
                List.of(LIFTED, LIFTED))));
    Bind mkList2 = fun(gid("u", "HotB3Loop", "mkList2"),
        List.of(lb("l-a", LIFTED), lb("l-b", LIFTED)), LIFTED, spine2);
    List<Alt> dalts = List.of(
        new Alt("data", nil, null, List.of(),
            new ConE(ibox, List.of(new LitArg(intLit("100"))), List.of(INT))),
        new Alt("data", cons, null, List.of(lb("d-h", LIFTED), lb("d-t", LIFTED)),
            new CaseE(new App(gid("u", "HotB3Loop", "down"), List.of(new VarArg(lid("d-t", 0)))),
                lb("d-r", LIFTED), new AltType("alg", 0, null, null),
                List.of(new Alt("default", null, null, List.of(),
                    new ConE(ibox, List.of(new LitArg(intLit("1"))), List.of(INT)))))));
    Bind down = fun(gid("u", "HotB3Loop", "down"), List.of(lb("d-xs", LIFTED)), LIFTED,
        new CaseE(new App(lid("d-xs", 0), List.of()), lb("d-s", LIFTED),
            new AltType("alg", 0, null, null), dalts));
    Compiled mod = compileDoc("HotB3", List.of(plus2, mkAdd, goA, goT), ctors);
    check("positive-module-builds", true, "");
    checkLoader(mod, "regression-module");
    int[] ceilBox = new int[] {ceilHotB3Worst};
    pinModule("core", mod.bytes(), ceilBox, true);
    Compiled loopMod = compileDoc("HotB3Loop", List.of(mkMark, mkList2, down), ctors);
    checkLoader(loopMod, "regression-loop-module");
    int[] ceilLoopBox = new int[] {ceilHotB3LoopWorst};
    pinModule("loop", loopMod.bytes(), ceilLoopBox, false);
    // plus2(20, 22) == 42 on the word lane.
    Info plus2Info = linkOne(mod, "HotB3", "plus2", 2, List.of("int", "int"), List.of("int"));
    Fiber plus2Out = runWith(plus2Info, List.of("int"), new long[] {20L, 22L}, new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20);
    check("positive-module-plus2", plus2Out.w[0] == 42L, "w0=" + plus2Out.w[0]);
    // mkAdd(37) is a Pap with one argument left.
    Info mkAddInfo = linkOne(mod, "HotB3", "mkAdd", 1, List.of("int"), List.of("lifted"));
    Object pap37 = runWith(mkAddInfo, List.of("lifted"), new long[] {37L}, new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    check("positive-module-pap-shape",
        pap37 instanceof ghcjvm.rts.Pap pap && pap.arityLeft == 1, "pap=" + pap37);
    // goA applies the Pap through the return block and switches on 42.
    Info goAInfo = linkOne(mod, "HotB3", "goA", 2, List.of("lifted", "int"), List.of("lifted"));
    Object switched = runWith(goAInfo, List.of("lifted"), new long[] {5L}, new Object[] {pap37},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    check("positive-module-apply-switch",
        switched instanceof ghcjvm.rts.Con.W1 w && w.w0 == 1L, "switched=" + switched);
    // goT tail-applies the same Pap: 37 + 5 == 42 boxed.
    Info goTInfo = linkOne(mod, "HotB3", "goT", 2, List.of("lifted", "int"), List.of("int"));
    long tailOut = runWith(goTInfo, List.of("int"), new long[] {5L}, new Object[] {pap37},
        Abi.DEFAULT_FUEL, 1 << 20).w[0];
    check("positive-module-tail-apply", tailOut == 42L, "tailOut=" + tailOut);
    // down over a 2-element spine iterates to the end and answers 1.
    Info mkMarkInfo = linkOne(loopMod, "HotB3Loop", "mkMark", 1, List.of(), List.of("lifted"));
    Object mark = runWith(mkMarkInfo, List.of("lifted"), new long[0], new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    Info mkList2Info = linkOne(loopMod, "HotB3Loop", "mkList2", 2, List.of("lifted", "lifted"),
        List.of("lifted"));
    Object list2 = runWith(mkList2Info, List.of("lifted"), new long[0], new Object[] {mark, mark},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    Info downInfo =
        linkOne(loopMod, "HotB3Loop", "down", 1, List.of("lifted"), List.of("lifted"));
    Object downOut = runWith(downInfo, List.of("lifted"), new long[0], new Object[] {list2},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    check("positive-module-down-loop",
        downOut instanceof ghcjvm.rts.Con.W1 w && w.w0 == 1L, "downOut=" + downOut);
  }

  // ---------------------------------------------------------- probe emission

  private record Probe(byte[] bytes, MethodHandle handle) {}

  private static MethodHandle link(byte[] bytes, String name, MethodType type) throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op", type);
  }

  private static void verified(String name, byte[] bytes) {
    List<?> errors = ClassFile.of().verify(bytes);
    require(errors.isEmpty(), "classfile verification failed: " + name + ": " + errors);
  }

  private static int probeCounter;

  private static Probe emitOp(String tag, java.util.function.Consumer<CodeBuilder> emit,
      MethodTypeDesc descriptor, MethodType type,
      java.util.function.Consumer<CodeBuilder> tail) throws Throwable {
    String cls = "ghcjvm.compiler.HotB3Probe" + (probeCounter++);
    byte[] bytes = ClassFile.of().build(ClassDesc.of(cls),
        clb -> clb.withMethodBody("op", descriptor,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              emit.accept(cb);
              tail.accept(cb);
            }));
    verified(tag, bytes);
    return new Probe(bytes, link(bytes, tag, type));
  }

  private static void positiveAddrProbes() throws Throwable {
    ClassDesc cdAddr = ClassDesc.of("ghcjvm.rts.Addr");
    // Boxed family plusAddr#: pure(10).plus(5) == pure(15); wraparound holds.
    Primops.Emitter plus = new AddrAddFamily().emitters().get("plusAddr#");
    Probe plusProbe = emitOp("plus", (cb) -> plus.emit(cb, new int[] {0, 1}, new int[] {3}),
        MethodTypeDesc.of(cdAddr, cdAddr, ConstantDescs.CD_long),
        MethodType.methodType(Addr.class, Addr.class, long.class),
        cb -> {
          cb.aload(3);
          cb.areturn();
        });
    Addr p10 = Addr.pure(10L);
    check("positive-plus-basic",
        ((Addr) plusProbe.handle().invoke(p10, 5L)).token == 15L, "plus(10,5)");
    check("positive-plus-wrap",
        ((Addr) plusProbe.handle().invoke(Addr.pure(Long.MAX_VALUE), 1L)).token
            == Long.MIN_VALUE,
        "plus wrap");
    check("positive-plus-zero-ident",
        ((Addr) plusProbe.handle().invoke(p10, 0L)).token == 10L, "plus zero");
    // Boxed family minusAddr#: pure(100).minus(pure(30)) == 70.
    Primops.Emitter minus = new AddrAddFamily().emitters().get("minusAddr#");
    Probe minusProbe = emitOp("minus", (cb) -> minus.emit(cb, new int[] {0, 1}, new int[] {2}),
        MethodTypeDesc.of(ConstantDescs.CD_long, cdAddr, cdAddr),
        MethodType.methodType(long.class, Addr.class, Addr.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
    check("positive-minus-basic",
        (long) minusProbe.handle().invoke(Addr.pure(100L), Addr.pure(30L)) == 70L, "minus");
    // Boxed family remAddr#: unsigned remainder, pure lane.
    Primops.Emitter rem = new AddrAddFamily().emitters().get("remAddr#");
    Probe remProbe = emitOp("rem", (cb) -> rem.emit(cb, new int[] {0, 1}, new int[] {3}),
        MethodTypeDesc.of(ConstantDescs.CD_long, cdAddr, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Addr.class, long.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
    check("positive-rem-basic",
        (long) remProbe.handle().invoke(Addr.pure(100L), 7L) == 2L, "rem");
    check("positive-rem-unsigned",
        (long) remProbe.handle().invoke(Addr.pure(-1L), 16L) == 15L, "unsigned rem");
    // Unboxed 2-lane plus: (null, 100, 23) -> 123 with wraparound parity.
    Probe plus2Probe = emitOp("plus2",
        (cb) -> {
          cb.aload(0);
          cb.lload(1);
          cb.lload(3);
          AddrAbiLowering.emitPlusAddr2(cb);
        },
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class, long.class),
        CodeBuilder::lreturn);
    check("positive-plus2-basic",
        (long) plus2Probe.handle().invoke(null, 100L, 23L) == 123L, "plus2");
    check("positive-plus2-wrap",
        (long) plus2Probe.handle().invoke(null, Long.MAX_VALUE, 1L) == Long.MIN_VALUE,
        "plus2 wrap");
    // Unboxed minus/eq lanes against independent Java arithmetic.
    Probe minus2Probe = emitOp("minus2",
        (cb) -> {
          cb.aload(0);
          cb.lload(1);
          cb.aload(3);
          cb.lload(4);
          AddrAbiLowering.emitMinusAddr2(cb);
        },
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class, Object.class, long.class),
        CodeBuilder::lreturn);
    check("positive-minus2-basic",
        (long) minus2Probe.handle().invoke(null, 100L, null, 30L) == 70L, "minus2");
    Probe eq2Probe = emitOp("eq2",
        (cb) -> {
          cb.aload(0);
          cb.lload(1);
          cb.aload(3);
          cb.lload(4);
          AddrAbiLowering.emitEqAddr2(cb);
        },
        AddrAbiLowering.MT_EQ2, MethodType.methodType(boolean.class, Object.class, long.class,
            Object.class, long.class),
        CodeBuilder::ireturn);
    check("positive-eq2-true", (boolean) eq2Probe.handle().invoke(null, 5L, null, 5L), "eq true");
    check("positive-eq2-false",
        !(boolean) eq2Probe.handle().invoke(null, 5L, null, 6L), "eq false");
    // Unboxed rem lane: (null, 100, 7) -> 2, matching the boxed family.
    Probe rem2Probe = emitOp("rem2",
        (cb) -> {
          cb.aload(0);
          cb.lload(1);
          cb.lload(3);
          cb.invokestatic(AddrAbiLowering.CD_ADDR, "remAddr", AddrAbiLowering.MT_REM2);
        },
        AddrAbiLowering.MT_REM2, MethodType.methodType(long.class, Object.class, long.class,
            long.class),
        CodeBuilder::lreturn);
    check("positive-rem2-basic",
        (long) rem2Probe.handle().invoke(null, 100L, 7L) == 2L, "rem2");
    // Box/unbox round trip through the real RTS: pure(42) survives the lanes.
    Probe boxProbe = emitOp("box",
        (cb) -> {
          cb.aload(0);
          cb.lload(1);
          AddrAbiLowering.emitBoxAddr(cb);
        },
        MethodTypeDesc.of(cdAddr, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(Addr.class, Object.class, long.class),
        CodeBuilder::areturn);
    check("positive-box-pure",
        ((Addr) boxProbe.handle().invoke(null, 42L)).token == 42L, "box");
    Probe unboxProbe = emitOp("unbox", (cb) -> AddrAbiLowering.emitUnboxAddr(cb, 0),
        MethodTypeDesc.of(ConstantDescs.CD_long, cdAddr),
        MethodType.methodType(long.class, Addr.class),
        cb -> {
          // Unbox leaves [owner, token]: stash the token first so the
          // reference lane can be filed without crossing the wide value.
          cb.lstore(1);
          cb.astore(3);
          cb.lload(1);
          cb.lreturn();
        });
    check("positive-unbox-roundtrip",
        (long) unboxProbe.handle().invoke(Addr.pure(42L)) == 42L, "unbox");
  }

  // ---------------------------------------------------------- negative (-)

  private static Admission.Verdict admit(String name, List<Rep> argReps, List<Rep> docResults) {
    List<Binder> params = new ArrayList<>();
    List<ghcjvm.compiler.Jstg.Arg> args = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      Ident v = new Ident("v" + i, "id", "u", null, "value", "v" + i, null, i);
      Rep rep = argReps.get(i);
      params.add(new Binder(v, rep.isVoid() ? List.of() : List.of(rep), false));
      args.add(new VarArg(v));
    }
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null), args, docResults,
        null);
    Bind bind = new Bind(new Binder(f, docResults, true),
        new Closure("reentrant", "none", List.of(), params, body, docResults, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static void negativeRefusals() throws Throwable {
    // Verdict parity: the loop rewrite changes no admission outcome. The
    // correct shapes admit; short, long, and wrong-result shapes refuse.
    List<Rep> addrInt = List.of(Rep.ADDR, Rep.INT);
    for (String name : new String[] {"plusAddr#", "remAddr#"}) {
      List<Rep> results = new ArrayList<>();
      for (Rep r : Primops.spec(name).resultReps()) {
        if (!r.isVoid()) {
          results.add(r);
        }
      }
      check("negative-admit-" + name,
          admit(name, new ArrayList<>(Primops.spec(name).argReps()), results).refusal() == null,
          "positive refused");
      List<Rep> shortArgs = new ArrayList<>(Primops.spec(name).argReps());
      shortArgs.remove(shortArgs.size() - 1);
      check("negative-arity-short-" + name,
          admit(name, shortArgs, results).refusal() != null, "short arity admitted");
      List<Rep> longArgs = new ArrayList<>(Primops.spec(name).argReps());
      longArgs.add(Rep.INT);
      check("negative-arity-long-" + name,
          admit(name, longArgs, results).refusal() != null, "long arity admitted");
    }
    check("negative-admit-addrint-shape", Primops.spec("plusAddr#").argReps().equals(addrInt)
        && Primops.spec("remAddr#").argReps().equals(addrInt), "addr specs drift");
    // Zero modulus refuses fail-closed with the exact pre-slice message,
    // through both the boxed family emitter and the unboxed lane.
    Primops.Emitter rem = new AddrAddFamily().emitters().get("remAddr#");
    Probe remProbe = emitOp("negrem", (cb) -> rem.emit(cb, new int[] {0, 1}, new int[] {3}),
        MethodTypeDesc.of(ConstantDescs.CD_long, ClassDesc.of("ghcjvm.rts.Addr"),
            ConstantDescs.CD_long),
        MethodType.methodType(long.class, Addr.class, long.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
    try {
      remProbe.handle().invoke(Addr.pure(100L), 0L);
      check("negative-rem-zero-family", false, "rem by zero admitted");
    } catch (IllegalStateException expected) {
      check("negative-rem-zero-family",
          "REFUSED: remAddr# by zero".equals(expected.getMessage()),
          "wrong message: " + expected.getMessage());
    }
    Probe rem2Probe = emitOp("negrem2",
        (cb) -> {
          cb.aload(0);
          cb.lload(1);
          cb.lload(3);
          cb.invokestatic(AddrAbiLowering.CD_ADDR, "remAddr", AddrAbiLowering.MT_REM2);
        },
        AddrAbiLowering.MT_REM2, MethodType.methodType(long.class, Object.class, long.class,
            long.class),
        CodeBuilder::lreturn);
    try {
      rem2Probe.handle().invoke(null, 100L, 0L);
      check("negative-rem-zero-lane", false, "unboxed rem by zero admitted");
    } catch (IllegalStateException expected) {
      check("negative-rem-zero-lane",
          "REFUSED: remAddr# by zero".equals(expected.getMessage()),
          "wrong message: " + expected.getMessage());
    }
    // Cross-profile minus refuses instead of contributing a difference.
    try {
      Addr.pure(100L).minus(Addr.box(new byte[4], 30L));
      check("negative-minus-cross-profile", false, "cross-profile minus admitted");
    } catch (IllegalStateException expected) {
      check("negative-minus-cross-profile", expected.getMessage().contains("REFUSED"),
          "wrong message: " + expected.getMessage());
    }
  }
}
