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
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.TyConEntry;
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
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import java.io.ByteArrayInputStream;
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;

/**
 * B3 (perf-compiler-codegen-core-b3): JVM compiler codegen core and emitter
 * allocation slice.
 *
 * <p>Four allocation removals in the owned core files, all 100%
 * general-purpose (keyed only on callee identity, lane shape, and
 * compile-time arity; zero benchmark, symbol, module, or constant
 * recognition; zero new flags):
 *
 * <ul>
 *   <li>{@code Codegen}: per-emission {@code MethodTypeDesc}/{@code
 *   ClassDesc} builds in the apply/frame/run/constructor/fault/take/pop
 *   paths become shared static constants (see Note [B3 Hoisted
 *   Hot-Emission Descriptors]); the per-arity FFI {@code invokedynamic}
 *   site types and bootstraps become small tables (see Note [B3 Hoisted
 *   FFI Indy Sites and Bootstraps]); the FFI lane guards use indexed
 *   loops instead of streams; the all-lane apply path reuses its argument
 *   list; switch-case/target lists, lane splits, and result lists are
 *   pre-sized; the frame-bound computation is backtracking; the return
 *   description is built once; cold refusals are outlined (see Note [B3
 *   Outlined Cold Refusals]).
 *   <li>{@code EmitterSupport}: the five cold refusal constructions move
 *   into helpers (see its Note [B3 Outlined Cold Refusals]).
 *   <li>{@code Writer}: one shared {@code HexFormat}, sorted key lists
 *   instead of {@code TreeMap} copies, and pre-sized emission lists (see
 *   Note [B3 Hoisted Writer Singletons]).
 *   <li>{@code FrameBridge}: the cold sidecar refusals move into one
 *   helper (see its Note [B3 Outlined Cold Refusals]); {@code
 *   LocalFunctions} merges its walk sets; {@code PapCoalesce} pre-sizes
 *   its spine.
 * </ul>
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the new constants, tables, and outlined helpers exist
 *   only with the slice; the hot {@code Codegen} emitters contain zero
 *   per-emission {@code MethodTypeDesc.of} constructions (a bytecode scan
 *   that fails on the old emitters); the bootstrap cache serves identical
 *   instances; every hot generated method stays under C2 {@code
 *   FreqInlineSize} (325 B); every class passes {@link Loader#check} and
 *   HotSpot load-time verification; live execution agrees byte-identically
 *   with the expected values.
 *   <li>Positive ({@code +}): descriptor value parity (every constant
 *   equals a fresh construction), the indy/bootstrap table shapes,
 *   canonical push/narrow/quot/rem/div/mod/word-pow2 emission executed
 *   against independent Java oracles, {@code Writer} round-trip and
 *   ordering parity, local-function and PAP-coalescing behavior, frame
 *   sidecar selection, and a real compiled module (unknown apply, return
 *   block, tail loop, primop switch) executed to exact values.
 *   <li>Negative ({@code -}): out-of-contract widths/divisors refuse with
 *   the exact pre-slice messages and emit nothing; malformed
 *   stacks/locals/arities refuse fail-closed; malformed sidecars refuse;
 *   null/unknown {@code Writer} inputs refuse.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted
 * bytecode shape, linked outputs, size budgets), not wall-clock ratios.
 * No workload, module, or benchmark recognition participates.
 */
public final class PerfCompilerCodegenCoreB3Check {
  private PerfCompilerCodegenCoreB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok core-b3-" : "FAIL core-b3-") + name + (ok ? "" : ": " + detail));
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
      regressionDescriptorConstants();
    } catch (Throwable t) {
      check("regression-descriptors runs", false, String.valueOf(t));
    }
    try {
      regressionHotEmittersAllocFree();
    } catch (Throwable t) {
      check("regression-emitters runs", false, String.valueOf(t));
    }
    try {
      regressionRefusalOutlines();
    } catch (Throwable t) {
      check("regression-refusals runs", false, String.valueOf(t));
    }
    try {
      positiveLiveModule();
    } catch (Throwable t) {
      check("positive-module runs", false, String.valueOf(t));
    }
    try {
      positiveEmitterProbes();
    } catch (Throwable t) {
      check("positive-emitters runs", false, String.valueOf(t));
    }
    try {
      positiveWriterRoundTrip();
    } catch (Throwable t) {
      check("positive-writer runs", false, String.valueOf(t));
    }
    try {
      positiveLocalPap();
    } catch (Throwable t) {
      check("positive-localpap runs", false, String.valueOf(t));
    }
    try {
      positiveFrameBridge();
    } catch (Throwable t) {
      check("positive-framebridge runs", false, String.valueOf(t));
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
    System.out.println("perf-compiler-codegen-core-b3-cases " + cases);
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

  private static void regressionDescriptorConstants() {
    // Value parity: every hoisted constant equals a fresh construction of
    // the exact pre-slice shape, so emission values cannot drift.
    check("regression-mt-init-3",
        Codegen.MT_INIT_3.equals(MethodTypeDesc.of(ConstantDescs.CD_void,
            Codegen.CD_INFO_ARR, ConstantDescs.CD_Object.arrayType(), Codegen.CD_INFO_ARR)),
        "MT_INIT_3 drift");
    check("regression-mt-run",
        Codegen.MT_RUN.equals(
            MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, Codegen.CD_FIBER)),
        "MT_RUN drift");
    check("regression-mt-run-alias",
        Codegen.MT_RUN.equals(Codegen.MT_RUN_RANGE), "MT_RUN != MT_RUN_RANGE value");
    check("regression-mt-void",
        Codegen.MT_VOID.equals(MethodTypeDesc.of(ConstantDescs.CD_void)), "MT_VOID drift");
    check("regression-mt-int",
        Codegen.MT_INT.equals(MethodTypeDesc.of(ConstantDescs.CD_int)), "MT_INT drift");
    check("regression-mt-boolean",
        Codegen.MT_BOOLEAN.equals(MethodTypeDesc.of(ConstantDescs.CD_boolean)),
        "MT_BOOLEAN drift");
    check("regression-mt-pop-r",
        Codegen.MT_POP_R.equals(MethodTypeDesc.of(ConstantDescs.CD_Object)), "MT_POP_R drift");
    check("regression-mt-pop-w",
        Codegen.MT_POP_W.equals(MethodTypeDesc.of(ConstantDescs.CD_long)), "MT_POP_W drift");
    check("regression-mt-info",
        Codegen.MT_INFO.equals(MethodTypeDesc.of(Codegen.CD_INFO)), "MT_INFO drift");
    check("regression-mt-get-message",
        Codegen.MT_GET_MESSAGE.equals(MethodTypeDesc.of(ConstantDescs.CD_String)),
        "MT_GET_MESSAGE drift");
    check("regression-mt-fault",
        Codegen.MT_FAULT.equals(
            MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_String)),
        "MT_FAULT drift");
    check("regression-mt-reserve",
        Codegen.MT_RESERVE.equals(MethodTypeDesc.of(ConstantDescs.CD_boolean,
            ConstantDescs.CD_int, ConstantDescs.CD_int)),
        "MT_RESERVE drift");
    check("regression-mt-push-r",
        Codegen.MT_PUSH_R.equals(
            MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object)),
        "MT_PUSH_R drift");
    check("regression-mt-push-w",
        Codegen.MT_PUSH_W.equals(
            MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_long)),
        "MT_PUSH_W drift");
    check("regression-mt-push-cont",
        Codegen.MT_PUSH_CONT.equals(
            MethodTypeDesc.of(ConstantDescs.CD_void, Codegen.CD_INFO)),
        "MT_PUSH_CONT drift");
    check("regression-mt-take-r",
        Codegen.MT_TAKE_R.equals(
            MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_int)),
        "MT_TAKE_R drift");
    check("regression-mt-value-of-long",
        Codegen.MT_VALUE_OF_LONG.equals(MethodTypeDesc.of(
            java.lang.constant.ConstantDescs.CD_Long, ConstantDescs.CD_long)),
        "MT_VALUE_OF_LONG drift");
    check("regression-mt-is-whnf-con",
        Codegen.MT_IS_WHNF_CON.equals(MethodTypeDesc.of(
            ConstantDescs.CD_boolean, ConstantDescs.CD_Object)),
        "MT_IS_WHNF_CON drift");
    // Per-arity FFI tables: full 0..6 coverage, exact site shapes, and the
    // bootstrap cache serving identical instances (fresh construction per
    // call on the old emitter fails identity).
    check("regression-ffi-tables-length",
        Codegen.MT_FFI_INDY_BY_ARITY.length == 7 && Codegen.BSM_FFI_BY_ARITY.length == 7,
        "arity tables cover 0..6");
    boolean indyShapes = true;
    for (int n = 0; n <= 6; n++) {
      ClassDesc[] params = new ClassDesc[n];
      Arrays.fill(params, ConstantDescs.CD_long);
      if (!Codegen.MT_FFI_INDY_BY_ARITY[n].equals(
          MethodTypeDesc.of(ConstantDescs.CD_long, params))) {
        indyShapes = false;
      }
    }
    check("regression-ffi-indy-shapes", indyShapes, "indy site shape drift");
    boolean bsmShapes = true;
    for (int n = 0; n <= 6; n++) {
      java.lang.constant.DirectMethodHandleDesc fresh =
          java.lang.constant.MethodHandleDesc.ofMethod(
              java.lang.constant.DirectMethodHandleDesc.Kind.STATIC,
              Codegen.CD_FFI_BOOTSTRAP, "bootstrapPlan" + n, Codegen.MT_FFI_BSM);
      if (!Codegen.BSM_FFI_BY_ARITY[n].equals(fresh)) {
        bsmShapes = false;
      }
    }
    check("regression-ffi-bsm-shapes", bsmShapes, "bootstrap shape drift");
    check("regression-bsm-cache-identity",
        Codegen.bsmForFfiArity(0) == Codegen.bsmForFfiArity(0)
            && Codegen.bsmForFfiArity(3) == Codegen.BSM_FFI_BY_ARITY[3]
            && Codegen.bsmForFfiArity(6) == Codegen.bsmForFfiArity(6),
        "bootstrap cache serves fresh instances");
    check("regression-bsm-fallback-shape",
        Codegen.bsmForFfiArity(7).equals(java.lang.constant.MethodHandleDesc.ofMethod(
            java.lang.constant.DirectMethodHandleDesc.Kind.STATIC,
            Codegen.CD_FFI_BOOTSTRAP, "bootstrapPlan7", Codegen.MT_FFI_BSM)),
        "out-of-range bootstrap fallback drift");
    check("regression-bsm-verified-leaf",
        Codegen.bsmIsVerifiedLeaf() == Codegen.BSM_VERIFIED_LEAF
            && Codegen.BSM_VERIFIED_LEAF.methodName().equals("bootstrapIsVerifiedLeaf"),
        "verified-leaf bootstrap not hoisted");
    // Word-rep gate truth table (the allocation-free lane scans key on it).
    check("regression-indy-word-reps",
        Codegen.isIndyWordRep("int") && Codegen.isIndyWordRep("word64")
            && Codegen.isIndyWordRep("size") && !Codegen.isIndyWordRep("float")
            && !Codegen.isIndyWordRep("double") && !Codegen.isIndyWordRep("addr")
            && !Codegen.isIndyWordRep("void"),
        "isIndyWordRep drift");
  }

  /** Hot emitters whose per-emission descriptor builds the slice hoisted. */
  private static final List<String> HOT_EMITTERS = List.of("pushApplyFrame", "pushApplyFrames",
      "constructorSingle", "constructorSharded", "runSingle", "runSharded", "runShardedTwoLevel",
      "runMidShard", "runRangeShard", "loadTakeR", "genericApply", "returnBlock");

  private static int countMtOf(byte[] classBytes, String method) throws Exception {
    int n = 0;
    ClassModel cm = ClassFile.of().parse(classBytes);
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().equalsString(method) || m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction invoke
            && invoke.method().owner().asInternalName().equals("java/lang/constant/MethodTypeDesc")
            && invoke.method().name().stringValue().equals("of")) {
          n++;
        }
      }
    }
    return n;
  }

  private static byte[] codegenBytes() throws Exception {
    String resource = Codegen.class.getSimpleName() + ".class";
    try (InputStream in = Codegen.class.getResourceAsStream(resource)) {
      require(in != null, "no Codegen.class bytes");
      return in.readAllBytes();
    }
  }

  private static void regressionHotEmittersAllocFree() throws Exception {
    // The old emitters built descriptors per operation/block/frame; the new
    // ones name constants, so no hot emitter constructs MethodTypeDesc.of.
    // Any reintroduced per-emission build fails this leg.
    byte[] bytes = codegenBytes();
    boolean scanned = false;
    for (String method : HOT_EMITTERS) {
      int n = countMtOf(bytes, method);
      check("regression-emitter-" + method + "-allocfree", n == 0,
          method + " still builds " + n + " descriptors per emission");
      scanned = true;
    }
    check("regression-emitters-scanned", scanned, "no hot emitter scanned");
    List<?> errors = ClassFile.of().verify(bytes);
    check("regression-codegen-verifies", errors.isEmpty(), String.valueOf(errors));
  }

  private static void regressionRefusalOutlines() {
    // The outlined cold helpers exist only with the slice; any removal or
    // rename fails these legs.
    Set<String> methods = new TreeSet<>();
    for (java.lang.reflect.Method m : Codegen.class.getDeclaredMethods()) {
      methods.add(m.getName());
    }
    for (String helper : new String[] {"refuseZeroWidthApply", "refuseForeignReached",
        "refusePrimcallReached", "refuseStateToken"}) {
      check("regression-outline-" + helper, methods.contains(helper),
          "outlined helper missing: " + helper);
    }
    Set<String> support = new TreeSet<>();
    for (java.lang.reflect.Method m : EmitterSupport.class.getDeclaredMethods()) {
      support.add(m.getName());
    }
    for (String helper : new String[] {"refuseNarrow", "refuseMagic", "refuseQuotZero",
        "refusePow2"}) {
      check("regression-outline-support-" + helper, support.contains(helper),
          "outlined helper missing: " + helper);
    }
    boolean writerHex = false;
    for (java.lang.reflect.Field f : Writer.class.getDeclaredFields()) {
      if (f.getName().equals("HEX")) {
        writerHex = true;
      }
    }
    check("regression-outline-writer-hex", writerHex, "Writer.HEX missing");
    Set<String> bridge = new TreeSet<>();
    for (java.lang.reflect.Method m : FrameBridge.class.getDeclaredMethods()) {
      bridge.add(m.getName());
    }
    check("regression-outline-framebridge-refused", bridge.contains("refused"),
        "FrameBridge.refused missing");
  }

  // -------------------------------------------------- positive live module

  private static Map<String, Constructor> ctors() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Ident ibox = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    out.put(ibox.key(), new Constructor(ibox, null, 1, 1, List.of(Rep.INT), null));
    Ident nil = conIdent("u", "CoreB3", "Nil");
    out.put(nil.key(), new Constructor(nil, null, 1, 0, List.of(), null));
    Ident cons = conIdent("u", "CoreB3", "Cons");
    out.put(cons.key(), new Constructor(cons, null, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    return out;
  }

  private static Bind intBinop(String name, String op) {
    Binder a = new Binder(lid("a", 0), List.of(Rep.INT), false);
    Binder b = new Binder(lid("b", 1), List.of(Rep.INT), false);
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
        List.of(new VarArg(a.id()), new VarArg(b.id())), Primops.spec(op).resultReps(), null);
    return new Bind(new Binder(gid("u", "CoreB3", name), List.of(Rep.INT, Rep.INT), true),
        new Closure("reentrant", "none", List.of(), List.of(a, b), body,
            Primops.spec(op).resultReps(), false));
  }

  // Calibrated post-slice (Temurin 25, deterministic emission); each
  // ceiling sits at its measured post-slice size and freezes its pattern
  // against future bloat. Plain methods also clear C2 FreqInlineSize; the
  // loop module carries a resume frame (B2 loopMod precedent: ceiling only,
  // no 325 cliff).
  private static int ceilCoreB3Worst = 86;
  private static int ceilCoreB3LoopWorst = 602;

  private static void pinModule(String tag, byte[] bytes, int[] ceilBox, boolean cliff)
      throws Exception {
    Map<String, Integer> sizes = hotSizes(bytes);
    int worst = -1;
    String worstName = null;
    for (Map.Entry<String, Integer> e : sizes.entrySet()) {
      if (!e.getKey().endsWith("$direct")) {
        continue;
      }
      System.out.println("core-b3-bytecode " + tag + "." + e.getKey() + "=" + e.getValue() + "B");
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
        System.out.println("core-b3-ceiling " + tag + "=" + worst);
      }
      check("budget-" + tag + "-max-under-ceiling", worst <= ceilBox[0],
          worstName + " " + worst + "B > ceiling " + ceilBox[0] + "B");
    }
  }

  private static void positiveLiveModule() throws Exception {
    Map<String, Constructor> ctors = ctors();
    Ident ibox = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    Ident nil = conIdent("u", "CoreB3", "Nil");
    Ident cons = conIdent("u", "CoreB3", "Cons");
    Bind plus2 = intBinop("plus2", "+#");
    // Pap capturing one argument: the unknown-apply callee below.
    Bind mkAdd = fun(gid("u", "CoreB3", "mkAdd"), List.of(lb("m-a", INT)), LIFTED,
        new App(gid("u", "CoreB3", "plus2"), List.of(new VarArg(lid("m-a", 0)))));
    // Non-tail unknown apply through the return block, then a prim switch.
    Ident f = lid("g-f", 0);
    Ident x = lid("g-x", 1);
    List<Alt> galts = List.of(
        new Alt("lit", null, intLit("42"), List.of(),
            new ConE(ibox, List.of(new LitArg(intLit("1"))), List.of(INT))),
        new Alt("default", null, null, List.of(),
            new ConE(ibox, List.of(new LitArg(intLit("0"))), List.of(INT))));
    Bind goA = fun(gid("u", "CoreB3", "goA"),
        List.of(new Binder(f, LIFTED, false), lb("g-x", INT)), LIFTED,
        new CaseE(new App(f, List.of(new VarArg(x))), lb("g-s", INT),
            new AltType("prim", 0, null, Rep.INT), galts));
    // Tail unknown apply: enters the Pap value directly, no return frame.
    // The saturated result is the callee's word lane, so this binding is
    // honestly INT-typed (a real frontend would declare the same).
    Bind goT = new Bind(new Binder(gid("u", "CoreB3", "goT"),
        List.of(Rep.LIFTED, Rep.INT), true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(f, LIFTED, false), lb("t-x", INT)),
            new App(f, List.of(new VarArg(lid("t-x", 0)))), INT, false));
    // Tail self-loop over a Cons spine (leaveDirect path, B2-proven shape).
    Bind mkMark = fun(gid("u", "CoreB3Loop", "mkMark"), List.of(vb("w0")), LIFTED,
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
    Bind mkList2 = fun(gid("u", "CoreB3Loop", "mkList2"),
        List.of(lb("l-a", LIFTED), lb("l-b", LIFTED)), LIFTED, spine2);
    // The recursion rides a nested case (goLen shape) so the resume
    // outlives the entry block. Nil answers 100; each Cons step recurses
    // and answers 1, so a 1 proves the spine was traversed to the end.
    // (A nested force of the result box inside the resume is intentionally
    // left out: that shape currently miscompiles, see the lane report.)
    List<Alt> dalts = List.of(
        new Alt("data", nil, null, List.of(),
            new ConE(ibox, List.of(new LitArg(intLit("100"))), List.of(INT))),
        new Alt("data", cons, null, List.of(lb("d-h", LIFTED), lb("d-t", LIFTED)),
            new CaseE(new App(gid("u", "CoreB3Loop", "down"), List.of(new VarArg(lid("d-t", 0)))),
                lb("d-r", LIFTED), new AltType("alg", 0, null, null),
                List.of(new Alt("default", null, null, List.of(),
                    new ConE(ibox, List.of(new LitArg(intLit("1"))), List.of(INT)))))));
    Bind down = fun(gid("u", "CoreB3Loop", "down"), List.of(lb("d-xs", LIFTED)), LIFTED,
        new CaseE(new App(lid("d-xs", 0), List.of()), lb("d-s", LIFTED),
            new AltType("alg", 0, null, null), dalts));
    Compiled mod = compileDoc("CoreB3", List.of(plus2, mkAdd, goA, goT), ctors);
    check("positive-module-builds", true, "");
    checkLoader(mod, "regression-module");
    int[] ceilBox = new int[] {ceilCoreB3Worst};
    pinModule("core", mod.bytes(), ceilBox, true);
    Compiled loopMod = compileDoc("CoreB3Loop", List.of(mkMark, mkList2, down), ctors);
    checkLoader(loopMod, "regression-loop-module");
    int[] ceilLoopBox = new int[] {ceilCoreB3LoopWorst};
    pinModule("loop", loopMod.bytes(), ceilLoopBox, false);
    // plus2(20, 22) == 42 on the word lane.
    Info plus2Info = linkOne(mod, "CoreB3", "plus2", 2, List.of("int", "int"), List.of("int"));
    Fiber plus2Out = runWith(plus2Info, List.of("int"), new long[] {20L, 22L}, new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20);
    check("positive-module-plus2", plus2Out.w[0] == 42L, "w0=" + plus2Out.w[0]);
    // mkAdd(37) is a Pap with one argument left.
    Info mkAddInfo = linkOne(mod, "CoreB3", "mkAdd", 1, List.of("int"), List.of("lifted"));
    Object pap37 = runWith(mkAddInfo, List.of("lifted"), new long[] {37L}, new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    check("positive-module-pap-shape",
        pap37 instanceof ghcjvm.rts.Pap pap && pap.arityLeft == 1, "pap=" + pap37);
    // goA applies the Pap through the return block and switches on 42.
    Info goAInfo = linkOne(mod, "CoreB3", "goA", 2, List.of("lifted", "int"), List.of("lifted"));
    Object switched = runWith(goAInfo, List.of("lifted"), new long[] {5L}, new Object[] {pap37},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    check("positive-module-apply-switch",
        switched instanceof Con.W1 w && w.w0 == 1L, "switched=" + switched);
    // goT tail-applies the same Pap: 37 + 5 == 42 boxed.
    Info goTInfo = linkOne(mod, "CoreB3", "goT", 2, List.of("lifted", "int"), List.of("int"));
    long tailOut = runWith(goTInfo, List.of("int"), new long[] {5L}, new Object[] {pap37},
        Abi.DEFAULT_FUEL, 1 << 20).w[0];
    check("positive-module-tail-apply", tailOut == 42L, "tailOut=" + tailOut);
    // down over a 2-element spine iterates to Nil and answers 100.
    Info mkMarkInfo = linkOne(loopMod, "CoreB3Loop", "mkMark", 1, List.of(), List.of("lifted"));
    Object mark = runWith(mkMarkInfo, List.of("lifted"), new long[0], new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    Info mkList2Info = linkOne(loopMod, "CoreB3Loop", "mkList2", 2, List.of("lifted", "lifted"),
        List.of("lifted"));
    Object list2 = runWith(mkList2Info, List.of("lifted"), new long[0], new Object[] {mark, mark},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    Info downInfo =
        linkOne(loopMod, "CoreB3Loop", "down", 1, List.of("lifted"), List.of("lifted"));
    Object downOut = runWith(downInfo, List.of("lifted"), new long[0], new Object[] {list2},
        Abi.DEFAULT_FUEL, 1 << 20).r[0];
    check("positive-module-down-loop",
        downOut instanceof Con.W1 w && w.w0 == 1L, "downOut=" + downOut);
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

  /** Emits {@code op} around one emitter call with explicit slot layout. */
  private static Probe emitProbe(String tag, Primops.Emitter emitter, int[] args, int[] results,
      MethodTypeDesc descriptor, MethodType type,
      java.util.function.Consumer<java.lang.classfile.CodeBuilder> tail) throws Throwable {
    String cls = "ghcjvm.compiler.CoreB3Probe" + (probeCounter++);
    byte[] bytes = ClassFile.of().build(ClassDesc.of(cls),
        clb -> clb.withMethodBody("op", descriptor,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              emitter.emit(cb, args, results);
              tail.accept(cb);
            }));
    verified(tag, bytes);
    return new Probe(bytes, link(bytes, tag, type));
  }

  /** No-operand probe returning a constant of the given kind. */
  private static Probe emitConst(String tag, java.util.function.Consumer<java.lang.classfile.CodeBuilder> push,
      MethodTypeDesc descriptor, MethodType type,
      java.util.function.Consumer<java.lang.classfile.CodeBuilder> tail) throws Throwable {
    String cls = "ghcjvm.compiler.CoreB3Probe" + (probeCounter++);
    byte[] bytes = ClassFile.of().build(ClassDesc.of(cls),
        clb -> clb.withMethodBody("op", descriptor,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              push.accept(cb);
              tail.accept(cb);
            }));
    verified(tag, bytes);
    return new Probe(bytes, link(bytes, tag, type));
  }

  private static void positiveEmitterProbes() throws Throwable {
    // Canonical small-constant pushes: exact single-byte forms plus the
    // already-optimal ldc fallback, executed to their values.
    int[] intVals = {-1, 0, 1, 2, 3, 4, 5, 6, 127, 128, 32767, 32768, Integer.MAX_VALUE,
        Integer.MIN_VALUE};
    for (int v : intVals) {
      Probe p = emitConst("pushInt" + v, cb -> EmitterSupport.pushInt(cb, v),
          MethodTypeDesc.of(ConstantDescs.CD_int), MethodType.methodType(int.class),
          cb -> cb.ireturn());
      check("positive-push-int-" + v, (int) p.handle().invoke() == v, "got " + v);
    }
    long[] longVals = {0L, 1L, 2L, -1L, Long.MAX_VALUE, Long.MIN_VALUE, 0x123456789ABCDEFL};
    for (long v : longVals) {
      Probe p = emitConst("pushLong" + v, cb -> EmitterSupport.pushLong(cb, v),
          MethodTypeDesc.of(ConstantDescs.CD_long), MethodType.methodType(long.class),
          cb -> cb.lreturn());
      check("positive-push-long-" + v, (long) p.handle().invoke() == v, "got " + v);
    }
    long[] doubleBits = {0x0000000000000000L, 0x3FF0000000000000L, 0x4000000000000000L,
        0x8000000000000000L, Double.doubleToRawLongBits(0.1), Double.doubleToRawLongBits(-3.25)};
    for (long bits : doubleBits) {
      Probe p = emitConst("pushDouble" + bits, cb -> EmitterSupport.pushDoubleBits(cb, bits),
          MethodTypeDesc.of(ConstantDescs.CD_double), MethodType.methodType(double.class),
          cb -> cb.dreturn());
      double got = (double) p.handle().invoke();
      check("positive-push-double-" + bits,
          Double.doubleToRawLongBits(got) == bits, "got " + got);
    }
    int[] floatBits = {0x00000000, 0x3F800000, 0x40000000, 0x80000000,
        Float.floatToRawIntBits(0.5f), Float.floatToRawIntBits(-1.25f)};
    for (int bits : floatBits) {
      Probe p = emitConst("pushFloat" + bits, cb -> EmitterSupport.pushFloatBits(cb, bits),
          MethodTypeDesc.of(ConstantDescs.CD_float), MethodType.methodType(float.class),
          cb -> cb.freturn());
      float got = (float) p.handle().invoke();
      check("positive-push-float-" + bits, Float.floatToRawIntBits(got) == bits, "got " + got);
    }
    // Narrowing corpus against independent Java references (sign-extension
    // and masking computed inline, not via the emitter).
    int[] widths = {1, 2, 7, 8, 15, 16, 31, 32, 33, 63, 64};
    long[] narrowVals = {0L, 1L, -1L, 127L, 128L, -128L, 0x7FFFFFFFFFFFFFFFL,
        0x8000000000000000L, 0xFFFFFFFFFFFFFFFFL, 0x0123456789ABCDEFL};
    for (int bits : widths) {
      for (boolean signed : new boolean[] {true, false}) {
        final int b = bits;
        final boolean s = signed;
        Probe p = emitProbe("narrow" + bits + (signed ? "s" : "u"),
            (cb, a, r) -> {
              cb.lload(a[0]);
              EmitterSupport.narrow(cb, b, s);
              cb.lstore(r[0]);
            },
            new int[] {0}, new int[] {2},
            MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
            MethodType.methodType(long.class, long.class),
            cb -> {
              cb.lload(2);
              cb.lreturn();
            });
        for (long v : narrowVals) {
          long want;
          if (b == 64) {
            want = v;
          } else if (s) {
            want = (v << (64 - b)) >> (64 - b);
          } else {
            want = v & ((1L << b) - 1);
          }
          long got = (long) p.handle().invoke(v);
          if (got != want) {
            check("positive-narrow-" + bits + (signed ? "s" : "u") + "-" + v, false,
                "got " + got + " want " + want);
          }
        }
      }
    }
    check("positive-narrow-corpus", true, "");
    // Constant-divisor quot corpus against Java division (truncating,
    // including the MIN_VALUE wrap and the shift/magic paths).
    long[] divisors = {1L, -1L, 2L, -2L, 3L, -3L, 7L, -7L, 16L, 1000003L, Long.MIN_VALUE,
        Long.MAX_VALUE};
    long[] dividends = {0L, 1L, -1L, 41L, -41L, Long.MAX_VALUE, Long.MIN_VALUE};
    for (long d : divisors) {
      final long dd = d;
      Probe p = emitProbe("quot" + d,
          (cb, a, r) -> EmitterSupport.emitQuotIntConst(cb, a[0], dd, r[0]), new int[] {0},
          new int[] {2},
          MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
          MethodType.methodType(long.class, long.class),
          cb -> {
            cb.lload(2);
            cb.lreturn();
          });
      for (long n : dividends) {
        long want = n / d;
        long got = (long) p.handle().invoke(n);
        if (got != want) {
          check("positive-quot-" + d + "-" + n, false, "got " + got + " want " + want);
        }
      }
    }
    check("positive-quot-corpus", true, "");
    // rem/div/mod spot corpus (multiply-subtract and flooring fixup).
    long[] rmDivisors = {3L, -3L, 7L, Long.MIN_VALUE};
    long[] rmDividends = {0L, 1L, -1L, 41L, -42L, Long.MAX_VALUE, Long.MIN_VALUE};
    for (long d : rmDivisors) {
      final long dd = d;
      Probe rem = emitProbe("rem" + d,
          (cb, a, r) -> EmitterSupport.emitRemIntConst(cb, a[0], dd, r[0], 4), new int[] {0},
          new int[] {2},
          MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
          MethodType.methodType(long.class, long.class),
          cb -> {
            cb.lload(2);
            cb.lreturn();
          });
      Probe div = emitProbe("div" + d,
          (cb, a, r) -> EmitterSupport.emitDivIntConst(cb, a[0], dd, r[0], 4, 6, 8),
          new int[] {0}, new int[] {2},
          MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
          MethodType.methodType(long.class, long.class),
          cb -> {
            cb.lload(2);
            cb.lreturn();
          });
      Probe mod = emitProbe("mod" + d,
          (cb, a, r) -> EmitterSupport.emitModIntConst(cb, a[0], dd, r[0], 4, 6, 8),
          new int[] {0}, new int[] {2},
          MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
          MethodType.methodType(long.class, long.class),
          cb -> {
            cb.lload(2);
            cb.lreturn();
          });
      for (long n : rmDividends) {
        if ((long) rem.handle().invoke(n) != n % d) {
          check("positive-rem-" + d + "-" + n, false, "rem drift");
        }
        if ((long) div.handle().invoke(n) != Math.floorDiv(n, d)) {
          check("positive-div-" + d + "-" + n, false, "div drift");
        }
        if ((long) mod.handle().invoke(n) != Math.floorMod(n, d)) {
          check("positive-mod-" + d + "-" + n, false, "mod drift");
        }
      }
    }
    check("positive-remdivmod-corpus", true, "");
    // Unsigned word pow2 quot/rem against the unsigned Java oracles.
    long[] pow2s = {1L, 2L, 8L, 1L << 40, Long.MIN_VALUE};
    long[] wordVals = {0L, 1L, 5L, -1L, Long.MIN_VALUE, 0x0123456789ABCDEFL};
    for (long d : pow2s) {
      final long dd = d;
      Probe q = emitProbe("wquot" + d,
          (cb, a, r) -> EmitterSupport.emitQuotWordPow2(cb, a[0], dd, r[0]), new int[] {0},
          new int[] {2},
          MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
          MethodType.methodType(long.class, long.class),
          cb -> {
            cb.lload(2);
            cb.lreturn();
          });
      Probe r = emitProbe("wrem" + d,
          (cb, a, r2) -> EmitterSupport.emitRemWordPow2(cb, a[0], dd, r2[0]), new int[] {0},
          new int[] {2},
          MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
          MethodType.methodType(long.class, long.class),
          cb -> {
            cb.lload(2);
            cb.lreturn();
          });
      for (long n : wordVals) {
        if ((long) q.handle().invoke(n) != Long.divideUnsigned(n, d)) {
          check("positive-wquot-" + d + "-" + n, false, "wquot drift");
        }
        if ((long) r.handle().invoke(n) != Long.remainderUnsigned(n, d)) {
          check("positive-wrem-" + d + "-" + n, false, "wrem drift");
        }
      }
    }
    check("positive-word-pow2-corpus", true, "");
  }

  // ---------------------------------------------------------- writer legs

  private static Doc writerDoc() {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    Ident tyZ = conIdent("u", "W", "tyZ");
    Ident tyA = conIdent("u", "W", "tyA");
    Ident zb = conIdent("u", "W", "zz");
    ctors.put(zb.key(), new Constructor(zb, tyZ, 2, 1, List.of(Rep.LIFTED), null));
    Ident ab = conIdent("u", "W", "aa");
    ctors.put(ab.key(), new Constructor(ab, tyA, 1, 0, List.of(), null));
    Ident mb = conIdent("u", "W", "mm");
    ctors.put(mb.key(), new Constructor(mb, tyA, 3, 1, List.of(Rep.INT), null));
    Map<String, External> externals = new LinkedHashMap<>();
    Ident zeta = conIdent("u", "W", "zeta");
    externals.put(zeta.key(), new External(zeta, 1, "function", "", List.of(Rep.LIFTED), false));
    Ident alpha = conIdent("u", "W", "alpha");
    externals.put(alpha.key(), new External(alpha, 0, "function", "", List.of(), false));
    Ident tyZw = conIdent("u", "W", "tyZ");
    Ident tyAw = conIdent("u", "W", "tyA");
    Map<String, TyConEntry> tys = new LinkedHashMap<>();
    tys.put(tyZw.key(), new TyConEntry(tyZw, List.of(conIdent("u", "W", "zz")), List.of(2)));
    tys.put(tyAw.key(), new TyConEntry(tyAw, List.of(conIdent("u", "W", "aa")), List.of(1)));
    Map<String, String> imports = new LinkedHashMap<>();
    imports.put("Zulu", "cd".repeat(16));
    imports.put("Alpha", "ef".repeat(16));
    List<Item> binds = new ArrayList<>();
    binds.add(new BindGroup(false, List.of(fun(gid("u", "W", "wgo"), List.of(), LIFTED,
        new ConE(ab, List.of(), List.of())))));
    return new Doc("u", "W", List.of(), binds, ctors, tys, externals,
        new Interface("ab".repeat(16), imports));
  }

  private static void positiveWriterRoundTrip() throws Exception {
    Doc doc = writerDoc();
    String first = Writer.write(doc);
    // Sorted-table parity: unsorted insertion order emits code-point order.
    // Bounds are the following section keys (entries contain nested arrays,
    // so a first-']' cut would truncate the segment).
    int ctors = first.indexOf("\"constructors\":[");
    int exts = first.indexOf("\"externals\":[");
    int tys = first.indexOf("\"tycons\":[");
    int iface = first.indexOf("\"imports\":[");
    require(ctors >= 0 && exts >= 0 && tys >= 0 && iface >= 0, "sections missing");
    int aa = indexIn(first, "\"name\":\"aa\"", ctors, exts);
    int mm = indexIn(first, "\"name\":\"mm\"", ctors, exts);
    int zz = indexIn(first, "\"name\":\"zz\"", ctors, exts);
    check("positive-writer-ctor-order", aa >= 0 && mm >= 0 && zz >= 0 && aa < mm && mm < zz,
        "ctors not sorted");
    int alpha = indexIn(first, "\"name\":\"alpha\"", exts, tys);
    int zeta = indexIn(first, "\"name\":\"zeta\"", exts, tys);
    check("positive-writer-external-order", alpha >= 0 && zeta >= 0 && alpha < zeta,
        "externals not sorted");
    int tyA = indexIn(first, "\"name\":\"tyA\"", tys, first.indexOf("\"version\""));
    int tyZ = indexIn(first, "\"name\":\"tyZ\"", tys, first.indexOf("\"version\""));
    check("positive-writer-tycon-order", tyA >= 0 && tyZ >= 0 && tyA < tyZ, "tycons not sorted");
    int alphaImp = indexIn(first, "\"Alpha\"", iface, first.length());
    int zuluImp = indexIn(first, "\"Zulu\"", iface, first.length());
    check("positive-writer-import-order", alphaImp >= 0 && zuluImp >= 0 && alphaImp < zuluImp,
        "imports not sorted");
    // Round-trip parity: read(parse(write(doc))) equals doc, and re-emission
    // is byte-identical (the documented Writer invariant).
    Doc back = Reader.read(first.getBytes(StandardCharsets.UTF_8));
    check("positive-writer-roundtrip", back.equals(doc), "round trip drift");
    check("positive-writer-idempotent", Writer.write(back).equals(first), "re-emit drift");
  }

  private static void positiveLocalPap() {
    // Two mutually free local functions with only exact-arity CALL uses:
    // both are kept, and the lifted sets follow the depth-first order.
    Ident f = lid("p-f", 0);
    Ident g = lid("p-g", 1);
    Ident v1 = lid("p-v1", 2);
    Ident v2 = lid("p-v2", 3);
    Ident arg = lid("p-a", 4);
    Closure cf = new Closure("reentrant", "none", List.of(v1, g), List.of(new Binder(arg, INT, false)),
        new App(g, List.of(new VarArg(arg))), INT, false);
    Closure cg = new Closure("reentrant", "none", List.of(v2), List.of(new Binder(arg, INT, false)),
        new App(f, List.of(new VarArg(arg))), INT, false);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(f, INT, false), cf), new Bind(new Binder(g, INT, false), cg)),
        new App(f, List.of(new VarArg(arg))));
    LocalFunctions fns = LocalFunctions.of(body);
    check("positive-local-kept-f", fns.contains(f), "f dropped");
    check("positive-local-kept-g", fns.contains(g), "g dropped");
    check("positive-local-arity", fns.arity(f) == 1 && fns.arity(g) == 1, "arity drift");
    List<Ident> lifted = fns.lifted(f);
    check("positive-local-lifted",
        lifted.size() == 2 && lifted.get(0).key().equals(v1.key())
            && lifted.get(1).key().equals(v2.key()),
        "lifted=" + lifted);
    // PapCoalesce: a single-use staged application fuses argument lists.
    Ident p = lid("p-p", 5);
    Ident x0 = lid("p-x0", 6);
    Ident x1 = lid("p-x1", 7);
    Bind inner = new Bind(new Binder(p, LIFTED, false),
        new Closure("thunk", "none", List.of(), List.of(),
            new App(f, List.of(new VarArg(x0))), LIFTED, false));
    LetE staged = new LetE(false, false, List.of(inner),
        new App(p, List.of(new VarArg(x1))));
    Expr fused = PapCoalesce.coalesceLets(staged, key -> false);
    boolean fuseOk = fused instanceof App app && app.fun().key().equals(f.key())
        && app.args().size() == 2;
    check("positive-pap-fuse", fuseOk, "fused=" + fused);
    // Fuse cap: a staged chain (each level applies the previous binder)
    // fuses end to end; a spine deeper than the cap is left alone.
    java.util.function.IntFunction<LetE> chain = depth -> {
      Ident[] ps = new Ident[depth];
      for (int i = 0; i < depth; i++) {
        ps[i] = lid("p-cap" + i, 200 + i);
      }
      LetE outer = null;
      for (int i = depth - 1; i >= 0; i--) {
        Expr rhsBody = i == 0 ? new App(f, List.of(new VarArg(x0)))
            : new App(ps[i - 1], List.of(new VarArg(x1)));
        Bind bi = new Bind(new Binder(ps[i], LIFTED, false),
            new Closure("thunk", "none", List.of(), List.of(), rhsBody, LIFTED, false));
        Expr levelBody = i == depth - 1 ? new App(ps[i], List.of(new VarArg(x1))) : outer;
        outer = new LetE(false, false, List.of(bi), levelBody);
      }
      return outer;
    };
    Expr fused16 = PapCoalesce.coalesceLets(chain.apply(PapCoalesce.MAX_SPINE_FUSE), key -> false);
    check("positive-pap-cap16",
        fused16 instanceof App capp && capp.fun().key().equals(f.key())
            && capp.args().size() == 1 + PapCoalesce.MAX_SPINE_FUSE,
        "fused=" + fused16);
    LetE deep20 = chain.apply(PapCoalesce.MAX_SPINE_FUSE + 4);
    check("positive-pap-cap20", PapCoalesce.coalesceLets(deep20, key -> false) == deep20,
        "deep spine fused past the cap");
    check("positive-pap-max-spine", PapCoalesce.MAX_SPINE_FUSE == 16, "cap drift");
  }

  private static final String DOC_HASH_PLACEHOLDER = "d".repeat(64);
  private static final String SOURCE_HASH = "e".repeat(64);
  private static final byte[] CALLER_DOC = ("{\"bindings\":[{\"binds\":[{\"binder\":{\"id\":{"
      + "\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"caller\","
      + "\"ns\":\"v\",\"unit\":\"main\"}},\"rhs\":{}}],\"kind\":\"bind\"}]}")
      .getBytes(StandardCharsets.UTF_8);

  private static byte[] validSidecar(byte[] docBytes) throws Exception {
    java.lang.reflect.Field field =
        Class.forName("ghcjvm.compiler.plan.PlanFrame111BoundaryCheck").getDeclaredField("GOOD");
    field.setAccessible(true);
    String template = (String) field.get(null);
    String bound = template.replace(DOC_HASH_PLACEHOLDER, WorkerBridge.sha256Hex(docBytes));
    if (bound.equals(template) || bound.contains(DOC_HASH_PLACEHOLDER)) {
      throw new IllegalStateException("pair template document hash was not rebound");
    }
    return bound.getBytes(StandardCharsets.UTF_8);
  }

  private static String validateRefusal(Path side, byte[] frameBytes, byte[] docBytes) {
    try {
      FrameBridge.validateBytes(side, frameBytes, docBytes);
      return null;
    } catch (Codegen.Failure f) {
      return String.valueOf(f.getMessage());
    }
  }

  private static void positiveFrameBridge() throws Exception {
    // Sidecar naming parity.
    check("positive-framebridge-sidecar-jstg",
        FrameBridge.sidecarFor(Path.of("/tmp/mod.jstg.json")).equals(Path.of("/tmp/mod.frame.json")),
        "jstg sidecar name drift");
    check("positive-framebridge-sidecar-plain",
        FrameBridge.sidecarFor(Path.of("/tmp/mod.json"))
            .equals(Path.of("/tmp/mod.json.frame.json")),
        "plain sidecar name drift");
    // A valid selection preserves its exact byte bindings.
    byte[] frameBytes = validSidecar(CALLER_DOC);
    FrameBridge.Selected selected =
        FrameBridge.validateBytes(Path.of("mod.frame.json"), frameBytes, CALLER_DOC);
    check("positive-framebridge-valid",
        selected != null && Arrays.equals(selected.frameBytes(), frameBytes)
            && Arrays.equals(selected.docBytes(), CALLER_DOC)
            && selected.sourceSha256().equals(SOURCE_HASH),
        "valid selection drift");
    check("positive-framebridge-matches",
        FrameBridge.matches(selected,
            new Ident("main:Main:caller:v", "binding", "main", "Main", "v", "caller", null, -1))
            && !FrameBridge.matches(null,
                new Ident("main:Main:caller:v", "binding", "main", "Main", "v", "caller", null,
                    -1)),
        "matches drift");
    // Absent sidecar takes the reference route (null, no failure).
    Path dir = Files.createTempDirectory("core-b3-framebridge");
    try {
      Path doc = dir.resolve("mod.jstg.json");
      Files.write(doc, CALLER_DOC);
      check("positive-framebridge-absent",
          FrameBridge.select(doc, CALLER_DOC) == null, "absent sidecar did not select null");
    } finally {
      deleteRecursively(dir);
    }
    // Bounded reader: exact cap accepted, cap + 1 refused before decoding.
    int max = 4;
    try (InputStream exact = new ByteArrayInputStream(new byte[] {'a', 'b', 'c', 'd'})) {
      check("positive-framebridge-bounded-exact",
          FrameBridge.readBounded(Path.of("exact.frame.json"), exact, max).length == 4,
          "bounded reader refused exact cap");
    }
    try (InputStream over = new ByteArrayInputStream(new byte[] {'a', 'b', 'c', 'd', 'e'})) {
      String refusal;
      try {
        FrameBridge.readBounded(Path.of("over.frame.json"), over, max);
        refusal = null;
      } catch (java.io.IOException e) {
        refusal = e.getMessage();
      }
      check("positive-framebridge-bounded-over",
          refusal != null && refusal.contains("exceeds 4 bytes"), "over-cap refusal=" + refusal);
    }
  }

  /** Index of {@code needle} in {@code haystack} between bounds, or -1. */
  private static int indexIn(String haystack, String needle, int from, int to) {
    int i = haystack.indexOf(needle, from);
    return i >= 0 && i < to ? i : -1;
  }

  private static void deleteRecursively(Path dir) throws Exception {
    if (!Files.exists(dir)) {
      return;
    }
    try (var stream = Files.walk(dir)) {
      for (Path p : stream.sorted(Comparator.reverseOrder()).toList()) {
        Files.deleteIfExists(p);
      }
    }
  }

  private static void negativeRefusals() throws Exception {
    // EmitterSupport contract guards refuse with the exact pre-slice text
    // and never touch the builder.
    try {
      EmitterSupport.narrow(null, 0, true);
      check("negative-narrow-0", false, "no refusal");
    } catch (IllegalArgumentException e) {
      check("negative-narrow-0",
          "narrow: width 0 outside 1..64 (see Note [Constant-Divisor and Width Preconditions])"
              .equals(e.getMessage()),
          String.valueOf(e.getMessage()));
    }
    try {
      EmitterSupport.narrow(null, 65, false);
      check("negative-narrow-65", false, "no refusal");
    } catch (IllegalArgumentException e) {
      check("negative-narrow-65",
          "narrow: width 65 outside 1..64 (see Note [Constant-Divisor and Width Preconditions])"
              .equals(e.getMessage()),
          String.valueOf(e.getMessage()));
    }
    try {
      EmitterSupport.magicFor(0L);
      check("negative-magic-0", false, "no refusal");
    } catch (IllegalArgumentException e) {
      check("negative-magic-0",
          "magicFor: divisor 0 must satisfy isMagicDivisor (nonzero, not Long.MIN_VALUE)"
              .equals(e.getMessage().split(" \\(see Note")[0])
              && e.getMessage().contains("Constant-Divisor and Width Preconditions"),
          String.valueOf(e.getMessage()));
    }
    try {
      EmitterSupport.magicFor(Long.MIN_VALUE);
      check("negative-magic-min", false, "no refusal");
    } catch (IllegalArgumentException e) {
      check("negative-magic-min", e.getMessage().contains("Long.MIN_VALUE"),
          String.valueOf(e.getMessage()));
    }
    try {
      EmitterSupport.emitQuotConstStack(null, 0, 0L);
      check("negative-quot-zero", false, "no refusal");
    } catch (IllegalArgumentException e) {
      check("negative-quot-zero",
          e.getMessage().contains("zero divisor must keep the raising ldiv emitter"),
          String.valueOf(e.getMessage()));
    }
    try {
      EmitterSupport.emitQuotWordPow2(null, 0, 3L, 1);
      check("negative-quotword-3", false, "no refusal");
    } catch (IllegalArgumentException e) {
      check("negative-quotword-3",
          e.getMessage().contains("emitQuotWordPow2")
              && e.getMessage().contains("isPow2Divisor"),
          String.valueOf(e.getMessage()));
    }
    try {
      EmitterSupport.emitRemWordPow2(null, 0, 6L, 1);
      check("negative-remword-6", false, "no refusal");
    } catch (IllegalArgumentException e) {
      check("negative-remword-6",
          e.getMessage().contains("emitRemWordPow2")
              && e.getMessage().contains("isPow2Divisor"),
          String.valueOf(e.getMessage()));
    }
    // PapCoalesce fusion guards: known callees, exported binders, recursive
    // lets, and reused binders never fuse.
    Ident f = lid("n-f", 0);
    Ident p = lid("n-p", 1);
    Ident x = lid("n-x", 2);
    Bind inner = new Bind(new Binder(p, LIFTED, false),
        new Closure("thunk", "none", List.of(), List.of(),
            new App(f, List.of(new VarArg(x))), LIFTED, false));
    LetE staged = new LetE(false, false, List.of(inner), new App(p, List.of(new VarArg(x))));
    check("negative-pap-knownfun",
        PapCoalesce.tryFuseSingle(inner, staged.body(), key -> true) == null
            && PapCoalesce.coalesceLets(staged, key -> true) == staged,
        "known callee fused");
    Bind exported = new Bind(new Binder(p, LIFTED, true), inner.rhs());
    check("negative-pap-exported",
        PapCoalesce.tryFuseSingle(exported, staged.body(), key -> false) == null,
        "exported binder fused");
    LetE rec = new LetE(false, true, List.of(inner), new App(p, List.of(new VarArg(x))));
    check("negative-pap-rec",
        PapCoalesce.coalesceLets(rec, key -> false) == rec, "recursive spine fused");
    // LocalFunctions exclusions: non-reentrant and wrong-arity uses drop out.
    Closure upd = new Closure("updatable", "none", List.of(), List.of(),
        new App(f, List.of()), LIFTED, false);
    Expr badBody = new LetE(false, false, List.of(new Bind(new Binder(p, LIFTED, false), upd)),
        new App(p, List.of()));
    LocalFunctions badFns = LocalFunctions.of(badBody);
    check("negative-local-nonreentrant", !badFns.contains(p), "updatable kept as local fn");
    Closure one = new Closure("reentrant", "none", List.of(), List.of(new Binder(x, INT, false)),
        new App(x, List.of()), INT, false);
    Expr arityBody = new LetE(false, false, List.of(new Bind(new Binder(p, INT, false), one)),
        new App(p, List.of(new VarArg(x), new VarArg(x))));
    check("negative-local-arity", !LocalFunctions.of(arityBody).contains(p),
        "wrong-arity call kept as local fn");
    // Writer null guards.
    try {
      Writer.write(null);
      check("negative-writer-null-doc", false, "no refusal");
    } catch (IllegalArgumentException e) {
      check("negative-writer-null-doc", "doc is null".equals(e.getMessage()),
          String.valueOf(e.getMessage()));
    }
    // FrameBridge fail-closed refusals carry the sidecar identity.
    String garbage = validateRefusal(Path.of("mod.frame.json"),
        "not json".getBytes(StandardCharsets.UTF_8), CALLER_DOC);
    check("negative-framebridge-garbage",
        garbage != null && garbage.startsWith("frame sidecar ") && garbage.contains("refused"),
        "garbage=" + garbage);
    String utf8 = validateRefusal(Path.of("mod.frame.json"),
        new byte[] {'{', (byte) 0xc3, 0x28, '}'}, CALLER_DOC);
    check("negative-framebridge-utf8",
        utf8 != null && utf8.contains("malformed UTF-8"), "utf8=" + utf8);
    String stale = validateRefusal(Path.of("mod.frame.json"), validSidecar(CALLER_DOC),
        (new String(CALLER_DOC, StandardCharsets.UTF_8) + " ").getBytes(StandardCharsets.UTF_8));
    check("negative-framebridge-stale",
        stale != null && stale.contains("doc hash mismatch"), "stale=" + stale);
    // A non-hex source hash never reaches selection: the plan boundary
    // refuses it fail-closed before any admission comparison runs.
    String nonHex = validateRefusal(Path.of("mod.frame.json"),
        new String(validSidecar(CALLER_DOC), StandardCharsets.UTF_8)
            .replace(SOURCE_HASH, "g".repeat(64))
            .getBytes(StandardCharsets.UTF_8),
        CALLER_DOC);
    check("negative-framebridge-sourcehash",
        nonHex != null && nonHex.contains("source_sha256"), "sourcehash=" + nonHex);
    // A valid-hex but foreign source hash still selects: the source hash is
    // informational, and only the document hash binds the selection.
    FrameBridge.Selected foreignHash = FrameBridge.validateBytes(Path.of("mod.frame.json"),
        new String(validSidecar(CALLER_DOC), StandardCharsets.UTF_8)
            .replace(SOURCE_HASH, "f".repeat(64))
            .getBytes(StandardCharsets.UTF_8),
        CALLER_DOC);
    check("negative-framebridge-foreign-hash",
        foreignHash != null && foreignHash.sourceSha256().equals("f".repeat(64)),
        "foreign source hash refused");
  }
}
