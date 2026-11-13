// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Apply;
import ghcjvm.rts.ApplyBootstrap;
import ghcjvm.rts.Blocker;
import ghcjvm.rts.CancelResult;
import ghcjvm.rts.Code;
import ghcjvm.rts.ContinueResume;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.Info;
import ghcjvm.rts.Interruptibility;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Pap;
import ghcjvm.rts.RtsLock;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.WaitEdge;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.constantpool.MethodHandleEntry;
import java.lang.classfile.constantpool.PoolEntry;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.DirectMethodHandleDesc;
import java.lang.constant.MethodHandleDesc;
import java.lang.constant.DynamicCallSiteDesc;
import java.lang.constant.DynamicConstantDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 13-2 check: ADR 0012 §1a {@code BootstrapMethods} sandboxing plus the
 * {@code invokedynamic} {@link ApplyBootstrap} polymorphic inline cache.
 *
 * <p>Negative legs plant classes carrying a forbidden bootstrap, handle, condy,
 * descriptor or reference kind and require {@link Loader#check} to refuse each
 * with {@link Loader.Rejected}. Positive legs prove the compiler emits
 * {@code invokedynamic} sites bootstrapped by {@code ApplyBootstrap} that pass
 * the loader and run end to end, and drive every bootstrap directly for PIC
 * correctness: monomorphic saturation, polymorphic dispatch (2-4 shapes),
 * megamorphic stability (6 shapes, stable target after transition), thunk
 * fall-through, over/under-saturation parity with {@link Apply}, and a warm
 * {@code invokedynamic} vs {@code Apply.applyRef} microbenchmark.
 *
 * <p>Wave 13-4 adds the {@code b<N>$addr2} 2-lane worker leg: an
 * {@code (Addr#, Int#)} entry emits the unboxed worker plus the
 * {@code Code.runDirectAddrW1} override, and the override dispatches to the
 * same value as the boxed {@code Info} path.
 */
public final class Wave13IndyPicAndLoaderCheck {
  private Wave13IndyPicAndLoaderCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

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
      negLambdaMetafactory();
    } catch (Throwable t) {
      check("w13: lambda-metafactory refused", false, String.valueOf(t));
    }
    try {
      negSmuggledHandleArg();
    } catch (Throwable t) {
      check("w13: smuggled handle arg refused", false, String.valueOf(t));
    }
    try {
      negStandaloneHandle();
    } catch (Throwable t) {
      check("w13: standalone handle refused", false, String.valueOf(t));
    }
    try {
      negDynamic();
    } catch (Throwable t) {
      check("w13: dynamic refused", false, String.valueOf(t));
    }
    try {
      negFileDescriptor();
    } catch (Throwable t) {
      check("w13: file descriptor refused", false, String.valueOf(t));
    }
    try {
      negVirtualKind();
    } catch (Throwable t) {
      check("w13: virtual kind refused", false, String.valueOf(t));
    }
    try {
      indyEmissionAndRun();
    } catch (Throwable t) {
      check("w13: indy emission runs", false, String.valueOf(t));
    }
    try {
      addr2WorkerAndOverride();
    } catch (Throwable t) {
      check("w13: addr2 worker runs", false, String.valueOf(t));
    }
    try {
      picMononorphic();
    } catch (Throwable t) {
      check("w13: pic monomorphic runs", false, String.valueOf(t));
    }
    try {
      picPolymorphic();
    } catch (Throwable t) {
      check("w13: pic polymorphic runs", false, String.valueOf(t));
    }
    try {
      picMegamorphic();
    } catch (Throwable t) {
      check("w13: pic megamorphic runs", false, String.valueOf(t));
    }
    try {
      picThunk();
    } catch (Throwable t) {
      check("w13: pic thunk runs", false, String.valueOf(t));
    }
    try {
      picOverUnderSat();
    } catch (Throwable t) {
      check("w13: pic over/under runs", false, String.valueOf(t));
    }
    try {
      picDirectParkBlock();
    } catch (Throwable t) {
      check("w13: pic direct park/block runs", false, String.valueOf(t));
    }
    try {
      picTrailingVoidDirect();
    } catch (Throwable t) {
      check("w13: pic trailing-void direct runs", false, String.valueOf(t));
    }
    try {
      picMicrobench();
    } catch (Throwable t) {
      check("w13: pic microbench runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    // The bound-entry and direct-grant legs below exercise the saturating
    // Pap fast paths (Apply.tryDirect*, ApplyBootstrap fast*/direct*),
    // which honor the async/checking drain gate: that gate opens only when
    // the RTS fast runtime is enabled. Enable it before any RTS class
    // initializes (no RTS class is touched before run() below), so the
    // direct branches are actually taken. Legs without a $direct callee
    // (CalleeProbe shapes) provably keep the register path either way, and
    // the compiler-emission legs use checking fibers (gate closed), so no
    // existing leg changes behavior.
    System.setProperty("ghcjvm.fastRuntime", "true");
    int n = run();
    System.out.println("wave13-indy-pic-and-loader-checks " + checks);
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------- planted classes

  private static final ClassDesc CD_CODE = ClassDesc.of("ghcjvm.rts.Code");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_INT = ConstantDescs.CD_int;
  private static final String BSM_DESC =
      "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;)"
          + "Ljava/lang/invoke/CallSite;";
  private static final MethodTypeDesc MT_REF =
      MethodTypeDesc.of(CD_INT, CD_FIBER, ClassDesc.of("java.lang.Object"),
          ClassDesc.of("java.lang.Object"));

  private static DirectMethodHandleDesc bsm(
      DirectMethodHandleDesc.Kind kind, String owner, String name, String desc) {
    return MethodHandleDesc.of(kind, ClassDesc.ofInternalName(owner), name, desc);
  }

  /** Minimal {@code Code} subclass carrying one static probe method. */
  private static byte[] planted(
      String internal, MethodTypeDesc type, java.util.function.Consumer<CodeBuilder> body) {
    return ClassFile.of().build(ClassDesc.ofInternalName(internal), builder -> {
      builder.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_SUPER);
      builder.withSuperclass(CD_CODE);
      builder.withMethodBody("probe", type,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, body);
    });
  }

  private static void expectRejected(String tag, String internal, byte[] bytes) {
    try {
      Loader.check(internal, internal, bytes);
      check(tag, false, "expected Rejected");
    } catch (Loader.Rejected expected) {
      check(tag, true, "");
    } catch (Throwable t) {
      check(tag, false, "wrong failure: " + t);
    }
  }

  /** 1. LambdaMetafactory bootstrap must be refused (owner allowlist). */
  private static void negLambdaMetafactory() {
    String internal = "hs/test/W13NegLam";
    DirectMethodHandleDesc meta = bsm(DirectMethodHandleDesc.Kind.STATIC,
        "java/lang/invoke/LambdaMetafactory", "metafactory",
        "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;"
            + "Ljava/lang/invoke/MethodType;Ljava/lang/invoke/MethodType;"
            + "Ljava/lang/invoke/MethodHandle;Ljava/lang/invoke/MethodType;)"
            + "Ljava/lang/invoke/CallSite;");
    byte[] bytes = planted(internal, MethodTypeDesc.of(CD_INT, CD_FIBER),
        code -> {
          code.aload(0);
          code.invokedynamic(DynamicCallSiteDesc.of(meta, "run",
              MethodTypeDesc.of(CD_INT, CD_FIBER)));
          code.ireturn();
        });
    expectRejected("w13: lambda-metafactory refused", internal, bytes);
  }

  /** 2. ApplyBootstrap bootstrap smuggling a MethodHandle static arg. */
  private static void negSmuggledHandleArg() {
    String internal = "hs/test/W13NegArg";
    DirectMethodHandleDesc good = bsm(DirectMethodHandleDesc.Kind.STATIC,
        "ghcjvm/rts/ApplyBootstrap", "bootstrapRef", BSM_DESC);
    DirectMethodHandleDesc smuggled = bsm(DirectMethodHandleDesc.Kind.STATIC,
        "java/lang/System", "exit", "(I)V");
    byte[] bytes = planted(internal, MT_REF,
        code -> {
          code.aload(0);
          code.aload(1);
          code.aload(2);
          code.invokedynamic(
              DynamicCallSiteDesc.of(good, "applyRef", MT_REF, smuggled));
          code.ireturn();
        });
    expectRejected("w13: smuggled handle arg refused", internal, bytes);
  }

  /** 3. Standalone CONSTANT_MethodHandle to System.exit must be refused. */
  private static void negStandaloneHandle() {
    String internal = "hs/test/W13NegMH";
    DirectMethodHandleDesc exit = bsm(DirectMethodHandleDesc.Kind.STATIC,
        "java/lang/System", "exit", "(I)V");
    byte[] bytes = planted(internal, MethodTypeDesc.ofDescriptor("()V"),
        code -> {
          code.ldc(exit);
          code.pop();
          code.return_();
        });
    expectRejected("w13: standalone handle refused", internal, bytes);
  }

  /** 4. CONSTANT_Dynamic (condy) must be refused unconditionally. */
  private static void negDynamic() {
    String internal = "hs/test/W13NegDyn";
    DirectMethodHandleDesc good = bsm(DirectMethodHandleDesc.Kind.STATIC,
        "ghcjvm/rts/ApplyBootstrap", "bootstrapRef", BSM_DESC);
    DynamicConstantDesc<?> condy = DynamicConstantDesc.of(good, "c",
        ClassDesc.of("java.lang.Integer"));
    byte[] bytes = planted(internal, MethodTypeDesc.ofDescriptor("()V"),
        code -> {
          code.ldc(condy);
          code.pop();
          code.return_();
        });
    expectRejected("w13: dynamic refused", internal, bytes);
  }

  /** 5. InvokeDynamic whose call-site descriptor names java/io/File. */
  private static void negFileDescriptor() {
    String internal = "hs/test/W13NegFile";
    DirectMethodHandleDesc good = bsm(DirectMethodHandleDesc.Kind.STATIC,
        "ghcjvm/rts/ApplyBootstrap", "bootstrapRef", BSM_DESC);
    MethodTypeDesc fileMt = MethodTypeDesc.of(CD_INT, CD_FIBER,
        ClassDesc.of("java.io.File"));
    byte[] bytes = planted(internal, fileMt,
        code -> {
          code.aload(0);
          code.aload(1);
          code.invokedynamic(DynamicCallSiteDesc.of(good, "applyRef", fileMt));
          code.ireturn();
        });
    expectRejected("w13: file descriptor refused", internal, bytes);
  }

  /** 6. REF_invokeVirtual on ApplyBootstrap instead of REF_invokeStatic. */
  private static void negVirtualKind() {
    String internal = "hs/test/W13NegVirt";
    DirectMethodHandleDesc virt = bsm(DirectMethodHandleDesc.Kind.VIRTUAL,
        "ghcjvm/rts/ApplyBootstrap", "bootstrapRef", BSM_DESC);
    byte[] bytes = planted(internal, MethodTypeDesc.of(CD_INT, CD_FIBER),
        code -> {
          code.aload(0);
          code.invokedynamic(DynamicCallSiteDesc.of(virt, "run",
              MethodTypeDesc.of(CD_INT, CD_FIBER)));
          code.ireturn();
        });
    expectRejected("w13: virtual kind refused", internal, bytes);
  }

  // ------------------------------------------------- compiler emission

  private static Map<String, Object> lid(String name) {
    return Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0);
  }

  private static Map<String, Object> gid(String module, String entity, String ns, String name) {
    return Map.of("entity", entity, "unit", "main", "module", module, "ns", ns,
        "name", name);
  }

  private static Map<String, Object> var(String name) {
    return Map.of("var", lid(name));
  }

  private static Map<String, Object> app(Object fun, List<?> args) {
    return Map.of("e", "app", "fun", fun, "args", args);
  }

  private static Map<String, Object> formal(String name, List<String> reps) {
    return Map.of("id", lid(name), "reps", reps);
  }

  private static Map<String, Object> closure(List<?> formals, Object body,
      List<String> results) {
    Map<String, Object> rhs = new LinkedHashMap<>();
    rhs.put("kind", "closure");
    rhs.put("update", "reentrant");
    rhs.put("ccs", "dont-care");
    rhs.put("args", formals);
    rhs.put("free", List.of());
    rhs.put("body", body);
    rhs.put("type_reps", results);
    return rhs;
  }

  private static Map<String, Object> topBind(String module, String name, List<?> formals,
      Object body, List<String> results) {
    return Map.of("kind", "bind", "rec", false, "binds",
        List.of(Map.of("binder",
            Map.of("id", gid(module, "binding", "v", name), "reps", List.of("lifted"),
                "exported", true),
            "rhs", closure(formals, body, results))));
  }

  private static Map<String, Object> document(String module, List<Object> bindings) {
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "wave13-indy-check")),
        Map.entry("profile",
            Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
                "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface",
            Map.of("hash", "dddddddddddddddddddddddddddddddd", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings),
        Map.entry("constructors", List.of()), Map.entry("tycons", List.of()),
        Map.entry("externals", List.of()));
  }

  private static Map<String, byte[]> compile(Path work, String module,
      Map<String, Object> doc) throws Exception {
    Path path = work.resolve(module + ".json");
    Files.writeString(path, ghcjvm.rts.Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  private static byte[] classBytes(Map<String, byte[]> files, String module) {
    String prefix = "hs/main/" + module;
    byte[] bytes = files.get(prefix + ".class");
    if (bytes == null) {
      bytes = files.get(prefix);
    }
    if (bytes == null) {
      throw new IllegalStateException("no class bytes for " + module + ": " + files.keySet());
    }
    return bytes;
  }

  private static Map<String, byte[]> classesOnly(Map<String, byte[]> files) {
    Map<String, byte[]> out = new LinkedHashMap<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class")) {
        out.put(e.getKey().substring(0, e.getKey().length() - ".class".length()),
            e.getValue());
      }
    }
    return out;
  }

  /** Bootstrap handle names on ApplyBootstrap found in the constant pool. */
  private static List<String> bootstrapNames(byte[] bytes) throws Exception {
    List<String> out = new ArrayList<>();
    for (PoolEntry e : ClassFile.of().parse(bytes).constantPool()) {
      if (e instanceof MethodHandleEntry mh
          && mh.reference().owner().asInternalName().equals("ghcjvm/rts/ApplyBootstrap")) {
        out.add(mh.reference().name().stringValue());
      }
    }
    return out;
  }

  /** Legacy invokestatic Apply targets still present (must be empty now). */
  private static List<String> staticApplyCalls(byte[] bytes) throws Exception {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction ii
            && ii.method().owner().asInternalName().equals("ghcjvm/rts/Apply")) {
          out.add(ii.method().name().stringValue());
        }
      }
    }
    return out;
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(Wave13IndyPicAndLoaderCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static void verifyClass(String tag, byte[] bytes) {
    ProbeLoader loader = new ProbeLoader();
    loader.define(bytes);
    var errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption
        .of(ClassHierarchyResolver.ofClassLoading(loader))).verify(bytes);
    check(tag + ".verify", errors.isEmpty(), String.valueOf(errors));
  }

  private static final class CalleeProbe extends Code {
    static final Object SENTINEL = new Object();
    Object seen0;
    Object seen1;

    @Override
    public int run(int label, Fiber f) {
      seen0 = f.r[0];
      seen1 = f.r[1];
      f.r[0] = SENTINEL;
      for (int i = 1; i < f.r.length; i++) {
        f.r[i] = null;
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  /** Minimal test blocker: links are recorded, cancel is a loss. */
  private static final class RecordingBlocker implements Blocker {
    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {}

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      return CancelResult.LOST;
    }
  }

  /**
   * W13-fix: a $direct-capable callee whose scalar entry parks. Must be
   * public (with a public entry method) so {@link Info#directEntry()}
   * resolves the bound {@code b0$direct} handle through the public lookup.
   * The entry parks the fiber (which zeroes the direct depth and releases
   * the fiber), interlocks with the simulated thief capability while the
   * BLOCK return is in flight, then answers {@link Abi#BLOCK}.
   */
  public static final class ParkProbe extends Code {
    final CountDownLatch parked = new CountDownLatch(1);
    final CountDownLatch thiefEntered = new CountDownLatch(1);
    final CountDownLatch releaseThief = new CountDownLatch(1);
    final Blocker blocker = new RecordingBlocker();

    /** Scalar entry for label 0, shape (0 words, 1 ref). */
    public int b0$direct(Fiber f, Object r0) {
      f.next = ContinueResume.frame();
      WaitEdge edge = new WaitEdge(
          WaitEdge.Kind.TIMER, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, blocker, f, 77L);
      synchronized (RtsLock.LOCK) {
        Fiber.park(f, blocker, edge);
      }
      parked.countDown();
      // Hold the BLOCK return until the simulated thief capability holds a
      // direct grant on this parked fiber: a stale leaveDirect() after
      // BLOCK would steal that grant (visible as depth 0 below), while the
      // fixed bracket never touches the fiber.
      await(thiefEntered, "thief never entered");
      return Abi.BLOCK;
    }

    private static void await(CountDownLatch latch, String what) {
      try {
        if (!latch.await(30, TimeUnit.SECONDS)) {
          throw new IllegalStateException(what);
        }
      } catch (InterruptedException ie) {
        Thread.currentThread().interrupt();
        throw new IllegalStateException(ie);
      }
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  /**
   * W13-FIX2: a $direct-capable callee family whose formal arity exceeds the
   * lane count (one trailing {@code void} formal). One public
   * {@code b0$direct} overload per saturated lane image records entry without
   * touching the fiber protocol, so the leg can tell premature entry (the
   * bound-entry {@code direct*} firing on an undersaturated shape) apart from
   * a correct Pap extension. Must be public with public entry methods so
   * {@link Info#directEntry()} resolves each overload through the public
   * lookup for its exact {@code (Fiber, long * words, Object * refs)int}
   * lane type.
   */
  public static final class TrailingVoidProbe extends Code {
    final AtomicBoolean entered = new AtomicBoolean(false);

    private int mark(Fiber f) {
      entered.set(true);
      f.r[0] = CalleeProbe.SENTINEL;
      return Abi.RETURN;
    }

    /** Scalar entry for label 0, shape (0 words, 0 refs). */
    public int b0$direct(Fiber f) {
      return mark(f);
    }

    /** Scalar entry for label 0, shape (0 words, 1 ref). */
    public int b0$direct(Fiber f, Object r0) {
      return mark(f);
    }

    /** Scalar entry for label 0, shape (1 word, 0 refs). */
    public int b0$direct(Fiber f, long w0) {
      return mark(f);
    }

    /** Scalar entry for label 0, shape (0 words, 2 refs). */
    public int b0$direct(Fiber f, Object r0, Object r1) {
      return mark(f);
    }

    /** Scalar entry for label 0, shape (1 word, 1 ref); serves RW and WR. */
    public int b0$direct(Fiber f, long w0, Object r0) {
      return mark(f);
    }

    /** Scalar entry for label 0, shape (2 words, 0 refs). */
    public int b0$direct(Fiber f, long w0, long w1) {
      return mark(f);
    }

    @Override
    public int run(int label, Fiber f) {
      entered.set(true);
      f.r[0] = CalleeProbe.SENTINEL;
      for (int i = 1; i < f.r.length; i++) {
        f.r[i] = null;
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  private static final class RunOutcome {
    final Object value;
    final Fiber fiber;
    final int status;

    RunOutcome(Object value, Fiber fiber, int status) {
      this.value = value;
      this.fiber = fiber;
      this.status = status;
    }
  }

  private static RunOutcome runEntry(Info entry, Object[] refs, long[] words) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.next = entry;
    int status = Dispatcher.run(f);
    return new RunOutcome(f.r[0], f, status);
  }

  /**
   * The compiler emits {@code invokedynamic} bootstrapped by ApplyBootstrap for
   * every unknown-application lane mix; the loader accepts each; one module runs
   * end to end through the freshly linked call site.
   */
  private static void indyEmissionAndRun() throws Exception {
    assertIndyEmission("W13AppRR", List.of("lifted", "lifted"), "bootstrapRR");
    assertIndyEmission("W13AppRW", List.of("lifted", "int"), "bootstrapRW");
    assertIndyEmission("W13AppWR", List.of("int", "lifted"), "bootstrapWR");
    assertIndyEmission("W13AppWW", List.of("int", "int"), "bootstrapWW");
    assertIndyEmission("W13AppR", List.of("lifted"), "bootstrapRef");
    assertIndyEmission("W13AppW", List.of("int"), "bootstrapWord");
    // The void bootstrap helper emits a loader-clean site on its own.
    byte[] voidSite = planted("hs/test/W13VoidSite",
        MethodTypeDesc.of(ConstantDescs.CD_int, CD_FIBER, ClassDesc.of("java.lang.Object")),
        code -> {
          code.aload(0);
          code.aload(1);
          Codegen.indyApply(code, "applyVoid", Codegen.MT_APPLY_VOID, Codegen.BSM_VOID);
          code.ireturn();
        });
    try {
      Loader.check("hs/test/W13VoidSite", "hs/test/W13VoidSite", voidSite);
      check("w13: void indy passes loader", true, "");
    } catch (Loader.Rejected rej) {
      check("w13: void indy passes loader", false, String.valueOf(rej));
    }
    check("w13: void indy bootstraps ApplyBootstrap",
        bootstrapNames(voidSite).contains("bootstrapVoid"),
        String.valueOf(bootstrapNames(voidSite)));

    // End to end: the emitted RR site links its bootstrap at first run.
    String module = "W13AppRun";
    List<Object> formals = List.of(formal("f", List.of("lifted")),
        formal("a", List.of("lifted")), formal("b", List.of("lifted")),
        formal("s", List.of()));
    Object body = app(lid("f"), List.of(var("a"), var("b")));
    Map<String, Object> doc = document(module,
        List.of(topBind(module, "go", formals, body, List.of("lifted"))));
    Path work = Files.createTempDirectory("w13-apprun-");
    Map<String, byte[]> files = compile(work, module, doc);
    byte[] bytes = classBytes(files, module);
    verifyClass("w13.apprun", bytes);
    String internal = "hs/main/" + module;
    new Loader(classesOnly(files)).verify(internal, internal);
    Info entry = new Linker(files).link(module, "go", formals.size(),
        List.of("lifted", "lifted", "lifted"), List.of("lifted"));
    CalleeProbe probe = new CalleeProbe();
    Info callee = Info.blockWithFormal(probe, 0, Abi.FUNCTION, "w13-callee",
        0, 2, 2, 0, 0);
    Pap pap = Pap.ofFunction(callee);
    Object a = new Object();
    Object b = new Object();
    RunOutcome out = runEntry(entry, new Object[] {pap, a, b}, new long[0]);
    check("w13: apprun done", out.status == Abi.DONE, "status=" + out.status);
    check("w13: apprun result", out.value == CalleeProbe.SENTINEL,
        String.valueOf(out.value));
    check("w13: apprun lanes", probe.seen0 == a && probe.seen1 == b, "lanes installed");
  }

  private static void assertIndyEmission(String module, List<String> lanes, String want)
      throws Exception {
    List<Object> formals = new ArrayList<>();
    formals.add(formal("f", List.of("lifted")));
    List<Object> args = new ArrayList<>();
    for (int i = 0; i < lanes.size(); i++) {
      String v = "x" + i;
      formals.add(formal(v, List.of(lanes.get(i))));
      args.add(var(v));
    }
    formals.add(formal("s", List.of()));
    Object body = app(lid("f"), args);
    Map<String, Object> doc = document(module,
        List.of(topBind(module, "go", formals, body, List.of("lifted"))));
    Path work = Files.createTempDirectory("w13-app-");
    Map<String, byte[]> files = compile(work, module, doc);
    byte[] bytes = classBytes(files, module);
    verifyClass("w13." + module.toLowerCase(), bytes);
    String internal = "hs/main/" + module;
    new Loader(classesOnly(files)).verify(internal, internal);
    List<String> names = bootstrapNames(bytes);
    check("w13: " + module.toLowerCase() + " bootstraps " + want,
        names.contains(want), String.valueOf(names));
    List<String> legacy = staticApplyCalls(bytes);
    check("w13: " + module.toLowerCase() + " has no invokestatic Apply",
        legacy.isEmpty(), String.valueOf(legacy));
  }

  /**
   * W13-4: an {@code (Addr#, Int#)} entry emits the 2-lane
   * {@code b<N>$addr2} worker and the {@code Code.runDirectAddrW1}
   * override; the override dispatches to the same token as the boxed
   * {@code Info} path while {@code b<N>}, {@code $direct} and the
   * {@code Info} entrypoint stay intact for {@code Pap}/boot-archive
   * callers. The body ({@code addr2Int#}) reads only the address lanes,
   * so the word formal proves the words-last worker ordering.
   */
  private static void addr2WorkerAndOverride() throws Exception {
    String module = "W13Addr2";
    List<Object> formals = List.of(formal("a", List.of("addr")),
        formal("w", List.of("int")));
    Object body = Map.of("e", "op",
        "op", Map.of("k", "primop", "name", "addr2Int#"),
        "args", List.of(var("a")), "result_reps", List.of("int"));
    Map<String, Object> doc = document(module,
        List.of(topBind(module, "go", formals, body, List.of("int"))));
    Path work = Files.createTempDirectory("w13-addr2-");
    Map<String, byte[]> files = compile(work, module, doc);
    byte[] bytes = classBytes(files, module);
    String tag = "w13.addr2";
    verifyClass(tag, bytes);
    String internal = "hs/main/" + module;
    new Loader(classesOnly(files)).verify(internal, internal);
    List<String> methods = new ArrayList<>();
    List<String> addr2 = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      String name = m.methodName().stringValue();
      methods.add(name);
      if (name.endsWith("$addr2")) {
        addr2.add(name);
      }
    }
    check(tag + ".addr2-worker", addr2.size() == 1, String.valueOf(methods));
    check(tag + ".direct-override", methods.contains("runDirectAddrW1"),
        String.valueOf(methods));
    check(tag + ".boxed-entrypoints-intact",
        methods.stream().anyMatch(n -> n.endsWith("$direct"))
            && methods.stream().anyMatch(n -> n.startsWith("b") && !n.contains("$")),
        String.valueOf(methods));
    // Runtime parity: the override runs the body straight to the token;
    // the boxed Info path answers identically.
    Info entry = new Linker(files).link(module, "go", formals.size(),
        List.of("addr", "int"), List.of("int"));
    Addr addr = Addr.pure(12345L);
    RunOutcome boxed = runEntry(entry, new Object[] {addr}, new long[] {7L});
    check(tag + ".boxed-done", boxed.status == Abi.DONE, "status=" + boxed.status);
    check(tag + ".boxed-token", boxed.fiber.w[0] == 12345L,
        "w0=" + boxed.fiber.w[0]);
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    int st = entry.code.runDirectAddrW1(entry.label, f, null, 12345L, 7L);
    check(tag + ".direct-returns", st == Abi.RETURN, "status=" + st);
    check(tag + ".direct-token", f.w[0] == 12345L, "w0=" + f.w[0]);
  }

  // ------------------------------------------------------- PIC behaviour

  private static Fiber freshFiber() {
    return new Fiber(1L << 40, 1 << 20, false);
  }

  private static Info fun(String name, int words, int refs, int arity) {
    return Info.blockWithFormal(new CalleeProbe(), 0, Abi.FUNCTION, name, words, refs,
        arity, 0, 0);
  }

  private static Info thunkInfo(String name) {
    return Info.thunkBlock(new CalleeProbe(), 0, name, 0, 0, 0, 0, false);
  }

  /** (a) Monomorphic saturation: one shape, 100k calls through the PIC. */
  private static void picMononorphic() throws Throwable {
    Info callee = fun("w13-mono", 0, 2, 2);
    Pap pap = Pap.ofFunction(callee);
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    CallSite site = ApplyBootstrap.bootstrapRR(lookup, "applyRR",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class,
            Object.class));
    var invoker = site.dynamicInvoker();
    Object a = new Object();
    Object b = new Object();
    int bad = 0;
    Fiber f = freshFiber();
    for (int i = 0; i < 100_000; i++) {
      int st = (int) invoker.invoke(f, (Object) pap, a, b);
      if (st != Abi.CONTINUE || f.next != callee || f.r[0] != a || f.r[1] != b) {
        bad++;
      }
    }
    check("w13: mono saturation identical", bad == 0, "bad=" + bad);
  }

  /** (b) Polymorphic dispatch across 2..4 distinct Pap functions. */
  private static void picPolymorphic() throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    CallSite site = ApplyBootstrap.bootstrapRef(lookup, "applyRef",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
    var invoker = site.dynamicInvoker();
    List<Pap> paps = new ArrayList<>();
    for (int i = 0; i < 4; i++) {
      paps.add(Pap.ofFunction(fun("w13-poly" + i, 0, 1, 1)));
    }
    int bad = 0;
    Fiber f = freshFiber();
    for (int round = 0; round < 25_000; round++) {
      for (Pap pap : paps) {
        Object arg = new Object();
        int st = (int) invoker.invoke(f, (Object) pap, arg);
        if (st != Abi.CONTINUE || f.next != pap.fun || f.r[0] != arg) {
          bad++;
        }
      }
    }
    check("w13: poly dispatch identical", bad == 0, "bad=" + bad);
  }

  /** (c) Megamorphic: 6 shapes transition once, then run stable. */
  private static void picMegamorphic() throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    CallSite site = ApplyBootstrap.bootstrapRef(lookup, "applyRef",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
    var invoker = site.dynamicInvoker();
    List<Pap> paps = new ArrayList<>();
    for (int i = 0; i < 6; i++) {
      paps.add(Pap.ofFunction(fun("w13-mega" + i, 0, 1, 1)));
    }
    int bad = 0;
    Fiber f = freshFiber();
    for (int round = 0; round < 100; round++) {
      for (Pap pap : paps) {
        Object arg = new Object();
        int st = (int) invoker.invoke(f, (Object) pap, arg);
        if (st != Abi.CONTINUE || f.next != pap.fun || f.r[0] != arg) {
          bad++;
        }
      }
    }
    check("w13: mega correctness identical", bad == 0, "bad=" + bad);
    Object before = site.getTarget();
    for (int round = 0; round < 1_000; round++) {
      for (Pap pap : paps) {
        int st = (int) invoker.invoke(f, (Object) pap, new Object());
        if (st != Abi.CONTINUE) {
          bad++;
        }
      }
    }
    check("w13: mega target stable", site.getTarget() == before,
        "target churned after transition");
    check("w13: mega stays identical", bad == 0, "bad=" + bad);
  }

  /** (d) Thunk targets evaluate then fall through with Apply-identical effects. */
  private static void picThunk() throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    CallSite site = ApplyBootstrap.bootstrapRef(lookup, "applyRef",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
    var invoker = site.dynamicInvoker();
    // Evaluated thunk published over a Pap: PIC and Apply agree.
    Info callee = fun("w13-thunkfn", 0, 1, 1);
    Pap pap = Pap.ofFunction(callee);
    Thunk eval = new Thunk(thunkInfo("w13-thunke"));
    eval.publish(pap);
    Object arg = new Object();
    Fiber f1 = freshFiber();
    int picSt = (int) invoker.invoke(f1, (Object) eval, arg);
    Fiber f2 = freshFiber();
    int applySt = Apply.applyRef(f2, eval, arg);
    check("w13: thunk eval status identical", picSt == applySt,
        "pic=" + picSt + " apply=" + applySt);
    check("w13: thunk eval stack identical",
        f1.stackDepthRefs() == f2.stackDepthRefs()
            && f1.stackDepthWords() == f2.stackDepthWords(),
        "pic=" + f1.stackDepthRefs() + "/" + f1.stackDepthWords()
            + " apply=" + f2.stackDepthRefs() + "/" + f2.stackDepthWords());
    // Unevaluated thunk: both push the apply frame and ENTER.
    Thunk fresh = new Thunk(thunkInfo("w13-thunku"));
    Fiber f3 = freshFiber();
    int picSt2 = (int) invoker.invoke(f3, (Object) fresh, arg);
    Fiber f4 = freshFiber();
    int applySt2 = Apply.applyRef(f4, fresh, arg);
    check("w13: thunk uneval status identical", picSt2 == applySt2,
        "pic=" + picSt2 + " apply=" + applySt2);
  }

  /** (e,f) Over-saturated chains and under-saturated extension match Apply. */
  private static void picOverUnderSat() throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    // Over-saturated: arity-1 Pap applied to two refs (RR).
    CallSite rr = ApplyBootstrap.bootstrapRR(lookup, "applyRR",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class,
            Object.class));
    var rrinv = rr.dynamicInvoker();
    Info one = fun("w13-over", 0, 1, 1);
    Pap pap = Pap.ofFunction(one);
    Object a0 = new Object();
    Object a1 = new Object();
    Fiber f1 = freshFiber();
    int picSt = (int) rrinv.invoke(f1, (Object) pap, a0, a1);
    Fiber f2 = freshFiber();
    int applySt = Apply.applyRR(f2, pap, a0, a1);
    check("w13: oversat status identical", picSt == applySt,
        "pic=" + picSt + " apply=" + applySt);
    check("w13: oversat next identical", f1.next == f2.next,
        "pic=" + f1.next + " apply=" + f2.next);
    // Under-saturated: arity-3 Pap applied to one ref extends by one.
    CallSite ref = ApplyBootstrap.bootstrapRef(lookup, "applyRef",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
    var refinv = ref.dynamicInvoker();
    Info three = fun("w13-under", 0, 3, 3);
    Pap base = Pap.ofFunction(three);
    Object arg = new Object();
    Fiber f3 = freshFiber();
    int picSt3 = (int) refinv.invoke(f3, (Object) base, arg);
    Fiber f4 = freshFiber();
    int applySt3 = Apply.applyRef(f4, base, arg);
    check("w13: undersat status identical", picSt3 == applySt3,
        "pic=" + picSt3 + " apply=" + applySt3);
    check("w13: undersat extends Pap",
        picSt3 == Abi.RETURN && f3.r[0] instanceof Pap grown
            && grown.arityLeft == base.arityLeft - 1,
        "status=" + picSt3 + " r0=" + f3.r[0]);
  }

  /**
   * W13-fix: a $direct-capable function invoked through the
   * {@code invokedynamic} {@link ApplyBootstrap} PIC that parks. The second
   * call hits the bound-entry guard target (the $direct handle bound into
   * the PIC, not the megamorphic runDirect dispatch): the entry parks the
   * fiber and returns {@link Abi#BLOCK}. While that BLOCK return is in
   * flight, a simulated thief capability enters a direct grant on the
   * parked fiber; the fixed bracket never touches the fiber after BLOCK,
   * so the thief's grant (depth 1) survives the return, and the fiber
   * stays BLOCKED with depth exactly as park left it (0 before the thief
   * enters, never negative). A stale {@code leaveDirect()} after BLOCK
   * would steal the thief's grant and fail the depth assertions.
   */
  private static void picDirectParkBlock() throws Throwable {
    ParkProbe probe = new ParkProbe();
    Info fun = Info.blockWithFormal(probe, 0, Abi.FUNCTION, "w13-park", 0, 1, 1, 0, 0);
    // The bound $direct entry must resolve with the exact (Fiber, Object)int
    // lane type: without it the PIC keeps the runDirect fallback and this
    // leg could never observe the bound-entry BLOCK path.
    java.lang.invoke.MethodHandle entry = fun.directEntry();
    check("w13: park probe exposes bound $direct",
        entry != null
            && entry.type()
                .equals(MethodType.methodType(int.class, Fiber.class, Object.class)),
        "entry=" + (entry == null ? "null" : entry.type()));
    Pap pap = Pap.ofFunction(fun);
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    CallSite site = ApplyBootstrap.bootstrapRef(lookup, "applyRef",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
    var invoker = site.dynamicInvoker();
    Object arg = new Object();
    // First call: the fallback runs Apply (register path through the default
    // runDirectR1 trampoline, which answers RETURN) and caches the
    // saturating (fun, 0, 0) shape; the PIC target for that shape binds the
    // $direct entry resolved above.
    Fiber f1 = freshFiber();
    int st1 = (int) invoker.invoke(f1, (Object) pap, arg);
    check("w13: park first call returns", st1 == Abi.RETURN, "status=" + st1);
    check("w13: park first call unwinds depth", f1.directDepth == 0,
        "depth=" + f1.directDepth);
    // Second call: the guard hits the bound-entry target, which parks and
    // answers BLOCK. The thief enters a direct grant on the parked fiber
    // while the BLOCK return is in flight.
    Fiber f2 = freshFiber();
    AtomicReference<Throwable> thiefFault = new AtomicReference<>();
    AtomicBoolean thiefGranted = new AtomicBoolean(false);
    Thread thief = new Thread(() -> {
      try {
        if (!probe.parked.await(30, TimeUnit.SECONDS)) {
          throw new IllegalStateException("park never happened");
        }
        thiefGranted.set(f2.tryEnterDirect());
        probe.thiefEntered.countDown();
        if (!probe.releaseThief.await(30, TimeUnit.SECONDS)) {
          throw new IllegalStateException("release never happened");
        }
        f2.leaveDirect();
      } catch (Throwable t) {
        thiefFault.compareAndSet(null, t);
        probe.thiefEntered.countDown();
      }
    });
    thief.setDaemon(true);
    thief.start();
    int st2 = (int) invoker.invoke(f2, (Object) pap, arg);
    check("w13: park bound-entry call blocks", st2 == Abi.BLOCK, "status=" + st2);
    check("w13: park leaves fiber blocked", f2.state == FiberState.BLOCKED,
        "state=" + f2.state);
    // The thief's grant must be intact: nothing may touch the fiber after
    // BLOCK (a stale leaveDirect would have stolen it back to 0).
    check("w13: thief grant taken", thiefGranted.get(), "grant refused");
    check("w13: thief grant survives BLOCK", f2.directDepth == 1,
        "depth=" + f2.directDepth);
    probe.releaseThief.countDown();
    thief.join(30_000);
    if (thiefFault.get() != null) {
      throw new AssertionError("thief fault", thiefFault.get());
    }
    check("w13: thief unwound cleanly", !thief.isAlive() && f2.directDepth == 0,
        "alive=" + thief.isAlive() + " depth=" + f2.directDepth);
  }

  /**
   * W13-FIX2: every {@code $direct}-capable function with a trailing
   * {@code void} formal (formal arity = lanes + 1) applied through a fresh
   * {@code invokedynamic} {@link ApplyBootstrap} PIC. Each site is driven
   * cold (fallback, caches the shape) and warm (cached guard): every
   * non-void apply must extend to an undersaturated {@link Pap} with
   * {@code arityLeft == 1} and status {@link Abi#RETURN} without entering
   * the body. The body runs only once the trailing void is applied. The
   * void site saturates immediately and must complete with the body
   * entered. Before the fix, the warm call bound the {@code direct*} entry
   * for the lane-matching but undersaturated shape and entered the body
   * prematurely (missing {@code p.arityLeft} guard + arity-blind shape
   * cache).
   */
  private static void picTrailingVoidDirect() throws Throwable {
    checkTrailingVoidShape("Void", 0, 0);
    checkTrailingVoidShape("Ref", 0, 1);
    checkTrailingVoidShape("Word", 1, 0);
    checkTrailingVoidShape("RR", 0, 2);
    checkTrailingVoidShape("RW", 1, 1);
    checkTrailingVoidShape("WR", 1, 1);
    checkTrailingVoidShape("WW", 2, 0);
  }

  private static CallSite trailingVoidSite(String site) throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    return switch (site) {
      case "Void" -> ApplyBootstrap.bootstrapVoid(lookup, "applyVoid",
          MethodType.methodType(int.class, Fiber.class, Object.class));
      case "Ref" -> ApplyBootstrap.bootstrapRef(lookup, "applyRef",
          MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
      case "Word" -> ApplyBootstrap.bootstrapWord(lookup, "applyWord",
          MethodType.methodType(int.class, Fiber.class, Object.class, long.class));
      case "RR" -> ApplyBootstrap.bootstrapRR(lookup, "applyRR",
          MethodType.methodType(int.class, Fiber.class, Object.class, Object.class,
              Object.class));
      case "RW" -> ApplyBootstrap.bootstrapRW(lookup, "applyRW",
          MethodType.methodType(int.class, Fiber.class, Object.class, Object.class,
              long.class));
      case "WR" -> ApplyBootstrap.bootstrapWR(lookup, "applyWR",
          MethodType.methodType(int.class, Fiber.class, Object.class, long.class,
              Object.class));
      case "WW" -> ApplyBootstrap.bootstrapWW(lookup, "applyWW",
          MethodType.methodType(int.class, Fiber.class, Object.class, long.class,
              long.class));
      default -> throw new IllegalArgumentException("unknown site: " + site);
    };
  }

  private static Object[] trailingVoidArgs(String site, int round) {
    return switch (site) {
      case "Ref" -> new Object[] {new Object()};
      case "Word" -> new Object[] {0x1L + round};
      case "RR" -> new Object[] {new Object(), new Object()};
      case "RW" -> new Object[] {new Object(), 0x10L + round};
      case "WR" -> new Object[] {0x20L + round, new Object()};
      case "WW" -> new Object[] {0x30L + round, 0x40L + round};
      default -> throw new IllegalArgumentException("unknown site: " + site);
    };
  }

  private static void checkTrailingVoidShape(String site, int words, int refs)
      throws Throwable {
    String tag = "w13: trailing-" + site.toLowerCase();
    TrailingVoidProbe probe = new TrailingVoidProbe();
    int formal = words + refs + 1;
    Info fun = Info.blockWithFormal(probe, 0, Abi.FUNCTION,
        "w13-trailing-" + site.toLowerCase(), words, refs, formal, 0, 0);
    Class<?>[] ptypes = new Class<?>[1 + words + refs];
    ptypes[0] = Fiber.class;
    for (int i = 0; i < words; i++) {
      ptypes[1 + i] = long.class;
    }
    for (int i = 0; i < refs; i++) {
      ptypes[1 + words + i] = Object.class;
    }
    MethodType expect = MethodType.methodType(int.class, ptypes);
    MethodHandle entry = fun.directEntry();
    check(tag + ".exposes-bound-$direct",
        entry != null && entry.type().equals(expect),
        "entry=" + (entry == null ? "null" : entry.type()));
    Pap pap = Pap.ofFunction(fun);
    check(tag + ".base-arity", pap.arityLeft == formal,
        "arityLeft=" + pap.arityLeft);
    CallSite callSite = trailingVoidSite(site);
    var invoker = callSite.dynamicInvoker();
    if (site.equals("Void")) {
      // Saturating shape (formal arity 1): completes with the body entered.
      Fiber f = freshFiber();
      f.pushInfo(Stop.frame(0, 1));
      int st = (int) invoker.invokeWithArguments(f, (Object) pap);
      if (st == Abi.CONTINUE) {
        st = Dispatcher.run(f);
      }
      check(tag + ".completes", st == Abi.RETURN || st == Abi.DONE, "status=" + st);
      check(tag + ".enters-body", probe.entered.get(), "body never entered");
      return;
    }
    // Undersaturated shape: cold fallback plus two warm cached calls must
    // all extend (RETURN + Pap with one arity left) without entering.
    Pap grown = null;
    for (int round = 0; round < 3; round++) {
      Fiber f = freshFiber();
      Object[] args = trailingVoidArgs(site, round);
      Object[] call = new Object[2 + args.length];
      call[0] = f;
      call[1] = pap;
      System.arraycopy(args, 0, call, 2, args.length);
      int st = (int) invoker.invokeWithArguments(call);
      check(tag + ".round" + round + "-extends", st == Abi.RETURN, "status=" + st);
      check(tag + ".round" + round + "-pap",
          f.r[0] instanceof Pap g && g.fun == fun && g.arityLeft == 1,
          "r0=" + f.r[0]);
      check(tag + ".round" + round + "-no-enter", !probe.entered.get(),
          "body entered prematurely");
      if (f.r[0] instanceof Pap g) {
        grown = g;
      }
    }
    // The trailing void saturates the grown Pap and finally enters the body.
    Fiber f = freshFiber();
    f.pushInfo(Stop.frame(0, 1));
    int st = Apply.applyVoid(f, grown);
    if (st == Abi.CONTINUE) {
      st = Dispatcher.run(f);
    }
    check(tag + ".void-completes", st == Abi.RETURN || st == Abi.DONE,
        "status=" + st);
    check(tag + ".void-enters-body", probe.entered.get(), "body never entered");
  }

  /** Warm microbenchmark: opaque-Pap loop through the PIC vs Apply.applyRef. */
  private static void picMicrobench() throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    CallSite site = ApplyBootstrap.bootstrapRef(lookup, "applyRef",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
    var invoker = site.dynamicInvoker();
    Info callee = fun("w13-bench", 0, 1, 1);
    Pap pap = Pap.ofFunction(callee);
    Object arg = new Object();
    Fiber f = freshFiber();
    for (int i = 0; i < 20_000; i++) {
      invoker.invoke(f, (Object) pap, arg);
      Apply.applyRef(f, pap, arg);
    }
    int n = 200_000;
    long t0 = System.nanoTime();
    for (int i = 0; i < n; i++) {
      int st = (int) invoker.invoke(f, (Object) pap, arg);
      if (st != Abi.CONTINUE) {
        throw new IllegalStateException("pic drift " + st);
      }
    }
    long picNs = System.nanoTime() - t0;
    long t1 = System.nanoTime();
    for (int i = 0; i < n; i++) {
      int st = Apply.applyRef(f, pap, arg);
      if (st != Abi.CONTINUE) {
        throw new IllegalStateException("apply drift " + st);
      }
    }
    long applyNs = System.nanoTime() - t1;
    System.out.println("w13: microbench pic_ms=" + picNs / 1_000_000
        + " apply_ms=" + applyNs / 1_000_000 + " n=" + n);
    check("w13: microbench completes", true, "");
  }
}
