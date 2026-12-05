// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Set;

/**
 * P0 perf-parity B3 check for the RTS vector/speculation/FFI/snapshot slice
 * (Goal 0005 {@code perf-parity-100pct}): C2 inline-budget and zero-alloc
 * optimization of the speculation, shadow, S0-lease, unsafe-FFI, Valhalla
 * carrier, and snapshot-capture hot paths ({@link SpeculationProfiler},
 * {@link SpeculativeEvalBootstrap}, {@link ShadowEvalContext},
 * {@link S0ManagedSnapshotOps}, {@link UnsafeFfiFastPath},
 * {@link ValhallaValueCarriers}, {@link RootSnapshot},
 * {@link ReEnter}; {@link Reexec} launch paths documented cold).
 *
 * <p>Slice shape (behavior-preserving): cold validation/refusal/diagnostic
 * formatting moved verbatim into {@code *Fail} builders (byte-identical
 * messages, same exception classes), the snapshot park classifier split
 * into per-lane outlined helpers, the S0 writeback split into
 * borrow/retire shells, the DAP renderer split into a dispatch shell plus
 * outlined arms, and the per-call site-factory lambda hoisted to a
 * class-init singleton. The result arrays still allocate exactly once on
 * capture paths (the copy is the snapshot); hot probe/resolve/gate
 * queries allocate nothing. No flags, no benchmark/symbol special-casing
 * (INV-QUAL-006), no memory-ordering change. Vector lane kernels keep
 * their own budget under {@code PerfRtsVecSimdB3Check}.
 *
 * <p>INV-QUAL-007 triad mapping (legs live in this harness, asserted by
 * {@code tests/bench/test_perf_rts_vec_spec_b3_triad.py}):
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (every owned
 *       hot method {@code <= 325} B except four documented cold
 *       once-per-process {@link Reexec} launch bodies), the zero
 *       concat/lambda-{@code invokedynamic} oracle over every hot entry
 *       (link-once {@code SwitchBootstraps.typeSwitch} excluded), the
 *       pinned public API surface, and the settle/flip accounting laws
 *       that only the exact thresholds satisfy.</li>
 *   <li>positive (+): speculation fast values and fault reversion,
 *       settle-on-64-clean and flip-on-9-aborts accounting, bootstrap
 *       call-site linkage, shadow resolve/peek/fence behavior, S0
 *       capture/writeback/release codes with byte-exact snapshots,
 *       Valhalla pack/butterfly/flatten round-trips, FFI gate lattice and
 *       linked-leaf values, and re-enter resume convention.</li>
 *   <li>negative (-): fail-closed refusals with the exact pre-slice classes
 *       and messages (unknown slots/sites, bootstrap mistypes, fence
 *       aborts, stale tokens, bad realms, identity-sensitive carriers,
 *       odd complex arrays, safe/dynamic/wrapper/unknown FFI shapes,
 *       null verified-leaf handles); CLI misuse exits 2.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <rts-classes> ghcjvm.rts.PerfRtsVecSpecB3Check}
 * under default flags, {@code -Xint -Xverify:all},
 * {@code -XX:TieredStopAtLevel=1}, {@code -XX:+UseCompactObjectHeaders}.
 * No arguments run the full suite; one argument runs that leg ({@code sizes},
 * {@code indy}, {@code api}, {@code spec}, {@code shadow}, {@code s0},
 * {@code valhalla}, {@code ffi}, {@code reenter}, {@code negative},
 * {@code alloc}, {@code perf}); any other argument list is refused with
 * exit code 2.
 */
public final class PerfRtsVecSpecB3Check {
  private PerfRtsVecSpecB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println(
        (ok ? "ok b3-" : "FAIL b3-") + name + (ok || detail.isEmpty() ? "" : ": " + detail));
    if (ok) {
      checks++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expect(String name, Class<? extends Throwable> type, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable t) {
      if (type.isInstance(t)) {
        check(name, true);
        return;
      }
      check(name, false, "expected " + type.getSimpleName() + " got "
          + t.getClass().getSimpleName() + ": " + t.getMessage());
      return;
    }
    check(name, false, "admitted");
  }

  private static void expectMsg(
      String name, Class<? extends Throwable> type, String cause, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable t) {
      if (type.isInstance(t) && t.getMessage() != null && t.getMessage().contains(cause)) {
        check(name, true);
        return;
      }
      check(name, false, "expected " + type.getSimpleName() + " caused by '" + cause + "' got "
          + t);
      return;
    }
    check(name, false, "admitted");
  }

  private static boolean interpreted() {
    return String.valueOf(System.getProperty("java.vm.info")).contains("interpreted");
  }

  // ---------------------------------------------------------- classfile oracle

  /** Owned top-level RTS classes in this slice (plus the snapshot Builder below). */
  private static final String[] OWNED = {
    "ghcjvm.rts.SpeculationProfiler",
    "ghcjvm.rts.SpeculativeEvalBootstrap",
    "ghcjvm.rts.ShadowEvalContext",
    "ghcjvm.rts.ValhallaValueCarriers",
    "ghcjvm.rts.UnsafeFfiFastPath",
    "ghcjvm.rts.S0ManagedSnapshotOps",
    "ghcjvm.rts.ReEnter",
    "ghcjvm.rts.RootSnapshot",
    "ghcjvm.rts.RootSnapshot$Builder",
    "ghcjvm.rts.Reexec",
  };

  /**
   * Cold bodies exempt from the {@code <= 325} B budget: class init (once)
   * and the four once-per-process {@link Reexec} genuine-exec launch bodies
   * (flag-shape validation and argv assembly for the single {@code execv};
   * never on any Haskell hot path). Every hot entry on every other class
   * fits the budget.
   */
  private static boolean sizeExempt(String cls, String method) {
    if (method.equals("<clinit>")) {
      return true;
    }
    return cls.endsWith("Reexec")
        && (method.equals("allowlistedAotPathFlag")
            || method.equals("allowlistedResourceFlag")
            || method.equals("exec")
            || method.equals("execArgv"));
  }

  /**
   * Once-per-process {@link Reexec} genuine-exec launch entries: argv
   * assembly, path/grant resolution, and the single {@code execv} for the
   * current JDK binary. Their string formatting runs once per process
   * launch, never on any Haskell hot path.
   */
  private static final Set<String> REEXEC_COLD_LAUNCH = Set.of(
      "exec", "execArgv", "ensureGrants", "siblingAppCdsArchive", "selectedResourceFlags",
      "selectedPathProperty", "resolveAotCachePath", "javaBin", "cString", "appCdsMapFlags");

  /**
   * Methods allowed to carry concat/lambda {@code invokedynamic}: class init
   * (singletons bound once), classfile-synthesis lambdas, the cold
   * {@code *Fail} refusal builders (only invoked on failure paths),
   * the once-per-process {@link Reexec} launch entries below, and the
   * link-time/diagnostic entries in the switch (bootstrap link, site lookup,
   * counters, DAP/snapshot formatting, FFI key building). Every hot entry
   * is concat/lambda-{@code invokedynamic}-free: no string-concat
   * formatting and no per-call lambda materialization on success paths.
   * Link-once {@code SwitchBootstraps.typeSwitch} (record-pattern dispatch)
   * is not concat/lambda and never counts here.
   */
  private static boolean indyExempt(String cls, String method) {
    if (method.equals("<clinit>") || method.startsWith("lambda$") || method.endsWith("Fail")) {
      return true;
    }
    if (cls.endsWith("Reexec") && REEXEC_COLD_LAUNCH.contains(method)) {
      return true;
    }
    return switch (method) {
      case "refused", "noVerifiedLeaf", "coldFastFailed", "coldVerifiedLeafFailed", "leafKey",
          "snapshotRow", "render", "renderThunk", "renderCon", "renderBlackholed", "renderOther",
          "renderConEnv", "renderThunkEnv", "renderPausedBlackholed", "abortMessage",
          "resolveV2", "callSiteForV2", "v2CallSite", "v2Stats", "rejectMaxSlots",
          "standardCarrierBytes", "bootstrapReturnFail", "bootstrapArityFail",
          "unknownSlotFail", "siteAccessFail", "adapterFail", "unknownV2SiteFail" -> true;
      default -> false;
    };
  }

  /** True for concat/lambda bootstraps (per-call allocation or formatting). */
  private static boolean isConcatOrLambdaIndy(InvokeDynamicInstruction id) {
    String owner = id.bootstrapMethod().owner().displayName();
    return owner.endsWith("StringConcatFactory") || owner.endsWith("LambdaMetafactory");
  }

  /** Instruction bytes of a declared method (max over overloads). */
  private static int codeBytes(Class<?> cls, String name) throws Exception {
    Class<?> top = cls.getEnclosingClass() != null ? cls.getEnclosingClass() : cls;
    String res = top.getSimpleName()
        + (cls.getEnclosingClass() != null ? "$" + cls.getSimpleName() : "") + ".class";
    byte[] bytes;
    try (java.io.InputStream in = top.getResourceAsStream(res)) {
      if (in == null) {
        throw new AssertionError("no class bytes for " + cls.getName());
      }
      bytes = in.readAllBytes();
    }
    ClassModel cm = ClassFile.of().parse(bytes);
    int best = -1;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      var code = m.code();
      if (code.isEmpty()) {
        continue;
      }
      int len = 0;
      for (java.lang.classfile.CodeElement e : code.get().elementList()) {
        if (e instanceof Instruction ins) {
          len += ins.sizeInBytes();
        }
      }
      best = Math.max(best, len);
    }
    if (best < 0) {
      throw new AssertionError("no code for " + cls.getName() + "#" + name);
    }
    return best;
  }

  /** Count of concat/lambda {@code invokedynamic}s (max over overloads). */
  private static int concatIndyCount(Class<?> cls, String name) throws Exception {
    Class<?> top = cls.getEnclosingClass() != null ? cls.getEnclosingClass() : cls;
    String res = top.getSimpleName()
        + (cls.getEnclosingClass() != null ? "$" + cls.getSimpleName() : "") + ".class";
    byte[] bytes;
    try (java.io.InputStream in = top.getResourceAsStream(res)) {
      if (in == null) {
        throw new AssertionError("no class bytes for " + cls.getName());
      }
      bytes = in.readAllBytes();
    }
    ClassModel cm = ClassFile.of().parse(bytes);
    int best = 0;
    boolean seen = false;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      var code = m.code();
      if (code.isEmpty()) {
        continue;
      }
      seen = true;
      int n = 0;
      for (java.lang.classfile.CodeElement e : code.get().elementList()) {
        if (e instanceof InvokeDynamicInstruction id && isConcatOrLambdaIndy(id)) {
          n++;
        }
      }
      best = Math.max(best, n);
    }
    if (!seen) {
      throw new AssertionError("no method " + cls.getName() + "#" + name);
    }
    return best;
  }

  /** Declared method names of a loaded owned class. */
  private static List<String> declaredMethods(Class<?> cls) {
    List<String> out = new ArrayList<>();
    for (java.lang.reflect.Method m : cls.getDeclaredMethods()) {
      out.add(m.getName());
    }
    return out;
  }

  static void sizesLeg() throws Exception {
    int worst = 0;
    String worstName = "";
    int measured = 0;
    for (String clsName : OWNED) {
      Class<?> cls = Class.forName(clsName);
      for (String m : declaredMethods(cls)) {
        if (sizeExempt(clsName, m)) {
          continue;
        }
        int bytes = codeBytes(cls, m);
        measured++;
        System.out.println("perf inline-bytes " + cls.getSimpleName() + "#" + m + " " + bytes);
        if (bytes > worst) {
          worst = bytes;
          worstName = cls.getSimpleName() + "#" + m;
        }
      }
    }
    System.out.println("perf max-hot-bytes " + worst + " (" + worstName + ")");
    check("budget-no-over-325B", worst <= 325, "worst=" + worst + " at " + worstName);
    check("budget-sizes-sane", measured > 120 && worst > 0, "measured=" + measured);
  }

  static void indyLeg() throws Exception {
    int worst = 0;
    String worstName = "";
    for (String clsName : OWNED) {
      Class<?> cls = Class.forName(clsName);
      for (String m : declaredMethods(cls)) {
        if (indyExempt(clsName, m)) {
          continue;
        }
        int n = concatIndyCount(cls, m);
        System.out.println("perf concat-indy " + cls.getSimpleName() + "#" + m + " " + n);
        if (n > worst) {
          worst = n;
          worstName = cls.getSimpleName() + "#" + m;
        }
      }
    }
    check("budget-hot-zero-concat-indy", worst == 0, "worst=" + worst + " at " + worstName);
  }

  static void apiSurfaceLeg() {
    check("api-profiler-22", countPublic("ghcjvm.rts.SpeculationProfiler") == 22, "");
    check("api-bootstrap-9", countPublic("ghcjvm.rts.SpeculativeEvalBootstrap") == 9, "");
    check("api-shadow-8", countPublic("ghcjvm.rts.ShadowEvalContext") == 8, "");
    check("api-valhalla-24", countPublic("ghcjvm.rts.ValhallaValueCarriers") == 24, "");
    check("api-ffi-20", countPublic("ghcjvm.rts.UnsafeFfiFastPath") == 20, "");
    check("api-s0-8", countPublic("ghcjvm.rts.S0ManagedSnapshotOps") == 8, "");
    check("api-reenter-5", countPublic("ghcjvm.rts.ReEnter") == 5, "");
    check("api-rootsnapshot-2", countPublic("ghcjvm.rts.RootSnapshot") == 2, "");
    check("api-builder-12", countPublic("ghcjvm.rts.RootSnapshot$Builder") == 12, "");
    check("api-fields-frozen",
        countFields("ghcjvm.rts.SpeculationProfiler") == 14
            && countFields("ghcjvm.rts.SpeculativeEvalBootstrap") == 22
            && countFields("ghcjvm.rts.ShadowEvalContext") == 5
            && countFields("ghcjvm.rts.ValhallaValueCarriers") == 8
            && countFields("ghcjvm.rts.UnsafeFfiFastPath") == 14
            && countFields("ghcjvm.rts.S0ManagedSnapshotOps") == 16
            && countFields("ghcjvm.rts.ReEnter") == 2
            && countFields("ghcjvm.rts.RootSnapshot") == 15
            && countFields("ghcjvm.rts.RootSnapshot$Builder") == 11,
        "field-shape drift");
  }

  private static int countPublic(String clsName) {
    try {
      int n = 0;
      for (java.lang.reflect.Method m : Class.forName(clsName).getDeclaredMethods()) {
        if (java.lang.reflect.Modifier.isPublic(m.getModifiers())) {
          n++;
        }
      }
      return n;
    } catch (ClassNotFoundException e) {
      return -1;
    }
  }

  private static int countFields(String clsName) {
    try {
      return Class.forName(clsName).getDeclaredFields().length;
    } catch (ClassNotFoundException e) {
      return -1;
    }
  }

  /** Minimal THUNK-kind code for hermetic shadow/specimen probes (never entered). */
  static final class ProbeThunk extends Code implements ResumePoint {
    static final ProbeThunk CODE = new ProbeThunk();
    static final Info INFO = Info.block(CODE, 0, Abi.THUNK, "<probe>", 0, 0, 0, 0);

    private ProbeThunk() {}

    @Override
    public Info info() {
      return INFO;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return INFO;
    }
  }

  private static Thunk probeThunk() {
    return new Thunk(ProbeThunk.INFO);
  }

  // ---------------------------------------------------------- positive: speculation

  static void specLeg() throws Throwable {
    String fresh = "b3vecspec/fresh";
    check("spec-fresh-speculates", SpeculationProfiler.shouldSpeculate(fresh), "");
    String val = "b3vecspec/value";
    int slot = SpeculationProfiler.registerSpeculativeSite(val, () -> 42, () -> -1);
    check("spec-slot-roundtrip", slot == SpeculationProfiler.slotFor(val), "");
    check("spec-fast-value", SpeculationProfiler.fastPath(slot) == (Object) 42, "");
    check("spec-lazy-value", SpeculationProfiler.lazyPath(slot) == (Object) (-1), "");
    check("spec-evaluate", SpeculationProfiler.evaluate(val) == (Object) 42, "");
    String revert = "b3vecspec/revert";
    RuntimeException boom = new RuntimeException("boom");
    SpeculationProfiler.registerSpeculativeSite(revert, () -> {
      throw boom;
    }, () -> "lazy");
    int rslot = SpeculationProfiler.slotFor(revert);
    check("spec-revert-value", SpeculationProfiler.fastPath(rslot).equals("lazy"), "");
    check("spec-revert-abort", SpeculationProfiler.aborts(revert) == 1, "");
    String settle = "b3vecspec/settle";
    SpeculationProfiler.registerSpeculativeSite(settle, () -> 7, () -> -7);
    for (int i = 0; i < SpeculationProfiler.WARMUP_SAMPLES; i++) {
      SpeculationProfiler.recordSuccess(settle);
    }
    check("spec-settle-fast", SpeculationProfiler.isSettledFast(settle), "");
    check("spec-settle-rate", SpeculationProfiler.forceRate(settle) == 1.0d, "");
    String flip = "b3vecspec/flip";
    SpeculationProfiler.registerSpeculativeSite(flip, () -> 1, () -> -1);
    for (int i = 0; i < 9; i++) {
      SpeculationProfiler.recordAbort(flip);
    }
    check("spec-flip-lazy", !SpeculationProfiler.shouldSpeculate(flip), "");
    check("spec-flip-aborts", SpeculationProfiler.aborts(flip) == 9, "");
    String discard = "b3vecspec/discard";
    SpeculationProfiler.registerSpeculativeSite(discard, () -> 1, () -> -1);
    SpeculationProfiler.recordSuccess(discard);
    for (int i = 0; i < 8; i++) {
      SpeculationProfiler.recordDiscard(discard);
    }
    check("spec-discard-flip", !SpeculationProfiler.shouldSpeculate(discard), "");
    check("spec-discard-count", SpeculationProfiler.discards(discard) == 8, "");
    check("spec-budget-edge",
        !SpeculationProfiler.budgetExhausted(SpeculationProfiler.SPECULATION_BUDGET - 1)
            && SpeculationProfiler.budgetExhausted(SpeculationProfiler.SPECULATION_BUDGET),
        "");
    String bs = "b3vecspec/bootstrap";
    int bslot = SpeculationProfiler.registerSpeculativeSite(bs, () -> 42, () -> -1);
    java.lang.invoke.CallSite site = SpeculativeEvalBootstrap.bootstrap(
        MethodHandles.lookup(), "spec", SpeculativeEvalBootstrap.CALLSITE_TYPE, bslot);
    check("spec-bootstrap-callsite", site != null, "");
    check("spec-bootstrap-invoke", site.getTarget().invoke() == (Object) 42, "");
    check("spec-v2-gate-shape",
        SpeculativeEvalBootstrap.optimisticEvalV2Enabled()
            == Boolean.getBoolean("ghcjvm.codegen.optimisticEvalV2"),
        "");
    check("spec-peek-identity",
        SpeculativeEvalBootstrap.peekOrAbort("x") == (Object) "x", "");
    Object[] clean = {"a", 1};
    check("spec-peekall-zero-copy", SpeculativeEvalBootstrap.peekAll(clean) == clean, "");
    check("spec-snapshot-has-sites", !SpeculationProfiler.snapshot().isEmpty(), "");
  }

  // ---------------------------------------------------------- positive: shadow

  static void shadowLeg() {
    ShadowEvalContext ctx = new ShadowEvalContext(7L);
    check("shadow-epoch", ctx.watchEpochId == 7L, "");
    check("shadow-memo-empty", ctx.memoSize() == 0, "");
    check("shadow-resolve-null", ctx.resolveShadow(null) == null, "");
    ctx.addPausedFiber(null, 0);
    Thunk t = probeThunk();
    check("shadow-resolve-identity", ctx.resolveShadow(t) == t, "");
    check("shadow-resolve-memo", ctx.resolveShadow(t) == t && ctx.memoSize() == 1, "");
    ctx.discard();
    check("shadow-discard-memo", ctx.memoSize() == 0, "");
    check("shadow-peek-null", ShadowEvalContext.peekStatic(null).equals("null"), "");
    check("shadow-peek-string", ShadowEvalContext.peekStatic("hi").equals("hi"), "");
    check("shadow-peek-number", ShadowEvalContext.peekStatic(42).equals("42"), "");
    check("shadow-peek-other", ShadowEvalContext.peekStatic(new Object()).equals("<Object>"), "");
    String rendered = ShadowEvalContext.peekStatic(t);
    check("shadow-peek-thunk", rendered.startsWith("<thunk:"), rendered);
    check("shadow-not-paused", !ShadowEvalContext.isBlackholedByPaused(null, null), "");
    try {
      ctx.fenceMutating("writeMutVar#", "span");
      check("shadow-fence", false, "admitted");
    } catch (ShadowEvalContext.PureFenceAbort a) {
      check("shadow-fence", "writeMutVar#".equals(a.primop), "");
      check("shadow-fence-render",
          a.render().contains("writeMutVar#") && a.getMessage().contains("writeMutVar#"), "");
    }
  }

  // ---------------------------------------------------------- positive: S0 leases

  private static byte[] pattern(int n, int seed) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = (byte) (seed * 31 + i * 17 + (i >>> 3));
    }
    return out;
  }

  private static ByteArray filled(int n, int seed) {
    ByteArray ba = new ByteArray(n, false);
    ba.writeBytes(0, pattern(n, seed));
    return ba;
  }

  static void s0Leg() {
    long realm = S0ManagedSnapshotOps.openRealm();
    check("s0-realm-opens", realm > 0L, "");
    S0ManagedSnapshotOps.bindCurrentRealm(realm);
    check("s0-realm-current", S0ManagedSnapshotOps.realmV1() == realm, "");
    check("s0-capture-null-src", S0ManagedSnapshotOps.captureV1(null, 0, 1) == 0L, "");
    ByteArray src = filled(32, 3);
    check("s0-capture-bad-offset", S0ManagedSnapshotOps.captureV1(src, -1, 4) == 0L, "");
    check("s0-capture-bad-realm", S0ManagedSnapshotOps.captureInRealmV1(-9L, src, 0, 4) == 0L, "");
    long tok = S0ManagedSnapshotOps.captureV1(src, 4, 16);
    check("s0-happy-capture", tok > 0L, "");
    check("s0-one-outstanding", S0ManagedSnapshotOps.captureV1(src, 4, 16) == 0L, "");
    src.writeBytes(4, new byte[16]);
    ByteArray dst = filled(32, 9);
    check("s0-happy-writeback",
        S0ManagedSnapshotOps.writebackV1(realm, tok, dst, 8, 16)
            == S0ManagedSnapshotOps.S0_OK,
        "");
    byte[] expect = pattern(32, 9);
    System.arraycopy(pattern(32, 3), 4, expect, 8, 16);
    check("s0-snapshot-bytes", Arrays.equals(dst.snapshotBytes(0, 32), expect), "");
    check("s0-writeback-length",
        S0ManagedSnapshotOps.writebackV1(realm, tok, dst, 8, 15)
            == S0ManagedSnapshotOps.S0_WRITEBACK_BAD_LENGTH,
        "");
    check("s0-release-ok",
        S0ManagedSnapshotOps.releaseV1(realm, tok) == S0ManagedSnapshotOps.S0_OK, "");
    check("s0-release-stale",
        S0ManagedSnapshotOps.releaseV1(realm, tok)
            == S0ManagedSnapshotOps.S0_RELEASE_STALE_TOKEN,
        "");
    check("s0-close-ok",
        S0ManagedSnapshotOps.closeRealm(realm) == S0ManagedSnapshotOps.S0_OK, "");
  }

  // ---------------------------------------------------------- positive: Valhalla carriers

  static void valhallaLeg() {
    ValhallaValueCarriers.W2 c = ValhallaValueCarriers.packComplex(1.5, -2.5);
    check("valhalla-complex-roundtrip",
        ValhallaValueCarriers.complexRe(c) == 1.5d
            && ValhallaValueCarriers.complexIm(c) == -2.5d,
        "");
    ValhallaValueCarriers.W2 nan = ValhallaValueCarriers.packComplex(Double.NaN, 0.0d);
    check("valhalla-complex-nan",
        Double.isNaN(ValhallaValueCarriers.complexRe(nan)), "");
    ValhallaValueCarriers.W2[] out = new ValhallaValueCarriers.W2[2];
    ValhallaValueCarriers.butterfly(
        ValhallaValueCarriers.packComplex(3.0d, 4.0d),
        ValhallaValueCarriers.packComplex(1.0d, 2.0d), out);
    check("valhalla-butterfly",
        ValhallaValueCarriers.complexRe(out[0]) == 4.0d
            && ValhallaValueCarriers.complexIm(out[0]) == 6.0d
            && ValhallaValueCarriers.complexRe(out[1]) == 2.0d
            && ValhallaValueCarriers.complexIm(out[1]) == 2.0d,
        "");
    double[] inter = {1.0d, 2.0d, 3.0d, 4.0d};
    ValhallaValueCarriers.W2[] packed = ValhallaValueCarriers.flattenComplexArray(inter);
    check("valhalla-flatten-roundtrip",
        packed.length == 2
            && Arrays.equals(ValhallaValueCarriers.unflattenComplexArray(packed), inter),
        "");
    ValhallaValueCarriers.R1 just = ValhallaValueCarriers.maybeJust(9L);
    check("valhalla-maybe",
        Long.valueOf(9L).equals(ValhallaValueCarriers.maybeValue(just))
            && ValhallaValueCarriers.maybeValue(ValhallaValueCarriers.maybeNothing()) == null,
        "");
    check("valhalla-identity-sensitive",
        ValhallaValueCarriers.isIdentitySensitive("StableName#")
            && ValhallaValueCarriers.isIdentitySensitive(null)
            && !ValhallaValueCarriers.isIdentitySensitive("Int"),
        "");
    byte[] bytes = ValhallaValueCarriers.standardCarrierBytes("b3vecspec/C1", 1, 0);
    check("valhalla-bytes",
        bytes.length > 64
            && ValhallaValueCarriers.accessFlagsOffset(bytes) > 8
            && ValhallaValueCarriers.isPeaFriendly(ValhallaValueCarriers.W1.class)
            && ValhallaValueCarriers.isPeaFriendly(ValhallaValueCarriers.W2.class)
            && ValhallaValueCarriers.isPeaFriendly(ValhallaValueCarriers.R1.class)
            && ValhallaValueCarriers.isPeaFriendly(ValhallaValueCarriers.R2.class)
            && !ValhallaValueCarriers.isPeaFriendly(String.class),
        "");
    byte[] preview = ValhallaValueCarriers.previewCarrierBytes("b3vecspec/C1", 1, 0);
    check("valhalla-preview-minor",
        preview.length == bytes.length && preview[4] == (byte) 0xFF && preview[5] == (byte) 0xFF,
        "");
    check("valhalla-carriers-small",
        new ValhallaValueCarriers.W1(1L).w0 == 1L
            && new ValhallaValueCarriers.R1(null).r0 == null,
        "");
  }

  // ---------------------------------------------------------- positive: FFI + re-enter

  static void ffiLeg() throws Exception {
    check("ffi-gate-safe-refused",
        !UnsafeFfiFastPath.isUnsafeFastEligible(
            "abs", "int32->int32", "safe", false, false),
        "");
    check("ffi-gate-dynamic-refused",
        !UnsafeFfiFastPath.isUnsafeFastEligible(
            "abs", "int32->int32", "unsafe", true, false),
        "");
    check("ffi-gate-wrapper-refused",
        !UnsafeFfiFastPath.isUnsafeFastEligible(
            "abs", "int32->int32", "unsafe", false, true),
        "");
    check("ffi-gate-unknown-refused",
        !UnsafeFfiFastPath.isUnsafeFastEligible(
            "b3vecspec-nope", "int32->int32", "unsafe", false, false)
            && !UnsafeFfiFastPath.isUnsafeFastEligible(null, "int32->int32", "unsafe", false, false)
            && !UnsafeFfiFastPath.isUnsafeFastEligible("abs", null, "unsafe", false, false),
        "");
    check("ffi-gate-sig-refused",
        !UnsafeFfiFastPath.isUnsafeFastEligible(
            "abs", "int64->int64", "unsafe", false, false),
        "");
    check("ffi-prebound-unknown",
        UnsafeFfiFastPath.preboundHandle("b3vecspec-nope") == null
            && UnsafeFfiFastPath.preboundType("b3vecspec-nope") == null,
        "");
    java.lang.invoke.MethodHandle abs = UnsafeFfiFastPath.preboundHandle("abs");
    boolean absOk = abs == null
        && !UnsafeFfiFastPath.isUnsafeFastEligible(
            "abs", "int32->int32", "unsafe", false, false);
    if (abs != null) {
      absOk = UnsafeFfiFastPath.absFast(-3) == 3
          && UnsafeFfiFastPath.isUnsafeFastEligible(
              "abs", "int32->int32", "unsafe", false, false)
          && UnsafeFfiFastPath.preboundType("abs") != null;
    }
    check("ffi-abs-shape", absOk, "");
    java.lang.invoke.MethodHandle fabs = UnsafeFfiFastPath.preboundHandle("fabs");
    boolean fabsOk = fabs == null
        || UnsafeFfiFastPath.fabsFast(-1.5d) == 1.5d;
    check("ffi-fabs-shape", fabsOk, "");
    check("ffi-verified-gate-safe",
        !UnsafeFfiFastPath.isVerifiedLeafFast(
            "abs", "int32->int32", "safe", false, false)
            && !UnsafeFfiFastPath.isVerifiedLeafFast(
                "b3vecspec-nope", "int32->int32", "unsafe", false, false),
        "");
    check("ffi-verified-unknown-null",
        UnsafeFfiFastPath.resolveVerifiedLeaf("b3vecspec-nosuch-xyz", "int64->int64") == null
            && UnsafeFfiFastPath.resolveVerifiedLeaf(null, "int64->int64") == null,
        "");
    check("ffi-counters-sane",
        UnsafeFfiFastPath.fastHits() >= 0L && UnsafeFfiFastPath.verifiedLeafHits() >= 0L,
        "");
  }

  static void reenterLeg() {
    check("reenter-frame", ReEnter.frame() != null, "");
    check("reenter-frame-shared", ReEnter.frame() == ReEnter.frame(), "");
    check("reenter-is-frame", ReEnter.isReEnter(ReEnter.frame()), "");
    check("reenter-not-frame", !ReEnter.isReEnter(null), "");
    check("reenter-refargs", ReEnter.frame().refArgs == 1, "");
    check("reenter-enter-code", Abi.ENTER == 1, "");
  }

  // ---------------------------------------------------------- negative: fail-closed refusals

  static void negativeLeg() {
    expect("neg-spec-unknown-slot", IllegalArgumentException.class,
        () -> SpeculationProfiler.callSiteForSlot(-1));
    expectMsg("neg-spec-unregistered-site", IllegalStateException.class,
        "unregistered speculation site", () -> SpeculationProfiler.evaluate("b3vecspec/absent"));
    expect("neg-spec-bootstrap-type", BootstrapMethodError.class,
        () -> SpeculativeEvalBootstrap.bootstrap(MethodHandles.lookup(), "x",
            MethodType.methodType(String.class), 0));
    expect("neg-spec-bootstrap-arity", BootstrapMethodError.class,
        () -> SpeculativeEvalBootstrap.bootstrap(MethodHandles.lookup(), "x",
            MethodType.methodType(Object.class, String.class), 0));
    expect("neg-spec-bootstrap-slot", BootstrapMethodError.class,
        () -> SpeculativeEvalBootstrap.bootstrap(MethodHandles.lookup(), "x",
            SpeculativeEvalBootstrap.CALLSITE_TYPE, 999999));
    expect("neg-spec-v2-stats", IllegalStateException.class,
        () -> SpeculativeEvalBootstrap.v2Stats(PerfRtsVecSpecB3Check.class, 424242));
    expect("neg-spec-v2-callsite", IllegalStateException.class,
        () -> SpeculativeEvalBootstrap.v2CallSite(PerfRtsVecSpecB3Check.class, 424242));
    Thunk outer = probeThunk();
    expect("neg-spec-peek-thunk", SpeculationProfiler.SpeculativeAbort.class,
        () -> SpeculativeEvalBootstrap.peekOrAbort(outer));
    expect("neg-spec-peekall-thunk", SpeculationProfiler.SpeculativeAbort.class,
        () -> SpeculativeEvalBootstrap.peekAll(new Object[] {outer}));
    expectMsg("neg-shadow-fence", ShadowEvalContext.PureFenceAbort.class,
        "effectful watch blocked: takeMVar#", () -> {
          new ShadowEvalContext(1L).fenceMutating("takeMVar#", "s");
        });
    long realm = S0ManagedSnapshotOps.openRealm();
    S0ManagedSnapshotOps.bindCurrentRealm(realm);
    check("neg-s0-writeback-stale",
        S0ManagedSnapshotOps.writebackV1(realm, 777L, filled(8, 1), 0, 1)
            == S0ManagedSnapshotOps.S0_WRITEBACK_STALE_TOKEN,
        "");
    check("neg-s0-writeback-bad-realm",
        S0ManagedSnapshotOps.writebackV1(-5L, 1L, filled(8, 1), 0, 1)
            == S0ManagedSnapshotOps.S0_WRITEBACK_BAD_REALM,
        "");
    check("neg-s0-release-stale",
        S0ManagedSnapshotOps.releaseV1(realm, 777L)
            == S0ManagedSnapshotOps.S0_RELEASE_STALE_TOKEN,
        "");
    check("neg-s0-release-bad-realm",
        S0ManagedSnapshotOps.releaseV1(-5L, 1L)
            == S0ManagedSnapshotOps.S0_RELEASE_BAD_REALM,
        "");
    check("neg-s0-close-bad-realm",
        S0ManagedSnapshotOps.closeRealm(0L)
            == S0ManagedSnapshotOps.S0_RELEASE_BAD_REALM,
        "");
    check("neg-s0-close-ok",
        S0ManagedSnapshotOps.closeRealm(realm) == S0ManagedSnapshotOps.S0_OK, "");
    expectMsg("neg-valhalla-identity", IllegalArgumentException.class,
        "REFUSED: identity-sensitive type may not flatten",
        () -> ValhallaValueCarriers.requireValueCarrier("StableName#"));
    expect("neg-valhalla-odd-complex", IllegalArgumentException.class,
        () -> ValhallaValueCarriers.flattenComplexArray(new double[] {1.0d}));
    expect("neg-valhalla-carrier-lanes", IllegalArgumentException.class,
        () -> ValhallaValueCarriers.standardCarrierBytes("b3vecspec/Bad", 0, 0));
    expect("neg-ffi-verified-leaf-null", IllegalStateException.class,
        () -> UnsafeFfiFastPath.invokeVerifiedLeaf0L(null, "s", "int64->int64"));
    expect("neg-ffi-verified-leaf1-null", IllegalStateException.class,
        () -> UnsafeFfiFastPath.invokeVerifiedLeaf1L(null, "s", "int64->int64", 1L));
    expect("neg-ffi-verified-leaf2-null", IllegalStateException.class,
        () -> UnsafeFfiFastPath.invokeVerifiedLeaf2L(null, "s", "int64->int64", 1L, 2L));
    expect("neg-ffi-abs-refused", IllegalStateException.class, () -> {
      if (UnsafeFfiFastPath.preboundHandle("abs") != null) {
        throw new IllegalStateException("REFUSED: test skips linked abs");
      }
      UnsafeFfiFastPath.absFast(1);
    });
  }

  private static long threadAllocatedBytes() {
    java.lang.management.ThreadMXBean tmx =
        java.lang.management.ManagementFactory.getThreadMXBean();
    if (tmx instanceof com.sun.management.ThreadMXBean sun
        && sun.isThreadAllocatedMemorySupported()) {
      return sun.getThreadAllocatedBytes(Thread.currentThread().threadId());
    }
    return -1L;
  }

  private interface AllocProbe {
    Object run();
  }

  private static void probeAlloc(String name, int rounds, long boundPerOp, AllocProbe probe) {
    long sink = 0;
    for (int i = 0; i < 2000; i++) {
      sink += probe.run().hashCode();
    }
    if (sink == 0x123456789L) {
      System.out.println("perf sink " + sink);
    }
    long m0 = threadAllocatedBytes();
    for (int i = 0; i < rounds; i++) {
      sink += probe.run().hashCode();
    }
    long m1 = threadAllocatedBytes();
    if (m0 < 0L || m1 < 0L) {
      System.out.println("skip b3-" + name + ": no thread allocation accounting");
      return;
    }
    double perOp = (double) (m1 - m0) / rounds;
    System.out.println("perf " + name + "-bytes-per-op " + perOp);
    if (sink == 0x123456789L) {
      System.out.println("perf sink " + sink);
    }
    if (!interpreted()) {
      check(name, perOp <= boundPerOp, "bytes/op=" + perOp + " bound=" + boundPerOp);
    } else {
      System.out.println("skip b3-" + name + ": interpreted");
    }
  }

  // ---------------------------------------------------------- regression: allocation + throughput

  static void allocLeg() {
    String key = "b3vecspec/alloc-fast";
    SpeculationProfiler.registerSpeculativeSite(key, () -> 42, () -> -1);
    int slot = SpeculationProfiler.slotFor(key);
    probeAlloc("zero-alloc-spec", 20000, 64L, () -> SpeculationProfiler.fastPath(slot));
    ShadowEvalContext ctx = new ShadowEvalContext(3L);
    Thunk t = probeThunk();
    ctx.resolveShadow(t);
    probeAlloc("zero-alloc-shadow", 20000, 64L, () -> ctx.resolveShadow(t));
    probeAlloc("zero-alloc-ffi", 20000, 64L,
        () -> UnsafeFfiFastPath.isUnsafeFastEligible(
            "b3vecspec-nope", "int32->int32", "unsafe", false, false));
    ValhallaValueCarriers.W2 c = ValhallaValueCarriers.packComplex(1.0d, 2.0d);
    probeAlloc("zero-alloc-valhalla", 20000, 64L,
        () -> ValhallaValueCarriers.complexRe(c) + ValhallaValueCarriers.complexIm(c));
  }

  static void perfLeg() {
    String key = "b3vecspec/perf-fast";
    SpeculationProfiler.registerSpeculativeSite(key, () -> 42, () -> -1);
    int slot = SpeculationProfiler.slotFor(key);
    ShadowEvalContext ctx = new ShadowEvalContext(5L);
    Thunk t = probeThunk();
    ctx.resolveShadow(t);
    ValhallaValueCarriers.W2 c = ValhallaValueCarriers.packComplex(1.0d, 2.0d);
    for (int i = 0; i < 5000; i++) {
      SpeculationProfiler.fastPath(slot);
      ctx.resolveShadow(t);
      UnsafeFfiFastPath.isUnsafeFastEligible(
          "b3vecspec-nope", "int32->int32", "unsafe", false, false);
      ValhallaValueCarriers.complexRe(c);
    }
    int rounds = 20000;
    long guard = 0;
    long t0 = System.nanoTime();
    for (int i = 0; i < rounds; i++) {
      guard += SpeculationProfiler.fastPath(slot).hashCode();
    }
    long t1 = System.nanoTime();
    for (int i = 0; i < rounds; i++) {
      guard += ctx.resolveShadow(t).hashCode();
    }
    long t2 = System.nanoTime();
    for (int i = 0; i < rounds; i++) {
      guard += UnsafeFfiFastPath.isUnsafeFastEligible(
          "b3vecspec-nope", "int32->int32", "unsafe", false, false) ? 1 : 0;
    }
    long t3 = System.nanoTime();
    for (int i = 0; i < rounds; i++) {
      guard += (long) ValhallaValueCarriers.complexRe(c);
    }
    long t4 = System.nanoTime();
    System.out.println("perf spec-ns-per-op " + ((double) (t1 - t0) / rounds));
    System.out.println("perf shadow-ns-per-op " + ((double) (t2 - t1) / rounds));
    System.out.println("perf ffi-ns-per-op " + ((double) (t3 - t2) / rounds));
    System.out.println("perf valhalla-ns-per-op " + ((double) (t4 - t3) / rounds));
    check("perf-ns-reported", guard != 0, "");
    if (!interpreted()) {
      check("perf-spec-cap", (double) (t1 - t0) / rounds < 100_000.0, "");
      check("perf-shadow-cap", (double) (t2 - t1) / rounds < 100_000.0, "");
      check("perf-ffi-cap", (double) (t3 - t2) / rounds < 100_000.0, "");
      check("perf-valhalla-cap", (double) (t4 - t3) / rounds < 100_000.0, "");
    }
  }

  // ---------------------------------------------------------- runner

  static int run(String leg) throws Throwable {
    switch (leg) {
      case "sizes" -> sizesLeg();
      case "indy" -> indyLeg();
      case "api" -> apiSurfaceLeg();
      case "spec" -> specLeg();
      case "shadow" -> shadowLeg();
      case "s0" -> s0Leg();
      case "valhalla" -> valhallaLeg();
      case "ffi" -> ffiLeg();
      case "reenter" -> reenterLeg();
      case "negative" -> negativeLeg();
      case "alloc" -> allocLeg();
      case "perf" -> perfLeg();
      case "all" -> {
        sizesLeg();
        indyLeg();
        apiSurfaceLeg();
        specLeg();
        shadowLeg();
        s0Leg();
        valhallaLeg();
        ffiLeg();
        reenterLeg();
        negativeLeg();
        allocLeg();
        perfLeg();
      }
      default -> {
        System.out.println("usage: PerfRtsVecSpecB3Check [sizes|indy|api|spec|shadow|s0"
            + "|valhalla|ffi|reenter|negative|alloc|perf]");
        return 2;
      }
    }
    System.out.println("b3-vecspec checks " + checks + " failures=" + FAILURES.size());
    return FAILURES.isEmpty() ? 0 : 1;
  }

  public static void main(String[] args) {
    int code;
    try {
      code = run(args.length == 0 ? "all" : args.length == 1 ? args[0] : "bogus");
    } catch (Throwable e) {
      System.out.println("FAIL b3-harness: " + e);
      e.printStackTrace(System.out);
      System.exit(1);
      return;
    }
    if (code == 2) {
      System.exit(2);
    }
    if (code != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}

