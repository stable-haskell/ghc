// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Apply;
import ghcjvm.rts.ApplyBootstrap;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.ImportBootstrap;
import ghcjvm.rts.Info;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.Pap;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.UnboxedRet;
import java.lang.invoke.CallSite;
import java.lang.invoke.ConstantCallSite;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.invoke.MutableCallSite;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 35G Gate-1 regression: bound {@code $unboxed} import freezing, zero
 * steady-state indy retargets, and fast exception/mask unwind.
 *
 * <p>Covers the Wave 35G deltas in exclusively owned files:
 * <ul>
 *   <li>{@code ImportBootstrap}: {@code bootstrapUnboxed} freezes to a
 *       {@link ConstantCallSite} even when the target exposes no matching
 *       {@code $unboxed} worker (bound eager trampoline over the constant
 *       target), and the lazy fallback freezes the same way once the target
 *       registers. Non-{@code RETURN} statuses still bounce through the
 *       exact {@code unboxedStatus} encoding, and every refusal check keeps
 *       its pre-35G verdict.</li>
 *   <li>{@code ApplyBootstrap}: the post-link retarget counter stays flat
 *       across steady-state warm-plus-measure windows (mono, poly,
 *       megamorphic, and thunk legs).</li>
 *   <li>{@code MaskFrame}: {@code finishInline} still bounces on a live
 *       poll word or a queued async {@code throwTo} after the
 *       no-async-throw speculation flips, and still proceeds on a bare flip
 *       with an empty queue.</li>
 *   <li>{@code Dispatcher}: thunk-update unwind collapses a run of update
 *       frames, faults fail-closed on a foreign updatee, and the bare
 *       return path stays exact.</li>
 * </ul>
 *
 * <p>Run in both modes: {@code ... Wave35GImportUnboxedAndIndyFastCheck}
 * with default flags and with {@code -Dghcjvm.fastRuntime=true
 * -Dghcjvm.allowUserFfi=true}.
 */
public final class Wave35GImportUnboxedAndIndyFastCheck {
  private Wave35GImportUnboxedAndIndyFastCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static final long FUEL = 1_000_000L;
  private static final int LIMIT = 1 << 20;

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      importEagerFrozen();
      importLazyFreeze();
      importDirectWorkerHit();
      importBounceStatus();
      importRefusals();
      applyZeroThrash();
      maskFinishInline();
      dispatcherThunkUnwind();
    } catch (Throwable e) {
      FAILURES.add("unexpected exception: " + e);
      e.printStackTrace(System.out);
    }
    if (FAILURES.isEmpty()) {
      System.out.println("WAVE35G-IMPORT-UNBOXED-AND-INDY-FAST-CHECK: PASS (" + checks + " checks)");
    }
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    if (run() != 0) {
      System.out.println("WAVE35G-IMPORT-UNBOXED-AND-INDY-FAST-CHECK: FAILURES=" + FAILURES.size());
      for (String f : FAILURES) {
        System.out.println("FAIL " + f);
      }
      System.exit(1);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (!ok) {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    } else {
      System.out.println("ok " + name);
    }
  }

  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  private static void withProp(String key, String value, ThrowingRunnable body) throws Exception {
    String saved = System.getProperty(key);
    System.setProperty(key, value);
    try {
      body.run();
    } finally {
      if (saved == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, value);
      }
    }
  }

  private static Fiber freshFiber() {
    return new Fiber(FUEL, LIMIT, false);
  }

  // ------------------------------------------------------------ scaffolding

  /** Package-private probe: no {@code $unboxed} worker, so reflective lookup misses. */
  static final class NoWorker extends Code {
    final int status;
    final Object[] marks;
    boolean pushedFrame;

    NoWorker(int status, Object... marks) {
      this.status = status;
      this.marks = marks;
    }

    private int runDirectCommon(Fiber f) {
      // Markers ride the register bank where fromCarrier reads them.
      for (int i = 0; i < marks.length; i++) {
        f.r[i] = marks[i];
      }
      return status;
    }

    @Override
    public int runDirectR3(int label, Fiber f, Object r0, Object r1, Object r2) {
      return runDirectCommon(f);
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r0) {
      return runDirectCommon(f);
    }

    @Override
    public int runDirectW1(int label, Fiber f, long w0) {
      f.w[0] = w0 + 1000L;
      f.w[1] = 7L;
      return status;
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
   * Public worker probe: the {@code b0$unboxed} entry resolves through the
   * public lookup exactly like a compiled worker, so the direct branch wins.
   */
  public static final class UnboxedProbe extends Code {
    static int calls;
    final Object mark0;
    final Object mark1;

    public UnboxedProbe(Object mark0, Object mark1) {
      this.mark0 = mark0;
      this.mark1 = mark1;
    }

    /** Direct {@code $unboxed} worker for label 0, shape {@code (R1)}. */
    public UnboxedRet.RetRR b0$unboxed(Fiber f, Object r0) {
      calls++;
      return new UnboxedRet.RetRR(mark0, mark1);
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

  /** Minimal appliable callee for the PIC legs (mirrors the W13 probe). */
  static final class W35GProbe extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  private static Info fun(String name, int words, int refs, int arity) {
    return Info.blockWithFormal(new W35GProbe(), 0, Abi.FUNCTION, name, words, refs,
        arity, 0, 0);
  }

  private static Info callerRet(String name, int words, int refs) {
    return Info.block(new W35GProbe(), 0, Abi.RETURN_POINT, name, words, refs, 0, 0);
  }

  // ------------------------------------------------------- Fix 1: eager freeze

  /**
   * A registered target with no {@code $unboxed} worker still freezes to a
   * {@link ConstantCallSite} at bootstrap, and repeated steady-state calls
   * keep succeeding with zero registry traffic.
   */
  private static void importEagerFrozen() throws Throwable {
    ImportBootstrap.resetForTests();
    Object m0 = new Object();
    Object m1 = new Object();
    Object m2 = new Object();
    Info target = Info.block(new NoWorker(Abi.RETURN, m0, m1, m2), 0, Abi.FUNCTION,
        "w35g.eager", 0, 3, 0, 0);
    ImportBootstrap.register("u", "W35G", "eager03", target);
    MethodType type = MethodType.methodType(UnboxedRet.RetRRR.class, Fiber.class, Object.class,
        Object.class, Object.class);
    CallSite cs = ImportBootstrap.bootstrapUnboxed(MethodHandles.lookup(), "u03", type, "u",
        "W35G", "eager03", 3);
    check("w35g: eager no-worker freezes to ConstantCallSite",
        cs instanceof ConstantCallSite, cs.getClass().getSimpleName());
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(callerRet("w35g-eager-ret", 0, 0));
    Object a0 = new Object();
    Object a1 = new Object();
    Object a2 = new Object();
    Object out = cs.dynamicInvoker().invoke(f, a0, a1, a2);
    check("w35g: eager carrier builds from banks", out instanceof UnboxedRet.RetRRR,
        String.valueOf(out));
    UnboxedRet.RetRRR rr = (UnboxedRet.RetRRR) out;
    check("w35g: eager carrier lane 0", rr.r0 == m0, String.valueOf(rr.r0));
    check("w35g: eager carrier lane 1", rr.r1 == m1, String.valueOf(rr.r1));
    check("w35g: eager carrier lane 2", rr.r2 == m2, String.valueOf(rr.r2));
    // Word-lane shape through the same trampoline family.
    Info targetW = Info.block(new NoWorker(Abi.RETURN), 0, Abi.FUNCTION, "w35g.eagerW", 1, 0,
        0, 0);
    ImportBootstrap.register("u", "W35G", "eager10", targetW);
    MethodType typeW =
        MethodType.methodType(UnboxedRet.RetWW.class, Fiber.class, long.class);
    CallSite csW = ImportBootstrap.bootstrapUnboxed(MethodHandles.lookup(), "u10", typeW, "u",
        "W35G", "eager10", 1);
    check("w35g: eager word shape freezes to ConstantCallSite",
        csW instanceof ConstantCallSite, csW.getClass().getSimpleName());
    Fiber fw = freshFiber();
    if (!fw.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + fw.faultMessage());
    }
    fw.pushInfo(callerRet("w35g-eagerW-ret", 0, 0));
    Object outW = csW.dynamicInvoker().invoke(fw, 41L);
    check("w35g: eager word carrier builds", outW instanceof UnboxedRet.RetWW,
        String.valueOf(outW));
    UnboxedRet.RetWW ww = (UnboxedRet.RetWW) outW;
    check("w35g: eager word lane exact", ww.w0 == 1041L && ww.w1 == 7L,
        "w0=" + ww.w0 + " w1=" + ww.w1);
    // Steady state: the frozen handle serves every call with no relink.
    for (int i = 0; i < 50; i++) {
      Fiber g = freshFiber();
      if (!g.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + g.faultMessage());
      }
      g.pushInfo(callerRet("w35g-eager-steady", 0, 0));
      Object o = cs.dynamicInvoker().invoke(g, a0, a1, a2);
      if (!(o instanceof UnboxedRet.RetRRR r) || r.r0 != m0 || r.r1 != m1 || r.r2 != m2) {
        check("w35g: eager steady call " + i, false, String.valueOf(o));
        return;
      }
    }
    check("w35g: eager 50 steady calls exact", true, null);
    check("w35g: eager site stays frozen", cs.getTarget() != null, "null target");
  }

  /**
   * A target registering after the caller links freezes the mutable site on
   * the first post-registration call (mirrors the scalar lazy contract).
   */
  private static void importLazyFreeze() throws Throwable {
    ImportBootstrap.resetForTests();
    Object m0 = new Object();
    MethodType type = MethodType.methodType(UnboxedRet.RetRR.class, Fiber.class, Object.class);
    CallSite cs = ImportBootstrap.bootstrapUnboxed(
        MethodHandles.lookup(), "u01", type, "u", "W35G", "lazy01", 1);
    check("w35g: lazy pre-registration site is mutable", cs instanceof MutableCallSite,
        cs.getClass().getSimpleName());
    Fiber f0 = freshFiber();
    if (!f0.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f0.faultMessage());
    }
    f0.pushInfo(callerRet("w35g-lazy-ret", 0, 0));
    boolean refused = false;
    try {
      cs.dynamicInvoker().invoke(f0, new Object());
    } catch (IllegalStateException expected) {
      refused = true;
    }
    check("w35g: lazy pre-registration call refuses", refused, "no refusal");
    Object before = cs.getTarget();
    Info target = Info.block(new NoWorker(Abi.RETURN, m0, m0), 0, Abi.FUNCTION, "w35g.lazy",
        0, 1, 0, 0);
    ImportBootstrap.register("u", "W35G", "lazy01", target);
    Fiber f1 = freshFiber();
    if (!f1.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f1.faultMessage());
    }
    f1.pushInfo(callerRet("w35g-lazy-ret", 0, 0));
    Object out = cs.dynamicInvoker().invoke(f1, new Object());
    check("w35g: lazy post-registration call succeeds", out instanceof UnboxedRet.RetRR,
        String.valueOf(out));
    check("w35g: lazy site froze on first post-registration call", cs.getTarget() != before,
        "target unchanged");
    Object frozen = cs.getTarget();
    Fiber f2 = freshFiber();
    if (!f2.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f2.faultMessage());
    }
    f2.pushInfo(callerRet("w35g-lazy-ret", 0, 0));
    Object out2 = cs.dynamicInvoker().invoke(f2, new Object());
    check("w35g: lazy frozen call stays exact", out2 instanceof UnboxedRet.RetRR,
        String.valueOf(out2));
    check("w35g: lazy frozen target stable", cs.getTarget() == frozen, "target churned");
  }

  /**
   * A target exposing a matching {@code $unboxed} worker still binds it
   * directly (the worker wins over the eager trampoline).
   */
  private static void importDirectWorkerHit() throws Throwable {
    ImportBootstrap.resetForTests();
    Object m0 = new Object();
    Object m1 = new Object();
    UnboxedProbe.calls = 0;
    Info target = Info.block(new UnboxedProbe(m0, m1), 0, Abi.FUNCTION, "w35g.direct", 0, 1,
        0, 0);
    ImportBootstrap.register("u", "W35G", "direct01", target);
    MethodType type = MethodType.methodType(UnboxedRet.RetRR.class, Fiber.class, Object.class);
    CallSite cs = ImportBootstrap.bootstrapUnboxed(
        MethodHandles.lookup(), "u01", type, "u", "W35G", "direct01", 1);
    check("w35g: direct worker freezes to ConstantCallSite", cs instanceof ConstantCallSite,
        cs.getClass().getSimpleName());
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(callerRet("w35g-direct-ret", 0, 0));
    Object out = cs.dynamicInvoker().invoke(f, new Object());
    check("w35g: direct worker result exact",
        out instanceof UnboxedRet.RetRR r && r.r0 == m0 && r.r1 == m1, String.valueOf(out));
    check("w35g: direct worker ran once", UnboxedProbe.calls == 1, "calls=" + UnboxedProbe.calls);
  }

  /**
   * Non-{@code RETURN} statuses and displaced frames bounce through the
   * exact {@code unboxedStatus} encoding on the frozen trampoline path.
   */
  private static void importBounceStatus() throws Throwable {
    ImportBootstrap.resetForTests();
    // CONTINUE status with an undisturbed stack encodes st + 1 and yields null.
    Info contTarget = Info.block(new NoWorker(Abi.CONTINUE), 0, Abi.FUNCTION, "w35g.bounceC",
        0, 3, 0, 0);
    ImportBootstrap.register("u", "W35G", "bounce03", contTarget);
    MethodType type = MethodType.methodType(UnboxedRet.RetRRR.class, Fiber.class, Object.class,
        Object.class, Object.class);
    CallSite cs = ImportBootstrap.bootstrapUnboxed(
        MethodHandles.lookup(), "u03", type, "u", "W35G", "bounce03", 3);
    check("w35g: bounce site frozen", cs instanceof ConstantCallSite,
        cs.getClass().getSimpleName());
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(callerRet("w35g-bounce-ret", 0, 0));
    f.unboxedStatus = 0;
    Object out = cs.dynamicInvoker().invoke(f, new Object(), new Object(), new Object());
    check("w35g: CONTINUE bounces null", out == null, String.valueOf(out));
    check("w35g: CONTINUE encodes st + 1", f.unboxedStatus == Abi.CONTINUE + 1,
        "status=" + f.unboxedStatus);
    // A displaced frame with RETURN status bounces the same way (the caller
    // must pop its own pushed frame and retry, exactly like the legacy path).
    Info frameTarget = Info.block(new Code() {
      @Override
      public int runDirectR1(int label, Fiber f, Object r0) {
        f.pushR(new Object());
        f.pushInfo(callerRet("w35g-bounce-inner", 0, 0));
        return Abi.RETURN;
      }

      @Override
      public int run(int label, Fiber ff) {
        return Abi.RETURN;
      }

      @Override
      public Info info(int label) {
        throw new UnsupportedOperationException("probe");
      }
    }, 0, Abi.FUNCTION, "w35g.bounceF", 0, 1, 0, 0);
    ImportBootstrap.register("u", "W35G", "bounce01", frameTarget);
    MethodType type1 = MethodType.methodType(UnboxedRet.RetRR.class, Fiber.class, Object.class);
    CallSite cs1 = ImportBootstrap.bootstrapUnboxed(
        MethodHandles.lookup(), "u01", type1, "u", "W35G", "bounce01", 1);
    Fiber f2 = freshFiber();
    if (!f2.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f2.faultMessage());
    }
    f2.pushInfo(callerRet("w35g-bounce-ret", 0, 0));
    int depthBefore = f2.stackDepthRefs();
    f2.unboxedStatus = 0;
    Object out2 = cs1.dynamicInvoker().invoke(f2, new Object());
    check("w35g: displaced RETURN bounces null", out2 == null, String.valueOf(out2));
    check("w35g: displaced RETURN encodes st + 1", f2.unboxedStatus == Abi.RETURN + 1,
        "status=" + f2.unboxedStatus);
    check("w35g: displaced frame stays for the caller",
        f2.stackDepthRefs() == depthBefore + 2, "refs=" + f2.stackDepthRefs());
  }

  /**
   * Every refusal check keeps its pre-35G verdict: the eager freeze only
   * fires for registered {@code FUNCTION} targets with matching lanes.
   */
  private static void importRefusals() throws Throwable {
    ImportBootstrap.resetForTests();
    MethodType type03 = MethodType.methodType(UnboxedRet.RetRRR.class, Fiber.class, Object.class,
        Object.class, Object.class);
    // Non-FUNCTION targets refuse at call time, like the scalar path.
    Info thunkTarget = Info.thunk(new W35GProbe(), 0, "w35g.thunk");
    ImportBootstrap.register("u", "W35G", "thunk03", thunkTarget);
    CallSite thunkSite = ImportBootstrap.bootstrapUnboxed(
        MethodHandles.lookup(), "u03", type03, "u", "W35G", "thunk03", 3);
    check("w35g: non-FUNCTION links mutable", thunkSite instanceof MutableCallSite,
        thunkSite.getClass().getSimpleName());
    boolean thunkRefused = false;
    try {
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(callerRet("w35g-ref-ret", 0, 0));
      thunkSite.dynamicInvoker().invoke(f, new Object(), new Object(), new Object());
    } catch (LinkageError expected) {
      thunkRefused = true;
    }
    check("w35g: non-FUNCTION refuses LinkageError", thunkRefused, "no refusal");
    // The scalar path refuses the same coordinates at link time, so the
    // unboxed call-time refusal is the strictly weaker (lazier) verdict.
    boolean scalarRefused = false;
    try {
      ImportBootstrap.bootstrap(MethodHandles.lookup(), "runDirect",
          MethodType.methodType(int.class, Fiber.class, Object.class, Object.class, Object.class),
          "u", "W35G", "thunk03", 3);
    } catch (LinkageError expected) {
      scalarRefused = true;
    }
    check("w35g: scalar parity refuses non-FUNCTION", scalarRefused, "no scalar refusal");
    // Lane mismatch: registered 1-word target against a 0-word/3-ref site.
    Info laneTarget = Info.block(new NoWorker(Abi.RETURN), 0, Abi.FUNCTION, "w35g.lane", 1, 0,
        0, 0);
    ImportBootstrap.register("u", "W35G", "lane03", laneTarget);
    CallSite laneSite = ImportBootstrap.bootstrapUnboxed(
        MethodHandles.lookup(), "u03", type03, "u", "W35G", "lane03", 3);
    check("w35g: lane mismatch links mutable", laneSite instanceof MutableCallSite,
        laneSite.getClass().getSimpleName());
    boolean laneRefused = false;
    try {
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(callerRet("w35g-ref-ret", 0, 0));
      laneSite.dynamicInvoker().invoke(f, new Object(), new Object(), new Object());
    } catch (LinkageError expected) {
      laneRefused = true;
    }
    check("w35g: lane mismatch refuses LinkageError", laneRefused, "no refusal");
    // Arity mismatch refuses at link time.
    boolean arityRefused = false;
    try {
      ImportBootstrap.bootstrapUnboxed(
          MethodHandles.lookup(), "u03", type03, "u", "W35G", "eager03", 2);
    } catch (LinkageError expected) {
      arityRefused = true;
    }
    check("w35g: arity mismatch refuses at link", arityRefused, "no refusal");
    // The base UnboxedRet class never appears on a site.
    boolean baseRefused = false;
    try {
      ImportBootstrap.bootstrapUnboxed(MethodHandles.lookup(), "u03",
          MethodType.methodType(UnboxedRet.class, Fiber.class, Object.class, Object.class,
              Object.class),
          "u", "W35G", "eager03", 3);
    } catch (IllegalArgumentException expected) {
      baseRefused = true;
    }
    check("w35g: base carrier refuses at link", baseRefused, "no refusal");
    // Malformed coordinates refuse at link time.
    boolean malformedRefused = false;
    try {
      ImportBootstrap.bootstrapUnboxed(
          MethodHandles.lookup(), "u03", type03, "", "W35G", "eager03", 3);
    } catch (IllegalArgumentException expected) {
      malformedRefused = true;
    }
    check("w35g: malformed unit refuses at link", malformedRefused, "no refusal");
  }

  // ------------------------------------------------------- Fix 2: zero thrash

  /**
   * Post-link {@code setTarget} transitions settle during warmup and stay
   * flat across the steady-state window (mono, poly, megamorphic, thunk).
   */
  private static void applyZeroThrash() throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    // Monomorphic saturation: one warmup retarget, then a flat window.
    ApplyBootstrap.resetRetargetsForTests();
    CallSite mono = ApplyBootstrap.bootstrapRR(lookup, "applyRR",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class, Object.class));
    var monoInv = mono.dynamicInvoker();
    Pap monoPap = Pap.ofFunction(fun("w35g-mono", 0, 2, 2));
    Object ma = new Object();
    Object mb = new Object();
    Fiber fm = freshFiber();
    int bad = 0;
    for (int i = 0; i < 20_000; i++) {
      int st = (int) monoInv.invoke(fm, (Object) monoPap, ma, mb);
      if (st != Abi.CONTINUE || fm.next != monoPap.fun || fm.r[0] != ma || fm.r[1] != mb) {
        bad++;
      }
    }
    check("w35g: mono warmup identical", bad == 0, "bad=" + bad);
    long monoBase = ApplyBootstrap.retargetCountForTests();
    check("w35g: mono warmup linked", monoBase >= 1, "retargets=" + monoBase);
    Object monoTarget = mono.getTarget();
    for (int i = 0; i < 20_000; i++) {
      int st = (int) monoInv.invoke(fm, (Object) monoPap, ma, mb);
      if (st != Abi.CONTINUE) {
        bad++;
      }
    }
    check("w35g: mono steady identical", bad == 0, "bad=" + bad);
    check("w35g: mono zero steady retargets",
        ApplyBootstrap.retargetCountForTests() == monoBase,
        "delta=" + (ApplyBootstrap.retargetCountForTests() - monoBase));
    check("w35g: mono target stable", mono.getTarget() == monoTarget, "target churned");
    // Bimorphic: two shapes link during warmup, then the window is flat.
    ApplyBootstrap.resetRetargetsForTests();
    CallSite poly = ApplyBootstrap.bootstrapRef(lookup, "applyRef",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
    var polyInv = poly.dynamicInvoker();
    Pap p0 = Pap.ofFunction(fun("w35g-poly0", 0, 1, 1));
    Pap p1 = Pap.ofFunction(fun("w35g-poly1", 0, 1, 1));
    Fiber fp = freshFiber();
    for (int i = 0; i < 10_000; i++) {
      Pap p = (i & 1) == 0 ? p0 : p1;
      Object arg = new Object();
      int st = (int) polyInv.invoke(fp, (Object) p, arg);
      if (st != Abi.CONTINUE || fp.next != p.fun || fp.r[0] != arg) {
        bad++;
      }
    }
    check("w35g: poly warmup identical", bad == 0, "bad=" + bad);
    long polyBase = ApplyBootstrap.retargetCountForTests();
    check("w35g: poly warmup linked twice", polyBase >= 2, "retargets=" + polyBase);
    for (int i = 0; i < 10_000; i++) {
      Pap p = (i & 1) == 0 ? p0 : p1;
      int st = (int) polyInv.invoke(fp, (Object) p, new Object());
      if (st != Abi.CONTINUE) {
        bad++;
      }
    }
    check("w35g: poly steady identical", bad == 0, "bad=" + bad);
    check("w35g: poly zero steady retargets",
        ApplyBootstrap.retargetCountForTests() == polyBase,
        "delta=" + (ApplyBootstrap.retargetCountForTests() - polyBase));
    // Megamorphic: the flip happens once in warmup, then the window is flat.
    ApplyBootstrap.resetRetargetsForTests();
    CallSite mega = ApplyBootstrap.bootstrapRef(lookup, "applyRef",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
    var megaInv = mega.dynamicInvoker();
    List<Pap> shapes = new ArrayList<>();
    for (int i = 0; i < 6; i++) {
      shapes.add(Pap.ofFunction(fun("w35g-mega" + i, 0, 1, 1)));
    }
    Fiber fg = freshFiber();
    for (int round = 0; round < 100; round++) {
      for (Pap p : shapes) {
        Object arg = new Object();
        int st = (int) megaInv.invoke(fg, (Object) p, arg);
        if (st != Abi.CONTINUE || fg.next != p.fun || fg.r[0] != arg) {
          bad++;
        }
      }
    }
    check("w35g: mega warmup identical", bad == 0, "bad=" + bad);
    check("w35g: mega flipped", ApplyBootstrap.isMegamorphicForTests(mega), "not megamorphic");
    long megaBase = ApplyBootstrap.retargetCountForTests();
    Object megaTarget = mega.getTarget();
    for (int round = 0; round < 100; round++) {
      for (Pap p : shapes) {
        int st = (int) megaInv.invoke(fg, (Object) p, new Object());
        if (st != Abi.CONTINUE) {
          bad++;
        }
      }
    }
    check("w35g: mega steady identical", bad == 0, "bad=" + bad);
    check("w35g: mega zero steady retargets",
        ApplyBootstrap.retargetCountForTests() == megaBase,
        "delta=" + (ApplyBootstrap.retargetCountForTests() - megaBase));
    check("w35g: mega target stable", mega.getTarget() == megaTarget, "target churned");
    // Evaluated-thunk indirection matches Apply with identical stack effects.
    CallSite th = ApplyBootstrap.bootstrapRef(lookup, "applyRef",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
    var thInv = th.dynamicInvoker();
    Pap settled = Pap.ofFunction(fun("w35g-thunkfn", 0, 1, 1));
    Thunk eval = new Thunk(Info.thunk(new W35GProbe(), 0, "w35g-thunke"));
    eval.publish(settled);
    Object arg = new Object();
    Fiber f1 = freshFiber();
    int picSt = (int) thInv.invoke(f1, (Object) eval, arg);
    Fiber f2 = freshFiber();
    int applySt = Apply.applyRef(f2, eval, arg);
    check("w35g: thunk eval status identical", picSt == applySt,
        "pic=" + picSt + " apply=" + applySt);
    check("w35g: thunk eval stack identical",
        f1.stackDepthRefs() == f2.stackDepthRefs()
            && f1.stackDepthWords() == f2.stackDepthWords(),
        "pic=" + f1.stackDepthRefs() + "/" + f1.stackDepthWords() + " apply="
            + f2.stackDepthRefs() + "/" + f2.stackDepthWords());
  }

  // ------------------------------------------------------- Fix 3: mask inline

  /**
   * {@code MaskFrame.finishInline} keeps every delivery verdict: the poll
   * word still bounces, a queued async {@code throwTo} still bounces after
   * the speculation flips, a bare flip with an empty queue still proceeds,
   * and the skip-top geometry still validates.
   */
  private static void maskFinishInline() throws Throwable {
    RtsSwitchPoints.resetForTests();
    check("w35g: mask no-async speculation holds after reset",
        RtsSwitchPoints.isNoAsyncThrow(), "speculation already flipped");
    // Happy path: restore + inline resume gated by the fast runtime.
    Fiber f = freshFiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new IllegalStateException("push: " + f.faultMessage());
    }
    long fuelBefore = f.fuel;
    boolean resumed = MaskFrame.finishInline(f, 1, null);
    check("w35g: mask happy resumes iff fast", resumed == FAST, "resumed=" + resumed);
    check("w35g: mask happy restores mask", f.mask == Abi.UNMASKED, "mask=" + f.mask);
    check("w35g: mask happy balances refs", f.stackDepthRefs() == 0,
        "refs=" + f.stackDepthRefs());
    // The fuel tick rides the fast gate (short-circuit skips it when the
    // gate is closed), mirroring the production expression exactly.
    check("w35g: mask happy consumes fuel", f.fuel == (FAST ? fuelBefore - 1 : fuelBefore),
        "fuel=" + f.fuel);
    // A live poll word still bounces with zeroed fuel.
    Fiber p = freshFiber();
    p.mask = Abi.MASKED_INTERRUPTIBLE;
    if (!MaskFrame.push(p, Abi.UNMASKED)) {
      throw new IllegalStateException("push: " + p.faultMessage());
    }
    p.pollFlags = 1;
    check("w35g: mask polled declines", !MaskFrame.finishInline(p, 1, null), "resumed");
    check("w35g: mask polled zeroes fuel", p.fuel == 0L, "fuel=" + p.fuel);
    check("w35g: mask polled still restores", p.mask == Abi.UNMASKED, "mask=" + p.mask);
    // A queued async throwTo still bounces once the speculation flips.
    Fiber q = freshFiber();
    q.mask = Abi.MASKED_INTERRUPTIBLE;
    if (!MaskFrame.push(q, Abi.UNMASKED)) {
      throw new IllegalStateException("push: " + q.faultMessage());
    }
    java.lang.reflect.Method enqueue =
        Fiber.class.getDeclaredMethod("enqueueAsync", ghcjvm.rts.AsyncReq.class);
    enqueue.setAccessible(true);
    enqueue.invoke(q,
        new ghcjvm.rts.AsyncReq(0L, new HsException(HsException.USER, new Object()), "w35g",
            null));
    check("w35g: mask enqueue armed the poll word", q.pollFlags != 0,
        "pollFlags=" + q.pollFlags);
    check("w35g: mask enqueue flipped speculation", !RtsSwitchPoints.isNoAsyncThrow(),
        "speculation held");
    q.pollFlags = 0; // Isolate the queue gate from the poll-word leg.
    check("w35g: mask queued async declines", !MaskFrame.finishInline(q, 1, null), "resumed");
    check("w35g: mask queued async zeroes fuel", q.fuel == 0L, "fuel=" + q.fuel);
    // A bare flip with an empty queue still proceeds (no false positive).
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateNoAsyncThrow();
    check("w35g: mask flip lands", !RtsSwitchPoints.isNoAsyncThrow(), "speculation held");
    Fiber n = freshFiber();
    n.mask = Abi.MASKED_INTERRUPTIBLE;
    if (!MaskFrame.push(n, Abi.UNMASKED)) {
      throw new IllegalStateException("push: " + n.faultMessage());
    }
    check("w35g: mask bare flip proceeds", MaskFrame.finishInline(n, 1, null) == FAST,
        "declined");
    check("w35g: mask bare flip restores", n.mask == Abi.UNMASKED, "mask=" + n.mask);
    // Skip-top geometry: exact top proceeds, anything else declines.
    RtsSwitchPoints.resetForTests();
    Info cont = callerRet("w35g-skip-cont", 0, 0);
    Info other = callerRet("w35g-skip-other", 0, 0);
    Fiber s = freshFiber();
    s.mask = Abi.MASKED_INTERRUPTIBLE;
    s.pushInfo(cont);
    check("w35g: mask skip-top exact proceeds",
        MaskFrame.finishInline(s, -1, cont) == FAST, "declined");
    Fiber s2 = freshFiber();
    s2.mask = Abi.MASKED_INTERRUPTIBLE;
    s2.pushInfo(cont);
    check("w35g: mask skip-top foreign declines",
        !MaskFrame.finishInline(s2, -1, other), "resumed");
    Fiber s3 = freshFiber();
    s3.mask = Abi.MASKED_INTERRUPTIBLE;
    s3.pushInfo(cont);
    check("w35g: mask skip-top depth declines",
        !MaskFrame.finishInline(s3, -2, cont), "resumed");
  }

  // ------------------------------------------------------- Fix 4: unwind fast case

  /** Entry probe returning a fixed status with a fixed register result. */
  static final class RetCode extends Code {
    final Info entry;
    final int status;
    final Object value;

    RetCode(String name, int status, Object value) {
      this.entry = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
      this.status = status;
      this.value = value;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return status;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /**
   * Thunk-update unwind: the bare return path stays exact, a run of update
   * frames collapses with publication and result restore, a foreign updatee
   * faults fail-closed, and the checking slow path stays exact.
   */
  private static void dispatcherThunkUnwind() {
    // Bare return: no update frame on top, immediate return through Stop.
    Fiber a = freshFiber();
    if (!a.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + a.faultMessage());
    }
    Object va = new Object();
    RetCode ra = new RetCode("w35g-ret-a", Abi.RETURN, va);
    a.pushInfo(Stop.frame(0, 0));
    a.next = ra.entry;
    int sta = Dispatcher.run(a);
    check("w35g: unwind bare return completes", sta == Abi.DONE,
        "status=" + sta + " fault=" + a.faultMessage());
    // Two update frames collapse: both thunks publish the result.
    Fiber b = freshFiber();
    if (!b.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + b.faultMessage());
    }
    Pap result = Pap.ofFunction(fun("w35g-unwind-res", 0, 1, 1));
    RetCode rb = new RetCode("w35g-ret-b", Abi.RETURN, result);
    Thunk t1 = new Thunk(Info.thunk(new W35GProbe(), 0, "w35g-u1"));
    Thunk t2 = new Thunk(Info.thunk(new W35GProbe(), 0, "w35g-u2"));
    b.pushInfo(Stop.frame(0, 0));
    b.pushR(t1);
    b.pushInfo(ghcjvm.rts.ThunkUpdate.frame());
    b.pushR(t2);
    b.pushInfo(ghcjvm.rts.ThunkUpdate.frame());
    b.next = rb.entry;
    int stb = Dispatcher.run(b);
    check("w35g: unwind collapse completes", stb == Abi.DONE,
        "status=" + stb + " fault=" + b.faultMessage());
    check("w35g: unwind publishes first updatee", t1.unwrapWhnfOrNull() == result,
        String.valueOf(t1.unwrapWhnfOrNull()));
    check("w35g: unwind publishes second updatee", t2.unwrapWhnfOrNull() == result,
        String.valueOf(t2.unwrapWhnfOrNull()));
    check("w35g: unwind restores result", b.r[0] == result, String.valueOf(b.r[0]));
    // A foreign updatee faults fail-closed.
    Fiber d = freshFiber();
    if (!d.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + d.faultMessage());
    }
    RetCode rd = new RetCode("w35g-ret-d", Abi.RETURN, new Object());
    d.pushInfo(Stop.frame(0, 0));
    d.pushR(new Object());
    d.pushInfo(ghcjvm.rts.ThunkUpdate.frame());
    d.next = rd.entry;
    int std = Dispatcher.run(d);
    check("w35g: unwind foreign updatee faults", std == Abi.FAULT,
        "status=" + std + " fault=" + d.faultMessage());
    // Checking slow path: exact without the collapsed loop.
    Fiber e = new Fiber(FUEL, LIMIT, true);
    if (!e.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + e.faultMessage());
    }
    Pap resulte = Pap.ofFunction(fun("w35g-unwind-rese", 0, 1, 1));
    RetCode re = new RetCode("w35g-ret-e", Abi.RETURN, resulte);
    Thunk te = new Thunk(Info.thunk(new W35GProbe(), 0, "w35g-ue"));
    // The checking validator allows exactly the declared result lanes, so
    // the Stop frame carries the one live reference.
    e.pushInfo(Stop.frame(0, 1));
    e.pushR(te);
    e.pushInfo(ghcjvm.rts.ThunkUpdate.frame());
    e.next = re.entry;
    int ste = Dispatcher.run(e);
    check("w35g: unwind checking completes", ste == Abi.DONE,
        "status=" + ste + " fault=" + e.faultMessage());
    check("w35g: unwind checking publishes", te.unwrapWhnfOrNull() == resulte,
        String.valueOf(te.unwrapWhnfOrNull()));
  }
}
