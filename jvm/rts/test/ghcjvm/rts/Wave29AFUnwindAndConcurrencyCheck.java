// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;

/**
 * Wave 29AF warm-exception-unwind + concurrency fast-path checks: the two
 * allocation/instruction cuts that keep every frame geometry, guard shape, and
 * delivery verdict untouched.
 *
 * <ul>
 *   <li>Queued-async probes behind the no-async-throw switchpoint
 *       ({@code MVar.fastSyncGate}, {@code CatchFrame.popCompiledInline} /
 *       {@code tryUnwindSyncRaiseInline}, {@code KillThreadOps.canResumeInline},
 *       {@code Fiber.tryDirectUnknownReturn} / {@code tryConsumeVoidReturn}):
 *       while no {@code throwTo} was ever queued the fiber's pending queue is
 *       provably empty (created only in {@code Fiber.enqueueAsync}, which
 *       retires the speculation first), so skipping the virtual
 *       {@code isEmpty} call is verdict-identical. Delivery-armed fibers
 *       still miss exactly as before.</li>
 *   <li>Shared STM-retry carrier ({@code HsException.STM_RETRY_SHARED} raised
 *       by {@code Stm.retry}): one immutable instance per retry instead of one
 *       allocation. It propagates past {@code catch#} on the tag only, and no
 *       {@code AsyncReq} ever carries it, so the {@code raised !=
 *       req.exception} identity checks keep their verdicts.</li>
 * </ul>
 *
 * <p>Pure in-process RTS check, mode-agnostic. Reads no system properties, so
 * it adds no flag-sprawl registry entries.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29AFUnwindAndConcurrencyCheck}.
 */
public final class Wave29AFUnwindAndConcurrencyCheck {
  private Wave29AFUnwindAndConcurrencyCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static Fiber mounted(Scheduler s, Capability cap) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    f.scheduler = s;
    f.capId = 0;
    f.mountedCap = cap;
    return f;
  }

  /** Direct-unwind pop-catch return point (never overrides unwind). */
  private static final class PopCode extends Code {
    static final PopCode CODE = new PopCode();
    static final Info POP = Info.block(CODE, 0, Abi.RETURN_POINT, "<af-pop>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return POP;
    }
  }

  // -------------------------------------------------------- bytecode budget

  private static int codeSize(Class<?> c, String method) throws Exception {
    String res = c.getSimpleName() + ".class";
    try (var raw = c.getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      byte[] bytes = raw.readAllBytes();
      ClassModel cm = ClassFile.of().parse(bytes);
      for (MethodModel mm : cm.methods()) {
        if (!mm.methodName().stringValue().equals(method)) {
          continue;
        }
        var code = mm.code();
        if (code.isEmpty()) {
          return -1;
        }
        CodeModel cmodel = code.get();
        int sum = 0;
        for (CodeElement e : cmodel) {
          if (e instanceof Instruction i) {
            sum += i.sizeInBytes();
          }
        }
        return sum;
      }
    }
    return -1;
  }

  private static void budgets() throws Exception {
    // Changed hot entries stay well under HotSpot C2 FreqInlineSize (325B).
    int gate = codeSize(MVar.class, "fastSyncGate");
    check("af-budget-gate", gate >= 0 && gate <= 325, "fastSyncGate=" + gate);
    int resume = codeSize(KillThreadOps.class, "canResumeInline");
    check("af-budget-resume", resume >= 0 && resume <= 325, "canResumeInline=" + resume);
    int retry = codeSize(Stm.class, "retry");
    check("af-budget-retry", retry >= 0 && retry <= 325, "retry=" + retry);
    System.out.println(
        "af-bytecode fastSyncGate=" + gate + " canResumeInline=" + resume + " retry=" + retry);
  }

  // --------------------------------------- MVar steady-state stays zero-alloc

  /**
   * Behavioral fast-runtime probe (no system-property reads): a FULL cell
   * delivers its payload through the fast probe only when the gate grants.
   */
  private static boolean fastProbesGrant() {
    MVar probe = new MVar();
    Fiber f = fiber();
    f.r[1] = new Object();
    if (probe.put(f) != Abi.CONTINUE) {
      return false;
    }
    return probe.tryTakeSyncFast(f) != MVar.FAST_MISS;
  }

  private static void mvarSteadyState() {
    RtsSwitchPoints.resetForTests();
    try {
      boolean fast = fastProbesGrant();
      Scheduler s = new Scheduler(1);
      Capability cap = s.caps.get(0);
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber f1 = mounted(s, cap);
      Fiber f2 = mounted(s, cap);
      Object seed = new Object();
      f1.r[1] = seed;
      check("af-mvar-prime", a.put(f1) == Abi.CONTINUE, String.valueOf(f1.state));
      long allocsBefore = MVar.waiterAllocations();
      Object v = seed;
      boolean exact = true;
      for (int i = 0; i < 2000 && exact; i++) {
        if (fast) {
          Object t1 = a.tryTakeSyncFast(f1);
          boolean p1 = t1 == v && b.tryPutSyncFast(f1, t1);
          Object t2 = p1 ? b.tryTakeSyncFast(f2) : null;
          boolean p2 = t2 == v && a.tryPutSyncFast(f2, t2);
          exact = p1 && p2;
        } else {
          f1.r[1] = null;
          int s1 = a.take(f1);
          Object t1 = f1.r[0];
          f1.r[1] = t1;
          int p1 = (s1 == Abi.CONTINUE && t1 == v) ? b.put(f1) : -1;
          f2.r[1] = null;
          int s2 = (p1 == Abi.CONTINUE) ? b.take(f2) : -1;
          Object t2 = f2.r[0];
          f2.r[1] = t2;
          int p2 = (s2 == Abi.CONTINUE && t2 == v) ? a.put(f2) : -1;
          exact = p2 == Abi.CONTINUE;
        }
      }
      check("af-mvar-ping-exact", exact);
      check("af-mvar-no-waiter-alloc", MVar.waiterAllocations() == allocsBefore,
          "before=" + allocsBefore + " after=" + MVar.waiterAllocations());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // --------------------------------- switchpoint-gated probes stay verdicts

  private static void gateVerdicts() {
    RtsSwitchPoints.resetForTests();
    boolean fast = fastProbesGrant();
    Fiber cleanTake = fiber();
    Fiber cleanPut = fiber();
    Fiber cleanDirect = fiber();
    Fiber cleanConsume = fiber();
    Fiber cleanResume = fiber();
    try {
      // Speculation ON: mode-independent misses always miss.
      MVar empty = new MVar();
      check("af-gate-take-miss", empty.tryTakeSyncFast(cleanTake) == MVar.FAST_MISS);
      MVar occupied = new MVar();
      cleanPut.r[1] = new Object();
      check("af-gate-put-prime", occupied.put(cleanPut) == Abi.CONTINUE);
      check("af-gate-put-miss-full", !occupied.tryPutSyncFast(cleanPut, new Object()));

      // Speculation ON: hits grant exactly when the fast runtime is on;
      // otherwise the same probes miss without touching the cell.
      MVar full = new MVar();
      cleanTake.r[1] = new Object();
      check("af-gate-prime", full.put(cleanTake) == Abi.CONTINUE);
      Object takeResult = full.tryTakeSyncFast(cleanTake);
      if (fast) {
        // The fast probe returns the payload directly and never stages
        // through f.r (INV-HEAP-002): only the return value is significant.
        check("af-gate-take-hit",
            takeResult != MVar.FAST_MISS && takeResult != null,
            String.valueOf(takeResult));
        MVar target = new MVar();
        check("af-gate-put-hit", target.tryPutSyncFast(cleanPut, new Object()));
      } else {
        check("af-gate-take-flagless-miss", takeResult == MVar.FAST_MISS);
        MVar target = new MVar();
        check("af-gate-put-flagless-miss",
            !target.tryPutSyncFast(cleanPut, new Object()));
      }

      // Direct-return grant has no fast-runtime leg: deterministic in
      // both modes.
      Info pop = PopCode.POP;
      cleanDirect.pushInfo(pop);
      int directDepth = cleanDirect.stackDepthRefs();
      check("af-gate-direct",
          cleanDirect.tryDirectUnknownReturn(directDepth, Abi.RETURN, pop));
      cleanDirect.popR();

      // Void-consume and kill-resume grants have a fast-runtime leg.
      cleanConsume.pushInfo(ApplyFrame.voidFrame());
      int consumeDepth = cleanConsume.stackDepthRefs();
      if (fast) {
        check("af-gate-consume", cleanConsume.tryConsumeVoidReturn(consumeDepth));
        check("af-gate-resume-clean", KillThreadOps.canResumeInline(cleanResume));
      } else {
        check("af-gate-consume-flagless-miss",
            !cleanConsume.tryConsumeVoidReturn(consumeDepth));
        check("af-gate-resume-flagless-miss",
            !KillThreadOps.canResumeInline(cleanResume));
      }

      // Arm async delivery on every fiber: retires the speculation globally.
      HsException reqEx = new HsException(HsException.USER, new Object());
      AsyncReq req;
      cleanTake.enqueueAsync(req = new AsyncReq(0L, reqEx, "w29af-test", cleanTake));
      cleanPut.enqueueAsync(new AsyncReq(1L, reqEx, "w29af-test", cleanPut));
      cleanDirect.enqueueAsync(new AsyncReq(2L, reqEx, "w29af-test", cleanDirect));
      cleanConsume.enqueueAsync(new AsyncReq(3L, reqEx, "w29af-test", cleanConsume));
      cleanResume.enqueueAsync(new AsyncReq(4L, reqEx, "w29af-test", cleanResume));
      check("af-gate-specl-off", !RtsSwitchPoints.isNoAsyncThrow());

      // Speculation OFF: armed fibers miss in both modes; clean fibers keep
      // the exact ON verdicts. A fresh cell: the ON take may not have
      // emptied `full` in flagless mode (the probe missed there too).
      MVar full2 = new MVar();
      cleanTake.r[1] = new Object();
      check("af-gate-take-armed-prime", full2.put(cleanTake) == Abi.CONTINUE);
      check("af-gate-take-armed-miss",
          full2.tryTakeSyncFast(cleanTake) == MVar.FAST_MISS,
          String.valueOf(cleanTake.r[0]));
      MVar target2 = new MVar();
      cleanPut.r[1] = new Object();
      check("af-gate-put-armed-prime", target2.put(cleanPut) == Abi.CONTINUE);
      check("af-gate-put-armed-miss",
          !target2.tryPutSyncFast(cleanPut, new Object()));
      cleanDirect.pushInfo(pop);
      int directDepth2 = cleanDirect.stackDepthRefs();
      check("af-gate-direct-armed-miss",
          !cleanDirect.tryDirectUnknownReturn(directDepth2, Abi.RETURN, pop));
      cleanConsume.pushInfo(ApplyFrame.voidFrame());
      int consumeDepth2 = cleanConsume.stackDepthRefs();
      check("af-gate-consume-armed-miss",
          !cleanConsume.tryConsumeVoidReturn(consumeDepth2));
      check("af-gate-resume-armed-miss", !KillThreadOps.canResumeInline(cleanResume));

      Fiber postClean = fiber();
      MVar postFull = new MVar();
      postClean.r[1] = new Object();
      postFull.put(postClean);
      Object postResult = postFull.tryTakeSyncFast(postClean);
      if (fast) {
        check("af-gate-take-postclean-hit",
            postResult != MVar.FAST_MISS && postResult != null,
            String.valueOf(postResult));
      } else {
        check("af-gate-take-postclean-miss", postResult == MVar.FAST_MISS);
      }

      // Drain every queue so the trailing reset restores a pristine word.
      cleanTake.pollAsync();
      cleanPut.pollAsync();
      cleanDirect.pollAsync();
      cleanConsume.pollAsync();
      cleanResume.pollAsync();
      check("af-gate-req", req != null);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ---------------------------------------- catch inline paths still inline

  /**
   * Normal-return pop contract under {@code fast}: inline pop on a clean
   * fiber, dispatcher bounce (untouched stack) otherwise. Runs once with the
   * speculation on and once after it retires; both runs take the same
   * verdict on clean fibers.
   */
  private static void catchPopOnce(String tag, boolean fast) {
    Object handler = new Object();
    Fiber f = fiber();
    check("af-catch-push-" + tag,
        CatchFrame.pushCompiledWithPop(f, CatchFrame.standardTrampoline(), handler, f.mask,
            PopCode.POP));
    int depth = f.stackDepthRefs();
    boolean inlined = CatchFrame.popCompiledInline(f, PopCode.POP, depth);
    if (fast) {
      check("af-catch-pop-" + tag, inlined);
    } else {
      // Flagless pop still drops the fused frames inline, then bounces
      // (returns false) so the dispatcher resumes below the catch.
      check("af-catch-pop-bounce-" + tag, !inlined);
    }
  }

  /**
   * Synchronous-raise contract under {@code fast}: inline handler install
   * (exception in {@code r[0]}, raise cleared) on a clean fiber, dispatcher
   * bounce (untouched stack, raise still armed) otherwise.
   */
  private static void catchRaiseOnce(String tag, boolean fast) {
    Object payload = new Object();
    Fiber g = fiber();
    check("af-catch-push2-" + tag,
        CatchFrame.pushCompiledWithPop(g, CatchFrame.standardTrampoline(), payload, g.mask,
            PopCode.POP));
    int depth = g.stackDepthRefs();
    int maskBefore = g.mask;
    g.raiseUser(payload);
    int signed = CatchFrame.tryUnwindSyncRaiseInline(g, PopCode.POP, depth);
    if (fast) {
      check("af-catch-raise-inline-" + tag, signed != Integer.MIN_VALUE,
          "signed=" + signed);
      check("af-catch-raise-arg-" + tag, g.r[0] == payload, String.valueOf(g.r[0]));
      check("af-catch-raise-cleared-" + tag, g.raised == null, String.valueOf(g.raised));
    } else {
      // Flagless bounce: raise()'s range pre-pass already dropped the
      // default pop-catch frame above the handler, then the inline attempt
      // declines with the raise still armed, the mask untouched, and the
      // compiled catch on top for the dispatcher's frame-by-frame unwind.
      check("af-catch-raise-bounce-" + tag,
          signed == Integer.MIN_VALUE && g.raised != null && g.mask == maskBefore
              && g.topInfo() == CatchFrame.compiledFrame(),
          "signed=" + signed + " raised=" + g.raised + " depth=" + g.stackDepthRefs()
              + " expected=" + depth + " mask=" + g.mask + " maskBefore=" + maskBefore);
    }
  }

  private static void catchInline() {
    RtsSwitchPoints.resetForTests();
    try {
      boolean fast = fastProbesGrant();
      // Speculation ON.
      catchPopOnce("on", fast);
      catchRaiseOnce("on", fast);
      // Retire the speculation, then prove clean fibers keep the verdicts.
      Fiber armed = fiber();
      armed.enqueueAsync(new AsyncReq(0L, new HsException(HsException.USER, new Object()),
          "w29af-test", armed));
      check("af-catch-specl-off", !RtsSwitchPoints.isNoAsyncThrow());
      catchPopOnce("off", fast);
      catchRaiseOnce("off", fast);
      armed.pollAsync();
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------ STM retry shares one carrier

  private static void retryShared() {
    check("af-retry-tag", HsException.STM_RETRY_SHARED.tag() == HsException.STM_RETRY,
        String.valueOf(HsException.STM_RETRY_SHARED.tag()));
    check("af-retry-payload-null", HsException.STM_RETRY_SHARED.payload() == null);
    Fiber f = fiber();
    check("af-retry-push", AtomicallyFrame.push(f, new Object()));
    int st = Stm.retry(f);
    check("af-retry-raise", st == Abi.RAISE, "st=" + st);
    check("af-retry-shared", f.raised == HsException.STM_RETRY_SHARED,
        String.valueOf(f.raised));
    // A second retry reuses the identical carrier: zero allocation per retry.
    int st2 = Stm.retry(f);
    check("af-retry-raise2", st2 == Abi.RAISE, "st=" + st2);
    check("af-retry-shared2", f.raised == HsException.STM_RETRY_SHARED,
        String.valueOf(f.raised));
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    System.out.println("w29af-mode");
    budgets();
    mvarSteadyState();
    gateVerdicts();
    catchInline();
    retryShared();
    System.out.println(
        "wave29af-unwind-and-concurrency " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
