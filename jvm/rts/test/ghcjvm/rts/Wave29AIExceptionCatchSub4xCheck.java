// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;

/**
 * Wave 29AI sub-4x exception-catch-unwind regression check.
 *
 * <ul>
 *   <li>Nested synchronous {@code catch#} (compiled geometry) with normal
 *       returns, thrown returns, rethrows inside the handler, and interleaved
 *       normal/thrown iterations: the pooled USER-wrapper cell and the
 *       inline fast paths must leave nested frames exact.</li>
 *   <li>Masking-state preservation ({@code unmasked}, {@code
 *       maskedInterruptible}, {@code maskedUninterruptible}) across both
 *       normal exit and {@code raise#} unwind.</li>
 *   <li>{@code ThunkUpdate} blackhole settlement: synchronous {@code raise#}
 *       poisons the thunk (re-raise, never re-run) while {@code
 *       STACK_OVERFLOW}/{@code SPACE_LEAK} revert it, and asynchronous {@code
 *       AsyncUnwind} packages the suspension (never a sync poison) — the
 *       exact pre-existing sync-vs-async semantics.</li>
 *   <li>C2 inline budgets for the hot unwind entries.</li>
 * </ul>
 *
 * <p>Pure in-process RTS check, mode-agnostic (fast and flagless verdicts are
 * asserted explicitly). Reads no system properties, so it adds no flag-sprawl
 * registry entries.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29AIExceptionCatchSub4xCheck}.
 */
public final class Wave29AIExceptionCatchSub4xCheck {
  private Wave29AIExceptionCatchSub4xCheck() {}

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
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
  }

  /** Direct-unwind pop-catch return point (never overrides unwind). */
  private static final class Pop extends Code {
    final Info self;

    Pop(String name) {
      self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Direct-geometry handler: records the delivered value and entry mask. */
  private static final class RecordingHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "ai-handler", 0, 0, 0, 0);
    Object got;
    int entryMask = Integer.MIN_VALUE;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      entryMask = f.mask;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body that raises a pre-installed exception. */
  private static final class Raiser extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "ai-raiser", 0, 0, 0, 0);
    HsException toRaise;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raise(toRaise);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Behavioral fast-runtime probe: a compiled catch popped inline on a clean
   * fiber. Mirrors the exact gate the codegen inline paths test.
   */
  private static boolean fastInlineProbe() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop pop = new Pop("<ai-probe>");
      if (!CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), new Object(), f.mask, pop.self)) {
        return false;
      }
      int depth = f.stackDepthRefs();
      return CatchFrame.popCompiledInline(f, pop.self, depth);
    } finally {
      RtsSwitchPoints.resetForTests();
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
    int raise = codeSize(Fiber.class, "raise");
    int inline = codeSize(CatchFrame.class, "tryUnwindSyncRaiseInline");
    int unwind = codeSize(Dispatcher.class, "unwindRaise");
    int async = codeSize(AsyncUnwind.class, "run");
    int noCapture = codeSize(AsyncUnwind.class, "unwindWithoutCapture");
    int probe = codeSize(AsyncUnwind.class, "needsApStackCapture");
    check("ai-budget-raise-present", raise >= 0, "raise=" + raise);
    check("ai-budget-inline-present", inline >= 0, "tryUnwindSyncRaiseInline=" + inline);
    check("ai-budget-unwind-present", unwind >= 0, "unwindRaise=" + unwind);
    // The FreqInlineSize line the hot dispatchers must respect; the capturing
    // AsyncUnwind.run walk stays outlined by design (only its dispatch
    // decision must inline, covered behaviorally below).
    check("ai-budget-raise-inline", raise >= 0 && raise <= 325, "raise=" + raise);
    check("ai-budget-sync-inline", inline >= 0 && inline <= 325,
        "tryUnwindSyncRaiseInline=" + inline);
    check("ai-budget-dispatch-inline", unwind >= 0 && unwind <= 325, "unwindRaise=" + unwind);
    System.out.println("ai-bytecode raise=" + raise + " tryUnwindSyncRaiseInline=" + inline
        + " unwindRaise=" + unwind + " asyncRun=" + async + " unwindWithoutCapture=" + noCapture
        + " needsApStackCapture=" + probe);
  }

  // --------------------------------- nested compiled catches, normal return

  private static void nestedNormal(boolean fast) {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop p1 = new Pop("<ai-n1>");
      Pop p2 = new Pop("<ai-n2>");
      Pop p3 = new Pop("<ai-n3>");
      Object handler = new Object();
      check("ai-nest-push1", CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), handler, f.mask, p1.self));
      int d1 = f.stackDepthRefs();
      check("ai-nest-push2", CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), handler, f.mask, p2.self));
      int d2 = f.stackDepthRefs();
      check("ai-nest-push3", CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), handler, f.mask, p3.self));
      int d3 = f.stackDepthRefs();
      check("ai-nest-depths", d2 == d1 + 4 && d3 == d2 + 4,
          "d1=" + d1 + " d2=" + d2 + " d3=" + d3);
      // Flagless pop still drops the fused frames inline, then bounces
      // (returns false) so the dispatcher resumes below the catch.
      check("ai-nest-pop3", CatchFrame.popCompiledInline(f, p3.self, d3) == fast, "fast=" + fast);
      check("ai-nest-depth3", f.stackDepthRefs() == d2, "depth=" + f.stackDepthRefs());
      check("ai-nest-pop2", CatchFrame.popCompiledInline(f, p2.self, d2) == fast, "fast=" + fast);
      check("ai-nest-depth2", f.stackDepthRefs() == d1, "depth=" + f.stackDepthRefs());
      check("ai-nest-pop1", CatchFrame.popCompiledInline(f, p1.self, d1) == fast, "fast=" + fast);
      check("ai-nest-depth1", f.stackDepthRefs() == 0, "depth=" + f.stackDepthRefs());
      check("ai-nest-mask", f.mask == Abi.UNMASKED, "mask=" + f.mask);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------- nested compiled catches, throw and handler rethrow

  private static void nestedThrowRethrow(boolean fast) {
    RtsSwitchPoints.resetForTests();
    try {
      if (!fast) {
        // Flagless: single-level bounce verdicts (untouched stack, raise
        // still armed, mask unchanged, compiled catch on top).
        Fiber g = fiber();
        Pop pop = new Pop("<ai-bounce>");
        Object payload = new Object();
        check("ai-bounce-push", CatchFrame.pushCompiledWithPop(
            g, CatchFrame.standardTrampoline(), payload, g.mask, pop.self));
        int depth = g.stackDepthRefs();
        int maskBefore = g.mask;
        g.raiseUser(payload);
        int signed = CatchFrame.tryUnwindSyncRaiseInline(g, pop.self, depth);
        check("ai-bounce-decline", signed == Integer.MIN_VALUE, "signed=" + signed);
        check("ai-bounce-armed", g.raised != null, "raised=" + g.raised);
        check("ai-bounce-mask", g.mask == maskBefore, "mask=" + g.mask);
        check("ai-bounce-top", g.topInfo() == CatchFrame.compiledFrame(), "top=" + g.topInfo());
        return;
      }
      Fiber f = fiber();
      Pop p1 = new Pop("<ai-t1>");
      Pop p2 = new Pop("<ai-t2>");
      Pop p3 = new Pop("<ai-t3>");
      Object handler = new Object();
      CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), handler, f.mask, p1.self);
      int d1 = f.stackDepthRefs();
      CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), handler, f.mask, p2.self);
      int d2 = f.stackDepthRefs();
      CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), handler, f.mask, p3.self);
      int d3 = f.stackDepthRefs();
      Object payload = new Object();
      f.raiseUser(payload);
      HsException w1 = f.peekCachedUserExceptionForTest();
      check("ai-throw-wrapper", w1 != null && w1.payload() == payload, "w=" + w1);
      // Innermost install: the handler gets the payload with a clean raise.
      int s3 = CatchFrame.tryUnwindSyncRaiseInline(f, p3.self, d3);
      check("ai-throw-l3", s3 != Integer.MIN_VALUE && s3 > 0, "s3=" + s3);
      check("ai-throw-l3arg", f.r[0] == payload, String.valueOf(f.r[0]));
      check("ai-throw-l3mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
      // The handler rethrows the identical payload: the pooled wrapper is
      // reused, so no per-level allocation corrupts the nested frames.
      f.raiseUser(payload);
      check("ai-throw-reuse3", f.peekCachedUserExceptionForTest() == w1, "cell moved");
      int s2 = CatchFrame.tryUnwindSyncRaiseInline(f, p2.self, d2);
      check("ai-throw-l2", s2 != Integer.MIN_VALUE && s2 > 0, "s2=" + s2);
      check("ai-throw-l2arg", f.r[0] == payload, String.valueOf(f.r[0]));
      f.raiseUser(payload);
      check("ai-throw-reuse2", f.peekCachedUserExceptionForTest() == w1, "cell moved");
      int s1 = CatchFrame.tryUnwindSyncRaiseInline(f, p1.self, d1);
      check("ai-throw-l1", s1 != Integer.MIN_VALUE && s1 > 0, "s1=" + s1);
      check("ai-throw-l1arg", f.r[0] == payload, String.valueOf(f.r[0]));
      // The outermost handler completes: its restore pops and the entry mask
      // returns exactly.
      check("ai-throw-finish", MaskFrame.finishInline(f, s1, null), "s1=" + s1);
      check("ai-throw-mask", f.mask == Abi.UNMASKED, "mask=" + f.mask);
      check("ai-throw-depth", f.stackDepthRefs() == 0, "depth=" + f.stackDepthRefs());
      check("ai-throw-raised", f.raised == null, "raised=" + f.raised);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // --------------------------------- interleaved normal and thrown rounds

  private static void driveNormalRound(Fiber f, boolean fast, int tag) {
    Pop p1 = new Pop("<ai-i" + tag + "a>");
    Pop p2 = new Pop("<ai-i" + tag + "b>");
    Object handler = new Object();
    check("ai-interleave-push-" + tag, CatchFrame.pushCompiledWithPop(
        f, CatchFrame.standardTrampoline(), handler, f.mask, p1.self));
    int d1 = f.stackDepthRefs();
    check("ai-interleave-push2-" + tag, CatchFrame.pushCompiledWithPop(
        f, CatchFrame.standardTrampoline(), handler, f.mask, p2.self));
    int d2 = f.stackDepthRefs();
    check("ai-interleave-pop-" + tag,
        CatchFrame.popCompiledInline(f, p2.self, d2) == fast, "fast=" + fast);
    check("ai-interleave-pop2-" + tag,
        CatchFrame.popCompiledInline(f, p1.self, d1) == fast, "fast=" + fast);
  }

  private static HsException driveThrowRound(Fiber f, Object payload, int tag) {
    Pop p1 = new Pop("<ai-j" + tag + "a>");
    Pop p2 = new Pop("<ai-j" + tag + "b>");
    Object handler = new Object();
    check("ai-interleave-tpush-" + tag, CatchFrame.pushCompiledWithPop(
        f, CatchFrame.standardTrampoline(), handler, f.mask, p1.self));
    int d1 = f.stackDepthRefs();
    check("ai-interleave-tpush2-" + tag, CatchFrame.pushCompiledWithPop(
        f, CatchFrame.standardTrampoline(), handler, f.mask, p2.self));
    int d2 = f.stackDepthRefs();
    f.raiseUser(payload);
    int s2 = CatchFrame.tryUnwindSyncRaiseInline(f, p2.self, d2);
    check("ai-interleave-throw-" + tag, s2 != Integer.MIN_VALUE && s2 > 0, "s2=" + s2);
    check("ai-interleave-arg-" + tag, f.r[0] == payload, String.valueOf(f.r[0]));
    f.raiseUser(payload);
    int s1 = CatchFrame.tryUnwindSyncRaiseInline(f, p1.self, d1);
    check("ai-interleave-rethrow-" + tag, s1 != Integer.MIN_VALUE && s1 > 0, "s1=" + s1);
    check("ai-interleave-finish-" + tag, MaskFrame.finishInline(f, s1, null), "s1=" + s1);
    return f.peekCachedUserExceptionForTest();
  }

  private static void interleave(boolean fast) {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Object payload = new Object();
      HsException first = null;
      for (int i = 0; i < 10; i++) {
        if ((i & 1) == 0 || !fast) {
          driveNormalRound(f, fast, i);
        } else {
          HsException w = driveThrowRound(f, payload, i);
          if (first == null) {
            first = w;
          } else {
            check("ai-interleave-reuse-" + i, w == first, "cell moved");
          }
        }
        check("ai-interleave-clean-" + i,
            f.stackDepthRefs() == 0 && f.raised == null && f.mask == Abi.UNMASKED,
            "depth=" + f.stackDepthRefs() + " raised=" + f.raised + " mask=" + f.mask);
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // -------------------------------- masking preservation across exit modes

  private static void maskingMatrix() {
    int[] masks = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    for (int m : masks) {
      Fiber f = fiber();
      f.pushInfo(Stop.frame(0, 0));
      RecordingHandler h = new RecordingHandler();
      check("ai-mask-push-" + m, CatchFrame.push(f, h.self(), m));
      f.mask = m;
      Object payload = new Object();
      Raiser body = new Raiser();
      body.toRaise = new HsException(HsException.USER, payload);
      f.next = body.self();
      int st = Dispatcher.run(f);
      int expectEntry = m == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : m;
      check("ai-mask-done-" + m, st == Abi.DONE, "st=" + st);
      check("ai-mask-got-" + m, h.got == payload, String.valueOf(h.got));
      check("ai-mask-entry-" + m, h.entryMask == expectEntry, "entry=" + h.entryMask);
      check("ai-mask-final-" + m, f.mask == expectEntry, "final=" + f.mask);
    }
  }

  // ------------------------- blackhole settlement: sync raise vs async

  private static void syncBlackholeCase(String tag, boolean expectPoison) {
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    check("ai-bh-push-" + tag, CatchFrame.push(f, h.self(), Abi.UNMASKED));
    Raiser body = new Raiser();
    Thunk t = new Thunk(Info.thunk(body, 0, "ai-bh"));
    // Non-USER failures carry a null payload here so the handler observes the
    // raised carrier itself (a non-null payload is delivered instead, exactly
    // like a USER value).
    Object payload = expectPoison ? new Object() : null;
    body.toRaise = new HsException(tag, payload);
    check("ai-bh-claim-" + tag, t.tryClaimForTest(), "claim failed");
    check("ai-bh-blackholed-" + tag, t.stateAcquire() == Thunk.BLACKHOLE,
        "state=" + t.stateAcquire());
    t.installUpdateFrameForTest(f);
    f.mask = Abi.UNMASKED;
    f.next = body.self();
    int st = Dispatcher.run(f);
    check("ai-bh-done-" + tag, st == Abi.DONE, "st=" + st);
    if (expectPoison) {
      // Synchronous USER failure poisons the thunk: the body never re-runs.
      check("ai-bh-poison-" + tag, t.stateAcquire() == Thunk.INDIRECTION,
          "state=" + t.stateAcquire());
      check("ai-bh-got-" + tag, h.got == payload, String.valueOf(h.got));
    } else {
      // STACK_OVERFLOW/SPACE_LEAK revert the blackhole: re-forcing re-runs.
      check("ai-bh-revert-" + tag, t.stateAcquire() == Thunk.UNEVALUATED,
          "state=" + t.stateAcquire());
      check("ai-bh-got-raised-" + tag, h.got == body.toRaise, String.valueOf(h.got));
    }
  }

  private static void blackholeSync() {
    syncBlackholeCase(HsException.USER, true);
    syncBlackholeCase(HsException.STACK_OVERFLOW, false);
    syncBlackholeCase(HsException.SPACE_LEAK, false);
  }

  private static void asyncUnwind() {
    // An update above the catch: the capturing walk packages the suspension
    // and installs the handler (existing async semantics pinned).
    {
      Fiber f = fiber();
      f.pushInfo(Stop.frame(0, 0));
      RecordingHandler h = new RecordingHandler();
      check("ai-au-push", CatchFrame.push(f, h.self(), Abi.UNMASKED));
      Raiser body = new Raiser();
      Thunk t = new Thunk(Info.thunk(body, 0, "ai-au"));
      check("ai-au-claim", t.tryClaimForTest(), "claim failed");
      t.installUpdateFrameForTest(f);
      f.mask = Abi.UNMASKED;
      Object payload = new Object();
      f.deliveringAsync = true;
      f.raised = new HsException(HsException.USER, payload);
      int st = AsyncUnwind.run(f);
      check("ai-au-status", st == Abi.CONTINUE, "st=" + st);
      check("ai-au-suspension", t.stateAcquire() == Thunk.INDIRECTION
          && t.payload() instanceof ApStack, "state=" + t.stateAcquire());
      check("ai-au-handler", f.next == h.self(), "next=" + f.next);
      check("ai-au-arg", f.r[0] == payload, String.valueOf(f.r[0]));
      check("ai-au-cleared", f.raised == null && !f.deliveringAsync, "raised=" + f.raised);
    }
    // No update above the catch: the zero-allocation walk installs directly.
    {
      Fiber f = fiber();
      f.pushInfo(Stop.frame(0, 0));
      RecordingHandler h = new RecordingHandler();
      check("ai-au2-push", CatchFrame.push(f, h.self(), Abi.UNMASKED));
      f.mask = Abi.UNMASKED;
      Object payload = new Object();
      f.deliveringAsync = true;
      f.raised = new HsException(HsException.USER, payload);
      int st = AsyncUnwind.run(f);
      check("ai-au2-status", st == Abi.CONTINUE, "st=" + st);
      check("ai-au2-handler", f.next == h.self(), "next=" + f.next);
      check("ai-au2-arg", f.r[0] == payload, String.valueOf(f.r[0]));
      check("ai-au2-cleared", f.raised == null && !f.deliveringAsync, "raised=" + f.raised);
    }
  }

  // ------------------------------------ pooled USER-wrapper cell integrity

  private static void wrapperCell() {
    Fiber f = fiber();
    Object p1 = new Object();
    Object p2 = new Object();
    f.raiseUser(p1);
    HsException w1 = f.peekCachedUserExceptionForTest();
    check("ai-cell-cached", w1 != null && w1.payload() == p1, "w=" + w1);
    f.raiseUser(p1);
    check("ai-cell-reuse", f.peekCachedUserExceptionForTest() == w1, "moved");
    f.raiseUser(p2);
    HsException w2 = f.peekCachedUserExceptionForTest();
    check("ai-cell-replace",
        w2 != null && w2 != w1 && w2.payload() == p2, "w=" + w2);
    f.clearCachedUserException();
    check("ai-cell-clear", f.peekCachedUserExceptionForTest() == null, "not cleared");
    f.raiseUser(p1);
    HsException w3 = f.peekCachedUserExceptionForTest();
    check("ai-cell-fresh",
        w3 != null && w3 != w1 && w3.payload() == p1, "w=" + w3);
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    System.out.println("w29ai-mode");
    boolean fast = fastInlineProbe();
    System.out.println("w29ai-fast=" + fast);
    budgets();
    nestedNormal(fast);
    nestedThrowRethrow(fast);
    interleave(fast);
    maskingMatrix();
    blackholeSync();
    asyncUnwind();
    wrapperCell();
    System.out.println(
        "wave29ai-exception-catch-sub4x " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
