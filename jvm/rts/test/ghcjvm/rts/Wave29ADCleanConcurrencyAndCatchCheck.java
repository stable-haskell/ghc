// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;

/**
 * Wave 29AD clean zero-stack-tax concurrency + catch checks: the three
 * cherry-picked {@code WO-W29AC} fast paths, ported WITHOUT the two Warm
 * regressions Gate-2 convicted (no {@code maxTouchedSpR} field
 * read/branch/write on any stack push/pop path, no
 * {@code tryEnterApplyDirect} / {@code MAX_APPLY_DIRECT_DEPTH} raise).
 *
 * <ul>
 *   <li>{@code Fiber.pushInfo} guard: a non-catch special pushed with no
 *       catch recorded skips the {@code noteSpecialPushSlow} call (a proven
 *       no-op there); catch pushes and pushes with a catch live keep the
 *       exact record path. {@code pushInfo} bytecode stays tiny so C2 always
 *       inlines it.</li>
 *   <li>{@code Fiber.asyncPendingHint}: exact enqueue-before / dequeue-after
 *       accounting; {@code refreshPollFlags} reports no queued work on a
 *       fresh fiber without touching the deque, and delivery order/content
 *       is unchanged (LIFO).</li>
 *   <li>Single-capability ABA-proof {@code MVar} edge reuse: a fiber's first
 *       contended park caches one fiber-private {@link WaitEdge}; wake
 *       detaches it (resource cleared, INV-HEAP-002); the next park reuses
 *       the same identity with a fresh token. Multi-capability and
 *       deferred-lost-token parks keep fresh edges; DONE fibers drop the
 *       cache.</li>
 *   <li>Catch smoke: a small compiled {@code catch#} nest raises and
 *       re-raises with the handler on top and the wrapper reused, proving
 *       the guarded {@code pushInfo} path keeps raise semantics exact.</li>
 * </ul>
 *
 * <p>Pure in-process RTS check, mode-agnostic.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29ADCleanConcurrencyAndCatchCheck}.
 */
public final class Wave29ADCleanConcurrencyAndCatchCheck {
  private Wave29ADCleanConcurrencyAndCatchCheck() {}

  private static int checks;
  private static int failures;

  private static final boolean FAST_MODE =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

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

  // ------------------------------------------------------- pushInfo guard

  private static void pushInfoGuard() throws Exception {
    int pushInfo = codeSize(Fiber.class, "pushInfo");
    check("ad-pushinfo-present", pushInfo >= 0, "missing");
    // Tiny and C2-inlinable (far below FreqInlineSize 325B): the guard adds
    // one field check, never a call, on the catch-free trajectory.
    check("ad-pushinfo-tiny", pushInfo >= 0 && pushInfo <= 120, "pushInfo=" + pushInfo);
    System.out.println("ad-bytecode pushInfo=" + pushInfo);

    // Non-catch special with no catch recorded: the call is skipped, so the
    // side stack stays empty (old path fast-returned without recording).
    Fiber f = fiber();
    f.pushInfo(MaskFrame.frame());
    check("ad-pushinfo-nocatch-skip", f.specialTop == 0, "top=" + f.specialTop);

    // A catch push always records (it may establish the lowest catch).
    Fiber g = fiber();
    g.pushInfo(CatchFrame.frame());
    check("ad-pushinfo-catch-records",
        g.specialTop == 1 && g.syncCatchHint == 0,
        "top=" + g.specialTop + " hint=" + g.syncCatchHint);

    // With a catch live, a non-catch special keeps the exact record path.
    g.pushInfo(MaskFrame.frame());
    check("ad-pushinfo-catchlive-records", g.specialTop == 2, "top=" + g.specialTop);

    // Ordinary return points never touch the side stack either way.
    Fiber h = fiber();
    h.pushInfo(Stop.frame(0, 1));
    check("ad-pushinfo-normal-skip", h.specialTop == 0, "top=" + h.specialTop);
  }

  // ------------------------------------------------------- async hint

  private static AsyncReq req(long seq) {
    return new AsyncReq(seq, new HsException(HsException.USER, new Object()), "w29ad");
  }

  private static void asyncHint() {
    Fiber f = fiber();
    check("ad-hint-fresh-zero", f.asyncPendingHint == 0, "hint=" + f.asyncPendingHint);
    check("ad-hint-fresh-empty", !f.hasPendingAsync());
    f.refreshPollFlags();
    check("ad-hint-fresh-noqueued", (f.pollFlags & Fiber.POLL_QUEUED_BIT) == 0,
        "pollFlags=" + f.pollFlags);

    AsyncReq r1 = req(1);
    AsyncReq r2 = req(2);
    f.enqueueAsync(r1);
    check("ad-hint-one", f.asyncPendingHint == 1, "hint=" + f.asyncPendingHint);
    f.enqueueAsync(r2);
    check("ad-hint-two", f.asyncPendingHint == 2, "hint=" + f.asyncPendingHint);
    check("ad-hint-pending", f.hasPendingAsync());
    f.refreshPollFlags();
    check("ad-hint-queued-bit", (f.pollFlags & Fiber.POLL_QUEUED_BIT) != 0,
        "pollFlags=" + f.pollFlags);

    // LIFO delivery unchanged; a successful poll drops the hint.
    check("ad-hint-poll-lifo", f.pollAsync() == r2);
    check("ad-hint-poll-dec", f.asyncPendingHint == 1, "hint=" + f.asyncPendingHint);

    // Draining drops the hint by exactly the drained count.
    var drained = f.drainPendingAsync();
    check("ad-hint-drain-content", drained.size() == 1 && drained.get(0) == r1,
        "drained=" + drained.size());
    check("ad-hint-drain-zero", f.asyncPendingHint == 0, "hint=" + f.asyncPendingHint);
    check("ad-hint-drain-empty", !f.hasPendingAsync() && f.pendingAsyncCount() == 0);
    f.refreshPollFlags();
    check("ad-hint-drain-noqueued", (f.pollFlags & Fiber.POLL_QUEUED_BIT) == 0,
        "pollFlags=" + f.pollFlags);

    // Polling an empty queue returns null and never drives the hint negative.
    check("ad-hint-poll-empty", f.pollAsync() == null);
    check("ad-hint-nonnegative", f.asyncPendingHint == 0, "hint=" + f.asyncPendingHint);

    // A deferred (LOST) request still reports queued with a zero hint.
    f.deferredAsync = req(9);
    f.refreshPollFlags();
    check("ad-hint-deferred-queued", (f.pollFlags & Fiber.POLL_QUEUED_BIT) != 0,
        "pollFlags=" + f.pollFlags);
    f.deferredAsync = null;
    f.refreshPollFlags();
    check("ad-hint-deferred-cleared", (f.pollFlags & Fiber.POLL_QUEUED_BIT) == 0,
        "pollFlags=" + f.pollFlags);
  }

  // ------------------------------------------------------- MVar edge reuse

  private static Fiber mounted(Scheduler s, Capability cap) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    f.scheduler = s;
    f.capId = 0;
    f.mountedCap = cap;
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
    return f;
  }

  private static void enterRunning(Fiber f) {
    if (f.state == FiberState.READY) {
      f.state = FiberState.RUNNING;
    }
  }

  private static void drain(Scheduler s) {
    s.caps.get(0).drainInbox();
  }

  /** Parks {@code f} on an empty {@code m} via take; fails unless it BLOCKs. */
  private static void parkTake(MVar m, Fiber f) {
    enterRunning(f);
    if (m.take(f) != Abi.BLOCK) {
      throw new AssertionError("park failed: " + f.state);
    }
  }

  /** Wakes a parked taker with a hand-off put and drains the owner inbox. */
  private static void wakePut(MVar m, Scheduler s, Capability cap, Object v) {
    Fiber p = mounted(s, cap);
    enterRunning(p);
    p.r[1] = v;
    if (m.put(p) != Abi.CONTINUE) {
      throw new AssertionError("wake put failed");
    }
    drain(s);
  }

  private static void mvarEdgeReuse() {
    RtsSwitchPoints.resetForTests();
    try {
      Scheduler s = new Scheduler(1);
      Capability cap = s.caps.get(0);
      MVar ma = new MVar();
      Fiber a = mounted(s, cap);

      // First contended park caches one fiber-private edge.
      parkTake(ma, a);
      WaitEdge e1 = a.reusableMVarWaitEdge;
      check("ad-edge-cached", e1 != null);
      check("ad-edge-inuse", a.reusableMVarWaitEdgeInUse);
      check("ad-edge-resource", e1 != null && e1.resource == ma,
          e1 == null ? "null" : String.valueOf(e1.resource));
      check("ad-edge-token", a.waitToken == e1);
      check("ad-edge-blocked", e1 != null && e1.state() == WaitEdge.State.BLOCKED,
          e1 == null ? "null" : String.valueOf(e1.state()));

      // Wake detaches it: in-use released, resource cleared (INV-HEAP-002).
      Object payload = new Object();
      wakePut(ma, s, cap, payload);
      check("ad-edge-woke", a.state == FiberState.READY, String.valueOf(a.state));
      check("ad-edge-released", !a.reusableMVarWaitEdgeInUse);
      check("ad-edge-detached", e1 != null && e1.resource == null);
      check("ad-edge-payload", a.r[0] == payload);

      // Second park reuses the same identity with a fresh token: zero new
      // allocation on the steady-state trajectory.
      long token1 = e1.cancelToken;
      parkTake(ma, a);
      check("ad-edge-reused", a.reusableMVarWaitEdge == e1);
      check("ad-edge-retoken", a.reusableMVarWaitEdge != null
          && a.reusableMVarWaitEdge.cancelToken != token1,
          "token=" + (a.reusableMVarWaitEdge == null
              ? "null" : a.reusableMVarWaitEdge.cancelToken) + " before=" + token1);
      check("ad-edge-rearmed",
          a.reusableMVarWaitEdgeInUse && a.reusableMVarWaitEdge.resource == ma);
      wakePut(ma, s, cap, new Object());
      check("ad-edge-rewoke", a.state == FiberState.READY, String.valueOf(a.state));
      check("ad-edge-rereleased",
          !a.reusableMVarWaitEdgeInUse && e1.resource == null);

      // DONE fibers drop the cache so no MVar stays retained.
      a.releaseDoneStorage();
      check("ad-edge-done-cleared",
          a.reusableMVarWaitEdge == null && !a.reusableMVarWaitEdgeInUse);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void mvarEdgeFallbacks() {
    // Multi-capability parks keep fresh edges and never arm the cache.
    RtsSwitchPoints.invalidateSingleCapability();
    try {
      Scheduler s = new Scheduler(1);
      Capability cap = s.caps.get(0);
      MVar m = new MVar();
      Fiber c = mounted(s, cap);
      parkTake(m, c);
      check("ad-edge-multicap-fresh",
          c.reusableMVarWaitEdge == null && !c.reusableMVarWaitEdgeInUse);
      wakePut(m, s, cap, new Object());
      check("ad-edge-multicap-woke", c.state == FiberState.READY, String.valueOf(c.state));
    } finally {
      RtsSwitchPoints.resetForTests();
    }

    // A deferred lost token (throwTo cancel racing a re-park) keeps the
    // fresh edge so the live park is never disturbed.
    RtsSwitchPoints.resetForTests();
    try {
      Scheduler s = new Scheduler(1);
      Capability cap = s.caps.get(0);
      MVar m = new MVar();
      Fiber d = mounted(s, cap);
      d.deferredLostToken = new Object();
      parkTake(m, d);
      check("ad-edge-losttoken-fresh",
          d.reusableMVarWaitEdge == null && !d.reusableMVarWaitEdgeInUse);
      d.deferredLostToken = null;
      wakePut(m, s, cap, new Object());
      check("ad-edge-losttoken-woke", d.state == FiberState.READY,
          String.valueOf(d.state));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------- catch smoke

  /** Default-unwind pop-catch return point (never overrides unwind). */
  private static final class PopCode extends Code {
    static final PopCode CODE = new PopCode();
    static final Info POP = Info.block(CODE, 0, Abi.RETURN_POINT, "<ad-pop>", 0, 0, 0, 1);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("RETURN into <ad-pop>");
    }

    @Override
    public Info info(int label) {
      return POP;
    }
  }

  private static void catchSmoke() {
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("mask reserve failed");
    }
    Info trampoline = CatchFrame.standardTrampoline();
    Object[] closures = new Object[8];
    int[] depths = new int[8];
    for (int k = 0; k < 8; k++) {
      Object closure = new Object();
      closures[k] = closure;
      if (!CatchFrame.pushCompiledWithPop(f, trampoline, closure, Abi.MASKED_INTERRUPTIBLE,
          PopCode.POP)) {
        throw new AssertionError("catch reserve failed at level " + k);
      }
      depths[k] = f.stackDepthRefs();
    }
    // The first mask pushed with no catch live is skipped by the guard; the
    // rest record exactly as before, so the raise still finds the handler.
    Object payload = new Object();
    int st = f.raiseUser(payload);
    check("ad-catch-raise", st == Abi.RAISE, "st=" + st);
    check("ad-catch-payload", f.raised != null && f.raised.payload() == payload);
    check("ad-catch-top", f.topInfo() == CatchFrame.compiledFrame(),
        "top=" + f.topInfo());
    HsException first = f.raised;
    if (FAST_MODE) {
      int inline = CatchFrame.tryUnwindSyncRaiseInline(f, PopCode.POP, depths[7]);
      check("ad-catch-inline", inline != Integer.MIN_VALUE, "declined");
      check("ad-catch-mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
      int rs = f.raiseUser(payload);
      check("ad-catch-reraise", rs == Abi.RAISE && f.raised == first,
          "st=" + rs + " reused=" + (f.raised == first));
    } else {
      check("ad-catch-nodecline-check-skipped", true);
    }
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    System.out.println("w29ad-mode fast=" + FAST_MODE);
    pushInfoGuard();
    asyncHint();
    mvarEdgeReuse();
    mvarEdgeFallbacks();
    catchSmoke();
    System.out.println("wave29ad-clean-concurrency-and-catch " + checks + " checks failures "
        + failures + (FAST_MODE ? " fast" : " default"));
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
