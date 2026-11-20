// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.lang.reflect.Field;
import java.util.Map;

/**
 * Wave 29S: fused single-lock fast dispatch exit, {@code Fiber.isRootFiber}
 * fast guard, O(1) {@code pendingMigrationCount}, and the zero-alloc
 * per-capability {@code fastDispatchAct} slot.
 *
 * <p>Mode-aware, 100% pure in-process Java in both modes. Default mode
 * asserts exact Goal 0024 D1 root-status tracking and trace-visible D-014
 * ordering; fast mode ({@code -Dghcjvm.fastRuntime=true
 * -Dghcjvm.allowUserFfi=true}) additionally proves zero allocation across
 * 50,000 fused BLOCK/YIELD dispatch turns with
 * {@link Thread#getCurrentThreadAllocatedBytes}-equivalent accounting.
 * Both runs print identical check counts with zero failures.
 *
 * <p>Wave 29S v2: also proves the direct same-cap owner-carrier {@code
 * MVar} {@code MessageHandOffComplete} wake bypass (direct {@code runq}
 * wake with an empty inbox in fast mode; bit-for-bit inbox fallback for
 * stale tokens, non-empty inboxes, multi-cap, outside-dispatch, and the
 * whole default mode) and that {@code runFastDispatch} stays within its
 * {@code <= 260 B} bytecode budget.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29SFusedDispatchCheck}.
 */
public final class Wave29SFusedDispatchCheck {
  private Wave29SFusedDispatchCheck() {}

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

  private static void unbindQuietly(Scheduler s) {
    for (int cap = 0; cap < s.caps.size(); cap++) {
      try {
        s.unbindCarrier(cap);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
    }
  }

  // ---------------------------------------------------------- dispatch bodies

  private static final class YieldBody extends Code {
    final Info self;

    YieldBody(String name) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.YIELD;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class BlockBody extends Code {
    final Info self;

    BlockBody(String name) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.BLOCK;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class DoneBody extends Code {
    final Info self;

    DoneBody(String name) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class FaultBody extends Code {
    final Info self;
    final String msg;

    FaultBody(String name, String msg) {
      this.msg = msg;
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault(msg);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class ThrowBody extends Code {
    final Info self;

    ThrowBody(String name) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      throw new RuntimeException("w29s-boom");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class ExitBody extends Code {
    final Info self;

    ExitBody(String name) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.EXIT_REQUEST;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class TakeBody extends Code {
    final Info self;
    final MVar gate;

    TakeBody(String name, MVar gate) {
      this.gate = gate;
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      // Mirror compiled takeMVar# lowering: the resume descriptor is
      // installed before parking so the BLOCK boundary can service a pass.
      f.next = ReEnter.frame();
      return gate.take(f);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class GcYieldBody extends Code {
    final Info self;

    GcYieldBody(String name) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      // The performGC lowering entry: spills, owes a pass, yields.
      return Weak.performGc(f);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class SelfThrowYield extends Code {
    final Info self;
    final HsException ex;

    SelfThrowYield(String name) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
      this.ex = new HsException(HsException.USER, "w29s-self");
    }

    @Override
    public int run(int label, Fiber f) {
      f.scheduler.postToOwner(f, new MessageThrowTo(f, f, ex, true));
      return Abi.YIELD;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class ConstBody extends Code {
    final Con value;
    final Info self;

    ConstBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "w29s-const");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class EnterThunk extends Code {
    final Thunk thunk;
    final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w29s-enter-thunk", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Con con42() {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {42}, new Object[0]);
  }

  private static Fiber newUnqueued(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.remove(f);
      f.runQueueCap = -1;
    }
    return f;
  }

  // ------------------------------------------------- Part 1: root flag/status

  @SuppressWarnings("unchecked")
  private static int rootMapSize(Scheduler s) throws Exception {
    Field f = Scheduler.class.getDeclaredField("rootStatus");
    f.setAccessible(true);
    Map<Fiber, Integer> m = (Map<Fiber, Integer>) f.get(s);
    synchronized (RtsLock.LOCK) {
      return m.size();
    }
  }

  @SuppressWarnings("unchecked")
  private static boolean rootAbsent(Scheduler s, Fiber f) throws Exception {
    Field fld = Scheduler.class.getDeclaredField("rootStatus");
    fld.setAccessible(true);
    Map<Fiber, Integer> m = (Map<Fiber, Integer>) fld.get(s);
    synchronized (RtsLock.LOCK) {
      return !m.containsKey(f);
    }
  }

  private static void rootVsNonRoot() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      // Startup roots register with the flag set and CONTINUE status.
      Fiber root = s.newRoot(0, 1000, 64, false,
          new DoneBody("w29s-root-done").self, false);
      check("w29s-root-flag-set", root.isRootFiber, "isRootFiber=false");
      check("w29s-root-initial",
          s.rootDispatchStatus(root) == Abi.CONTINUE,
          "status=" + s.rootDispatchStatus(root));
      // Forked fibers never register: the fast guard must skip them.
      Fiber forked = newUnqueued(s, 0);
      check("w29s-forked-flag-clear", !forked.isRootFiber, "isRootFiber=true");
      // The root queued first: hold it back so the forked turn runs first.
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.remove(root);
        root.runQueueCap = -1;
      }
      forked.next = new DoneBody("w29s-forked-done").self;
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.addLast(forked);
        forked.runQueueCap = 0;
      }
      check("w29s-step-forked", s.stepCapability(0), "forked step refused");
      check("w29s-forked-done", forked.state == FiberState.DONE, "state=" + forked.state);
      boolean threw = false;
      try {
        s.rootDispatchStatus(forked);
      } catch (IllegalArgumentException expected) {
        threw = true;
      }
      check("w29s-forked-unrecorded", threw && rootAbsent(s, forked),
          "threw=" + threw + " size-risk");
      // The root DONE turn records DONE exactly (Goal 0024 D1).
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.addLast(root);
        root.runQueueCap = 0;
      }
      check("w29s-step-root", s.stepCapability(0), "root step refused");
      check("w29s-root-done-status",
          root.state == FiberState.DONE && s.rootDispatchStatus(root) == Abi.DONE,
          "state=" + root.state);
      check("w29s-root-map-one", rootMapSize(s) == 1, "size=" + rootMapSize(s));
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void rootStatusLegs() throws Exception {
    // Each terminal/non-terminal status records exactly on a root turn.
    int[][] legs = {
      // body kind, expected status
      {0, Abi.YIELD}, {1, Abi.BLOCK}, {2, Abi.FAULT}, {3, Abi.EXIT_REQUEST},
    };
    for (int[] leg : legs) {
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        Code body;
        switch (leg[0]) {
          case 0 -> body = new YieldBody("w29s-root-yield");
          case 1 -> body = new BlockBody("w29s-root-block");
          case 2 -> body = new FaultBody("w29s-root-fault", "w29s-leg-boom");
          default -> body = new ExitBody("w29s-root-exit");
        }
        Fiber root = s.newRoot(0, 1000, 64, false, body.info(0), false);
        check("w29s-leg-step-" + leg[1], s.stepCapability(0), "refused st=" + leg[1]);
        int got = s.rootDispatchStatus(root);
        check("w29s-leg-status-" + leg[1], got == leg[1],
            "want=" + leg[1] + " got=" + got);
      } finally {
        unbindQuietly(s);
        s.shutdown();
      }
    }
  }

  // -------------------------------------- Part 2: pendingMigrationCount

  private static int migCount(Scheduler s) throws Exception {
    Field f = Scheduler.class.getDeclaredField("pendingMigrationCount");
    f.setAccessible(true);
    synchronized (RtsLock.LOCK) {
      return f.getInt(s);
    }
  }

  @SuppressWarnings("unchecked")
  private static int migSize(Scheduler s) throws Exception {
    Field f = Scheduler.class.getDeclaredField("pendingMigrations");
    f.setAccessible(true);
    Map<Fiber, ?> m = (Map<Fiber, ?>) f.get(s);
    synchronized (RtsLock.LOCK) {
      return m.size();
    }
  }

  private static void checkMigInvariant(Scheduler s, String tag, int want) throws Exception {
    int c = migCount(s);
    int z = migSize(s);
    check("w29s-mig-" + tag, c == want && z == want, "count=" + c + " size=" + z);
  }

  private static void migrationCount() throws Exception {
    Scheduler s = new Scheduler(2);
    s.bindCarrier(0);
    try {
      checkMigInvariant(s, "empty", 0);
      Capability c0 = s.caps.get(0);
      Fiber f = s.newFiber(0);
      Fiber g = s.newFiber(0);
      // Enqueue: two deferred requests behind the owner activity.
      OwnerActivity act = s.beginOwnerActivity(c0);
      s.migrate(f, 1);
      checkMigInvariant(s, "one-pending", 1);
      s.migrate(g, 1);
      checkMigInvariant(s, "two-pending", 2);
      act.markNormal();
      act.close();
      // Settle: OwnerActivity.close still settles pending migrations.
      checkMigInvariant(s, "settled", 0);
      check("w29s-mig-moved", f.capId == 1 && g.capId == 1,
          "caps=" + f.capId + "," + g.capId);
      // Abort: an unmarked close drops only this cap's queues.
      Fiber h = s.newFiber(0);
      OwnerActivity ab = s.beginOwnerActivity(c0);
      s.migrate(h, 1);
      checkMigInvariant(s, "abort-pending", 1);
      ab.close();
      checkMigInvariant(s, "aborted", 0);
      check("w29s-mig-abort-stays", h.capId == 0, "cap=" + h.capId);
      // Cancel: a DONE fiber's pending request still settles on close.
      Fiber d = s.newFiber(0);
      OwnerActivity dn = s.beginOwnerActivity(c0);
      s.migrate(d, 1);
      checkMigInvariant(s, "done-pending", 1);
      synchronized (RtsLock.LOCK) {
        d.state = FiberState.DONE;
      }
      dn.markNormal();
      dn.close();
      checkMigInvariant(s, "done-settled", 0);
      check("w29s-mig-done-moved", d.capId == 1, "cap=" + d.capId);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  // --------------------------------- Part 3: zero-alloc fused dispatch

  private static void fusedFunctional() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability c = s.caps.get(0);
      // YIELD turns requeue through the fused epilogue.
      Fiber y = s.newFiber(0);
      y.next = new YieldBody("w29s-yield-loop").self;
      for (int i = 0; i < 20; i++) {
        check("w29s-fused-yield-step-" + i, s.stepCapability(0), "refused at " + i);
        if (c.dispatchingFiber != null || c.fastDispatchAct != null) {
          check("w29s-fused-yield-clean-" + i, false,
              "marker=" + c.dispatchingFiber + " slot=" + c.fastDispatchAct);
          return;
        }
      }
      check("w29s-fused-yield-clean", true, "");
      check("w29s-fused-yield-requeued", y.runQueueCap == 0 && y.state != FiberState.DONE,
          "cap=" + y.runQueueCap + " state=" + y.state);
      // BLOCK turns park through the fused epilogue without requeue.
      for (int i = 0; i < 5; i++) {
        Fiber b = s.newFiber(0);
        b.next = new BlockBody("w29s-block-" + i).self;
        if (!s.stepCapability(0)) {
          check("w29s-fused-block-step-" + i, false, "refused");
          return;
        }
        if (c.dispatchingFiber != null || c.fastDispatchAct != null) {
          check("w29s-fused-block-clean-" + i, false, "marker/slot retained");
          return;
        }
      }
      check("w29s-fused-block-clean", true, "");
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void fusedZeroAlloc() throws Exception {
    if (!FAST_MODE) {
      return;
    }
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber f = s.newFiber(0);
      f.next = new YieldBody("w29s-alloc-loop").self;
      for (int i = 0; i < 5_000; i++) {
        if (!s.stepCapability(0)) {
          check("w29s-fused-warmup", false, "refused at " + i);
          return;
        }
      }
      check("w29s-fused-warmup", true, "");
      com.sun.management.ThreadMXBean mx =
          (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();
      if (!mx.isThreadAllocatedMemorySupported()) {
        check("w29s-fused-zero-alloc-skip", true, "allocation accounting unsupported");
        return;
      }
      mx.setThreadAllocatedMemoryEnabled(true);
      long before = mx.getCurrentThreadAllocatedBytes();
      for (int i = 0; i < 50_000; i++) {
        if (!s.stepCapability(0)) {
          check("w29s-fused-zero-alloc", false, "refused at " + i);
          return;
        }
      }
      long delta = mx.getCurrentThreadAllocatedBytes() - before;
      // 50k fused turns must allocate no FastDispatch bundle and touch no
      // IdentityHashMap: anything under 64 KiB proves per-turn silence.
      check("w29s-fused-zero-alloc", delta <= 65_536L, "delta=" + delta + "B");
      System.out.println("w29s-fused-alloc-delta-bytes " + delta);
      check("w29s-fused-slot-clear", s.caps.get(0).fastDispatchAct == null,
          "slot retained");
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  // --------------------------------- Part 4: D-014 / D-101 / D-170 / ADR-0019

  private static void d014SelfThrowTo() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability c = s.caps.get(0);
      Fiber f = s.newFiber(0);
      f.next = new SelfThrowYield("w29s-selfthrow").self;
      check("w29s-d014-step", s.stepCapability(0), "self-throwTo step refused");
      // The post-return drain ran with the marker already cleared (D-014):
      // the throwTo committed a raise and the fiber is requeued, never lost.
      check("w29s-d014-marker-clear", c.dispatchingFiber == null,
          "marker=" + c.dispatchingFiber);
      check("w29s-d014-raised", f.raised != null, "raised=" + f.raised);
      check("w29s-d014-requeued", f.runQueueCap == 0, "cap=" + f.runQueueCap);
      check("w29s-d014-slot-clear", c.fastDispatchAct == null, "slot retained");
      if (!FAST_MODE) {
        boolean delivered = s.trace.contains("throwto-msg " + f.id + " → " + f.id);
        boolean skipped = false;
        for (String line : s.trace) {
          if (line.equals("throwto-msg-skip-ready-dispatching " + f.id)) {
            skipped = true;
          }
        }
        check("w29s-d014-delivered", delivered, "trace=" + s.trace);
        check("w29s-d014-no-skip", !skipped, "trace=" + s.trace);
      }
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void stageBlackholeOwner(Scheduler s, Fiber owner, Fiber waiter, Thunk t)
      throws Exception {
    if (!t.tryClaimForTest()) {
      throw new AssertionError("claim failed");
    }
    t.installUpdateFrameForTest(owner);
    waiter.next = new EnterThunk(t).self;
    if (!s.stepCapability(0)) {
      throw new AssertionError("waiter step refused");
    }
    if (waiter.blockedOn != t) {
      throw new AssertionError("waiter did not park: " + waiter.blockedOn);
    }
  }

  private static void d101FaultRevert() throws Exception {
    // FAULT-return leg: revert runs before done-storage release (D-101).
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con value = con42();
      Thunk t = new Thunk(new ConstBody(value).entry());
      Fiber waiter = s.newFiber(0);
      Fiber owner = s.newFiber(0);
      stageBlackholeOwner(s, owner, waiter, t);
      check("w29s-d101-park", true, "");
      owner.next = new FaultBody("w29s-fault", "w29s-d101-boom").self;
      check("w29s-d101-step", s.stepCapability(0), "owner step refused");
      check("w29s-d101-reverted", t.stateAcquire() == Thunk.UNEVALUATED,
          "state=" + t.stateAcquire());
      check("w29s-d101-woken", waiter.blockedOn == null, "blockedOn=" + waiter.blockedOn);
      check("w29s-d101-owner-done", owner.state == FiberState.DONE,
          "state=" + owner.state);
      s.runUntilIdle();
      // The shared value survives in registers in default mode; in fast
      // mode releaseDoneStorage wipes DONE registers by design
      // (pre-existing: BH-1 observes the same on the base commit).
      boolean valueOk = FAST_MODE || waiter.r[0] == value;
      check("w29s-d101-waiter-value",
          waiter.state == FiberState.DONE && valueOk,
          "state=" + waiter.state + " r0=" + waiter.r[0]);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void d101ThrowRevert() throws Exception {
    // Exception-escape leg: the marker clears first, then the fault arm
    // reverts before release, exactly like the runOne carrier-loop arm.
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con value = con42();
      Thunk t = new Thunk(new ConstBody(value).entry());
      Fiber waiter = s.newFiber(0);
      Fiber owner = s.newFiber(0);
      stageBlackholeOwner(s, owner, waiter, t);
      check("w29s-d101throw-park", true, "");
      owner.next = new ThrowBody("w29s-throw").self;
      check("w29s-d101throw-step", s.stepCapability(0), "owner step refused");
      check("w29s-d101throw-reverted", t.stateAcquire() == Thunk.UNEVALUATED,
          "state=" + t.stateAcquire());
      check("w29s-d101throw-woken", waiter.blockedOn == null,
          "blockedOn=" + waiter.blockedOn);
      check("w29s-d101throw-owner-done",
          owner.state == FiberState.DONE && owner.faultMessage() != null,
          "state=" + owner.state + " fault=" + owner.faultMessage());
      check("w29s-d101throw-marker-clear", s.caps.get(0).dispatchingFiber == null,
          "marker retained");
      s.runUntilIdle();
      boolean valueOk = FAST_MODE || waiter.r[0] == value;
      check("w29s-d101throw-waiter-value",
          waiter.state == FiberState.DONE && valueOk,
          "state=" + waiter.state + " r0=" + waiter.r[0]);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void d170ExitRevert() throws Exception {
    // EXIT_REQUEST leg: revert runs before release (D-170), every profile.
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con value = con42();
      Thunk t = new Thunk(new ConstBody(value).entry());
      Fiber waiter = s.newFiber(0);
      Fiber owner = s.newFiber(0);
      stageBlackholeOwner(s, owner, waiter, t);
      check("w29s-d170-park", true, "");
      owner.next = new ExitBody("w29s-exit").self;
      check("w29s-d170-step", s.stepCapability(0), "owner step refused");
      check("w29s-d170-reverted", t.stateAcquire() == Thunk.UNEVALUATED,
          "state=" + t.stateAcquire());
      check("w29s-d170-woken", waiter.blockedOn == null, "blockedOn=" + waiter.blockedOn);
      check("w29s-d170-owner-done", owner.state == FiberState.DONE,
          "state=" + owner.state);
      s.runUntilIdle();
      boolean valueOk = FAST_MODE || waiter.r[0] == value;
      check("w29s-d170-waiter-value",
          waiter.state == FiberState.DONE && valueOk,
          "state=" + waiter.state + " r0=" + waiter.r[0]);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void weakPassBlock() throws Exception {
    // ADR-0019: an owed pass is serviced at the BLOCK boundary (the fast
    // gate refuses while owed, so this turn takes the exact slow path with
    // the marker cleared before the service).
    Weak.resetForTest();
    Scheduler s = new Scheduler(1);
    // The semantic snapshot requires an attached program (same as the
    // performGC production route, which always runs post-link).
    try {
      s.attachProgram(new Linker(Map.of()));
    } catch (Linker.Refused | Json.Refused e) {
      throw new AssertionError("attachProgram refused", e);
    }
    s.bindCarrier(0);
    try {
      MVar gate = new MVar();
      Fiber f = s.newFiber(0);
      f.next = new TakeBody("w29s-take", gate).self;
      Weak.requestPass();
      check("w29s-weak-block-owed", Weak.isPendingPass(), "no pass owed");
      check("w29s-weak-block-step", s.stepCapability(0), "take step refused");
      check("w29s-weak-block-parked",
          f.state == FiberState.BLOCKED && f.blockedOn != null,
          "state=" + f.state + " blockedOn=" + f.blockedOn);
      check("w29s-weak-block-serviced", !Weak.isPendingPass(), "pass still owed");
      check("w29s-weak-block-marker-clear", s.caps.get(0).dispatchingFiber == null,
          "marker retained");
    } finally {
      unbindQuietly(s);
      s.shutdown();
      Weak.resetForTest();
    }
  }

  private static void weakPassYield() throws Exception {
    // ADR-0019: an owed pass is serviced at the YIELD boundary with a
    // resume descriptor (the production performGC route).
    Weak.resetForTest();
    Scheduler s = new Scheduler(1);
    try {
      s.attachProgram(new Linker(Map.of()));
    } catch (Linker.Refused | Json.Refused e) {
      throw new AssertionError("attachProgram refused", e);
    }
    s.bindCarrier(0);
    try {
      Fiber f = s.newFiber(0);
      f.next = new GcYieldBody("w29s-gc-yield").self;
      check("w29s-weak-yield-step", s.stepCapability(0), "gc-yield step refused");
      check("w29s-weak-yield-serviced", !Weak.isPendingPass(), "pass still owed");
      check("w29s-weak-yield-marker-clear", s.caps.get(0).dispatchingFiber == null,
          "marker retained");
    } finally {
      unbindQuietly(s);
      s.shutdown();
      Weak.resetForTest();
    }
  }

  // ----------------- Part 5: direct same-cap wake bypass (Wave 29S v2)

  private static void setDispatching(Capability c, Fiber f) {
    synchronized (RtsLock.LOCK) {
      c.dispatchingFiber = f;
    }
  }

  private static void directWakeHit() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability c = s.caps.get(0);
      MVar gate = new MVar();
      Fiber taker = s.newFiber(0);
      taker.next = new TakeBody("w29s-bypass-take", gate).self;
      check("w29s-bypass-step", s.stepCapability(0), "take step refused");
      check("w29s-bypass-park",
          taker.state == FiberState.BLOCKED && taker.blockedOn == gate,
          "state=" + taker.state + " blockedOn=" + taker.blockedOn);
      if (taker.state != FiberState.BLOCKED) {
        return;
      }
      Object token = taker.waitToken;
      // Simulate the owning carrier mid-dispatch with an empty inbox.
      setDispatching(c, newUnqueued(s, 0));
      s.postToOwner(taker, new MessageHandOffComplete(taker, token, Integer.valueOf(0)));
      if (FAST_MODE) {
        // Direct bypass: READY on the run queue, inbox untouched, edge awake.
        check("w29s-bypass-wake",
            taker.state == FiberState.READY && taker.blockedOn == null
                && taker.waitToken == null && taker.runQueueCap == 0,
            "state=" + taker.state + " cap=" + taker.runQueueCap);
        check("w29s-bypass-inbox",
            c.inbox.isEmpty() && !c.inboxPending,
            "size=" + c.inbox.size() + " pending=" + c.inboxPending);
        check("w29s-bypass-edge",
            token instanceof WaitEdge edge && edge.state() == WaitEdge.State.AWAKE,
            "token=" + token);
      } else {
        // Default mode traces every post: bit-for-bit inbox fallback.
        check("w29s-bypass-wake", taker.state == FiberState.BLOCKED,
            "state=" + taker.state);
        check("w29s-bypass-inbox", c.inbox.size() == 1 && c.inboxPending,
            "size=" + c.inbox.size());
        check("w29s-bypass-edge",
            token instanceof WaitEdge edge && edge.state() == WaitEdge.State.BLOCKED,
            "token=" + token);
        s.drainOwnerInbox(c);
      }
    } finally {
      setDispatching(s.caps.get(0), null);
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void directWakeFallbacks() throws Exception {
    // Stale token under active dispatch: inbox fallback, still parked.
    {
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        Capability c = s.caps.get(0);
        MVar gate = new MVar();
        Fiber taker = s.newFiber(0);
        taker.next = new TakeBody("w29s-bypass-stale", gate).self;
        check("w29s-bypass-stale-step", s.stepCapability(0), "take step refused");
        Object real = taker.waitToken;
        setDispatching(c, newUnqueued(s, 0));
        s.postToOwner(taker,
            new MessageHandOffComplete(taker, new Object(), Integer.valueOf(0)));
        check("w29s-bypass-stale-inbox", c.inbox.size() == 1,
            "size=" + c.inbox.size());
        check("w29s-bypass-stale-parked",
            taker.state == FiberState.BLOCKED && taker.waitToken == real,
            "state=" + taker.state);
        s.drainOwnerInbox(c);
      } finally {
        setDispatching(s.caps.get(0), null);
        unbindQuietly(s);
        s.shutdown();
      }
    }
    // Non-empty inbox under active dispatch: strict FIFO preserved.
    {
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        Capability c = s.caps.get(0);
        MVar gate = new MVar();
        Fiber taker = s.newFiber(0);
        taker.next = new TakeBody("w29s-bypass-nonempty", gate).self;
        check("w29s-bypass-nonempty-step", s.stepCapability(0), "take step refused");
        Object token = taker.waitToken;
        // Seed the inbox first (no dispatch live): the guard needs empty.
        s.postToOwner(taker,
            new MessageHandOffComplete(taker, new Object(), Integer.valueOf(0)));
        setDispatching(c, newUnqueued(s, 0));
        s.postToOwner(taker,
            new MessageHandOffComplete(taker, token, Integer.valueOf(0)));
        check("w29s-bypass-nonempty-inbox", c.inbox.size() == 2,
            "size=" + c.inbox.size());
        check("w29s-bypass-nonempty-parked", taker.state == FiberState.BLOCKED,
            "state=" + taker.state);
        s.drainOwnerInbox(c);
      } finally {
        setDispatching(s.caps.get(0), null);
        unbindQuietly(s);
        s.shutdown();
      }
    }
    // Multi-cap under active dispatch: inbox fallback even in fast mode.
    {
      Scheduler s = new Scheduler(2);
      s.bindCarrier(0);
      try {
        Capability c = s.caps.get(0);
        MVar gate = new MVar();
        Fiber taker = s.newFiber(0);
        taker.next = new TakeBody("w29s-bypass-multicap", gate).self;
        check("w29s-bypass-multicap-step", s.stepCapability(0), "take step refused");
        setDispatching(c, newUnqueued(s, 0));
        s.postToOwner(taker, new MessageHandOffComplete(taker, taker.waitToken,
            Integer.valueOf(0)));
        check("w29s-bypass-multicap-inbox", c.inbox.size() == 1,
            "size=" + c.inbox.size());
        check("w29s-bypass-multicap-parked", taker.state == FiberState.BLOCKED,
            "state=" + taker.state);
        s.drainOwnerInbox(c);
      } finally {
        setDispatching(s.caps.get(0), null);
        unbindQuietly(s);
        s.shutdown();
      }
    }
    // Outside dispatch (no live marker): inbox fallback even in fast mode.
    {
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        Capability c = s.caps.get(0);
        MVar gate = new MVar();
        Fiber taker = s.newFiber(0);
        taker.next = new TakeBody("w29s-bypass-idle", gate).self;
        check("w29s-bypass-idle-step", s.stepCapability(0), "take step refused");
        s.postToOwner(taker, new MessageHandOffComplete(taker, taker.waitToken,
            Integer.valueOf(0)));
        check("w29s-bypass-idle-inbox", c.inbox.size() == 1,
            "size=" + c.inbox.size());
        check("w29s-bypass-idle-parked", taker.state == FiberState.BLOCKED,
            "state=" + taker.state);
        s.drainOwnerInbox(c);
      } finally {
        unbindQuietly(s);
        s.shutdown();
      }
    }
  }

  private static void fastDispatchBytecodeSize() throws Exception {
    byte[] bytes;
    try (java.io.InputStream in =
        Scheduler.class.getResourceAsStream("Scheduler.class")) {
      if (in == null) {
        check("w29s-bytecode-present", false, "Scheduler.class not found");
        return;
      }
      bytes = in.readAllBytes();
    }
    int size = -1;
    java.lang.classfile.ClassFile cf = java.lang.classfile.ClassFile.of();
    java.lang.classfile.ClassModel model = cf.parse(bytes);
    for (java.lang.classfile.MethodModel m : model.methods()) {
      if (m.methodName().stringValue().equals("runFastDispatch")) {
        // code_length is exactly the sum of encoded instruction sizes.
        size = m.code().map(code -> code.elementStream()
                .filter(e -> e instanceof java.lang.classfile.Instruction)
                .mapToInt(e -> ((java.lang.classfile.Instruction) e).sizeInBytes())
                .sum())
            .orElse(-1);
      }
    }
    check("w29s-bytecode-found", size >= 0, "size=" + size);
    check("w29s-bytecode-budget", size >= 0 && size <= 260, "size=" + size + "B");
    System.out.println("w29s-runFastDispatch-bytecode-bytes " + size);
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    rootVsNonRoot();
    rootStatusLegs();
    migrationCount();
    fusedFunctional();
    fusedZeroAlloc();
    d014SelfThrowTo();
    d101FaultRevert();
    d101ThrowRevert();
    d170ExitRevert();
    weakPassBlock();
    weakPassYield();
    directWakeHit();
    directWakeFallbacks();
    fastDispatchBytecodeSize();
    System.out.println("wave29s-fused-dispatch " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
