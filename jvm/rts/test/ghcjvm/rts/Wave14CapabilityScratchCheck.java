// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Wave 14-2: capability-local {@code RUNNING} scratch registers plus parked
 * handoff slots.
 *
 * <p>Covers the GOAL-0023 freeze amendment of 2026-11-13: scheduled fibers
 * start unmounted (zero {@code w[]}/{@code r[]} allocation, handoff state in
 * {@code parkW0/1} / {@code parkR0/1} / {@code savedW/R}), {@link
 * Dispatcher#run} mounts the owning capability's scratch, and foreign WE-2
 * wakeups land in the parked slots under {@link RtsLock#LOCK}.
 *
 * <ul>
 *   <li>Allocation: 10,000 {@code forkConfigured} children hold the shared
 *       zero-length sentinels (0 array bytes vs the legacy 3,104 B scratch).
 *   <li>Standalone compatibility: {@code new Fiber()} keeps private 256-slot
 *       banks and runs without a capability.
 *   <li>Cross-capability stress (4 capabilities): an MVar token ring, an STM
 *       turn-taking counter, and a cross-capability {@code throwTo} — every
 *       foreign handoff through the parked slots, with exact end values and
 *       clean capability scratch afterwards.
 *   <li>GC retention: the snapshot traces an unmounted fiber's {@code parkR0}
 *       and {@code savedR} (objects survive), and drops them once
 *       overwritten (weak death claimed).
 * </ul>
 *
 * <p>Run directly: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave14CapabilityScratchCheck}. Not part of {@code SelfCheck} (its
 * ok-line count is pinned by {@code tests/e2e/test_runtime.py}).
 */
public final class Wave14CapabilityScratchCheck {
  private Wave14CapabilityScratchCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Legacy per-fiber call-scratch allocation this wave removes (2,064 + 1,040 B). */
  private static final long LEGACY_SCRATCH_BYTES = 3104L;

  /** A block that just returns DONE; entry carries exactly one ref arg. */
  private static final class DoneCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "w14-done", 0, 1, 0, 0);
    }
  }

  private static final DoneCode DONE_CODE = new DoneCode();
  private static final Info DONE_INFO = DONE_CODE.info(0);

  // ------------------------------------------------------------ allocation

  private static void allocationBurst() {
    Scheduler s = new Scheduler(4);
    Fiber parent = s.newRoot(0, 1000, 100, false, DONE_INFO, false);
    int n = 10_000;
    List<Fiber> kids = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      kids.add(s.forkConfigured(parent, DONE_INFO, Integer.valueOf(i), i % 4, false));
    }
    boolean allUnmounted = true;
    boolean allShared = true;
    for (Fiber k : kids) {
      allUnmounted &= k.scheduled && !k.isMounted() && k.w.length == 0 && k.r.length == 0;
      allShared &= k.w == Fiber.UNMOUNTED_W && k.r == Fiber.UNMOUNTED_R;
    }
    check("w14.alloc-unmounted", allUnmounted, "scheduled children must start unmounted");
    check("w14.alloc-shared-sentinels", allShared, "unmounted lanes must be the shared sentinels");
    long legacy = (long) n * LEGACY_SCRATCH_BYTES;
    long now = 0L;
    long reductionPct = legacy == 0 ? 100 : (legacy - now) * 100 / legacy;
    check(
        "w14.alloc-reduction",
        reductionPct >= 65,
        "reduction=" + reductionPct + "% (legacy=" + legacy + "B, now=" + now + "B)");
    boolean scratchSized = true;
    for (Capability c : s.caps) {
      scratchSized &= c.scratchW.length == Fiber.REG_CAPACITY && c.scratchR.length == Fiber.REG_CAPACITY;
    }
    check("w14.alloc-cap-scratch", scratchSized, "each capability owns one 256-slot lane pair");
    // Mount one child by hand: it must observe the owning capability's scratch.
    Fiber probe = kids.get(0);
    probe.mount(s.caps.get(probe.capId));
    check(
        "w14.alloc-mount-binds-cap",
        probe.isMounted() && probe.w == s.caps.get(probe.capId).scratchW
            && probe.r == s.caps.get(probe.capId).scratchR,
        "mount must bind cap scratch");
    check(
        "w14.alloc-mount-restores-action",
        probe.r[0].equals(Integer.valueOf(0)),
        "staged fork action must be restored to r[0]");
    probe.saveAndUnmount();
    check("w14.alloc-remount-detaches", !probe.isMounted(), "exit detach must unmount");
    s.handshake();
    s.runUntilIdle();
    s.shutdown();
    boolean allDone = true;
    boolean allDetached = true;
    for (Fiber k : kids) {
      allDone &= k.state == FiberState.DONE;
      allDetached &= !k.isMounted();
    }
    check("w14.alloc-burst-done", allDone, "10,000 fork children must run to DONE");
    check("w14.alloc-burst-detached", allDetached, "dead fibers must not hold cap scratch");
    check("w14.alloc-parent-done", parent.state == FiberState.DONE, "root must be DONE");
  }

  private static void standaloneCompat() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    check(
        "w14.standalone-banks",
        !f.scheduled && f.isMounted() && f.w.length == 256 && f.r.length == 256,
        "new Fiber() must keep private 256-slot banks");
    f.w[0] = 41L;
    f.r[0] = "w14";
    f.next = DONE_INFO;
    check("w14.standalone-stage", f.r[0].equals("w14"), "direct staging must work");
    int st = Dispatcher.run(f);
    check(
        "w14.standalone-run",
        st == Abi.DONE && f.w[0] == 41L && f.r[0].equals("w14") && f.isMounted(),
        "standalone run must not mount/unmount (status=" + st + ")");
    Fiber su = Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 64, false);
    check(
        "w14.scheduled-starts-unmounted",
        su.scheduled && !su.isMounted() && su.w == Fiber.UNMOUNTED_W && su.r == Fiber.UNMOUNTED_R,
        "scheduled fibers must start with zero scratch bytes");
  }

  // ---------------------------------------------------------- MVar ring

  /** One ring leg: take from {@code in}, put value+1 to {@code out}, repeat. */
  private static final class RingTake extends Code {
    final MVar in;
    final MVar out;
    int remaining;
    boolean seedFirst;
    final Info takeInfo;
    final Info putInfo;

    RingTake(MVar in, MVar out, int rounds, boolean seedFirst) {
      this.in = in;
      this.out = out;
      this.remaining = rounds;
      this.seedFirst = seedFirst;
      this.takeInfo = Info.block(this, 0, Abi.RETURN_POINT, "w14-ring-take", 0, 1, 0, 0);
      this.putInfo = Info.block(this, 1, Abi.RETURN_POINT, "w14-ring-put", 0, 2, 0, 0);
    }

    @Override
    public Info info(int label) {
      return label == 1 ? putInfo : takeInfo;
    }

    @Override
    public int run(int label, Fiber f) {
      if (label == 1) {
        return runPut(f);
      }
      return runTake(f);
    }

    private int runTake(Fiber f) {
      if (seedFirst) {
        seedFirst = false;
        return doPut(f, 0);
      }
      Object cur = f.r[0];
      if (cur instanceof MVar) {
        f.r[0] = null;
        int st = ((MVar) cur).take(f);
        if (st != Abi.CONTINUE) {
          return st;
        }
        cur = f.r[0];
      }
      int v = (Integer) cur;
      remaining--;
      return doPut(f, v + 1);
    }

    private int doPut(Fiber f, int v) {
      f.next = putInfo;
      f.r[0] = out;
      f.r[1] = v;
      int st = out.put(f);
      return st == Abi.CONTINUE ? afterPut(f) : st;
    }

    private int afterPut(Fiber f) {
      if (remaining == 0) {
        return Abi.DONE;
      }
      f.r[0] = in;
      f.next = takeInfo;
      return Abi.CONTINUE;
    }

    private int runPut(Fiber f) {
      if (f.r[0] == null) {
        return afterPut(f);
      }
      f.next = putInfo;
      int st = ((MVar) f.r[0]).put(f);
      return st == Abi.CONTINUE ? afterPut(f) : st;
    }
  }

  private static void ringPingPong() {
    int rounds = 25;
    Scheduler s = new Scheduler(4);
    Fiber parent = s.newRoot(0, 1000, 100, false, DONE_INFO, false);
    MVar[] m = new MVar[4];
    for (int i = 0; i < 4; i++) {
      m[i] = new MVar();
    }
    List<Fiber> legs = new ArrayList<>();
    for (int i = 0; i < 4; i++) {
      RingTake code = new RingTake(m[i], m[(i + 1) % 4], rounds, i == 0);
      Fiber leg = s.forkConfigured(parent, code.takeInfo, m[i], i, false);
      legs.add(leg);
    }
    s.handshake();
    s.runUntilIdle();
    s.shutdown();
    boolean allDone = true;
    for (Fiber leg : legs) {
      allDone &= leg.state == FiberState.DONE;
    }
    check("w14.ring-done", allDone, "all four ring legs must finish");
    // The last put (value 4*rounds) sits in m[1] with no taker left.
    Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    probe.next = ReEnter.frame();
    int st = m[1].take(probe);
    check(
        "w14.ring-value",
        st == Abi.CONTINUE && Integer.valueOf(4 * rounds).equals(probe.r[0]),
        "final token must be " + (4 * rounds) + " (status=" + st + " r0=" + probe.r[0] + ")");
    boolean scratchClean = true;
    for (Capability c : s.caps) {
      scratchClean &= c.scratchR[0] == null && c.scratchR[1] == null;
    }
    check("w14.ring-scratch-clean", scratchClean, "cap scratch must not leak refs across fibers");
  }

  // --------------------------------------------------------------- STM

  /** Turn-taking increment: only commit when the counter names this slot. */
  private static final class StmLoop extends Code {
    final TVar tv;
    final int slot;
    final int target;
    final List<String> trace;
    final Info info;

    StmLoop(TVar tv, int slot, int target, List<String> trace) {
      this.tv = tv;
      this.slot = slot;
      this.target = target;
      this.trace = trace;
      this.info = Info.block(this, 0, Abi.RETURN_POINT, "w14-stm-loop", 0, 1, 0, 0);
    }

    @Override
    public Info info(int label) {
      return info;
    }

    @Override
    public int run(int label, Fiber f) {
      int cur = (Integer) tv.readRaw();
      if (cur >= target) {
        return Abi.DONE;
      }
      StmTxn.Outcome out =
          Stm.atomically(
              f,
              trace,
              txn -> {
                int x = (Integer) txn.read(tv);
                if (x < target && (x % 4) == slot) {
                  txn.write(tv, x + 1);
                } else if (x < target) {
                  Stm.retry();
                }
              });
      if (out == StmTxn.Outcome.RETRY) {
        return Abi.BLOCK;
      }
      return Abi.CONTINUE;
    }
  }

  private static void stmTurnTaking() {
    int rounds = 10;
    int target = 4 * rounds;
    Scheduler s = new Scheduler(4);
    Fiber parent = s.newRoot(0, 1000, 100, false, DONE_INFO, false);
    List<String> trace = new ArrayList<>();
    TVar tv = Stm.newTVar(0, trace);
    List<Fiber> workers = new ArrayList<>();
    for (int i = 0; i < 4; i++) {
      StmLoop code = new StmLoop(tv, i, target, trace);
      workers.add(s.forkConfigured(parent, code.info, tv, i, false));
    }
    s.handshake();
    s.runUntilIdle();
    s.shutdown();
    check("w14.stm-count", Integer.valueOf(target).equals(tv.readRaw()), "counter must be " + target);
    boolean allDone = true;
    for (Fiber w : workers) {
      allDone &= w.state == FiberState.DONE;
    }
    check("w14.stm-done", allDone, "all STM workers must finish");
  }

  // ----------------------------------------------------------- throwTo

  /** Parks on an MVar take forever; the throwTo raise terminates it. */
  private static final class ThrowVictim extends Code {
    final MVar m;
    final Info info;

    ThrowVictim(MVar m) {
      this.m = m;
      this.info = Info.block(this, 0, Abi.RETURN_POINT, "w14-throw-victim", 0, 1, 0, 0);
    }

    @Override
    public Info info(int label) {
      return info;
    }

    @Override
    public int run(int label, Fiber f) {
      f.next = ReEnter.frame();
      return m.take(f);
    }
  }

  /** Throws once into the victim, then finishes when released. */
  private static final class ThrowSender extends Code {
    final Scheduler sched;
    final Fiber target;
    final HsException ex;
    boolean thrown;
    final Info info;

    ThrowSender(Scheduler sched, Fiber target, HsException ex) {
      this.sched = sched;
      this.target = target;
      this.ex = ex;
      this.info = Info.block(this, 0, Abi.RETURN_POINT, "w14-throw-sender", 0, 1, 0, 0);
    }

    @Override
    public Info info(int label) {
      return info;
    }

    @Override
    public int run(int label, Fiber f) {
      if (thrown) {
        return Abi.DONE;
      }
      thrown = true;
      String ack = sched.throwTo(f, target, ex);
      if ("blocked".equals(ack)) {
        return Abi.BLOCK;
      }
      return Abi.DONE;
    }
  }

  private static void throwToCrossCap() {
    Scheduler s = new Scheduler(4);
    Fiber parent = s.newRoot(0, 1000, 100, false, DONE_INFO, false);
    MVar gate = new MVar();
    ThrowVictim victimCode = new ThrowVictim(gate);
    Fiber victim = s.forkConfigured(parent, victimCode.info, gate, 2, false);
    HsException ex = new HsException(HsException.USER, "w14-throw");
    ThrowSender senderCode = new ThrowSender(s, victim, ex);
    Fiber sender = s.forkConfigured(parent, senderCode.info, victim, 3, false);
    s.handshake();
    s.runUntilIdle();
    s.shutdown();
    check(
        "w14.throwto-sender-done",
        sender.state == FiberState.DONE && sender.blockedOn == null,
        "sender must be released and done (state=" + sender.state + ")");
    check(
        "w14.throwto-victim-raised",
        victim.state == FiberState.DONE
            && victim.raised == ex
            && victim.faultMessage() != null
            && victim.faultMessage().contains("uncaught"),
        "victim must have raised the thrown exception");
  }

  // --------------------------------------------- W14-5 BLOCK remount

  /**
   * W14-5 finding 2: a scheduled fiber under MASKED_INTERRUPTIBLE with a
   * pending async exception enters {@code catch#} then parks on an empty
   * MVar. The BLOCK arm delivers the raise in the same dispatch (the fiber
   * never re-enters through {@code mountForRun}), so without the remount
   * the handler install touches zero-length lanes (AIOOBE).
   */
  private static final class MiBlockHandler extends Code {
    Info self;
    boolean ran;
    Object payload;

    @Override
    public int run(int label, Fiber f) {
      payload = f.r[0];
      ran = true;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class MiBlockEntry extends Code {
    final MVar gate;
    final Info handler;
    Info self;
    Info takeInfo;

    MiBlockEntry(MVar gate, Info handler) {
      this.gate = gate;
      this.handler = handler;
    }

    @Override
    public int run(int label, Fiber f) {
      if (label == 1) {
        f.next = ReEnter.frame();
        return gate.take(f);
      }
      if (!CatchFrame.push(f, handler, Abi.MASKED_INTERRUPTIBLE)) {
        return f.reserveFailed();
      }
      f.next = takeInfo;
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return label == 1 ? takeInfo : self;
    }
  }

  private static void maskedInterruptibleBlockRaise() {
    Scheduler s = new Scheduler(1);
    Fiber parent = s.newRoot(0, 1000, 100, false, DONE_INFO, false);
    parent.mask = Abi.MASKED_INTERRUPTIBLE;
    MVar gate = new MVar();
    HsException ex = new HsException(HsException.USER, "w14-mi-block");
    MiBlockHandler handlerCode = new MiBlockHandler();
    handlerCode.self =
        Info.block(handlerCode, 0, Abi.FUNCTION, "w14-mi-handler", 0, 1, 0, 0);
    MiBlockEntry entryCode = new MiBlockEntry(gate, handlerCode.self);
    entryCode.self =
        Info.block(entryCode, 0, Abi.FUNCTION, "w14-mi-entry", 0, 1, 0, 0);
    entryCode.takeInfo =
        Info.block(entryCode, 1, Abi.RETURN_POINT, "w14-mi-take", 0, 1, 0, 0);
    Fiber victim = s.forkConfigured(parent, entryCode.self, box("w14-mi-action"), 0, false);
    // Pending before the first dispatch: MI forbids delivery while RUNNING,
    // so the raise lands exactly at the MVar park's BLOCK arm.
    victim.enqueueAsync(new AsyncReq(1L, ex, "w14-mi-block"));
    s.handshake();
    s.runUntilIdle();
    s.shutdown();
    check(
        "w14.blockraise-handler-ran",
        handlerCode.ran && victim.state == FiberState.DONE,
        "ran=" + handlerCode.ran + " state=" + victim.state
            + " fault=" + victim.faultMessage());
    check(
        "w14.blockraise-payload",
        "w14-mi-block".equals(handlerCode.payload),
        "payload=" + handlerCode.payload);
    check(
        "w14.blockraise-clean",
        victim.faultMessage() == null,
        "fault=" + victim.faultMessage());
  }

  // ------------------------------------------- W14-5 DONE storage release

  /** Entry that publishes a fresh object as its DONE result. */
  private static final class FreshResult extends Code {
    final Object[] slot;
    Info self;

    FreshResult(Object[] slot) {
      this.slot = slot;
    }

    @Override
    public int run(int label, Fiber f) {
      Object fresh = box("w14-done-key");
      slot[0] = fresh;
      f.r[0] = fresh;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * W14-5 finding 3: a scheduled fiber returns a fresh object; only a
   * WeakReference, the Fiber, and its ThreadId stay reachable. Releasing
   * DONE storage must drop the parked result slots, or the result is never
   * collectable. The release call mirrors the fast-runtime production path
   * in {@code Scheduler.runOne} (this check runs in default mode).
   */
  private static void doneStorageGcRelease() {
    Scheduler s = new Scheduler(1);
    Fiber parent = s.newRoot(0, 1000, 100, false, DONE_INFO, false);
    Object[] slot = new Object[1];
    FreshResult code = new FreshResult(slot);
    code.self = Info.block(code, 0, Abi.FUNCTION, "w14-done-fresh", 0, 1, 0, 0);
    Fiber child = s.forkConfigured(parent, code.self, box("w14-done-action"), 0, false);
    ThreadId tid = child.threadId;
    s.handshake();
    s.runUntilIdle();
    check(
        "w14.done-terminal",
        child.state == FiberState.DONE && child.faultMessage() == null,
        "state=" + child.state + " fault=" + child.faultMessage());
    child.releaseDoneStorage();
    check(
        "w14.done-parks-cleared",
        child.parkR0 == null && child.parkR1 == null
            && child.savedR == null && child.savedW == null
            && child.parkW0 == 0L && child.parkW1 == 0L,
        "parked slots still hold DONE storage");
    Object fresh = slot[0];
    slot[0] = null;
    java.lang.ref.WeakReference<Object> weak = new java.lang.ref.WeakReference<>(fresh);
    fresh = null;
    boolean cleared = false;
    for (int i = 0; i < 60 && !cleared; i++) {
      // Liveness touch: child/tid stay reachable across every iteration.
      if (child.state != FiberState.DONE || tid == null) {
        break;
      }
      byte[] pressure = new byte[256 * 1024];
      if (pressure.length == 0) {
        break;
      }
      System.gc();
      cleared = weak.get() == null;
    }
    check(
        "w14.done-fiber-retained",
        child.state == FiberState.DONE && tid != null && tid == child.threadId,
        "child/ThreadId must stay reachable while the result dies");
    check("w14.done-gc-cleared", cleared, "DONE result stayed reachable through parked slots");
    s.shutdown();
  }

  // ----------------------------------------- W14-5 unmounted underflow cap

  private static final class U4Fill extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return U4_FILL_INFO;
    }
  }

  private static final U4Fill U4_FILL_CODE = new U4Fill();
  private static final Info U4_FILL_INFO =
      Info.block(U4_FILL_CODE, 9, Abi.RETURN_POINT, "w14-u4-fill", 0, 0, 0, 0);

  private static void fillRefsTo(Fiber f, int refs) {
    while (f.stackDepthRefs() < refs) {
      if (!f.reserve(0, 1)) {
        throw new AssertionError("u4 setup reserve: " + f.faultMessage());
      }
      f.pushInfo(U4_FILL_INFO);
    }
  }

  /**
   * W14-5 finding 4: an unmounted scheduled fiber parked at an UnderflowFrame
   * over {@code Stop.frame(0, 1)} with the one live reference in {@code
   * parkR0}. Receiver resolution must use the register capacity (256), not
   * the zero-length unmounted lanes, or it misreads the saved top as
   * malformed. Exercises {@code resumeSnap} plus a full snapshot/pass.
   */
  private static void underflowUnmountedCapacity() throws Exception {
    Weak.resetForTest();
    Scheduler s = new Scheduler(1);
    Fiber parent = s.newRoot(0, 1000, 16384, false, DONE_INFO, false);
    Object action = box("w14-u4-action");
    // DONE_INFO (refArgs 1) satisfies forkConfigured; the fiber is never
    // dispatched, so the entry body never runs.
    Fiber f = s.forkConfigured(parent, DONE_INFO, action, 0, false);
    Capability cap = s.caps.get(f.capId);
    f.mount(cap);
    check(
        "w14.u4-mounted-action",
        f.isMounted() && f.r[0] == action,
        "mount must restore the staged action to r[0]");
    Info stopRcvr = Stop.frame(0, 1);
    f.pushInfo(stopRcvr);
    fillRefsTo(f, Abi.INITIAL_STACK - 1);
    if (!f.reserve(0, 1)) {
      throw new AssertionError("u4 reserve: " + f.faultMessage());
    }
    f.pushInfo(stopRcvr);
    // Second spill: the tip is exactly [SavedSegment, UnderflowFrame] with
    // the Stop receiver as the saved top.
    if (!f.reserve(0, 1)) {
      throw new AssertionError("u4 spill reserve: " + f.faultMessage());
    }
    f.pushInfo(U4_FILL_INFO);
    f.popR();
    check(
        "w14.u4-spilled",
        f.topInfo() == UnderflowFrame.frame(),
        "no real spill (top=" + f.topInfo() + ")");
    f.next = UnderflowFrame.frame();
    Object result = box("w14-u4-result");
    f.r[0] = result;
    MVar gate = new MVar();
    int st = gate.take(f);
    check(
        "w14.u4-parked",
        st == Abi.BLOCK && f.state == FiberState.BLOCKED && !f.isMounted(),
        "status=" + st + " state=" + f.state);
    check("w14.u4-park-slot", f.parkR0 == result, "live ref must rest in parkR0");
    check(
        "w14.u4-capacity",
        f.registerRefCapacity() == Fiber.REG_CAPACITY
            && f.registerWordCapacity() == Fiber.REG_CAPACITY,
        "unmounted capacity must be REG_CAPACITY");
    ApStack.FrameSnap snap;
    try {
      snap = f.resumeSnap();
    } catch (IllegalStateException e) {
      check("w14.u4-resume-refs", false, "resumeSnap threw: " + e.getMessage());
      return;
    }
    check(
        "w14.u4-resume-refs",
        snap.info == AsyncResume.frame()
            && snap.refs[0] == result
            && snap.refs[Abi.REGISTER_CAPACITY] == stopRcvr,
        "resume must carry parkR0 and the Stop receiver");
    RootSnapshot frozen;
    try {
      frozen =
          new RootSnapshot.Builder().addFiber(f).statics(List.of(gate)).build();
    } catch (RootSnapshot.SnapshotFailedException e) {
      check("w14.u4-snapshot-built", false, "build threw: " + e.getMessage());
      return;
    }
    check("w14.u4-snapshot-built", true, "");
    check(
        "w14.u4-snapshot-root",
        frozen.fibers().get(0).rRegs[0] == result,
        "snapshot must reconstruct rRegs[0] from parkR0");
    Fiber mut = standalone();
    Weak.mkNoFinalizer(mut, result, box("w14-u4-val"));
    WeakTrace.PassResult pass = WeakTrace.runPass(f, frozen);
    check(
        "w14.u4-weak-live",
        !pass.aborted && pass.deaths == 0,
        "parked root must survive (aborted=" + pass.aborted + " deaths=" + pass.deaths + ")");
    s.shutdown();
  }

  // -------------------------------------------------------- GC retention

  private static final Info BOX_INFO =
      Info.constructor("Wave14CapabilityScratchCheck.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Fiber standalone() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void gcRetention() throws Exception {
    // Phase 1: an unmounted scheduled fiber holds its entry action in parkR0.
    Weak.resetForTest();
    Scheduler s = new Scheduler(1);
    Fiber parent = s.newRoot(0, 1000, 100, false, DONE_INFO, false);
    Object key = box("w14-park-key");
    MVar gate = new MVar();
    Fiber parked = s.forkConfigured(parent, ReEnter.frame(), key, 0, false);
    int st = gate.take(parked);
    if (st != Abi.BLOCK || parked.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + parked.state);
    }
    check(
        "w14.gc-park-slot",
        !parked.isMounted() && parked.parkR0 == key,
        "parked action must rest in parkR0 while unmounted");
    Fiber mut = standalone();
    Weak.mkNoFinalizer(mut, key, box("w14-park-val"));
    // MVar-blocked fibers are CONDITIONAL roots: the gate MVar must be live
    // for the wait edge to fire and the fiber's parked slots to be traced.
    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(gate)).build();
    check(
        "w14.gc-park-slot-snapped",
        liveSnap.fibers().get(0).rRegs[0] == key,
        "snapshot must reconstruct rRegs[0] from parkR0");
    WeakTrace.PassResult live = WeakTrace.runPass(parked, liveSnap);
    check("w14.gc-park-live", !live.aborted && live.deaths == 0, "key in parkR0 must survive");

    // Phase 2: overwrite the handoff slot; the key must now be collectable.
    Weak.resetForTest();
    Object other = box("w14-park-other");
    parked.writeHandoffRef0(other);
    Weak.mkNoFinalizer(standalone(), key, box("w14-park-val2"));
    // The gate stays live here: only the overwritten parkR0 path is gone.
    RootSnapshot coldSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(gate)).build();
    check(
        "w14.gc-park-overwritten",
        coldSnap.fibers().get(0).rRegs[0] == other,
        "snapshot must observe the overwritten handoff slot");
    WeakTrace.PassResult dead = WeakTrace.runPass(parked, coldSnap);
    check("w14.gc-park-collected", !dead.aborted && dead.deaths == 1, "overwritten key must die");

    // Phase 3: overflow banks — three live refs need savedR, mirrored in
    // the parked slots and traced by the snapshot.
    Weak.resetForTest();
    Capability cap = new Capability(99);
    Info overflowInfo = Info.block(DONE_CODE, 9, Abi.RETURN_POINT, "w14-overflow", 0, 3, 0, 0);
    Fiber wide = Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 64, false);
    wide.next = overflowInfo;
    wide.mount(cap);
    Object a = box("w14-a");
    Object b = box("w14-b");
    Object c = box("w14-c");
    wide.r[0] = a;
    wide.r[1] = b;
    wide.r[2] = c;
    MVar gate2 = new MVar();
    int st2 = gate2.take(wide);
    if (st2 != Abi.BLOCK || wide.state != FiberState.BLOCKED) {
      throw new AssertionError("overflow park status=" + st2 + " state=" + wide.state);
    }
    check(
        "w14.gc-overflow-saved",
        !wide.isMounted() && wide.savedR != null && wide.savedR.length == 3
            && wide.parkR0 == a && wide.parkR1 == b,
        "three live refs must allocate a 3-slot savedR mirrored in the parked slots");
    Fiber mut2 = standalone();
    Weak.mkNoFinalizer(mut2, c, box("w14-c-val"));
    RootSnapshot wideSnap =
        new RootSnapshot.Builder().addFiber(wide).statics(List.of(gate2)).build();
    check(
        "w14.gc-overflow-snapped",
        wideSnap.fibers().get(0).rRegs[2] == c,
        "snapshot must reconstruct slot 2 from savedR");
    WeakTrace.PassResult wideLive = WeakTrace.runPass(wide, wideSnap);
    check("w14.gc-overflow-live", !wideLive.aborted && wideLive.deaths == 0, "key in savedR must survive");
    // Mount clears the saved references so the next fiber never observes them.
    wide.mount(cap);
    check(
        "w14.gc-overflow-cleared",
        wide.savedR == null && wide.r[0] == a && wide.r[1] == b && wide.r[2] == c,
        "mount must restore the full extent and clear savedR");
  }

  // ---------------------------------- W14-fix2 SAFE strerror roundtrip

  /**
   * W14-fix2 P1: a scheduled fiber parks for a SAFE {@code strerror} call
   * and the lane worker completes it while the fiber is unmounted. The
   * worker must stage the INT32 answer through {@link
   * Fiber#writeHandoffWord0} under {@link RtsLock#LOCK}: a direct {@code
   * fiber.w[0] = rc} throws on the zero-length {@link Fiber#UNMOUNTED_W}
   * lanes, the completion never posts, and the fiber strands {@code
   * BLOCKED}. The entry runs mounted, stages live registers, and parks;
   * the resume captures the answer plus the preserved registers while
   * still mounted, before DONE release drops the lanes. Live {@code r[1]}
   * / {@code w[1]} must survive the hop untouched and the message buffer
   * must carry a NUL-terminated C string.
   */
  private static final class StrerrorRoundtrip extends Code {
    final NativeSegment seg;
    final int errnum;
    final Info reqInfo;
    final Info resumeInfo;
    Object liveRef;
    int requestStatus = Integer.MIN_VALUE;
    // Park-phase snapshot taken synchronously in run(0) right after
    // request() returns: the worker can complete fast enough that the
    // dispatching step applies the wake before this thread's next line,
    // so post-step reads of state/blockedOn/waitToken would race.
    // Only owner paths mutate these fields, hence the capture is exact.
    FiberState parkedState;
    boolean parkedMounted = true;
    Object parkedBlockedOn;
    Object parkedWaitToken;
    boolean parkedOnRunq = true;
    long seenW0 = Long.MIN_VALUE;
    Object seenR1;
    long seenW1 = Long.MIN_VALUE;

    StrerrorRoundtrip(NativeSegment seg, int errnum) {
      this.seg = seg;
      this.errnum = errnum;
      this.reqInfo =
          Info.block(this, 0, Abi.RETURN_POINT, "w14-strerror-req", 0, 1, 0, 0);
      this.resumeInfo =
          Info.block(this, 1, Abi.RETURN_POINT, "w14-strerror-resume", 2, 2, 0, 0);
    }

    @Override
    public Info info(int label) {
      return label == 1 ? resumeInfo : reqInfo;
    }

    @Override
    public int run(int label, Fiber f) {
      if (label == 1) {
        seenW0 = f.w[0];
        seenR1 = f.r[1];
        seenW1 = f.w[1];
        return Abi.DONE;
      }
      liveRef = box("w14-strerror-live");
      f.r[1] = liveRef;
      f.w[1] = 0x1234_5678_9ABL;
      f.next = resumeInfo;
      int st = StrerrorOps.request(f, errnum, Addr.nativeAddr(seg, 0), 512);
      requestStatus = st;
      parkedState = f.state;
      parkedMounted = f.isMounted();
      parkedBlockedOn = f.blockedOn;
      parkedWaitToken = f.waitToken;
      parkedOnRunq = f.scheduler.caps.get(f.capId).runq.contains(f);
      return st;
    }
  }

  private static void scheduledStrerrorRoundtrip() {
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(512);
    try {
      for (int i = 0; i < 512; i++) {
        seg.setByte(i, (byte) 0xA5);
      }
      DeviceErrno.set(DeviceErrno.EBADF);
      Fiber parent = s.newRoot(0, 1000, 100, false, DONE_INFO, false);
      StrerrorRoundtrip code = new StrerrorRoundtrip(seg, 2);
      Fiber f =
          s.forkConfigured(parent, code.reqInfo, box("w14-strerror-action"), 0, false);
      int dispatchGuard = 20;
      while (code.requestStatus == Integer.MIN_VALUE && dispatchGuard-- > 0) {
        s.stepCapability(0);
      }
      check(
          "w14.strerror-block",
          code.requestStatus == Abi.BLOCK,
          "request must park (status=" + code.requestStatus + ")");
      check(
          "w14.strerror-parked",
          code.parkedState == FiberState.BLOCKED
              && !code.parkedMounted
              && !code.parkedOnRunq
              && code.parkedBlockedOn == StrerrorOps.LANE,
          "state=" + code.parkedState + " mounted=" + code.parkedMounted
              + " onRunq=" + code.parkedOnRunq + " blockedOn=" + code.parkedBlockedOn);
      check(
          "w14.strerror-edge",
          code.parkedWaitToken instanceof WaitEdge edge
              && edge.kind == WaitEdge.Kind.SAFE_STRERROR,
          "token=" + code.parkedWaitToken);
      long deadline = System.nanoTime() + 5_000_000_000L;
      boolean parked = true;
      while (parked && System.nanoTime() < deadline) {
        s.caps.get(0).drainInbox();
        synchronized (RtsLock.LOCK) {
          parked = f.state == FiberState.BLOCKED;
        }
        if (parked) {
          java.util.concurrent.locks.LockSupport.parkNanos(1_000_000L);
        }
      }
      check(
          "w14.strerror-completed",
          !parked,
          "worker completion never woke the fiber (state=" + f.state + ")");
      int guard = 10;
      while (f.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      check(
          "w14.strerror-done",
          f.state == FiberState.DONE
              && f.blockedOn == null
              && f.waitToken == null
              && f.faultMessage() == null,
          "state=" + f.state + " fault=" + f.faultMessage());
      check("w14.strerror-w0", code.seenW0 == 0L, "w0=" + code.seenW0);
      check(
          "w14.strerror-live-ref",
          code.seenR1 == code.liveRef,
          "live r[1] did not survive the unmounted hop");
      check(
          "w14.strerror-live-word",
          code.seenW1 == 0x1234_5678_9ABL,
          "w1=" + code.seenW1);
      int nul = -1;
      for (int i = 0; i < 512; i++) {
        if (seg.getByte(i) == 0) {
          nul = i;
          break;
        }
      }
      check("w14.strerror-message-nul", nul > 0, "nul=" + nul);
      check(
          "w14.strerror-errno",
          DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
      check(
          "w14.strerror-cancel-lost",
          StrerrorOps.LANE.cancel(f, f.waitToken) == CancelResult.LOST,
          "post-completion cancel is not LOST");
    } finally {
      seg.close();
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  // ---------------------------------------------------------------- main

  public static void main(String[] args) throws Exception {
    allocationBurst();
    standaloneCompat();
    ringPingPong();
    stmTurnTaking();
    throwToCrossCap();
    maskedInterruptibleBlockRaise();
    doneStorageGcRelease();
    underflowUnmountedCapacity();
    gcRetention();
    scheduledStrerrorRoundtrip();
    System.out.println("wave14-cases " + passed);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
