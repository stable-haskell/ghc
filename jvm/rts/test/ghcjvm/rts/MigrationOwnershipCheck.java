// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.lang.management.ThreadInfo;
import java.lang.management.ThreadMXBean;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * D-015 migration-ownership regression check (REGRESSION author, bounded, source-only).
 *
 * <p>Companion to {@link PostToOwnerMigrationCheck} (DO NOT MODIFY that file;
 * only its harness idioms — ThreadMXBean gate, bounded joins outside the lock
 * with primary-failure preservation — are reused here). This check owns the
 * migration side: a {@link Scheduler#migrate} request must commit at the owner
 * boundary, never mid-dispatch, and every wake must still apply exactly once
 * to the current owner.
 *
 * <p>Witnesses: (a) executing-code migrate leaves cap/runq unchanged while the
 * body runs; (b) pause after production {@code takeNext}, migrate, then finish
 * the owner step through the same production phases (no reimplementation);
 * (c) migrate requested from a {@link Blocker#cancel} callback inside the
 * post-return drain after the D-014 marker clears (the {@code finally} at the
 * end of dispatch runs before that drain); (d) a blocker-forced poll/apply
 * interleave (apply of M0 migrates, M1 forwards) plus a second post proving
 * complete apply, order, and exact counts; (e) two destinations commit in
 * request order, a moved head stays pending while another owner is active
 * until owners drain it, and a concurrent cross-cap post still completes
 * within bound with exact counts (liveness only — never a lock-freedom
 * proof); (f) controls: idle-queued, BLOCKED exact-token stale/live,
 * DONE refusal, caught-Exception settlement without sticky abort,
 * escaping-Error identity without invented cleanup.
 *
 * <p><b>Execution status: UNRUN.</b> Source only; never compiled or executed
 * here (no javac/java/Nix/build/test/run in this slice). Milestone prediction
 * (UNRUN, claims no discrimination): on the old 6ade sources the
 * executing/dequeued migration witnesses (a)/(b) FAIL — migrate applies
 * synchronously mid-dispatch, so the destination run queue gains a duplicate
 * entry while the source still executes it; on the corrected production they
 * PASS. The actual RED/GREEN runs are both UNRUN until Root admits them.
 */
public final class MigrationOwnershipCheck {
  private MigrationOwnershipCheck() {}

  private static final long WAIT_MILLIS = 2_000;
  private static final int GATE_DEPTH = 16;
  private static final ThreadMXBean THREADS = ManagementFactory.getThreadMXBean();

  private static void check(String name, boolean condition, String detail) {
    if (!condition) {
      throw new AssertionError(name + ": " + detail);
    }
  }

  /** Prewarm monitor + post paths so bounded gates measure the interleave. */
  private static void prewarmMonitorAndPost() {
    THREADS.getThreadInfo(Thread.currentThread().threadId(), GATE_DEPTH);
    Scheduler warm = new Scheduler(1);
    Fiber f = warm.newFiber(0);
    warm.postToOwner(f, new MessageWakeup(f, new Object()));
  }

  /** True only for a {@code Scheduler.postToOwner} frame on the stack. */
  private static boolean hasPostToOwnerFrame(ThreadInfo info) {
    for (StackTraceElement frame : info.getStackTrace()) {
      if (frame.getClassName().equals(Scheduler.class.getName())
          && frame.getMethodName().equals("postToOwner")) {
        return true;
      }
    }
    return false;
  }

  /**
   * True only while the poster is BLOCKED on the exact {@link RtsLock#LOCK}
   * identity owned by this thread AND inside {@code postToOwner}. Early
   * completion returns false (caller fails it); BLOCKED anywhere else fails
   * loudly; the bounded deadline throws. No sleeps, no private JVM API.
   */
  private static boolean awaitPostGateOrCompletion(Thread poster, CountDownLatch completed) {
    long deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(WAIT_MILLIS);
    for (;;) {
      ThreadInfo info = THREADS.getThreadInfo(poster.threadId(), GATE_DEPTH);
      if (info != null && info.getThreadState() == Thread.State.BLOCKED) {
        boolean owned = info.getLockOwnerId() == Thread.currentThread().threadId();
        boolean locked = info.getLockInfo() != null
            && info.getLockInfo().getIdentityHashCode() == System.identityHashCode(RtsLock.LOCK);
        if (owned && locked && hasPostToOwnerFrame(info)) {
          return true;
        }
        throw new AssertionError("post gate: poster BLOCKED at wrong monitor/site"
            + " lock=" + info.getLockInfo()
            + " owner=" + info.getLockOwnerId());
      }
      if (completed.getCount() == 0) {
        return false;
      }
      if (System.nanoTime() >= deadline) {
        throw new AssertionError("post gate: poster neither reached RtsLock.LOCK nor completed");
      }
      Thread.yield();
    }
  }

  /** Join only after releasing the gate, preserving poster -&gt; gate lock order. */
  private static void joinBounded(Thread poster) throws InterruptedException {
    poster.join(WAIT_MILLIS);
    if (poster.isAlive()) {
      poster.interrupt();
      throw new AssertionError(poster.getName() + " exceeded bounded join");
    }
  }

  private static int runqOccurrences(Scheduler s, int cap, Fiber f) {
    synchronized (RtsLock.LOCK) {
      int n = 0;
      for (Fiber g : s.caps.get(cap).runq) {
        if (g == f) {
          n++;
        }
      }
      return n;
    }
  }

  private static List<String> traceSnapshot(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      return new ArrayList<>(s.trace);
    }
  }

  private static int countPrefix(List<String> trace, String prefix) {
    int n = 0;
    for (String line : trace) {
      if (line.startsWith(prefix)) {
        n++;
      }
    }
    return n;
  }

  private static int indexOf(List<String> trace, String infix) {
    for (int i = 0; i < trace.size(); i++) {
      if (trace.get(i).contains(infix)) {
        return i;
      }
    }
    return -1;
  }

  private static void unbindQuietly(Scheduler s, int cap) {
    try {
      s.unbindCarrier(cap);
    } catch (RuntimeException ignored) {
      // Already unbound; bindings stay clean either way.
    }
  }

  // ---- test-local executing bodies (precedent: BlackholeApStackRaceCheck ConstBody) ----

  /** Counts executions, then returns DONE. */
  private static final class DoneBody extends Code {
    final AtomicInteger executions = new AtomicInteger();
    final Info self = Info.thunk(this, 0, "mig-own-done");

    @Override
    public int run(int label, Fiber f) {
      executions.incrementAndGet();
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Stays inside Dispatcher.run until released (latch variant, bounded wait). */
  private static final class GateBody extends Code {
    final AtomicInteger executions = new AtomicInteger();
    final CountDownLatch entered = new CountDownLatch(1);
    final CountDownLatch release = new CountDownLatch(1);
    final Info self = Info.thunk(this, 0, "mig-own-gate");

    @Override
    public int run(int label, Fiber f) {
      executions.incrementAndGet();
      entered.countDown();
      try {
        if (!release.await(WAIT_MILLIS, TimeUnit.MILLISECONDS)) {
          return f.fault("mig-own-gate: release timeout");
        }
      } catch (InterruptedException interrupted) {
        Thread.currentThread().interrupt();
        return f.fault("mig-own-gate: interrupted");
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Throws a caught-by-runOne Exception (carrier-loop fault leg). */
  private static final class ThrowingBody extends Code {
    final Info self = Info.thunk(this, 0, "mig-own-throw");

    @Override
    public int run(int label, Fiber f) {
      throw new RuntimeException("mig-own-boom");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body that handles its own exception and settles normally (no escape). */
  private static final class CatchingBody extends Code {
    final Info self = Info.thunk(this, 0, "mig-own-catch");

    @Override
    public int run(int label, Fiber f) {
      try {
        throw new RuntimeException("mig-own-inner");
      } catch (RuntimeException expected) {
        return Abi.DONE;
      }
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Test lane whose owner-wake unlink requests a migrate from inside the
   * existing {@link Blocker#cancel} callback (one-shot). Uses only the
   * production {@link Scheduler#migrate} seam — no production hooks.
   */
  private static final class MigratingLane implements Blocker {
    final Scheduler sched;
    final int dest;
    int cancels;
    Object lastToken;
    boolean migrated;

    MigratingLane(Scheduler sched, int dest) {
      this.sched = sched;
      this.dest = dest;
    }

    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {}

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      cancels++;
      lastToken = token;
      if (!migrated) {
        migrated = true;
        sched.migrate(fiber, dest);
      }
      return CancelResult.REMOVED;
    }
  }

  private static Object parkOnLane(Scheduler s, Fiber f, MigratingLane lane) {
    f.next = ReEnter.frame();
    WaitEdge edge =
        new WaitEdge(WaitEdge.Kind.TIMER, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, lane, f, 0L);
    synchronized (RtsLock.LOCK) {
      return Fiber.park(f, lane, edge);
    }
  }

  /**
   * (a) Executing-code migrate: while the body runs inside
   * {@code Dispatcher.run} on cap0, a migrate request must leave cap and both
   * run queues unchanged until the owner boundary; the destination must never
   * execute or duplicate the fiber. Owned stepper thread + latch variant.
   */
  private static void executingMigrate() throws InterruptedException {
    prewarmMonitorAndPost();
    Scheduler s = new Scheduler(2);
    Fiber f = s.newFiber(0);
    GateBody body = new GateBody();
    f.next = body.self;
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread stepper = new Thread(() -> {
      try {
        s.stepCapability(0);
      } catch (Throwable thrown) {
        failure.set(thrown);
      } finally {
        unbindQuietly(s, 0);
      }
    }, "mig-own-stepper");
    stepper.setDaemon(true);
    stepper.start();
    check("body entered dispatch",
        body.entered.await(WAIT_MILLIS, TimeUnit.MILLISECONDS), "latch");
    synchronized (RtsLock.LOCK) {
      check("executing cap still 0", f.capId == 0, "capId=" + f.capId);
      check("executing off dest runq", runqOccurrences(s, 1, f) == 0, "duplicated");
    }
    // The release must fire even when the migration assertions below fail
    // (RED run): the stepper is an owned daemon with a bounded wait, and the
    // gate failure stays primary.
    try {
      s.migrate(f, 1);
      synchronized (RtsLock.LOCK) {
        check("migrate during dispatch leaves cap", f.capId == 0, "capId=" + f.capId);
        check("migrate during dispatch leaves source runq",
            runqOccurrences(s, 0, f) == 0, "requeued on source");
        check("migrate during dispatch leaves dest runq",
            runqOccurrences(s, 1, f) == 0, "executed/duplicated on dest");
      }
    } finally {
      body.release.countDown();
    }
    try {
      joinBounded(stepper);
    } finally {
      unbindQuietly(s, 1);
    }
    check("stepper clean", failure.get() == null, String.valueOf(failure.get()));
    check("single execution", body.executions.get() == 1, "n=" + body.executions.get());
    check("fiber DONE", f.state == FiberState.DONE, "state=" + f.state);
    // The destination must have nothing to dispatch: no execution/duplication.
    check("no destination dispatch", !s.stepCapability(1), "dispatched after DONE");
    unbindQuietly(s, 1);
    check("still single execution", body.executions.get() == 1, "n=" + body.executions.get());
    System.out.println("ok migration-ownership executing");
  }

  /**
   * (b) Pause after production {@code takeNext}, migrate, then complete the
   * entire owner step. The adapter below calls ONLY the production activity
   * phases in {@code stepCapability} order (same scope as
   * {@link OwnerStepSession#ownerStep}: {@code pollIngress} →
   * {@code drainOwnerInbox} → {@code takeNext} → {@code resumeStm} →
   * {@code runOne}), wrapped in the one production {@code OwnerActivity} the
   * caller holds across the pause; the migrate therefore defers and the
   * outer exit settles it. No parallel reimplementation of any phase.
   */
  private static Fiber pausedTakeNext(Scheduler s, int cap) {
    s.pollIngress();
    s.drainOwnerInbox(s.caps.get(cap));
    return s.takeNext(s.caps.get(cap));
  }

  private static void finishOwnerStep(Scheduler s, int cap, Fiber f) {
    Capability c = s.caps.get(cap);
    synchronized (RtsLock.LOCK) {
      s.trace.add("run " + f.id + " cap=" + c.id);
    }
    StmTxn.Outcome resumed = s.resumeStm(f);
    if (resumed == StmTxn.Outcome.RETRY) {
      synchronized (RtsLock.LOCK) {
        s.trace.add("block " + f.id);
      }
      return;
    }
    if (resumed == StmTxn.Outcome.COMMITTED
        || resumed == StmTxn.Outcome.ABORTED
        || resumed == StmTxn.Outcome.CONFLICT) {
      s.ready(f);
      return;
    }
    s.runOne(c, f);
  }

  private static void dequeuedMigrate() {
    Scheduler s = new Scheduler(2);
    Fiber f = s.newFiber(0);
    DoneBody body = new DoneBody();
    f.next = body.self;
    s.bindCarrier(0);
    // One production owner-activity scope across the whole pause: the
    // nested drain/runOne phases share it, so the migrate DEFERS instead
    // of committing, and the outer exit settles it. On old sources the
    // request commits immediately, so the still-cap0 assertion is RED.
    OwnerActivity act = OwnerActivity.begin(s, s.caps.get(0));
    try {
      Fiber got = pausedTakeNext(s, 0);
      check("pause dequeued the fiber", got == f, "got=" + got);
      s.migrate(f, 1);
      synchronized (RtsLock.LOCK) {
        check("migrate under activity leaves cap", f.capId == 0, "capId=" + f.capId);
      }
      finishOwnerStep(s, 0, f);
      act.markNormal();
    } finally {
      act.close();
      unbindQuietly(s, 0);
    }
    check("settled migration committed", f.capId == 1, "capId=" + f.capId);
    check("single execution", body.executions.get() == 1, "n=" + body.executions.get());
    check("fiber DONE", f.state == FiberState.DONE, "state=" + f.state);
    synchronized (RtsLock.LOCK) {
      check("source runq clean", runqOccurrences(s, 0, f) == 0, "stale on source");
      check("dest runq clean", runqOccurrences(s, 1, f) == 0, "stale duplicate on dest");
    }
    check("no further dispatch", !s.stepCapability(1), "dispatched after DONE");
    unbindQuietly(s, 1);
    System.out.println("ok migration-ownership dequeued");
  }

  /**
   * (c) Migrate requested from the existing {@link Blocker#cancel} callback
   * while a post-return drain applies a wake AFTER the D-014 marker clears
   * (the dispatch {@code finally} runs before that drain, so no
   * nested/skip-dispatching refusal may appear). Fiber g dispatches to DONE
   * on an owned stepper — DONE has no in-dispatch drain after the body, so
   * the wake, posted only once g is inside its body, is applied solely by
   * the post-return drain — and the lane migrates f mid-apply.
   */
  private static void cancelCallbackMigrate() throws InterruptedException {
    Scheduler s = new Scheduler(2);
    Fiber g = s.newFiber(0);
    GateBody gate = new GateBody();
    g.next = gate.self;
    MigratingLane lane = new MigratingLane(s, 1);
    Fiber f = s.newFiber(0);
    Object token = parkOnLane(s, f, lane);
    check("f parked BLOCKED", f.state == FiberState.BLOCKED, "state=" + f.state);
    Message wake = new MessageWakeup(f, token);
    // Owned stepper dispatches g; the wake is posted only AFTER g is inside
    // its body (past the dispatch-entry drain), and DONE takes no further
    // in-dispatch drain, so the ONLY drain that can apply it is the
    // post-return drain — after the D-014 marker clears in the dispatch
    // finally.
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread stepper = new Thread(() -> {
      try {
        s.stepCapability(0);
      } catch (Throwable thrown) {
        failure.set(thrown);
      } finally {
        unbindQuietly(s, 0);
      }
    }, "mig-own-cancel-stepper");
    stepper.setDaemon(true);
    stepper.start();
    check("g entered dispatch",
        gate.entered.await(WAIT_MILLIS, TimeUnit.MILLISECONDS), "latch");
    try {
      s.postToOwner(f, wake);
    } finally {
      gate.release.countDown();
    }
    joinBounded(stepper);
    check("stepper clean", failure.get() == null, String.valueOf(failure.get()));
    check("g DONE", g.state == FiberState.DONE, "state=" + g.state);
    check("cancel ran once", lane.cancels == 1, "cancels=" + lane.cancels);
    check("cancel saw exact token", lane.lastToken == token, "token=" + lane.lastToken);
    check("f READY", f.state == FiberState.READY, "state=" + f.state);
    check("f owned by dest", f.capId == 1, "capId=" + f.capId);
    check("f token cleared", f.waitToken == null, "token=" + f.waitToken);
    check("f unlinked", f.blockedOn == null, "blockedOn=" + f.blockedOn);
    synchronized (RtsLock.LOCK) {
      check("f single on dest", runqOccurrences(s, 1, f) == 1, "dest copies");
      check("f off source", runqOccurrences(s, 0, f) == 0, "source copies");
    }
    List<String> trace = traceSnapshot(s);
    int wokenAt = indexOf(trace, "wakeup " + f.id);
    int doneAt = indexOf(trace, "done " + g.id);
    check("wake applied", wokenAt >= 0, String.valueOf(trace));
    check("dispatch settled DONE", doneAt >= 0, String.valueOf(trace));
    check("wake applied before DONE arm", wokenAt < doneAt, String.valueOf(trace));
    check("no nested refusal", indexOf(trace, "nested-runone-refuse") < 0, String.valueOf(trace));
    check("no dispatching skip",
        indexOf(trace, "skip-ready-dispatching") < 0, String.valueOf(trace));
    System.out.println("ok migration-ownership cancel-callback");
  }

  /**
   * (d) Blocker-forced poll/apply interleave: M0's apply migrates f to cap1
   * from inside {@code cancel}, so M1 — polled from cap0 right after — must
   * forward instead of applying locally. A second post then verifies complete
   * apply, order, and exact counts. Single-threaded and deterministic.
   */
  private static void pollApplyInterleave() {
    Scheduler s = new Scheduler(2);
    MigratingLane lane = new MigratingLane(s, 1);
    Fiber f = s.newFiber(0);
    Object token = parkOnLane(s, f, lane);
    Message m0 = new MessageWakeup(f, token);
    Message m1 = new MessageWakeup(f, token);
    s.postToOwner(f, m0);
    s.postToOwner(f, m1);
    s.bindCarrier(0);
    try {
      s.drainOwnerInbox(s.caps.get(0));
    } finally {
      unbindQuietly(s, 0);
    }
    check("cancel ran once", lane.cancels == 1, "cancels=" + lane.cancels);
    List<String> trace = traceSnapshot(s);
    int applied = 0;
    int forwarded = 0;
    int appliedAt = -1;
    int forwardedAt = -1;
    for (int i = 0; i < trace.size(); i++) {
      String line = trace.get(i);
      if (line.startsWith("wakeup ") && !line.contains("-") && line.endsWith(" " + f.id)) {
        applied++;
        appliedAt = i;
      }
      if (line.startsWith("forward ")) {
        forwarded++;
        forwardedAt = i;
      }
    }
    check("exactly one apply", applied == 1, String.valueOf(trace));
    check("exactly one forward", forwarded == 1, String.valueOf(trace));
    check("apply before forward", appliedAt < forwardedAt, String.valueOf(trace));
    synchronized (RtsLock.LOCK) {
      check("source inbox drained", s.caps.get(0).inbox.isEmpty(), "inbox0");
      check("forwarded M1 pending on dest",
          s.caps.get(1).inbox.size() == 1 && s.caps.get(1).inbox.getFirst() == m1,
          "inbox=" + s.caps.get(1).inbox);
      check("f single on dest", runqOccurrences(s, 1, f) == 1, "dest copies");
    }
    // Drain the forwarded head: f is READY, so this apply must be a no-op
    // without a second enqueue.
    s.bindCarrier(1);
    try {
      s.drainOwnerInbox(s.caps.get(1));
    } finally {
      unbindQuietly(s, 1);
    }
    // Second post to the current owner: still no duplicate wake.
    Message m2 = new MessageWakeup(f, token);
    s.postToOwner(f, m2);
    s.bindCarrier(1);
    try {
      s.drainOwnerInbox(s.caps.get(1));
    } finally {
      unbindQuietly(s, 1);
    }
    List<String> end = traceSnapshot(s);
    check("posts exact", countPrefix(end, "post MessageWakeup") == 3, String.valueOf(end));
    check("apply still one", countPrefix(end, "wakeup " + f.id) == 1, String.valueOf(end));
    check("noops exact", countPrefix(end, "wakeup-noop") == 2, String.valueOf(end));
    check("forward still one", countPrefix(end, "forward ") == 1, String.valueOf(end));
    synchronized (RtsLock.LOCK) {
      check("both inboxes empty",
          s.caps.get(0).inbox.isEmpty() && s.caps.get(1).inbox.isEmpty(), "inboxes");
      check("f still single on dest", runqOccurrences(s, 1, f) == 1, "dest copies");
    }
    check("f READY", f.state == FiberState.READY, "state=" + f.state);
    System.out.println("ok migration-ownership poll-apply-interleave");
  }

  /**
   * (e1) Two destinations commit in request order: per-fiber FIFO hops
   * cap0 → cap1 → cap2 keep the wake at the later head with both earlier
   * inboxes clean.
   */
  private static void twoDestinationsInOrder() {
    Scheduler s = new Scheduler(3);
    Fiber k = s.newFiber(0);
    DoneBody body = new DoneBody();
    k.next = body.self;
    MVar mk = new MVar(s.trace);
    check("park BLOCK", mk.take(k) == Abi.BLOCK, "rc");
    Object token = k.waitToken;
    Message w = new MessageWakeup(k, token);
    s.postToOwner(k, w);
    s.migrate(k, 1);
    s.migrate(k, 2);
    check("owned by later dest", k.capId == 2, "capId=" + k.capId);
    check("keeps BLOCKED", k.state == FiberState.BLOCKED, "state=" + k.state);
    check("keeps token", k.waitToken == token, "token=" + k.waitToken);
    synchronized (RtsLock.LOCK) {
      check("cap0 inbox clean", s.caps.get(0).inbox.isEmpty(), "inbox0");
      check("cap1 inbox clean", s.caps.get(1).inbox.isEmpty(), "inbox1");
      check("later head holds wake once",
          s.caps.get(2).inbox.size() == 1 && s.caps.get(2).inbox.getFirst() == w,
          "inbox=" + s.caps.get(2).inbox);
    }
    List<String> trace = traceSnapshot(s);
    int first = indexOf(trace, "migrate " + k.id + " cap=1");
    int second = indexOf(trace, "migrate " + k.id + " cap=2");
    check("request order committed", first >= 0 && second > first, String.valueOf(trace));
    // An earlier destination still active (cap1 bound, dispatching) leaves
    // the later head pending: no cross-owner application happens.
    Fiber j = s.newFiber(1);
    DoneBody busy = new DoneBody();
    j.next = busy.self;
    s.bindCarrier(1);
    try {
      check("earlier owner dispatches", s.stepCapability(1), "idle");
    } finally {
      unbindQuietly(s, 1);
    }
    check("busy fiber DONE", j.state == FiberState.DONE, "state=" + j.state);
    synchronized (RtsLock.LOCK) {
      check("later head still pending",
          s.caps.get(2).inbox.size() == 1 && s.caps.get(2).inbox.getFirst() == w,
          "inbox=" + s.caps.get(2).inbox);
    }
    check("k still BLOCKED", k.state == FiberState.BLOCKED, "state=" + k.state);
    // The earlier owner exits; the later owner drains and applies exactly once.
    s.bindCarrier(2);
    try {
      s.drainOwnerInbox(s.caps.get(2));
    } finally {
      unbindQuietly(s, 2);
    }
    check("k READY", k.state == FiberState.READY, "state=" + k.state);
    synchronized (RtsLock.LOCK) {
      check("k single on later dest", runqOccurrences(s, 2, k) == 1, "copies");
      check("k off earlier dests",
          runqOccurrences(s, 0, k) == 0 && runqOccurrences(s, 1, k) == 0, "copies");
    }
    System.out.println("ok migration-ownership two-destinations");
  }

  /**
   * (e2) Cross-cap post during a forward drain still completes within bound
   * with exact counts. The poster is pinned on the RtsLock gate while the
   * controller queues the earlier wake and migrates first, so the destination
   * inbox holds exactly [earlier, later] by identity; the drain then applies
   * once and no-ops once. Bounded liveness only — this never claims a timing
   * observation proves invisible lock state.
   */
  private static void crossCapPostLiveness() throws InterruptedException {
    prewarmMonitorAndPost();
    Scheduler s = new Scheduler(2);
    Fiber q = s.newFiber(0);
    q.next = ContinueResume.frame();
    MVar mq = new MVar(s.trace);
    check("park BLOCK", mq.take(q) == Abi.BLOCK, "rc");
    Object token = q.waitToken;
    Message earlier = new MessageWakeup(q, token);
    Message later = new MessageWakeup(q, token);
    CountDownLatch started = new CountDownLatch(1);
    CountDownLatch completed = new CountDownLatch(1);
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread poster = new Thread(() -> {
      started.countDown();
      try {
        s.postToOwner(q, later);
      } catch (Throwable thrown) {
        failure.set(thrown);
      } finally {
        completed.countDown();
      }
    }, "mig-own-cross-post");
    poster.setDaemon(true);
    Throwable gateFailure = null;
    synchronized (RtsLock.LOCK) {
      try {
        poster.start();
        check("poster started", started.await(WAIT_MILLIS, TimeUnit.MILLISECONDS), "latch");
        check("poster gated on RtsLock in postToOwner",
            awaitPostGateOrCompletion(poster, completed), "completed before the gate");
        s.postToOwner(q, earlier);
        s.migrate(q, 1);
        check("migrated", q.capId == 1, "capId=" + q.capId);
      } catch (RuntimeException | Error | InterruptedException gateThrown) {
        gateFailure = gateThrown;
      }
    }
    try {
      joinBounded(poster);
    } catch (RuntimeException | Error | InterruptedException cleanupThrown) {
      if (gateFailure != null) {
        gateFailure.addSuppressed(cleanupThrown);
      } else {
        gateFailure = cleanupThrown;
      }
    }
    if (gateFailure instanceof InterruptedException interrupted) {
      throw interrupted;
    }
    if (gateFailure instanceof RuntimeException gateRuntime) {
      throw gateRuntime;
    }
    if (gateFailure instanceof Error gateError) {
      throw gateError;
    }
    check("poster clean", failure.get() == null, String.valueOf(failure.get()));
    synchronized (RtsLock.LOCK) {
      Object[] dest = s.caps.get(1).inbox.toArray();
      check("dest order [earlier, later]",
          dest.length == 2 && dest[0] == earlier && dest[1] == later,
          "dest=" + s.caps.get(1).inbox);
      check("source inbox clean", s.caps.get(0).inbox.isEmpty(), "inbox0");
    }
    s.bindCarrier(1);
    try {
      s.drainOwnerInbox(s.caps.get(1));
    } finally {
      unbindQuietly(s, 1);
    }
    List<String> trace = traceSnapshot(s);
    check("posts exact", countPrefix(trace, "post MessageWakeup") == 2, String.valueOf(trace));
    check("applied once", countPrefix(trace, "wakeup " + q.id) == 1, String.valueOf(trace));
    check("noop once", countPrefix(trace, "wakeup-noop") == 1, String.valueOf(trace));
    check("q READY", q.state == FiberState.READY, "state=" + q.state);
    synchronized (RtsLock.LOCK) {
      check("q single on dest", runqOccurrences(s, 1, q) == 1, "copies");
      check("dest inbox drained", s.caps.get(1).inbox.isEmpty(), "inbox1");
    }
    System.out.println("ok migration-ownership cross-cap-post");
  }

  /**
   * (f) Controls, each on independent fibers/schedulers: idle-queued
   * migration, BLOCKED exact-token stale/live discipline, DONE refusal,
   * caught-Exception settlement without sticky abort, and escaping-Error
   * identity without invented cleanup.
   */
  private static void controls() {
    // Idle queued: a RUNNING fiber that never dispatched moves queues and
    // re-points its harness to the destination capability.
    Scheduler idle = new Scheduler(2);
    Fiber g = idle.newFiber(0);
    idle.migrate(g, 1);
    check("idle migrate owner 1", g.capId == 1, "capId=" + g.capId);
    check("idle migrate rebinds harness",
        g.asyncHarness == idle.caps.get(1).async, "harness=" + g.asyncHarness);
    check("idle migrate leaves old runq", runqOccurrences(idle, 0, g) == 0, "still on cap0");
    check("idle migrate joins dest runq", runqOccurrences(idle, 1, g) == 1, "copies");
    check("idle migrate stays RUNNING", g.state == FiberState.RUNNING, "state=" + g.state);

    // BLOCKED exact token: stale refused + counted without unlinking; the
    // live wake then settles normally with a single enqueue.
    Scheduler stale = new Scheduler(2);
    Fiber v = stale.newFiber(0);
    v.next = ContinueResume.frame();
    MVar mv = new MVar(stale.trace);
    check("control park BLOCK", mv.take(v) == Abi.BLOCK, "rc");
    Object live = v.waitToken;
    int refusedBefore = stale.staleWakeRefused;
    stale.postToOwner(v, new MessageWakeup(v, new Object()));
    stale.bindCarrier(0);
    try {
      stale.caps.get(0).drainInbox();
    } finally {
      stale.unbindCarrier(0);
    }
    check("stale token refused", stale.staleWakeRefused == refusedBefore + 1,
        "refused=" + stale.staleWakeRefused);
    check("stale keeps BLOCKED", v.state == FiberState.BLOCKED, "state=" + v.state);
    check("stale keeps live token", v.waitToken == live, "token=" + v.waitToken);
    check("stale keeps link", v.blockedOn == mv, "blockedOn=" + v.blockedOn);
    Message liveWake = new MessageWakeup(v, live);
    stale.postToOwner(v, liveWake);
    stale.bindCarrier(0);
    try {
      stale.caps.get(0).drainInbox();
    } finally {
      stale.unbindCarrier(0);
    }
    check("live wake READY",
        v.state == FiberState.READY && runqOccurrences(stale, 0, v) == 1,
        "state=" + v.state);
    check("live wake unlinks MVar", mv.waiters() == 0, "waiters=" + mv.waiters());

    // DONE: a wake for a finished fiber refuses without effect.
    Scheduler done = new Scheduler(1);
    Fiber d = done.newFiber(0);
    DoneBody doneBody = new DoneBody();
    d.next = doneBody.self;
    check("control dispatches", done.stepCapability(0), "idle");
    unbindQuietly(done, 0);
    check("control DONE", d.state == FiberState.DONE, "state=" + d.state);
    done.postToOwner(d, new MessageWakeup(d, new Object()));
    done.bindCarrier(0);
    try {
      done.caps.get(0).drainInbox();
    } finally {
      done.unbindCarrier(0);
    }
    List<String> doneTrace = traceSnapshot(done);
    check("done wake refused", indexOf(doneTrace, "wakeup-refuse-done") >= 0,
        String.valueOf(doneTrace));
    check("stays DONE", d.state == FiberState.DONE, "state=" + d.state);
    check("DONE off runq", runqOccurrences(done, 0, d) == 0, "copies");

    // Caught-Exception: the carrier-loop fault leg settles the fiber DONE
    // with EXIT_FAULT, and the scheduler keeps dispatching siblings (no
    // sticky abort).
    Scheduler faulted = new Scheduler(1);
    Fiber x = faulted.newFiber(0);
    x.next = new ThrowingBody().self;
    check("fault dispatches", faulted.stepCapability(0), "idle");
    check("fault DONE", x.state == FiberState.DONE, "state=" + x.state);
    check("fault exit", faulted.exitStatus() == Abi.EXIT_FAULT, "exit=" + faulted.exitStatus());
    List<String> faultTrace = traceSnapshot(faulted);
    check("fault recorded", indexOf(faultTrace, "fault " + x.id) >= 0,
        String.valueOf(faultTrace));
    Fiber h = faulted.newFiber(0);
    DoneBody healthy = new DoneBody();
    h.next = healthy.self;
    check("sibling still dispatches", faulted.stepCapability(0), "stuck after fault");
    unbindQuietly(faulted, 0);
    check("sibling DONE", h.state == FiberState.DONE, "state=" + h.state);
    check("sibling ran once", healthy.executions.get() == 1, "n=" + healthy.executions.get());
    System.out.println("ok migration-ownership controls");
  }

  private static final Error SENTINEL = new Error("mig-own-sentinel");

  /**
   * (f) Escaping-Error: the exact throwable instance escapes
   * {@code stepCapability} (identity preserved), nothing invents fault
   * cleanup for it (it propagates unrecorded), sibling queues are
   * unaffected, and a nested normally-handled exception leaves no sticky
   * abort behind.
   */
  private static void escapingError() {
    Scheduler s = new Scheduler(2);
    Fiber e = s.newFiber(0);
    e.next = new ErrorBody().self;
    Throwable escaped = null;
    try {
      s.stepCapability(0);
    } catch (Error thrown) {
      escaped = thrown;
    } finally {
      unbindQuietly(s, 0);
    }
    check("error escapes", escaped != null, "swallowed");
    check("throwable identity preserved", escaped == SENTINEL, String.valueOf(escaped));
    List<String> trace = traceSnapshot(s);
    check("no invented fault cleanup", countPrefix(trace, "fault ") == 0,
        String.valueOf(trace));
    check("error fiber not diverted DONE", e.state != FiberState.DONE, "state=" + e.state);
    // A nested exception handled normally inside the body settles DONE with
    // no fault record and a clean exit status: no sticky abort.
    Fiber n = s.newFiber(0);
    n.next = new CatchingBody().self;
    check("nested handled dispatches", s.stepCapability(0), "stuck after error");
    unbindQuietly(s, 0);
    check("nested DONE", n.state == FiberState.DONE, "state=" + n.state);
    check("nested no fault", countPrefix(traceSnapshot(s), "fault ") == 0,
        String.valueOf(traceSnapshot(s)));
    check("nested exit clean", s.exitStatus() == Abi.EXIT_OK, "exit=" + s.exitStatus());
    // Abort restricted to affected queues: the other capability is unaffected.
    Fiber k = s.newFiber(1);
    DoneBody other = new DoneBody();
    k.next = other.self;
    check("other cap dispatches", s.stepCapability(1), "stuck after error");
    unbindQuietly(s, 1);
    check("other cap DONE", k.state == FiberState.DONE, "state=" + k.state);
    check("other ran once", other.executions.get() == 1, "n=" + other.executions.get());
    System.out.println("ok migration-ownership escaping-error");
  }

  /** Test-local body that throws the shared sentinel Error (never caught). */
  private static final class ErrorBody extends Code {
    final Info self = Info.thunk(this, 0, "mig-own-error");

    @Override
    public int run(int label, Fiber f) {
      throw SENTINEL;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  public static void main(String[] args) throws Exception {
    executingMigrate();
    dequeuedMigrate();
    cancelCallbackMigrate();
    pollApplyInterleave();
    twoDestinationsInOrder();
    crossCapPostLiveness();
    controls();
    escapingError();
    System.out.println("ok migration-ownership-check");
  }
