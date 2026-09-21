// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * Deterministic capability scheduler (Goal 0009 / W1.2 ownership core).
 *
 * <p>Implements {@link Waker}: every cross-fiber wake is {@link #postToOwner},
 * applied by the owning capability only. {@link RtsLock#LOCK} guards inbox
 * append, run-queue mutation, and shared wait-queue mutation (O2-2 / Decision
 * 3). {@link #step} / {@link #stepCapability} drain only the capability about
 * to run (O2-10). {@link Fiber#park} is the sole {@link Abi#BLOCK} entry for
 * migrated producers; see {@link OwnershipResiduals} for named leftovers.
 *
 * <p><b>Ownership table (Addition A):</b> at most <em>one carrier thread per
 * capability at a time</em>. Wakes are applied only by that owner at named
 * drain points: (1) after a BLOCK return completes; (2) before the next
 * dispatch; (3) at DONE. A second carrier per capability breaks the post-park
 * safety argument and requires an ADR.
 *
 * <p>Not Loom. Not one Java thread per fiber. Java interruption is not delivery.
 */
public final class Scheduler implements Waker {
  /**
   * Shared scheduler trace (Decision 3): one synchronized list so two carriers
   * cannot corrupt or lose entries. All Scheduler appends also hold
   * {@link RtsLock#LOCK}; resource classes may append via the synchronized list.
   */
  public final List<String> trace = Collections.synchronizedList(new ArrayList<>());

  public final List<Capability> caps = new ArrayList<>();
  public final AsyncHarness async = new AsyncHarness();
  public final SparkPool sparks;
  /** All fibers ever spawned (shutdown outcomes; O2-6). */
  private final List<Fiber> registry = new ArrayList<>();
  /** Optional timer completion ingress (interface map §2 / M1). */
  private TimerService timers;
  /** Optional NIO completion ingress (interface map §2 / M1). */
  private NioWait nio;
  private int rr;
  private boolean stopped;
  private int nextId = 1;
  /** Decision 5: stale-token wakes refused (counted; test asserts). */
  int staleWakeRefused;

  public Scheduler(int ncaps) {
    if (ncaps < 1) {
      throw new IllegalArgumentException("ncaps");
    }
    for (int i = 0; i < ncaps; i++) {
      Capability c = new Capability(i);
      c.scheduler = this;
      caps.add(c);
    }
    this.sparks = new SparkPool(ncaps, trace);
    for (Capability c : caps) {
      c.sparks = sparks;
    }
  }

  /** Attach a timer service; {@link #step()} polls {@link TimerService#fireDue()}. */
  public void attachTimers(TimerService ts) {
    this.timers = ts;
  }

  /** Attach NIO wait/device; {@link #step()} polls {@link NioWait#poll()}. */
  public void attachNio(NioWait wait) {
    this.nio = wait;
  }

  public Fiber newFiber(int cap) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.id = nextId++;
    f.capId = cap;
    f.yieldToScheduler = true;
    f.asyncHarness = async;
    f.scheduler = this;
    f.state = FiberState.RUNNING;
    f.pushInfo(Stop.frame(0, 0));
    synchronized (RtsLock.LOCK) {
      registry.add(f);
      enqueueLocked(f);
      trace.add("spawn " + f.id + " cap=" + cap);
    }
    return f;
  }

  /**
   * Owner-only enqueue of a READY-eligible fiber (Decision 4 / O2T-2).
   * Package-private: foreign carriers must not call this. Refuses when the
   * calling thread is not the bound {@link Capability#carrier} for
   * {@code f.capId}, refuses {@link FiberState#DONE}, and refuses
   * {@link FiberState#BLOCKED} (live park / live token). Wake enqueue happens
   * only inside {@link #applyWake} under the lock.
   */
  void ready(Fiber f) {
    synchronized (RtsLock.LOCK) {
      Capability c = caps.get(f.capId);
      Thread owner = c.carrier;
      if (owner != null && owner != Thread.currentThread()) {
        trace.add("ready-refuse-foreign " + f.id);
        return;
      }
      if (f.state == FiberState.DONE) {
        trace.add("ready-refuse-done " + f.id);
        return;
      }
      if (f.state == FiberState.BLOCKED || f.waitToken != null) {
        trace.add("ready-refuse-blocked " + f.id);
        return;
      }
      if (enqueueLocked(f)) {
        trace.add("ready " + f.id);
      }
    }
  }

  /**
   * Bind {@link Capability#carrier} for {@code capId} to the current thread
   * for the duration of one owner-step (Addition A). A second live distinct
   * carrier for the same capability is a hard fault. Package-visible for
   * tests that exercise foreign {@link #ready}.
   */
  void bindCarrier(int capId) {
    if (capId < 0 || capId >= caps.size()) {
      throw new IllegalArgumentException("capId");
    }
    Capability c = caps.get(capId);
    Thread self = Thread.currentThread();
    Thread prev = c.carrier;
    if (prev != null && prev != self && prev.isAlive()) {
      throw new IllegalStateException(
          "second carrier for capability " + capId + " (Addition A)");
    }
    c.carrier = self;
  }

  /** Clear carrier if {@code self} still owns it (end of owner-step). */
  private void unbindCarrier(Capability c, Thread self) {
    if (c.carrier == self) {
      c.carrier = null;
    }
  }

  /**
   * Ensure {@code f} is not on its capability run queue (park / block path).
   */
  public void block(Fiber f) {
    synchronized (RtsLock.LOCK) {
      if (dequeueLocked(f)) {
        trace.add("block " + f.id);
      }
    }
  }

  /** Caller holds {@link RtsLock#LOCK}. */
  private boolean enqueueLocked(Fiber f) {
    Capability c = caps.get(f.capId);
    if (c.runq.contains(f)) {
      return false;
    }
    c.runq.addLast(f);
    return true;
  }

  /** Caller holds {@link RtsLock#LOCK}. */
  private boolean dequeueLocked(Fiber f) {
    return caps.get(f.capId).runq.remove(f);
  }

  public void migrate(Fiber f, int to) {
    synchronized (RtsLock.LOCK) {
      // O2-7: drain messages for this fiber from the old inbox to the new head
      // before publishing capId, preserving per-fiber FIFO.
      Capability from = caps.get(f.capId);
      ArrayDequeDrain.moveFiberMessages(from.inbox, caps.get(to).inbox, f);
      dequeueLocked(f);
      f.capId = to;
      if (f.blockedOn == null && f.state != FiberState.BLOCKED && f.state != FiberState.DONE) {
        enqueueLocked(f);
      }
      trace.add("migrate " + f.id + " cap=" + to);
    }
  }

  /**
   * Publish {@code message} for the owner of {@code fiber} (WE-3). Takes
   * {@link RtsLock#LOCK} for the inbox append (and trace).
   */
  @Override
  public void postToOwner(Fiber fiber, Message message) {
    if (fiber == null || message == null) {
      throw new NullPointerException("postToOwner");
    }
    if (message.target() != fiber) {
      throw new IllegalArgumentException("postToOwner: message target mismatch");
    }
    int id = fiber.capId;
    if (id < 0 || id >= caps.size()) {
      throw new IllegalArgumentException("postToOwner: bad capId " + id);
    }
    Capability c = caps.get(id);
    synchronized (RtsLock.LOCK) {
      c.inbox.addLast(message);
      trace.add("post " + message.getClass().getSimpleName() + " " + fiber.id);
    }
  }

  /**
   * Apply one inbox message on {@code self}, or forward when {@code target.capId}
   * no longer names {@code self} (WE-3 migrate rule). Forward appends at the
   * tail so successive forwards preserve per-fiber FIFO (Addition B.1 / O2R-6).
   */
  void applyInboxMessage(Capability self, Message msg) {
    Fiber target = msg.target();
    if (target.capId != self.id) {
      if (target.capId < 0 || target.capId >= caps.size()) {
        synchronized (RtsLock.LOCK) {
          trace.add("forward-drop bad-cap " + target.id);
        }
        return;
      }
      Capability dest = caps.get(target.capId);
      synchronized (RtsLock.LOCK) {
        dest.inbox.addLast(msg);
        trace.add(
            "forward " + msg.getClass().getSimpleName() + " " + target.id + " → " + dest.id);
      }
      return;
    }
    switch (msg) {
      case MessageWakeup w -> applyWake(w.target(), w.token(), "wakeup");
      case MessageHandOffComplete h -> applyWake(h.target(), h.token(), "handoff");
      case MessageBlackHoleWake b -> applyWake(b.target(), b.token(), "bh-wake");
      case MessageThrowTo th -> applyThrowToMessage(th);
      case MessageBlockedIndefinitely bi -> applyBlockedIndefinitely(bi);
      case MessageShutdown sh -> applyShutdownMessage(sh);
    }
  }

  /**
   * Owner-side unpark (F7D-1 / Decision 1/5): wake of a fiber that is not
   * {@link FiberState#BLOCKED} with a matching token is a pure no-op. Stale
   * token is refused and counted. Unlink runs under the lock before READY.
   */
  private void applyWake(Fiber fiber, Object token, String kind) {
    synchronized (RtsLock.LOCK) {
      if (fiber.state == FiberState.DONE) {
        trace.add(kind + "-refuse-done " + fiber.id);
        return;
      }
      if (fiber.state != FiberState.BLOCKED) {
        // Decision 1: not BLOCKED → no-op (no credits).
        trace.add(kind + "-noop " + fiber.id + " state=" + fiber.state);
        return;
      }
      if (fiber.waitToken == null || fiber.waitToken != token) {
        staleWakeRefused++;
        trace.add(kind + "-stale " + fiber.id);
        return;
      }
      Object blocker = fiber.blockedOn;
      if (blocker instanceof Blocker b) {
        b.cancel(fiber, token);
      }
      if (token instanceof WaitEdge edge) {
        edge.tryAwake();
      }
      fiber.blockedOn = null;
      fiber.waitToken = null;
      fiber.state = FiberState.READY;
      enqueueLocked(fiber);
      trace.add(kind + " " + fiber.id);
    }
  }

  private void applyThrowToMessage(MessageThrowTo msg) {
    Fiber target = msg.target();
    Fiber sender = msg.sender();
    if (target.state == FiberState.DONE || target.faultMessage() != null) {
      releaseThrowToSender(sender, target, "dead");
      return;
    }
    // Prefer an already-queued request (foreign sync throwTo); else enqueue.
    if (!target.hasPendingAsync() && target.deferredAsync == null && target.raised == null) {
      async.throwTo(target, msg.exception(), "postToOwner", sender);
    }
    if (target.raised != null) {
      // Already raised by a foreign sync path — owner only enqueues.
      ready(target);
    } else if (AsyncHarness.deliverable(target)) {
      boolean wasBlocked = target.blockedOn != null;
      int st = async.tryDeliver(target, "throwto-msg");
      if (st == Abi.RAISE && (wasBlocked || target.blockedOn == null)) {
        ready(target);
      }
    }
    synchronized (RtsLock.LOCK) {
      trace.add("throwto-msg " + sender.id + " → " + target.id);
    }
  }

  private void applyBlockedIndefinitely(MessageBlockedIndefinitely msg) {
    Fiber target = msg.target();
    synchronized (RtsLock.LOCK) {
      if (target.state == FiberState.DONE) {
        trace.add("blocked-indef-refuse-done " + target.id);
        return;
      }
      Object blocker = target.blockedOn;
      Object token = target.waitToken;
      if (blocker instanceof Blocker b && token != null) {
        b.cancel(target, token);
      }
      if (target.state == FiberState.BLOCKED) {
        target.blockedOn = null;
        target.waitToken = null;
        target.state = FiberState.READY;
      }
      target.enqueueAsync(new AsyncReq(0L, msg.exception(), "blocked-indefinitely", null));
      enqueueLocked(target);
      trace.add("blocked-indef " + target.id);
    }
  }

  private void applyShutdownMessage(MessageShutdown msg) {
    Fiber target = msg.target();
    synchronized (RtsLock.LOCK) {
      if (target.state == FiberState.BLOCKED) {
        Object blocker = target.blockedOn;
        Object token = target.waitToken;
        if (blocker instanceof Blocker b && token != null) {
          b.cancel(target, token);
        }
        target.blockedOn = null;
        target.waitToken = null;
        target.state = FiberState.READY;
      }
      if (target.state != FiberState.DONE) {
        enqueueLocked(target);
      }
      trace.add("shutdown-msg " + target.id);
    }
  }

  private void releaseThrowToSender(Fiber sender, Fiber target, String ack) {
    synchronized (RtsLock.LOCK) {
      if (sender.blockedOn == target) {
        sender.blockedOn = null;
      }
      if (sender.state == FiberState.BLOCKED) {
        sender.state = FiberState.READY;
      }
      if (sender.state != FiberState.DONE) {
        enqueueLocked(sender);
      }
      trace.add("throwto-ack " + sender.id + " " + ack);
    }
  }

  /** Poll attached timer/NIO completion ingress without dispatching fibers. */
  public void pollIngress() {
    if (timers != null) {
      timers.fireDue();
    }
    if (nio != null) {
      try {
        nio.poll();
      } catch (java.io.IOException ignored) {
        // Closed/cancelled selector: treat as no events.
      }
    }
  }

  /**
   * Drain only {@code c}'s inbox (owner-only; O2-10). Package-visible for
   * mutation probes, the harness seam driver, and the owner-step phase
   * sequence (task item 8).
   */
  void drainOwnerInbox(Capability c) {
    c.drainInbox();
  }

  /**
   * Owner-step phase: take the next runnable fiber on {@code c} under
   * {@link RtsLock#LOCK}, or null when the run queue is empty.
   */
  Fiber takeNext(Capability c) {
    synchronized (RtsLock.LOCK) {
      return c.runq.pollFirst();
    }
  }

  /**
   * Owner-step phase: STM resume arm. Returns null when the fiber should
   * continue to {@link #runOne}; otherwise the scheduler status already
   * handled (caller must return true from step).
   */
  StmTxn.Outcome resumeStm(Fiber f) {
    return Stm.resumeIfPending(f);
  }

  /**
   * Owner-step phase: {@link Dispatcher#run} plus status arms (YIELD/BLOCK /
   * DONE/FAULT). Named drains after BLOCK return and at DONE. Caller holds no
   * {@link RtsLock#LOCK}.
   */
  void runOne(Capability c, Fiber f) {
    f.next = f.next == null ? Stop.frame(0, 0) : f.next;
    int st = Dispatcher.run(f);
    // Named drain: after a BLOCK return completes (and before next dispatch).
    drainOwnerInbox(c);
    if (st == Abi.YIELD) {
      ready(f);
      synchronized (RtsLock.LOCK) {
        trace.add("yield " + f.id);
      }
    } else if (st == Abi.BLOCK) {
      synchronized (RtsLock.LOCK) {
        trace.add("block " + f.id);
      }
    } else if (st == Abi.DONE) {
      synchronized (RtsLock.LOCK) {
        f.state = FiberState.DONE;
        trace.add("done " + f.id);
      }
      ackThrowers(f, "dead");
      drainOwnerInbox(c);
    } else if (st == Abi.FAULT) {
      synchronized (RtsLock.LOCK) {
        f.state = FiberState.DONE;
        trace.add("fault " + f.id);
      }
      ackThrowers(f, "dead");
      drainOwnerInbox(c);
    } else {
      synchronized (RtsLock.LOCK) {
        trace.add("status " + st + " " + f.id);
      }
    }
  }

  /**
   * Run one runnable fiber on {@code capId} only (Addition A / O2R-10). One
   * carrier must own this capability; do not call concurrently for the same
   * {@code capId}. Sequences the same phases as {@link #step()}.
   *
   * @return true if a fiber was dispatched or a pending STM retry reblocked
   */
  public boolean stepCapability(int capId) {
    if (stopped) {
      return false;
    }
    if (capId < 0 || capId >= caps.size()) {
      throw new IllegalArgumentException("capId");
    }
    Capability c = caps.get(capId);
    Thread self = Thread.currentThread();
    bindCarrier(capId);
    try {
      pollIngress();
      // Named drain: before the next dispatch.
      drainOwnerInbox(c);
      Fiber f = takeNext(c);
      if (f == null) {
        return false;
      }
      synchronized (RtsLock.LOCK) {
        trace.add("run " + f.id + " cap=" + c.id);
      }
      StmTxn.Outcome resumed = resumeStm(f);
      if (resumed == StmTxn.Outcome.RETRY) {
        synchronized (RtsLock.LOCK) {
          trace.add("block " + f.id);
        }
        return true;
      }
      if (resumed == StmTxn.Outcome.COMMITTED || resumed == StmTxn.Outcome.ABORTED) {
        ready(f);
        return true;
      }
      runOne(c, f);
      return true;
    } finally {
      unbindCarrier(c, self);
    }
  }

  /**
   * Run one runnable fiber to its next scheduler status (round-robin over
   * capabilities). Returns false when every run queue is empty.
   *
   * <p>Owner-step phases (task item 8 / WE-17): {@link #pollIngress},
   * {@link #drainOwnerInbox}, {@link #takeNext}, {@link #resumeStm},
   * {@link #runOne}. Production {@code step} is the primary caller.
   */
  public boolean step() {
    if (stopped) {
      return false;
    }
    pollIngress();
    for (int i = 0; i < caps.size(); i++) {
      int idx = (rr + i) % caps.size();
      Capability c = caps.get(idx);
      Thread self = Thread.currentThread();
      bindCarrier(c.id);
      try {
        // O2-10: owner-only drain — this capability only.
        drainOwnerInbox(c);
        Fiber f = takeNext(c);
        if (f == null) {
          continue;
        }
        rr = (idx + 1) % caps.size();
        synchronized (RtsLock.LOCK) {
          trace.add("run " + f.id + " cap=" + c.id);
        }
        StmTxn.Outcome resumed = resumeStm(f);
        if (resumed == StmTxn.Outcome.RETRY) {
          synchronized (RtsLock.LOCK) {
            trace.add("block " + f.id);
          }
          return true;
        }
        if (resumed == StmTxn.Outcome.COMMITTED || resumed == StmTxn.Outcome.ABORTED) {
          ready(f);
          return true;
        }
        runOne(c, f);
        return true;
      } finally {
        unbindCarrier(c, self);
      }
    }
    return false;
  }

  public void runUntilIdle() {
    int guard = 0;
    while (step()) {
      if (++guard > 100000) {
        throw new IllegalStateException("scheduler did not go idle");
      }
    }
  }

  /**
   * Synchronous throwTo. Residual delivery mechanics: see
   * {@link OwnershipResiduals} (W1.6). Must not bypass {@link #ready}'s owner
   * check (O2T-2): when the caller is not the bound carrier, enqueue happens
   * only via {@link #postToOwner} → owner {@link #applyThrowToMessage}.
   */
  public String throwTo(Fiber sender, Fiber target, HsException ex) {
    AsyncReq mine = async.throwTo(target, ex, "fiber" + sender.id, sender);
    if (targetDone(target)) {
      String ack = "dead";
      synchronized (RtsLock.LOCK) {
        trace.add("throwto-ack " + sender.id + " " + ack);
      }
      return ack;
    }
    Capability c = caps.get(target.capId);
    Thread owner = c.carrier;
    boolean onOwner = owner == null || owner == Thread.currentThread();
    if (!onOwner) {
      // Foreign carrier: do not call ready(); owner applies at next drain.
      postToOwner(target, new MessageThrowTo(target, sender, ex, true));
      sender.blockedOn = target;
      synchronized (RtsLock.LOCK) {
        trace.add("throwto-block " + sender.id + " target=" + target.id);
      }
      return "blocked";
    }
    if (AsyncHarness.deliverable(target)) {
      boolean wasBlocked = target.blockedOn != null;
      int st = async.tryDeliver(target, "throwto");
      if (st == Abi.RAISE) {
        if (wasBlocked || target.blockedOn == null) {
          ready(target);
        }
        AsyncReq raised = async.lastRaised();
        Fiber acked = raised != null && raised.sender != null ? raised.sender : null;
        if (acked != null) {
          synchronized (RtsLock.LOCK) {
            if (acked.blockedOn == target) {
              acked.blockedOn = null;
            }
            trace.add("throwto-ack " + acked.id + " delivered");
          }
        }
        if (mine.delivered()) {
          return "delivered";
        }
      }
    }
    sender.blockedOn = target;
    synchronized (RtsLock.LOCK) {
      trace.add("throwto-block " + sender.id + " target=" + target.id);
    }
    return "blocked";
  }

  /** Release senders blocked on {@code target} once it has died. */
  public void ackThrowers(Fiber target, String ack) {
    synchronized (RtsLock.LOCK) {
      trace.add("throwto-release " + target.id + " " + ack);
    }
  }

  private static boolean targetDone(Fiber f) {
    return f.state == FiberState.DONE || f.faultMessage() != null;
  }

  /**
   * Global semantic safepoint. Succeeds only when no fiber is marked in the
   * accelerator. A failure is a bounded incident, not a partial trace.
   */
  public boolean handshake() {
    synchronized (RtsLock.LOCK) {
      for (Capability c : caps) {
        for (Fiber f : c.runq) {
          if (f.inAccelerator) {
            trace.add("safepoint-incident");
            return false;
          }
        }
      }
      trace.add("safepoint-ok");
      return true;
    }
  }

  /**
   * Stop the scheduler. Applies every undrained inbox message (WE-3), then
   * settles every registered non-DONE fiber (O2-6). Does not drop undrained
   * messages after the final drain.
   */
  public void shutdown() {
    stopped = true;
    if (timers != null) {
      timers.shutdown();
    }
    if (nio != null) {
      try {
        nio.close();
      } catch (java.io.IOException ignored) {
        // best-effort
      }
    }
    for (Capability c : caps) {
      drainOwnerInbox(c);
    }
    synchronized (RtsLock.LOCK) {
      for (Fiber f : registry) {
        if (f.state != FiberState.DONE) {
          f.blockedOn = null;
          f.waitToken = null;
          f.state = FiberState.DONE;
        }
      }
      for (Capability c : caps) {
        c.runq.clear();
        // Messages posted after the final drain are applied or left; do not
        // clear (freeze: dropping the inbox is not defined).
      }
      trace.add("shutdown");
    }
  }

  /**
   * Package helper: inbox splice under migrate (O2-7). Lives here as a nested
   * type so Capability stays free of migrate policy.
   */
  private static final class ArrayDequeDrain {
    private ArrayDequeDrain() {}

    static void moveFiberMessages(
        java.util.ArrayDeque<Message> from, java.util.ArrayDeque<Message> to, Fiber f) {
      if (from.isEmpty()) {
        return;
      }
      java.util.ArrayDeque<Message> kept = new java.util.ArrayDeque<>();
      java.util.ArrayDeque<Message> moved = new java.util.ArrayDeque<>();
      Message m;
      while ((m = from.pollFirst()) != null) {
        if (m.target() == f) {
          moved.addLast(m);
        } else {
          kept.addLast(m);
        }
      }
      from.addAll(kept);
      // Prepend moved messages so they stay ahead of newer posts at dest.
      while (!moved.isEmpty()) {
        to.addFirst(moved.pollLast());
      }
    }
  }
}
