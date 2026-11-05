// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CyclicBarrier;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;

/**
 * {@code killThread#} seam legs over {@link KillThreadOps}: pinned synchronous
 * delivery through the existing {@code throwTo} handshake.
 *
 * <p>Self-kill (unmasked and masked-uninterruptible) arms the raise at once;
 * cross-fiber kills park the sender on a {@link ThrowToBlocker} until the
 * target's owner acknowledges the raise ({@link Abi#BLOCK}, resume at the
 * sender's explicit-stack continuation) unless the owner raises synchronously
 * ({@link Abi#CONTINUE}, the pinned null-message fast path) or the target is
 * dead ({@link Abi#CONTINUE}, the pinned {@code THROWTO_SUCCESS} no-op). Every
 * delivery leg asserts the payload is the lifted closure by identity, the
 * acknowledgement precedes the sender's resume, and a dead target in any
 * timing is success — never a throw, never a hang.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.rts.KillThreadCheck}.
 */
public final class KillThreadCheck {
  private KillThreadCheck() {}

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

  /** Handler recording the caught value; USER catch# delivers the payload itself. */
  private static final class PayloadHandler extends Code {
    final AtomicReference<Object> seen = new AtomicReference<>();
    Info self;

    @Override
    public int run(int label, Fiber f) {
      seen.set(f.r[0]);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static PayloadHandler catchPayload(Fiber f, int savedMask) {
    PayloadHandler h = new PayloadHandler();
    h.self = Info.block(h, 0, Abi.FUNCTION, "kt-handler", 0, 0, 0, 0);
    if (!CatchFrame.push(f, h.self, savedMask)) {
      throw new IllegalStateException("CatchFrame.push refused");
    }
    return h;
  }

  private static final class Done extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "kt-done", 0, 0, 0, 0);
    }
  }

  private static Info doneInfo() {
    return Info.block(new Done(), 0, Abi.FUNCTION, "kt-done", 0, 0, 0, 0);
  }

  /**
   * Sender continuation: a {@link Abi#RETURN_POINT} frame (a {@code
   * ResumePoint}, so the kill seam accepts it) that records its run and
   * finishes the sender.
   */
  private static Info contInfo(AtomicBoolean ran) {
    Code c =
        new Code() {
          @Override
          public int run(int label, Fiber f) {
            ran.set(true);
            return Abi.DONE;
          }

          @Override
          public Info info(int label) {
            return Info.block(this, 0, Abi.RETURN_POINT, "kt-cont", 0, 0, 0, 0);
          }
        };
    return Info.block(c, 0, Abi.RETURN_POINT, "kt-cont", 0, 0, 0, 0);
  }

  /** MVar-take park body with the resume frame installed (caller sets f.next). */
  private static Code mvarTakeBody(MVar m) {
    return new Code() {
      @Override
      public int run(int label, Fiber f) {
        f.next = ContinueResume.frame();
        return m.take(f);
      }

      @Override
      public Info info(int label) {
        return Info.block(this, 0, Abi.FUNCTION, "kt-park", 0, 0, 0, 0);
      }
    };
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        c.runq.clear();
      }
    }
  }

  private static void addRunq(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      // Remove-then-add: idempotent like the scheduler API.
      s.caps.get(f.capId).runq.remove(f);
      s.caps.get(f.capId).runq.addLast(f);
      f.runQueueCap = f.capId;
    }
  }

  private static void steps(Scheduler s, int cap, int n) {
    for (int i = 0; i < n; i++) {
      s.stepCapability(cap);
    }
  }

  private static String senderState(Fiber snd) {
    return "state=" + snd.state + " blockedOn=" + snd.blockedOn + " waitToken=" + snd.waitToken;
  }

  private static boolean senderPristine(Fiber snd) {
    return snd.state != FiberState.BLOCKED && snd.blockedOn == null && snd.waitToken == null;
  }

  /** Sender parked by the handshake on {@code t} with the throwTo wait edge. */
  private static boolean senderParkedOn(Fiber snd, Fiber t) {
    if (snd.state != FiberState.BLOCKED || !(snd.blockedOn instanceof ThrowToBlocker tb)) {
      return false;
    }
    if (tb.target() != t || !(snd.waitToken instanceof WaitEdge edge)) {
      return false;
    }
    return edge.kind == WaitEdge.Kind.THROWTO_SENDER && edge.waiter == snd;
  }

  private static AsyncReq blockerReq(Fiber snd) {
    return snd.blockedOn instanceof ThrowToBlocker tb ? tb.request() : null;
  }

  private static boolean hasAck(Scheduler s, long id, String ack) {
    String line = "throwto-ack " + id + " " + ack;
    synchronized (RtsLock.LOCK) {
      return s.trace.stream().anyMatch(line::equals);
    }
  }

  private static boolean noAckYet(Scheduler s, long id) {
    String prefix = "throwto-ack " + id + " ";
    synchronized (RtsLock.LOCK) {
      return s.trace.stream().noneMatch(line -> line.startsWith(prefix));
    }
  }

  private static int ackCount(Scheduler s, String ack) {
    synchronized (RtsLock.LOCK) {
      int n = 0;
      for (String line : s.trace) {
        if (line.startsWith("throwto-ack ") && line.endsWith(" " + ack)) {
          n++;
        }
      }
      return n;
    }
  }

  /** Self-kill arms the raise at once (the bounce) under the given mask. */
  private static void selfKill(int mask) {
    String tag = "self-kill mask=" + mask;
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber f = s.newFiber(0);
      clearRunq(s);
      f.mask = mask;
      PayloadHandler h = catchPayload(f, Abi.UNMASKED);
      AtomicBoolean contRan = new AtomicBoolean();
      f.next = contInfo(contRan);
      Object payload = "kt-self-" + mask;
      int st = KillThreadOps.killThread(f, ThreadId.forFiber(f), payload);
      check(tag + ": returns RAISE", st == Abi.RAISE, "st=" + st);
      check(
          tag + ": raise armed with USER payload",
          f.deliveringAsync && f.raised != null && f.raised.payload() == payload,
          "delivering=" + f.deliveringAsync + " raised=" + f.raised);
      int end = Dispatcher.run(f);
      check(tag + ": handler caught payload", h.seen.get() == payload, "seen=" + h.seen.get());
      check(
          tag + ": continuation skipped",
          !contRan.get() && end == Abi.DONE,
          "cont=" + contRan.get() + " end=" + end);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * Cross-fiber kill of an MVar-parked fiber via the foreign handshake path:
   * the sender parks until the owner raises, then resumes at its continuation.
   */
  private static void crossFiberParked() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      MVar m = new MVar(s.trace);
      Fiber t = s.newFiber(0);
      clearRunq(s);
      PayloadHandler h = catchPayload(t, Abi.UNMASKED);
      t.mask = Abi.UNMASKED;
      t.next = Info.block(mvarTakeBody(m), 0, Abi.FUNCTION, "kt-park", 0, 0, 0, 0);
      addRunq(s, t);
      steps(s, 0, 3);
      check(
          "parked: target BLOCKED on MVar",
          t.state == FiberState.BLOCKED && t.waitToken != null,
          "state=" + t.state + " token=" + t.waitToken);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      AtomicBoolean contRan = new AtomicBoolean();
      snd.next = contInfo(contRan);
      Object payload = "kt-parked";
      s.unbindCarrier(0);
      int st = KillThreadOps.killThread(snd, ThreadId.forFiber(t), payload);
      check("parked: returns BLOCK", st == Abi.BLOCK, "st=" + st);
      check("parked: sender parked on ThrowToBlocker", senderParkedOn(snd, t), senderState(snd));
      AsyncReq req = blockerReq(snd);
      check(
          "parked: handshake open (PENDING)",
          req != null && req.state() == AsyncReq.State.PENDING,
          "req=" + req);
      check("parked: continuation not run while parked", !contRan.get(), "cont=" + contRan.get());
      check("parked: no ack before delivery", noAckYet(s, snd.id), "trace=" + s.trace);
      s.bindCarrier(0);
      s.caps.get(0).drainInbox();
      check(
          "parked: raise installed",
          t.raised != null && t.raised.payload() == payload && t.deliveringAsync,
          "raised=" + t.raised + " delivering=" + t.deliveringAsync);
      List<String> events = t.asyncHarness.events();
      check(
          "parked: harness enqueued and delivered",
          events.stream().anyMatch(e -> e.startsWith("enqueue "))
              && events.stream().anyMatch(e -> e.startsWith("deliver ")),
          "events=" + events);
      check(
          "parked: delivered ack in trace", hasAck(s, snd.id, "delivered"), "trace=" + s.trace);
      check("parked: sender released", snd.blockedOn == null, senderState(snd));
      check(
          "parked: handshake completed (RAISED)",
          req.state() == AsyncReq.State.RAISED,
          "state=" + req.state());
      steps(s, 0, 8);
      check("parked: handler caught payload", h.seen.get() == payload, "seen=" + h.seen.get());
      check("parked: target DONE", t.state == FiberState.DONE, "state=" + t.state);
      check("parked: no dead ack", !hasAck(s, snd.id, "dead"), "trace=" + s.trace);
      check("parked: sender continuation ran", contRan.get(), "cont=" + contRan.get());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound on an early failure path.
      }
    }
  }

  /**
   * Masked-uninterruptible target queues the kill; the sender stays parked
   * under scheduler activity (no lost wakeup, no premature resume) and is
   * released when unmasking delivers it.
   */
  private static void maskedQueuedNotLost() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber t = s.newFiber(0);
      Fiber snd = s.newFiber(0);
      Fiber decoy = s.newFiber(0);
      clearRunq(s);
      t.mask = Abi.MASKED_UNINTERRUPTIBLE;
      PayloadHandler h = catchPayload(t, Abi.UNMASKED);
      t.next = doneInfo();
      AtomicBoolean contRan = new AtomicBoolean();
      snd.next = contInfo(contRan);
      decoy.next = doneInfo();
      addRunq(s, decoy);
      Object payload = "kt-masked";
      int st = KillThreadOps.killThread(snd, ThreadId.forFiber(t), payload);
      check("masked: returns BLOCK", st == Abi.BLOCK, "st=" + st);
      check("masked: sender parked on ThrowToBlocker", senderParkedOn(snd, t), senderState(snd));
      AsyncReq req = blockerReq(snd);
      check("masked: queued while MU", t.pendingAsyncCount() == 1, "n=" + t.pendingAsyncCount());
      check(
          "masked: not raised while MU",
          t.raised == null && !t.deliveringAsync,
          "raised=" + t.raised + " delivering=" + t.deliveringAsync);
      steps(s, 0, 5);
      check(
          "masked: scheduler stepped (decoy DONE)",
          decoy.state == FiberState.DONE,
          "state=" + decoy.state);
      check(
          "masked: sender still blocked under activity", senderParkedOn(snd, t), senderState(snd));
      check("masked: continuation not run before delivery", !contRan.get(), "cont=" + contRan.get());
      check("masked: no ack before delivery", noAckYet(s, snd.id), "trace=" + s.trace);
      t.mask = Abi.UNMASKED;
      addRunq(s, t);
      steps(s, 0, 8);
      check("masked: delivered after unmask", h.seen.get() == payload, "seen=" + h.seen.get());
      check(
          "masked: delivered ack in trace", hasAck(s, snd.id, "delivered"), "trace=" + s.trace);
      check("masked: no dead ack", !hasAck(s, snd.id, "dead"), "trace=" + s.trace);
      check("masked: sender released", snd.blockedOn == null, senderState(snd));
      check(
          "masked: handshake completed (RAISED)",
          req.state() == AsyncReq.State.RAISED,
          "state=" + req.state());
      check("masked: queue drained", t.pendingAsyncCount() == 0, "n=" + t.pendingAsyncCount());
      check("masked: target DONE", t.state == FiberState.DONE, "state=" + t.state);
      check("masked: sender continuation ran", contRan.get(), "cont=" + contRan.get());
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * Pinned {@code THROWTO_SUCCESS}: a finished or faulted target is immediate
   * no-op success — {@link Abi#CONTINUE} with the sender never parked, in
   * every timing. A dead target is not a refusal.
   */
  private static void deadTarget() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber t = s.newFiber(0);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      AtomicBoolean contRan = new AtomicBoolean();
      snd.next = contInfo(contRan);
      ThreadId tid = ThreadId.forFiber(t);
      t.state = FiberState.DONE;
      int st = KillThreadOps.killThread(snd, tid, "kt-dead");
      check("dead: DONE target returns CONTINUE", st == Abi.CONTINUE, "st=" + st);
      check("dead: sender never parks", senderPristine(snd), senderState(snd));
      check("dead: dead ack in trace", hasAck(s, snd.id, "dead"), "trace=" + s.trace);
      check("dead: no delivered ack", !hasAck(s, snd.id, "delivered"), "trace=" + s.trace);
      Fiber f2 = s.newFiber(0);
      clearRunq(s);
      ThreadId tid2 = ThreadId.forFiber(f2);
      f2.fault("kt-faulted");
      int st2 = KillThreadOps.killThread(snd, tid2, "kt-dead");
      check("dead: faulted target returns CONTINUE", st2 == Abi.CONTINUE, "st=" + st2);
      check("dead: sender still pristine", senderPristine(snd), senderState(snd));
      Fiber self = s.newFiber(0);
      clearRunq(s);
      self.state = FiberState.DONE;
      int st3 = KillThreadOps.killThread(self, ThreadId.forFiber(self), "kt-dead");
      check("dead: finished self returns CONTINUE", st3 == Abi.CONTINUE, "st=" + st3);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * Death races with a parked sender: the sender wakes with a {@code dead}
   * ack and resumes — never a throw, never a hang, never a false {@code
   * delivered} claim. Variant A posts the message and the target dies before
   * the owner applies it; variant B sync-enqueues and the target runs to
   * completion before ever reaching a delivery point.
   */
  private static void deadRaceParked() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber t = s.newFiber(0);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      t.mask = Abi.MASKED_UNINTERRUPTIBLE;
      t.next = doneInfo();
      AtomicBoolean contRan = new AtomicBoolean();
      snd.next = contInfo(contRan);
      s.unbindCarrier(0);
      int st = KillThreadOps.killThread(snd, ThreadId.forFiber(t), "kt-race");
      check("dead-race: posted kill returns BLOCK", st == Abi.BLOCK, "st=" + st);
      check("dead-race: sender parked", senderParkedOn(snd, t), senderState(snd));
      t.state = FiberState.DONE;
      s.ackThrowers(t, "dead");
      s.bindCarrier(0);
      s.caps.get(0).drainInbox();
      check("dead-race: dead ack in trace", hasAck(s, snd.id, "dead"), "trace=" + s.trace);
      check("dead-race: no delivered ack", !hasAck(s, snd.id, "delivered"), "trace=" + s.trace);
      check("dead-race: sender released", snd.blockedOn == null, senderState(snd));
      steps(s, 0, 5);
      check(
          "dead-race: sender continuation ran (no hang)", contRan.get(), "cont=" + contRan.get());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound on an early failure path.
      }
    }
    Scheduler s2 = new Scheduler(1);
    s2.bindCarrier(0);
    try {
      Fiber t = s2.newFiber(0);
      Fiber snd = s2.newFiber(0);
      clearRunq(s2);
      t.mask = Abi.MASKED_UNINTERRUPTIBLE;
      t.next = doneInfo();
      AtomicBoolean contRan = new AtomicBoolean();
      snd.next = contInfo(contRan);
      int st = KillThreadOps.killThread(snd, ThreadId.forFiber(t), "kt-race2");
      check("dead-race: sync kill returns BLOCK", st == Abi.BLOCK, "st=" + st);
      AsyncReq req = blockerReq(snd);
      addRunq(s2, t);
      steps(s2, 0, 8);
      check("dead-race: target DONE", t.state == FiberState.DONE, "state=" + t.state);
      check(
          "dead-race: request RELEASED",
          req != null && req.state() == AsyncReq.State.RELEASED,
          "req=" + req);
      check("dead-race: dead ack in trace", hasAck(s2, snd.id, "dead"), "trace=" + s2.trace);
      check(
          "dead-race: no delivered ack", !hasAck(s2, snd.id, "delivered"), "trace=" + s2.trace);
      check(
          "dead-race: sender continuation ran (no hang)", contRan.get(), "cont=" + contRan.get());
    } finally {
      s2.unbindCarrier(0);
    }
  }

  /** Unknown threads refuse loudly: non-holders, nulls, cross-scheduler. */
  private static void unknownRefusal() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber t = s.newFiber(0);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      try {
        KillThreadOps.killThread(snd, "not-a-thread", "kt-x");
        check("unknown: String arg throws", false, "no throw");
      } catch (IllegalArgumentException e) {
        check("unknown: String arg throws", true, "");
      }
      try {
        KillThreadOps.killThread(snd, t, "kt-x");
        check("unknown: raw Fiber arg throws", false, "no throw");
      } catch (IllegalArgumentException e) {
        check("unknown: raw Fiber arg throws", true, "");
      }
      try {
        KillThreadOps.killThread(snd, null, "kt-x");
        check("unknown: null holder throws", false, "no throw");
      } catch (NullPointerException e) {
        check("unknown: null holder throws", true, "");
      }
      try {
        KillThreadOps.killThread(snd, ThreadId.forFiber(t), null);
        check("unknown: null exception throws", false, "no throw");
      } catch (NullPointerException e) {
        check("unknown: null exception throws", true, "");
      }
      try {
        KillThreadOps.killThread(null, ThreadId.forFiber(t), "kt-x");
        check("unknown: null sender throws", false, "no throw");
      } catch (NullPointerException e) {
        check("unknown: null sender throws", true, "");
      }
      Scheduler s2 = new Scheduler(1);
      Fiber t2 = s2.newFiber(0);
      try {
        KillThreadOps.killThread(snd, ThreadId.forFiber(t2), "kt-x");
        check("unknown: cross-scheduler throws", false, "no throw");
      } catch (IllegalArgumentException e) {
        check("unknown: cross-scheduler throws", true, "");
      }
      check("unknown: sender untouched", senderPristine(snd), senderState(snd));
      // Cross-fiber kill with no sender continuation: loud refusal before any
      // park or enqueue; the target is untouched.
      Fiber live = s.newFiber(0);
      Fiber nos = s.newFiber(0);
      clearRunq(s);
      try {
        KillThreadOps.killThread(nos, ThreadId.forFiber(live), "kt-nocont");
        check("unknown: missing continuation throws", false, "no throw");
      } catch (IllegalStateException e) {
        check(
            "unknown: missing continuation throws",
            e.getMessage().contains("continuation"),
            e.getMessage());
      }
      check("unknown: refused sender pristine", senderPristine(nos), senderState(nos));
      check(
          "unknown: refused target untouched",
          live.pendingAsyncCount() == 0 && live.raised == null,
          "pending=" + live.pendingAsyncCount() + " raised=" + live.raised);
      // Self-kill needs no continuation (it never parks): still arms RAISE.
      Fiber self = s.newFiber(0);
      clearRunq(s);
      int selfSt = KillThreadOps.killThread(self, ThreadId.forFiber(self), "kt-self-nocont");
      check(
          "unknown: self without continuation still RAISEs",
          selfSt == Abi.RAISE && self.deliveringAsync,
          "st=" + selfSt + " delivering=" + self.deliveringAsync);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * Two capabilities with distinct owners: the sender parks on cap 1, the
   * target raises on cap 0, and the cross-cap wake releases the sender only
   * when its own owner drains. Completion ordering is exact: the {@code
   * delivered} ack is recorded while the sender is still parked, and the
   * continuation runs only after the sender's owner drains and schedules it.
   */
  private static void crossCapabilityResume() {
    Scheduler s = new Scheduler(2);
    try {
      Fiber t = s.newFiber(0);
      Fiber snd = s.newFiber(1);
      clearRunq(s);
      PayloadHandler h = catchPayload(t, Abi.UNMASKED);
      t.mask = Abi.UNMASKED;
      t.next = doneInfo();
      AtomicBoolean contRan = new AtomicBoolean();
      snd.next = contInfo(contRan);
      Object payload = "kt-xcap";
      s.bindCarrier(1);
      int st = KillThreadOps.killThread(snd, ThreadId.forFiber(t), payload);
      check("xcap: returns BLOCK", st == Abi.BLOCK, "st=" + st);
      check("xcap: sender parked on ThrowToBlocker", senderParkedOn(snd, t), senderState(snd));
      AsyncReq req = blockerReq(snd);
      check("xcap: continuation not run while parked", !contRan.get(), "cont=" + contRan.get());
      check("xcap: no ack before delivery", noAckYet(s, snd.id), "trace=" + s.trace);
      // Deliver on the target's owner while the sender's owner stays idle.
      s.unbindCarrier(1);
      s.bindCarrier(0);
      s.caps.get(0).drainInbox();
      check(
          "xcap: raise installed on target owner",
          t.raised != null && t.raised.payload() == payload && t.deliveringAsync,
          "raised=" + t.raised + " delivering=" + t.deliveringAsync);
      check("xcap: delivered ack recorded", hasAck(s, snd.id, "delivered"), "trace=" + s.trace);
      check(
          "xcap: handshake completed (RAISED)",
          req != null && req.state() == AsyncReq.State.RAISED,
          "req=" + req);
      check(
          "xcap: sender still parked before owner drain", senderParkedOn(snd, t), senderState(snd));
      check("xcap: continuation not run before owner drain", !contRan.get(), "cont=" + contRan.get());
      // Drain the sender's owner: the cross-cap wake releases the sender.
      s.unbindCarrier(0);
      s.bindCarrier(1);
      s.caps.get(1).drainInbox();
      check("xcap: sender released after owner drain", snd.blockedOn == null, senderState(snd));
      check("xcap: continuation not run before scheduling", !contRan.get(), "cont=" + contRan.get());
      steps(s, 1, 5);
      check("xcap: sender continuation ran on owner", contRan.get(), "cont=" + contRan.get());
      // Run the target to its handler on its own owner.
      s.unbindCarrier(1);
      s.bindCarrier(0);
      steps(s, 0, 8);
      check("xcap: handler caught payload", h.seen.get() == payload, "seen=" + h.seen.get());
      check("xcap: target DONE", t.state == FiberState.DONE, "state=" + t.state);
      check("xcap: no dead ack", !hasAck(s, snd.id, "dead"), "trace=" + s.trace);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound on an early failure path.
      }
      try {
        s.unbindCarrier(1);
      } catch (RuntimeException ignored) {
        // Already unbound on an early failure path.
      }
    }
  }

  /**
   * Masked-interruptible targets: an interruptible park raises promptly with
   * a synchronous acknowledgement (sender never parks — the pinned fast
   * path), while a running target queues the kill until it reaches an
   * interruptible wait, with the sender parked meanwhile.
   */
  private static void maskedInterruptible() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      MVar m = new MVar(s.trace);
      Fiber t = s.newFiber(0);
      clearRunq(s);
      PayloadHandler h = catchPayload(t, Abi.MASKED_INTERRUPTIBLE);
      t.mask = Abi.MASKED_INTERRUPTIBLE;
      t.next = Info.block(mvarTakeBody(m), 0, Abi.FUNCTION, "kt-mi-park", 0, 0, 0, 0);
      addRunq(s, t);
      steps(s, 0, 3);
      check(
          "mi: target BLOCKED at interruptible park",
          t.state == FiberState.BLOCKED && t.waitToken != null,
          "state=" + t.state + " token=" + t.waitToken);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      AtomicBoolean contRan = new AtomicBoolean();
      snd.next = contInfo(contRan);
      Object payload = "kt-mi";
      int st = KillThreadOps.killThread(snd, ThreadId.forFiber(t), payload);
      check("mi: interruptible park returns CONTINUE", st == Abi.CONTINUE, "st=" + st);
      check("mi: sender never parks on sync delivery", senderPristine(snd), senderState(snd));
      check("mi: delivered ack in trace", hasAck(s, snd.id, "delivered"), "trace=" + s.trace);
      check(
          "mi: raise installed",
          t.raised != null && t.raised.payload() == payload && t.deliveringAsync,
          "raised=" + t.raised + " delivering=" + t.deliveringAsync);
      steps(s, 0, 8);
      check("mi: handler caught payload", h.seen.get() == payload, "seen=" + h.seen.get());
      check("mi: target DONE", t.state == FiberState.DONE, "state=" + t.state);
      check(
          "mi: no spurious sender resume on sync path",
          !contRan.get(),
          "cont=" + contRan.get() + " " + senderState(snd));
    } finally {
      s.unbindCarrier(0);
    }
    Scheduler s2 = new Scheduler(1);
    s2.bindCarrier(0);
    try {
      MVar m2 = new MVar(s2.trace);
      Fiber t = s2.newFiber(0);
      Fiber snd = s2.newFiber(0);
      clearRunq(s2);
      PayloadHandler h = catchPayload(t, Abi.MASKED_INTERRUPTIBLE);
      t.mask = Abi.MASKED_INTERRUPTIBLE;
      t.next = Info.block(mvarTakeBody(m2), 0, Abi.FUNCTION, "kt-mi-run", 0, 0, 0, 0);
      AtomicBoolean contRan = new AtomicBoolean();
      snd.next = contInfo(contRan);
      Object payload = "kt-mi-q";
      int st = KillThreadOps.killThread(snd, ThreadId.forFiber(t), payload);
      check("mi: RUNNING MI returns BLOCK", st == Abi.BLOCK, "st=" + st);
      check("mi: sender parked while MI running", senderParkedOn(snd, t), senderState(snd));
      check("mi: queued while MI running", t.pendingAsyncCount() == 1, "n=" + t.pendingAsyncCount());
      check(
          "mi: not raised while MI running",
          t.raised == null && !t.deliveringAsync,
          "raised=" + t.raised + " delivering=" + t.deliveringAsync);
      addRunq(s2, t);
      steps(s2, 0, 10);
      check("mi: delivered at interruptible park", h.seen.get() == payload, "seen=" + h.seen.get());
      check("mi: delivered ack in trace", hasAck(s2, snd.id, "delivered"), "trace=" + s2.trace);
      check("mi: sender released", snd.blockedOn == null, senderState(snd));
      check("mi: queue drained", t.pendingAsyncCount() == 0, "n=" + t.pendingAsyncCount());
      check("mi: sender continuation ran", contRan.get(), "cont=" + contRan.get());
    } finally {
      s2.unbindCarrier(0);
    }
  }

  /**
   * Concurrent owners: two carrier threads kill across capabilities at once
   * (every kill takes the foreign park path), then drain concurrently. At
   * settle every payload is caught, every sender is released and resumed,
   * and every acknowledgement is exactly one {@code delivered}.
   */
  private static void concurrentOwners() {
    int per = 10;
    int total = 2 * per;
    Scheduler s = new Scheduler(2);
    List<Fiber> targets = new ArrayList<>();
    List<Fiber> senders = new ArrayList<>();
    List<PayloadHandler> handlers = new ArrayList<>();
    List<AtomicBoolean> conts = new ArrayList<>();
    List<Object> payloads = new ArrayList<>();
    for (int cap = 0; cap < 2; cap++) {
      for (int i = 0; i < per; i++) {
        Fiber t = s.newFiber(cap);
        PayloadHandler h = catchPayload(t, Abi.UNMASKED);
        t.mask = Abi.UNMASKED;
        t.next = doneInfo();
        Fiber snd = s.newFiber(1 - cap);
        AtomicBoolean ran = new AtomicBoolean();
        snd.next = contInfo(ran);
        Object payload = "kt-cc-" + cap + "-" + i;
        targets.add(t);
        senders.add(snd);
        handlers.add(h);
        conts.add(ran);
        payloads.add(payload);
      }
    }
    clearRunq(s);
    int[] statuses = new int[total];
    CyclicBarrier bar = new CyclicBarrier(2);
    CopyOnWriteArrayList<Throwable> errs = new CopyOnWriteArrayList<>();
    Thread[] th = new Thread[2];
    for (int cap = 0; cap < 2; cap++) {
      final int c = cap;
      th[cap] =
          new Thread(
              () -> {
                try {
                  s.bindCarrier(c);
                  bar.await();
                  // Kill the pairs whose targets live on the OTHER cap, so
                  // every kill here takes the foreign park path.
                  for (int i = (1 - c) * per; i < (2 - c) * per; i++) {
                    statuses[i] =
                        KillThreadOps.killThread(
                            senders.get(i), ThreadId.forFiber(targets.get(i)), payloads.get(i));
                  }
                  s.caps.get(c).drainInbox();
                } catch (Throwable e) {
                  errs.add(e);
                } finally {
                  s.unbindCarrier(c);
                }
              });
      th[cap].start();
    }
    try {
      th[0].join();
      th[1].join();
    } catch (InterruptedException ie) {
      Thread.currentThread().interrupt();
      errs.add(ie);
    }
    check("conc: no worker exceptions", errs.isEmpty(), String.valueOf(errs));
    int blocked = 0;
    for (int st : statuses) {
      if (st == Abi.BLOCK) {
        blocked++;
      }
    }
    check("conc: every kill took the foreign park path", blocked == total, "blocked=" + blocked);
    try {
      // Quiesce both inboxes before scheduling any fiber, so every
      // raise-site release wake is applied before any target can complete
      // (a target that completes first would redundantly re-release, by the
      // existing death drain, a sender whose wake is still queued —
      // idempotent, but noisy in the ack trace).
      for (int round = 0; round < 3; round++) {
        s.bindCarrier(0);
        s.caps.get(0).drainInbox();
        s.unbindCarrier(0);
        s.bindCarrier(1);
        s.caps.get(1).drainInbox();
        s.unbindCarrier(1);
      }
      for (int round = 0; round < 6; round++) {
        steps(s, 0, 40);
        steps(s, 1, 40);
      }
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound on an early failure path.
      }
      try {
        s.unbindCarrier(1);
      } catch (RuntimeException ignored) {
        // Already unbound on an early failure path.
      }
    }
    int caught = 0;
    for (int i = 0; i < total; i++) {
      if (handlers.get(i).seen.get() == payloads.get(i)) {
        caught++;
      }
    }
    check("conc: all handlers caught payloads", caught == total, caught + "/" + total);
    int stuck = 0;
    for (Fiber snd : senders) {
      if (snd.blockedOn != null || snd.state == FiberState.BLOCKED) {
        stuck++;
      }
    }
    check("conc: no stuck senders", stuck == 0, "stuck=" + stuck);
    int ran = 0;
    for (AtomicBoolean b : conts) {
      if (b.get()) {
        ran++;
      }
    }
    check("conc: all sender continuations ran", ran == total, ran + "/" + total);
    check("conc: delivered acks complete", ackCount(s, "delivered") == total, "trace=" + s.trace);
    check("conc: no dead acks", ackCount(s, "dead") == 0, "trace=" + s.trace);
  }

  public static void main(String[] args) {
    selfKill(Abi.UNMASKED);
    selfKill(Abi.MASKED_UNINTERRUPTIBLE);
    crossFiberParked();
    maskedQueuedNotLost();
    deadTarget();
    deadRaceParked();
    unknownRefusal();
    crossCapabilityResume();
    maskedInterruptible();
    concurrentOwners();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("killthread-cases " + passed);
  }
}
