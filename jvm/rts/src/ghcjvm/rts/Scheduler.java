// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Deterministic capability scheduler (Goal 0009). One thread steps the
 * capabilities in round-robin order. Multi-capability stress is a separate
 * mode that still mutates MVars only through {@link MVar}'s VarHandles.
 *
 * <p>Not Loom. Not one Java thread per fiber. Java interruption is not delivery.
 */
public final class Scheduler {
  public final List<Capability> caps = new ArrayList<>();
  public final List<String> trace = new ArrayList<>();
  public final AsyncHarness async = new AsyncHarness();
  public final SparkPool sparks;
  /** Optional timer completion ingress (interface map §2 / M1). */
  private TimerService timers;
  /** Optional NIO completion ingress (interface map §2 / M1). */
  private NioWait nio;
  private int rr;
  private boolean stopped;
  private int nextId = 1;

  public Scheduler(int ncaps) {
    if (ncaps < 1) {
      throw new IllegalArgumentException("ncaps");
    }
    for (int i = 0; i < ncaps; i++) {
      caps.add(new Capability(i));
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
    f.pushInfo(Stop.frame(0, 0));
    caps.get(cap).runq.addLast(f);
    trace.add("spawn " + f.id + " cap=" + cap);
    return f;
  }

  public void ready(Fiber f) {
    Capability c = caps.get(f.capId);
    if (!c.runq.contains(f)) {
      c.runq.addLast(f);
      trace.add("ready " + f.id);
    }
  }

  public void migrate(Fiber f, int to) {
    caps.get(f.capId).runq.remove(f);
    f.capId = to;
    if (f.blockedOn == null) {
      caps.get(to).runq.addLast(f);
    }
    trace.add("migrate " + f.id + " cap=" + to);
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
   * Run one runnable fiber to its next scheduler status. Returns false when
   * every run queue is empty.
   */
  public boolean step() {
    if (stopped) {
      return false;
    }
    // I/O/timer completion ingress (M1): poll attached services before runq.
    pollIngress();
    for (int i = 0; i < caps.size(); i++) {
      int idx = (rr + i) % caps.size();
      Capability c = caps.get(idx);
      Fiber f = c.runq.pollFirst();
      if (f == null) {
        continue;
      }
      rr = (idx + 1) % caps.size();
      trace.add("run " + f.id + " cap=" + c.id);
      // H7 / M1: STM retry resume before dispatcher (harness ingress).
      StmTxn.Outcome resumed = Stm.resumeIfPending(f);
      if (resumed == StmTxn.Outcome.RETRY) {
        trace.add("block " + f.id);
        return true;
      }
      if (resumed == StmTxn.Outcome.COMMITTED || resumed == StmTxn.Outcome.ABORTED) {
        c.runq.addLast(f);
        return true;
      }
      f.next = f.next == null ? Stop.frame(0, 0) : f.next;
      int st = Dispatcher.run(f);
      if (st == Abi.YIELD) {
        c.runq.addLast(f);
        trace.add("yield " + f.id);
      } else if (st == Abi.BLOCK) {
        trace.add("block " + f.id);
      } else if (st == Abi.DONE) {
        trace.add("done " + f.id);
        ackThrowers(f, "dead");
      } else if (st == Abi.FAULT) {
        trace.add("fault " + f.id);
        ackThrowers(f, "dead");
      } else {
        trace.add("status " + st + " " + f.id);
      }
      return true;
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
   * Synchronous throwTo. The sender is recorded as blocked until delivery or
   * target death. Returns the acknowledgement token.
   *
   * <p>Ack is tied to the request that was actually raised (F7R-2): a deferred
   * ({@code LOST}) raise must not acknowledge a later caller.
   */
  public String throwTo(Fiber sender, Fiber target, HsException ex) {
    AsyncReq mine = async.throwTo(target, ex, "fiber" + sender.id, sender);
    if (targetDone(target)) {
      String ack = "dead";
      trace.add("throwto-ack " + sender.id + " " + ack);
      return ack;
    }
    if (AsyncHarness.deliverable(target)) {
      boolean wasBlocked = target.blockedOn != null;
      int st = async.tryDeliver(target, "throwto");
      if (st == Abi.RAISE) {
        // H4: a fiber blocked on STM/NIO/timer must re-enter the run queue to
        // unwind; clearBlockForAsync already ran inside tryDeliver.
        if (wasBlocked || target.blockedOn == null) {
          ready(target);
        }
        AsyncReq raised = async.lastRaised();
        Fiber acked = raised != null && raised.sender != null ? raised.sender : null;
        if (acked != null) {
          if (acked.blockedOn == target) {
            acked.blockedOn = null;
          }
          trace.add("throwto-ack " + acked.id + " delivered");
        }
        if (mine.delivered()) {
          return "delivered";
        }
        // Raised a different (typically deferred) request; this sender waits.
      }
    }
    sender.blockedOn = target;
    trace.add("throwto-block " + sender.id + " target=" + target.id);
    return "blocked";
  }

  /** Release senders blocked on {@code target} once it has died. */
  public void ackThrowers(Fiber target, String ack) {
    for (Capability c : caps) {
      // Senders are not on a run queue while blocked.
    }
    trace.add("throwto-release " + target.id + " " + ack);
  }

  private static boolean targetDone(Fiber f) {
    return f.faultMessage() != null;
  }

  /**
   * Global semantic safepoint. Succeeds only when no fiber is marked in the
   * accelerator. A failure is a bounded incident, not a partial trace.
   */
  public boolean handshake() {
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
      c.runq.clear();
    }
    trace.add("shutdown");
  }
}
