// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * W1.2-r2 ownership probes: real-thread O2-2, mutation pins for drain/token,
 * wake-site funnel, applyWake BLOCKED(token) discipline. Not counted by
 * {@link SelfCheck} / e2e EXPECTED_CHECKS — named by {@code rts-iface-check}.
 */
public final class OwnershipCheck {
  private OwnershipCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static int run() {
    FAILURES.clear();
    wakeSitesPostToOwner();
    parkTwiceViaStepDrain();
    applyWakeNoOpWhenNotBlocked();
    wakeCreditSurvivesPrePark();
    shutdownSettlesParked();
    ownerOnlyDrainInStep();
    mutationDrainAtSafePointPinned();
    mutationStaleTokenPinned();
    mutationStepOwnerDrainPinned();
    realThreadCrossCapWakes();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("ownership-ok " + (10));
  }

  /** O2-1: production wake helpers post; bare ready is not the wake success path. */
  private static void wakeSitesPostToOwner() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber waiter = s.newFiber(0);
    waiter.next = ReEnter.frame();
    int st = m.take(waiter);
    check("wake-site: MVar.take parks BLOCK", st == Abi.BLOCK, "st=" + st);
    check("wake-site: MVar.take BLOCKED", waiter.state == FiberState.BLOCKED, "got " + waiter.state);
    Fiber putter = s.newFiber(0);
    putter.r[1] = "v";
    m.put(putter);
    check(
        "wake-site: MVar.put posted handoff",
        s.trace.stream().anyMatch(t -> t.startsWith("post MessageHandOffComplete")),
        "trace=" + s.trace);
    s.caps.get(0).drainInbox();
    check("wake-site: owner handoff READY", waiter.state == FiberState.READY, "got " + waiter.state);
    check("wake-site: owner cleared blockedOn", waiter.blockedOn == null, "left " + waiter.blockedOn);

    // Bare ready must not write READY (negative: not the production wake path).
    Fiber blocked = s.newFiber(0);
    StubBlocker b = new StubBlocker();
    blocked.next = reparkInfo(b, "bare");
    s.caps.get(0).runq.remove(blocked);
    Dispatcher.run(blocked);
    s.ready(blocked);
    check(
        "wake-site: bare ready leaves BLOCKED",
        blocked.state == FiberState.BLOCKED,
        "got " + blocked.state);
  }

  /** Mutation pin: Dispatcher.drainAtSafePoint applies inbox (M2). */
  private static void mutationDrainAtSafePointPinned() {
    Scheduler s = new Scheduler(1);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(0);
    AtomicInteger parks = new AtomicInteger();
    f.next = reparkInfoCounting(b, parks, "m2a", 1L);
    s.caps.get(0).runq.pollFirst();
    Dispatcher.run(f);
    Object token = f.waitToken;
    s.postToOwner(f, new MessageWakeup(f, token));
    f.next = reparkInfoCounting(b, parks, "m2b", 2L);
    int st = Dispatcher.run(f);
    check("mut-M2: safe-point drain repark BLOCK", st == Abi.BLOCK, "st=" + st);
    check("mut-M2: parked twice", parks.get() == 2, "parks=" + parks.get());
  }

  /** Mutation pin: stale token refused (M5). */
  private static void mutationStaleTokenPinned() {
    Scheduler s = new Scheduler(1);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(0);
    f.next = reparkInfo(b, "m5");
    s.caps.get(0).runq.pollFirst();
    Dispatcher.run(f);
    Object first = f.waitToken;
    s.postToOwner(f, new MessageWakeup(f, first));
    s.caps.get(0).drainInbox();
    check("mut-M5: first wake READY", f.state == FiberState.READY, "got " + f.state);
    f.next = reparkInfo(b, "m5b");
    Dispatcher.run(f);
    Object second = f.waitToken;
    check("mut-M5: reparks", f.state == FiberState.BLOCKED && second != first, "");
    s.postToOwner(f, new MessageWakeup(f, first));
    s.caps.get(0).drainInbox();
    check(
        "mut-M5: stale refused still BLOCKED",
        f.state == FiberState.BLOCKED,
        "got " + f.state + " trace=" + s.trace);
    check(
        "mut-M5: stale traced",
        s.trace.stream().anyMatch(t -> t.equals("wakeup-stale " + f.id)),
        "trace=" + s.trace);
  }

  private static void parkTwiceViaStepDrain() {
    Scheduler s = new Scheduler(1);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(0);
    AtomicInteger parks = new AtomicInteger();
    f.next = reparkInfoCounting(b, parks, "f7d1", 10L);
    s.step();
    check("F7D-1r2: parked", f.state == FiberState.BLOCKED && parks.get() == 1, "p=" + parks.get());
    Object token = f.waitToken;
    s.postToOwner(f, new MessageWakeup(f, token));
    f.next = reparkInfoCounting(b, parks, "f7d1b", 11L);
    s.step();
    check("F7D-1r2: woke and ran", parks.get() == 2 && f.state == FiberState.BLOCKED, "p=" + parks.get());
  }

  private static void applyWakeNoOpWhenNotBlocked() {
    Scheduler s = new Scheduler(1);
    Fiber sender = s.newFiber(0);
    Fiber target = s.newFiber(0);
    sender.blockedOn = target; // throwTo-sender shape: RUNNING + blockedOn
    Object tok = new Object();
    sender.waitToken = null;
    s.postToOwner(sender, new MessageWakeup(sender, tok));
    s.caps.get(0).drainInbox();
    check(
        "O2-3: RUNNING wake is credit not READY",
        sender.state == FiberState.RUNNING && sender.wakeCredits == 1,
        "state=" + sender.state + " credits=" + sender.wakeCredits);
    check("O2-3: blockedOn preserved", sender.blockedOn == target, "cleared");
  }

  private static void wakeCreditSurvivesPrePark() {
    Scheduler s = new Scheduler(1);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(0);
    Object tok = new Object();
    s.postToOwner(f, new MessageWakeup(f, tok));
    s.caps.get(0).drainInbox();
    check("O2-5: credit recorded", f.wakeCredits == 1, "credits=" + f.wakeCredits);
    f.next = ReEnter.frame();
    WaitEdge edge =
        new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "c", f, 1L);
    Fiber.park(f, b, edge);
    check("O2-5: park consumes credit stays RUNNING", f.state == FiberState.RUNNING, "got " + f.state);
    check("O2-5: credit zero", f.wakeCredits == 0, "credits=" + f.wakeCredits);
  }

  private static void shutdownSettlesParked() {
    Scheduler s = new Scheduler(1);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(0);
    f.next = reparkInfo(b, "shut");
    s.caps.get(0).runq.pollFirst();
    Dispatcher.run(f);
    check("O2-6: parked before shutdown", f.state == FiberState.BLOCKED, "");
    s.shutdown();
    check("O2-6: shutdown DONE", f.state == FiberState.DONE, "got " + f.state);
  }

  private static void ownerOnlyDrainInStep() {
    Scheduler s = new Scheduler(2);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(1);
    f.next = reparkInfo(b, "own");
    synchronized (RtsLock.LOCK) {
      s.caps.get(1).runq.remove(f);
    }
    Dispatcher.run(f);
    Object token = f.waitToken;
    s.postToOwner(f, new MessageWakeup(f, token));
    check("O2-10: message on cap1", !s.caps.get(1).inbox.isEmpty(), "empty");
    // Non-owner drain must not apply.
    s.caps.get(0).drainInbox();
    check("O2-10: still BLOCKED after foreign drain", f.state == FiberState.BLOCKED, "got " + f.state);
    check("O2-10: message still on cap1", !s.caps.get(1).inbox.isEmpty(), "stolen");
    s.caps.get(1).drainInbox();
    check("O2-10: owner drain READY", f.state == FiberState.READY, "got " + f.state);
  }

  /** Mutation pin: step's owner drain applies a posted wake (M1 would go green without this). */
  private static void mutationStepOwnerDrainPinned() {
    Scheduler s = new Scheduler(1);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(0);
    AtomicInteger parks = new AtomicInteger();
    f.next = reparkInfoCounting(b, parks, "m1a", 1L);
    boolean progressed = s.step();
    check("mut-M1: first step parks", progressed && f.state == FiberState.BLOCKED, "state=" + f.state);
    Object token = f.waitToken;
    s.postToOwner(f, new MessageWakeup(f, token));
    f.next = reparkInfoCounting(b, parks, "m1b", 2L);
    progressed = s.step();
    check(
        "mut-M1: step drain applies wake",
        progressed && parks.get() == 2 && f.state == FiberState.BLOCKED,
        "state=" + f.state + " parks=" + parks.get() + " trace=" + s.trace);
    check(
        "mut-M1: wakeup applied traced",
        s.trace.stream().anyMatch(t -> t.startsWith("wakeup " + f.id)),
        "trace=" + s.trace);
  }

  /**
   * O2-2: two capabilities, two platform threads, cross-cap postToOwner; no
   * duplicate enqueue; no ready of DONE; value conservation on trace posts.
   */
  private static void realThreadCrossCapWakes() {
    final int fibers = 32;
    final int rounds = 40;
    Scheduler s = new Scheduler(2);
    List<Fiber> parked = new ArrayList<>();
    StubBlocker b = new StubBlocker();
    for (int i = 0; i < fibers; i++) {
      Fiber f = s.newFiber(i % 2);
      f.next = reparkInfo(b, "rt" + i);
      synchronized (RtsLock.LOCK) {
        s.caps.get(f.capId).runq.remove(f);
      }
      Dispatcher.run(f);
      parked.add(f);
    }
    CountDownLatch start = new CountDownLatch(1);
    AtomicInteger posts = new AtomicInteger();
    AtomicReference<Throwable> boom = new AtomicReference<>();
    ExecutorService pool = Executors.newFixedThreadPool(3);
    try {
      pool.execute(
          () -> {
            try {
              start.await();
              for (int r = 0; r < rounds; r++) {
                for (Fiber f : parked) {
                  if (f.state == FiberState.DONE) {
                    continue;
                  }
                  Object tok = f.waitToken;
                  if (tok == null) {
                    continue;
                  }
                  s.postToOwner(f, new MessageWakeup(f, tok));
                  posts.incrementAndGet();
                }
                Thread.yield();
              }
            } catch (Throwable t) {
              boom.set(t);
            }
          });
      pool.execute(
          () -> {
            try {
              start.await();
              for (int r = 0; r < rounds * 4; r++) {
                s.caps.get(0).drainInbox();
                Thread.yield();
              }
            } catch (Throwable t) {
              boom.set(t);
            }
          });
      pool.execute(
          () -> {
            try {
              start.await();
              for (int r = 0; r < rounds * 4; r++) {
                s.caps.get(1).drainInbox();
                Thread.yield();
              }
            } catch (Throwable t) {
              boom.set(t);
            }
          });
      start.countDown();
      pool.shutdown();
      check("O2-2: pool terminated", pool.awaitTermination(30, TimeUnit.SECONDS), "timeout");
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      check("O2-2: interrupted", false, e.toString());
      return;
    }
    check("O2-2: no carrier exception", boom.get() == null, String.valueOf(boom.get()));
    for (Capability c : s.caps) {
      c.drainInbox();
    }
    Set<Fiber> seen = new HashSet<>();
    int dequeued = 0;
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        for (Fiber f : List.copyOf(c.runq)) {
          dequeued++;
          if (!seen.add(f)) {
            check("O2-2: duplicate on runq", false, "fiber " + f.id);
          }
        }
      }
    }
    check("O2-2: no duplicates", seen.size() == dequeued, "dequeued=" + dequeued + " distinct=" + seen.size());
    long postLines =
        s.trace.stream().filter(t -> t.startsWith("post MessageWakeup")).count();
    check(
        "O2-2: post trace conserved",
        postLines == posts.get(),
        "posts=" + posts.get() + " traced=" + postLines);
    for (Fiber f : parked) {
      check("O2-2: not DONE resurrect", f.state != FiberState.DONE || !seen.contains(f), "id=" + f.id);
    }
  }

  private static Info reparkInfo(StubBlocker b, String name) {
    return reparkInfoCounting(b, new AtomicInteger(), name, 1L);
  }

  private static Info reparkInfoCounting(
      StubBlocker b, AtomicInteger parks, String name, long edgeTok) {
    return Info.block(
        new Code() {
          @Override
          public int run(int label, Fiber fiber) {
            fiber.next = ReEnter.frame();
            WaitEdge edge =
                new WaitEdge(
                    WaitEdge.Kind.MVAR,
                    WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
                    name,
                    fiber,
                    edgeTok);
            Fiber.park(fiber, b, edge);
            parks.incrementAndGet();
            return fiber.state == FiberState.BLOCKED ? Abi.BLOCK : Abi.CONTINUE;
          }

          @Override
          public Info info(int label) {
            return Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
          }
        },
        0,
        Abi.FUNCTION,
        name,
        0,
        0,
        0,
        0);
  }

  private static final class StubBlocker implements Blocker {
    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {}

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      return CancelResult.REMOVED;
    }
  }
}
