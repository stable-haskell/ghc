// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * W1.3 MVar probes (fix tip). O2T-4: under {@link RtsLock}, concurrent tryPut /
 * tryTake cannot observe a null CONTINUE (both ops hold the same lock for the
 * whole transition; the in-lock value-before-FULL store order is therefore
 * unobservable — the gate is null-CONTINUE=0, not a store-order litmus).
 * Invoked from {@link OwnershipCheck}.
 */
public final class MVarCheck {
  private MVarCheck() {}

  /**
   * MR-6: N calibrated to historical null rate (~3–13 / 200000 on a milder
   * probe ⇒ ≥0.3 / 20000 expected if the race returned). Tip requires 0.
   */
  public static final int O2T4_SAMPLE = 20_000;

  public static final String O2T4_FN_BOUND =
      "N=20000; under RtsLock null-CONTINUE must be 0; "
          + "historical unlocked race ≥3/200000 ⇒ ≥0.3 expected in 20000 if race returned; "
          + "in-lock value-before-FULL order is unobservable to concurrent tryTake";

  /**
   * Returns count of successful tryTake CONTINUEs that observed a null value.
   * RF-1: registered fibers via {@link Scheduler#newFiber} (unqueued) — production
   * spawn shape; same null-CONTINUE=0 claim under {@link RtsLock}.
   */
  public static int o2t4NullTakes(int rounds) {
    return o2t4NullTakes(rounds, true);
  }

  /**
   * Dual-evidence / RF-1: {@code registered=false} uses bare {@code new Fiber}
   * (no scheduler); {@code registered=true} uses {@link Scheduler#newFiber}.
   * OwnershipCheck gates the registered path only.
   */
  public static int o2t4NullTakes(int rounds, boolean registered) {
    int nullContinues = 0;
    int progressEvery = Math.max(1, rounds / 10);
    // One scheduler + two registered fibers for the whole sample (RF-1).
    // Bare path keeps per-round construction for dual evidence.
    Scheduler shared = registered ? new Scheduler(1) : null;
    Fiber regPut = registered ? newUnqueued(shared, 0) : null;
    Fiber regTake = registered ? newUnqueued(shared, 0) : null;
    for (int i = 0; i < rounds; i++) {
      if (i > 0 && i % progressEvery == 0) {
        System.out.println(
            "o2t4-progress "
                + i
                + "/"
                + rounds
                + " nulls="
                + nullContinues
                + (registered ? " registered" : " bare"));
      }
      List<String> trace =
          registered ? shared.trace : Collections.synchronizedList(new ArrayList<>());
      MVar m = new MVar(trace);
      CountDownLatch go = new CountDownLatch(1);
      AtomicInteger putOk = new AtomicInteger(0);
      AtomicReference<Object> taken = new AtomicReference<>();
      AtomicInteger takeOk = new AtomicInteger(0);
      final Fiber putFiber =
          registered ? regPut : new Fiber(Abi.DEFAULT_FUEL, 64, false);
      final Fiber takeFiber =
          registered ? regTake : new Fiber(Abi.DEFAULT_FUEL, 64, false);
      Thread putter =
          new Thread(
              () -> {
                await(go);
                putFiber.r[1] = "V";
                putFiber.w[0] = 0;
                m.tryPut(putFiber);
                if (putFiber.w[0] == 1) {
                  putOk.set(1);
                }
              },
              "o2t4-put");
      Thread taker =
          new Thread(
              () -> {
                await(go);
                takeFiber.w[0] = 0;
                takeFiber.r[0] = null;
                for (int spin = 0; spin < 2_000_000; spin++) {
                  m.tryTake(takeFiber);
                  if (takeFiber.w[0] == 1) {
                    taken.set(takeFiber.r[0]);
                    takeOk.set(1);
                    return;
                  }
                  Thread.onSpinWait();
                }
              },
              "o2t4-take");
      putter.start();
      taker.start();
      go.countDown();
      join(putter);
      join(taker);
      if (putOk.get() == 1 && takeOk.get() == 1 && taken.get() == null) {
        nullContinues++;
      }
    }
    System.out.println(
        "o2t4-progress "
            + rounds
            + "/"
            + rounds
            + " nulls="
            + nullContinues
            + (registered ? " registered" : " bare"));
    return nullContinues;
  }

  /** OwnershipCheck hook: fail if any null CONTINUE at {@link #O2T4_SAMPLE} (registered). */
  static void o2t4NoNullContinue(OwnershipCheckHarness h) {
    int nulls = o2t4NullTakes(O2T4_SAMPLE, true);
    h.check(
        "O2T-4: no null CONTINUE under RtsLock registered (" + nulls + "/" + O2T4_SAMPLE + ")",
        nulls == 0,
        "nullContinues=" + nulls + "; " + O2T4_FN_BOUND);
  }

  /**
   * GHC put-into-empty: all readers then one taker; cell EMPTY afterwards.
   * Readers are LIFO (head-inserted).
   */
  static void putHandOffReadersThenTaker(OwnershipCheckHarness h) {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber rOlder = s.newFiber(0);
    rOlder.next = ContinueResume.frame();
    Fiber rNewer = s.newFiber(0);
    rNewer.next = ContinueResume.frame();
    Fiber taker = s.newFiber(0);
    taker.next = ContinueResume.frame();
    h.check("hand-off: older read parks", m.read(rOlder) == Abi.BLOCK, "st");
    h.check("hand-off: newer read parks", m.read(rNewer) == Abi.BLOCK, "st");
    h.check("hand-off: take parks", m.take(taker) == Abi.BLOCK, "st");
    Fiber putter = newUnqueued(s, 0);
    putter.r[1] = "H";
    putter.next = ContinueResume.frame();
    h.check("hand-off: put CONTINUE", m.put(putter) == Abi.CONTINUE, "st");
    h.check("hand-off: EMPTY after taker", !m.isFull(), "still FULL");
    h.check(
        "hand-off: posted MessageHandOffComplete before drain",
        s.trace.stream().anyMatch(t -> t.startsWith("post MessageHandOffComplete")),
        "trace=" + s.trace);
    s.caps.get(0).drainInbox();
    h.check("hand-off: newer reader READY first (LIFO)", rNewer.state == FiberState.READY, "got " + rNewer.state);
    h.check("hand-off: older reader READY", rOlder.state == FiberState.READY, "got " + rOlder.state);
    h.check("hand-off: taker READY", taker.state == FiberState.READY, "got " + taker.state);
    h.check("hand-off: newer saw H", "H".equals(rNewer.r[0]), "got " + rNewer.r[0]);
    h.check("hand-off: older saw H", "H".equals(rOlder.r[0]), "got " + rOlder.r[0]);
    h.check("hand-off: taker saw H", "H".equals(taker.r[0]), "got " + taker.r[0]);
  }

  /**
   * MR-4: observe reader wake order via per-message post order (LIFO → newer
   * first). Goes red if readers are linked FIFO ({@code addLast}) — older would
   * be posted first. Do not infer order from a single {@code drainInbox()} that
   * applies both messages (MV17-2).
   */
  static void readerWakeOrderLifo(OwnershipCheckHarness h) {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber rOlder = s.newFiber(0);
    rOlder.next = ContinueResume.frame();
    Fiber rNewer = s.newFiber(0);
    rNewer.next = ContinueResume.frame();
    h.check("reader-order: older parks", m.read(rOlder) == Abi.BLOCK, "st");
    h.check("reader-order: newer parks", m.read(rNewer) == Abi.BLOCK, "st");
    Fiber putter = newUnqueued(s, 0);
    putter.r[1] = "ORD";
    putter.next = ContinueResume.frame();
    h.check("reader-order: put CONTINUE", m.put(putter) == Abi.CONTINUE, "st");
    List<Long> wakeOrder = new ArrayList<>();
    for (String t : s.trace) {
      if (t.startsWith("post MessageHandOffComplete ")) {
        wakeOrder.add(Long.valueOf(t.substring("post MessageHandOffComplete ".length()).trim()));
      }
    }
    h.check(
        "reader-order: newer posted before older (LIFO; red on FIFO)",
        wakeOrder.size() >= 2
            && wakeOrder.get(0).longValue() == rNewer.id
            && wakeOrder.get(1).longValue() == rOlder.id,
        "order=" + wakeOrder + " newer=" + rNewer.id + " older=" + rOlder.id);
    s.caps.get(0).drainInbox();
    h.check("reader-order: newer READY", rNewer.state == FiberState.READY, "got " + rNewer.state);
    h.check("reader-order: older READY", rOlder.state == FiberState.READY, "got " + rOlder.state);
    h.check("reader-order: newer saw ORD", "ORD".equals(rNewer.r[0]), "got " + rNewer.r[0]);
    h.check("reader-order: older saw ORD", "ORD".equals(rOlder.r[0]), "got " + rOlder.r[0]);
  }

  /**
   * MV17-2: two parked takers + two puts — FIFO delivers first put to older
   * taker. Goes red if {@code takeQ.pollLast()} (takers-LIFO).
   */
  static void takerFifoOrder(OwnershipCheckHarness h) {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber tOlder = s.newFiber(0);
    tOlder.next = ContinueResume.frame();
    Fiber tNewer = s.newFiber(0);
    tNewer.next = ContinueResume.frame();
    h.check("taker-fifo: older parks", m.take(tOlder) == Abi.BLOCK, "st");
    h.check("taker-fifo: newer parks", m.take(tNewer) == Abi.BLOCK, "st");
    Fiber p1 = newUnqueued(s, 0);
    p1.r[1] = "A";
    p1.next = ContinueResume.frame();
    h.check("taker-fifo: put A CONTINUE", m.put(p1) == Abi.CONTINUE, "st");
    Fiber p2 = newUnqueued(s, 0);
    p2.r[1] = "B";
    p2.next = ContinueResume.frame();
    h.check("taker-fifo: put B CONTINUE", m.put(p2) == Abi.CONTINUE, "st");
    s.caps.get(0).drainInbox();
    h.check("taker-fifo: older READY", tOlder.state == FiberState.READY, "got " + tOlder.state);
    h.check("taker-fifo: newer READY", tNewer.state == FiberState.READY, "got " + tNewer.state);
    h.check("taker-fifo: older got A (FIFO)", "A".equals(tOlder.r[0]), "got " + tOlder.r[0]);
    h.check("taker-fifo: newer got B (FIFO)", "B".equals(tNewer.r[0]), "got " + tNewer.r[0]);
  }

  /**
   * MR-9: tryRead succeeds on FULL without emptying; fails on EMPTY without park;
   * isEmpty tracks FULL/EMPTY across take-refill (no FULL-without-value).
   */
  static void tryReadAndIsEmpty(OwnershipCheckHarness h) {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.next = ContinueResume.frame();
    h.check("tryRead: empty fails", m.tryRead(f) == Abi.CONTINUE && f.w[0] == 0, "w0=" + f.w[0]);
    h.check("tryRead: empty stays empty", m.isEmpty() && !m.isFull(), "state");
    Fiber putter = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    putter.r[1] = "TR";
    putter.next = ContinueResume.frame();
    h.check("tryRead: put CONTINUE", m.put(putter) == Abi.CONTINUE, "st");
    h.check("tryRead: full not empty", m.isFull() && !m.isEmpty(), "state");
    f.w[0] = -1;
    f.r[0] = null;
    h.check(
        "tryRead: full succeeds",
        m.tryRead(f) == Abi.CONTINUE && f.w[0] == 1 && "TR".equals(f.r[0]),
        "w0=" + f.w[0] + " r0=" + f.r[0]);
    h.check("tryRead: still FULL after tryRead", m.isFull() && !m.isEmpty(), "emptied");
    Fiber taker = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    taker.next = ContinueResume.frame();
    h.check("tryRead: take gets TR", m.take(taker) == Abi.CONTINUE && "TR".equals(taker.r[0]), "");
    h.check("tryRead: empty after take", m.isEmpty() && !m.isFull(), "state");
  }

  /** Take refill from a waiting putter leaves FULL. */
  static void takeRefillLeavesFull(OwnershipCheckHarness h) {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber putter = s.newFiber(0);
    putter.r[1] = "R";
    putter.next = ContinueResume.frame();
    Fiber seed = newUnqueued(s, 0);
    seed.r[1] = "S";
    m.put(seed);
    h.check("refill: first put FULL", m.isFull(), "empty");
    h.check("refill: second put parks", m.put(putter) == Abi.BLOCK, "st");
    Fiber taker = newUnqueued(s, 0);
    taker.next = ContinueResume.frame();
    h.check("refill: take CONTINUE", m.take(taker) == Abi.CONTINUE, "st");
    h.check("refill: took seed", "S".equals(taker.r[0]), "got " + taker.r[0]);
    h.check("refill: FULL after putter hand-off", m.isFull(), "empty");
    h.check(
        "refill: posted MessageHandOffComplete before drain",
        s.trace.stream().anyMatch(t -> t.startsWith("post MessageHandOffComplete")),
        "trace=" + s.trace);
    s.caps.get(0).drainInbox();
    h.check("refill: putter READY", putter.state == FiberState.READY, "got " + putter.state);
    Fiber take2 = newUnqueued(s, 0);
    h.check(
        "refill: second take gets R",
        m.take(take2) == Abi.CONTINUE && "R".equals(take2.r[0]),
        "got " + take2.r[0]);
  }
  /**
   * MR-2: cancel(Fiber, Object) must take RtsLock. Holder thread keeps the lock
   * and mutates a queue; cancel on another thread must block until unlock.
   */
  static void cancelTakesRtsLock(OwnershipCheckHarness h) {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber waiter = s.newFiber(0);
    waiter.next = ContinueResume.frame();
    h.check("cancel-lock: park take", m.take(waiter) == Abi.BLOCK, "st");
    Object token = waiter.waitToken;
    h.check("cancel-lock: has token", token != null, "token");
    CountDownLatch holding = new CountDownLatch(1);
    CountDownLatch release = new CountDownLatch(1);
    AtomicReference<CancelResult> result = new AtomicReference<>();
    AtomicReference<Throwable> boom = new AtomicReference<>();
    Thread holder =
        new Thread(
            () -> {
              synchronized (RtsLock.LOCK) {
                holding.countDown();
                await(release);
                m.waiters();
              }
            },
            "cancel-lock-holder");
    Thread canceler =
        new Thread(
            () -> {
              try {
                if (!holding.await(5, TimeUnit.SECONDS)) {
                  boom.set(new IllegalStateException("holder never acquired"));
                  return;
                }
                long start = System.nanoTime();
                result.set(m.cancel(waiter, token));
                long waitedNs = System.nanoTime() - start;
                if (waitedNs < TimeUnit.MILLISECONDS.toNanos(20)) {
                  boom.set(
                      new IllegalStateException(
                          "cancel returned too fast while lock held: " + waitedNs + "ns"));
                }
              } catch (Throwable t) {
                boom.set(t);
              }
            },
            "cancel-lock-canceler");
    holder.start();
    canceler.start();
    try {
      if (!holding.await(5, TimeUnit.SECONDS)) {
        h.check("cancel-lock: holder acquired", false, "timeout");
        return;
      }
      Thread.sleep(50);
      h.check(
          "cancel-lock: canceler blocked while lock held",
          canceler.getState() == Thread.State.BLOCKED,
          "state=" + canceler.getState());
      release.countDown();
      join(holder);
      join(canceler);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      h.check("cancel-lock: interrupted", false, e.toString());
      return;
    }
    h.check("cancel-lock: no throw", boom.get() == null, String.valueOf(boom.get()));
    h.check(
        "cancel-lock: REMOVED after unlock",
        result.get() == CancelResult.REMOVED,
        "got " + result.get());
  }

  /**
   * MR-5: N putters × N takers on one MVar, two capabilities, real carrier
   * threads (O2R-10 shape). Park all takers first; put unique values; step
   * both caps concurrently; taken multiset equals put multiset.
   */
  static void nxnTwoCapValueConservation(OwnershipCheckHarness h) {
    final int n = 16;
    Scheduler s = new Scheduler(2);
    MVar m = new MVar(s.trace);
    List<Fiber> takers = new ArrayList<>();
    Set<String> putValues = new HashSet<>();
    Set<String> takenValues = Collections.synchronizedSet(new HashSet<>());
    for (int i = 0; i < n; i++) {
      int cap = i % 2;
      Fiber f = s.newFiber(cap);
      f.next =
          Info.block(
              new Code() {
                @Override
                public int run(int label, Fiber fiber) {
                  if (label == 1) {
                    if (fiber.r[0] != null) {
                      takenValues.add(String.valueOf(fiber.r[0]));
                    }
                    fiber.next = Stop.frame(0, 0);
                    return Abi.DONE;
                  }
                  Info resume =
                      Info.block(this, 1, Abi.RETURN_POINT, "nxn-take-resume", 0, 1, 0, 0);
                  fiber.next = resume;
                  int st = m.take(fiber);
                  if (st == Abi.CONTINUE && fiber.r[0] != null) {
                    takenValues.add(String.valueOf(fiber.r[0]));
                    fiber.next = Stop.frame(0, 0);
                    return Abi.DONE;
                  }
                  if (st == Abi.BLOCK) {
                    return Abi.BLOCK;
                  }
                  fiber.next = Stop.frame(0, 0);
                  return Abi.DONE;
                }

                @Override
                public Info info(int label) {
                  return Info.block(
                      this,
                      label,
                      label == 1 ? Abi.RETURN_POINT : Abi.FUNCTION,
                      label == 1 ? "nxn-take-resume" : "nxn-take",
                      0,
                      label == 1 ? 1 : 0,
                      0,
                      0);
                }
              },
              0,
              Abi.FUNCTION,
              "nxn-take",
              0,
              0,
              0,
              0);
      takers.add(f);
    }
    for (Fiber f : takers) {
      int guard = 0;
      while (f.state != FiberState.BLOCKED && f.state != FiberState.DONE) {
        if (!s.stepCapability(f.capId)) {
          break;
        }
        if (++guard > 200) {
          h.check("nxn: park phase stuck", false, "fiber " + f.id + " state=" + f.state);
          return;
        }
      }
      h.check("nxn: taker parked", f.state == FiberState.BLOCKED, "id=" + f.id + " state=" + f.state);
    }
    // OT-2 / O2T-D2: park phase leaves the main thread bound; release before carriers.
    s.unbindCarrier(0);
    s.unbindCarrier(1);
    for (int i = 0; i < n; i++) {
      String v = "P" + i;
      putValues.add(v);
      Fiber p = newUnqueued(s, i % 2);
      p.r[1] = v;
      p.next = ContinueResume.frame();
      int st = m.put(p);
      h.check("nxn: put CONTINUE", st == Abi.CONTINUE, "st=" + st + " v=" + v);
    }
    h.check(
        "nxn: posted MessageHandOffComplete before drain",
        s.trace.stream().anyMatch(t -> t.startsWith("post MessageHandOffComplete")),
        "trace=" + s.trace);
    CountDownLatch start = new CountDownLatch(1);
    AtomicReference<Throwable> boom = new AtomicReference<>();
    Thread[] carriers = new Thread[2];
    for (int cap = 0; cap < 2; cap++) {
      final int c = cap;
      carriers[c] =
          new Thread(
              () -> {
                try {
                  await(start);
                  s.runCapabilityLoop(
                      c,
                      () -> {
                        long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(30);
                        while (System.nanoTime() < deadline && takenValues.size() < n) {
                          s.stepCapability(c);
                          s.caps.get(c).drainInbox();
                          Thread.onSpinWait();
                        }
                      });
                } catch (Throwable t) {
                  boom.compareAndSet(null, t);
                }
              },
              "nxn-carrier-" + c);
      carriers[c].start();
    }
    start.countDown();
    for (Thread t : carriers) {
      join(t);
    }
    s.runCapabilityLoop(
        0,
        () -> {
          for (int i = 0; i < 200 && takenValues.size() < n; i++) {
            s.stepCapability(0);
            s.caps.get(0).drainInbox();
          }
        });
    s.runCapabilityLoop(
        1,
        () -> {
          for (int i = 0; i < 200 && takenValues.size() < n; i++) {
            s.stepCapability(1);
            s.caps.get(1).drainInbox();
          }
        });
    h.check("nxn: no throw", boom.get() == null, String.valueOf(boom.get()));
    h.check(
        "nxn: taken multiset == put multiset",
        takenValues.equals(putValues) && takenValues.size() == n,
        "put=" + putValues + " taken=" + takenValues);
    h.check("nxn: EMPTY after conservation", !m.isFull() && m.waiters() == 0,
        "full=" + m.isFull() + " waiters=" + m.waiters());
  }

  interface OwnershipCheckHarness {
    void check(String name, boolean ok, String detail);
  }

  /** Spawn then dequeue — registered CONTINUE helper (RF-1 / RF-2). */
  static Fiber newUnqueued(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.remove(f);
    }
    return f;
  }

  private static void await(CountDownLatch go) {
    try {
      go.await();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
  }

  private static void join(Thread t) {
    try {
      t.join(60_000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
  }
}
