// SPDX-License-Identifier: Apache-2.0
// Read-only design probe #2 for WAIT-WAKE-PROTOCOL-OPTIONS.md option 1.
// Same two claims as Probe.java, but with an EXACT cancel path so the
// bounded-wait timeout cannot pollute the counters (Probe.java's stale-token
// losses in the "fixed" variant were a probe artefact of an unclean timeout).
//
// Nothing is written into any repository tree.
import java.util.ArrayDeque;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;

public final class Probe2 {

  static final long RUNNING = 0, BLOCKED = 1, READY = 2;

  static long pack(long st, long tok) { return st | (tok << 2); }
  static long st(long w) { return w & 3; }
  static long tok(long w) { return w >>> 2; }

  static final class Fib {
    final AtomicLong word = new AtomicLong(pack(RUNNING, 0));
    Object slot;              // "f.r[0]" -- plain, per the note's confinement rule 1
    long nextToken = 1;
  }

  static final class MV {
    final Object lock = new Object();
    boolean full;
    Object value;
    final ArrayDeque<Fib> takeQ = new ArrayDeque<>();
  }

  static final AtomicInteger lostByWaker = new AtomicInteger();   // dequeued + CAS lost => value dropped
  static final AtomicInteger nullDelivery = new AtomicInteger();  // READY observed, slot still null
  static final AtomicInteger delivered = new AtomicInteger();
  static final AtomicInteger cancelled = new AtomicInteger();
  static final AtomicInteger directTake = new AtomicInteger();
  static final AtomicInteger cellPut = new AtomicInteger();

  static void pad(int n) { for (int i = 0; i < n; i++) { Thread.onSpinWait(); } }

  static final Object CANCELLED = new Object();

  static Object take(MV m, Fib f, boolean casUnderLock, int parkPad, long budgetNanos) {
    long t;
    synchronized (m.lock) {
      if (m.full) {
        Object v = m.value;
        m.value = null;
        m.full = false;
        directTake.incrementAndGet();
        return v;
      }
      long prev = f.word.get();
      t = f.nextToken++;
      m.takeQ.addLast(f);
      if (casUnderLock) {
        f.word.compareAndSet(prev, pack(BLOCKED, t));      // link + mark under one lock
      }
    }
    if (!casUnderLock) {
      pad(parkPad);                                        // return through Dispatcher/Scheduler
      long prev = f.word.get();
      if (st(prev) == RUNNING) {
        f.word.compareAndSet(prev, pack(BLOCKED, t));      // note line 59: CAS after the link
      }
    }
    long deadline = System.nanoTime() + budgetNanos;
    while (st(f.word.get()) != READY) {
      if (System.nanoTime() > deadline) {
        // Exact cancel: unlink under the object lock, then retire the token.
        synchronized (m.lock) {
          if (st(f.word.get()) != READY) {
            m.takeQ.remove(f);
            f.word.set(pack(RUNNING, t));
            cancelled.incrementAndGet();
            return CANCELLED;
          }
        }
        break;
      }
      Thread.onSpinWait();
    }
    Object v = f.slot;                                     // plain read after the acquire
    if (v == null) { nullDelivery.incrementAndGet(); }
    f.slot = null;
    f.word.set(pack(RUNNING, tok(f.word.get())));
    return v;
  }

  static void put(MV m, Object v, boolean payloadBeforeCas, int handoffPad) {
    synchronized (m.lock) {
      Fib taker = m.takeQ.pollFirst();
      if (taker != null) {
        long w = taker.word.get();
        if (st(w) == BLOCKED) {
          if (payloadBeforeCas) {
            taker.slot = v;
            if (taker.word.compareAndSet(w, pack(READY, tok(w)))) {
              delivered.incrementAndGet();
              return;
            }
            taker.slot = null;
          } else {
            if (taker.word.compareAndSet(w, pack(READY, tok(w)))) {
              pad(handoffPad);
              taker.slot = v;                              // note lines 67 / 90
              delivered.incrementAndGet();
              return;
            }
          }
        }
        lostByWaker.incrementAndGet();                     // "a stale token loses and does nothing"
        return;
      }
      if (!m.full) {
        m.full = true;
        m.value = v;
        cellPut.incrementAndGet();
        return;
      }
    }
  }

  static void run(String name, boolean casUnderLock, boolean payloadBeforeCas,
                  int parkPad, int handoffPad, int takers, int putters, int rounds)
      throws Exception {
    lostByWaker.set(0); nullDelivery.set(0); delivered.set(0);
    cancelled.set(0); directTake.set(0); cellPut.set(0);
    MV m = new MV();
    CountDownLatch go = new CountDownLatch(1);
    Thread[] ts = new Thread[takers + putters];
    for (int i = 0; i < takers; i++) {
      final Fib f = new Fib();
      ts[i] = new Thread(() -> {
        try { go.await(); } catch (InterruptedException e) { return; }
        for (int k = 0; k < rounds; k++) {
          take(m, f, casUnderLock, parkPad, 2_000_000L);
        }
      }, "taker" + i);
    }
    for (int i = 0; i < putters; i++) {
      final int id = i;
      ts[takers + i] = new Thread(() -> {
        try { go.await(); } catch (InterruptedException e) { return; }
        for (int k = 0; k < rounds; k++) {
          put(m, "v" + id + "-" + k, payloadBeforeCas, handoffPad);
        }
      }, "putter" + i);
    }
    for (Thread t : ts) { t.start(); }
    go.countDown();
    for (Thread t : ts) { t.join(120_000); }
    System.out.printf(
        "%-32s | lostByWaker=%-6d nullDelivery=%-6d delivered=%-6d cancelled=%-6d "
        + "directTake=%-6d cellPut=%d%n",
        name, lostByWaker.get(), nullDelivery.get(), delivered.get(),
        cancelled.get(), directTake.get(), cellPut.get());
  }

  public static void main(String[] args) throws Exception {
    int rounds = args.length > 0 ? Integer.parseInt(args[0]) : 3000;
    System.out.println("rounds=" + rounds + " takers=4 putters=4");
    System.out.println("== P1: note line 59 order (link under lock, CAS after) ==");
    run("A link-then-CAS, pad=0",   false, true, 0,   0, 4, 4, rounds);
    run("A link-then-CAS, pad=32",  false, true, 32,  0, 4, 4, rounds);
    run("A link-then-CAS, pad=256", false, true, 256, 0, 4, 4, rounds);
    run("B link+CAS under lock",    true,  true, 0,   0, 4, 4, rounds);
    run("B link+CAS, pad=256",      true,  true, 256, 0, 4, 4, rounds);
    System.out.println("== P2: note lines 67/90 (payload written after the winning CAS) ==");
    run("A payload-after-CAS pad=0",  true, false, 0, 0,  4, 4, rounds);
    run("A payload-after-CAS pad=32", true, false, 0, 32, 4, 4, rounds);
    run("B payload-before-CAS pad=0", true, true,  0, 0,  4, 4, rounds);
    run("B payload-before-CAS pad=32",true, true,  0, 32, 4, 4, rounds);
  }
}
