// SPDX-License-Identifier: Apache-2.0
// Read-only design probe for WAIT-WAKE-PROTOCOL-OPTIONS.md option 1.
// Models ONLY the protocol text, not the repository's code. Nothing here is
// written into any repository tree.
//
// Two claims under test:
//   P1 ("park order"):  note line 59 says BLOCKED(t) is CAS'd by the fiber's
//       capability "after the fiber is linked into exactly one wait structure
//       under that structure's lock" -- i.e. the link is under the lock and the
//       CAS is not stated to be. Does a waker that takes the object lock in the
//       window see a fiber it has dequeued but cannot wake?
//   P2 ("payload after CAS"): note line 67/90 say a waker writes the result
//       register only AFTER winning BLOCKED(t)->READY. Is the wait word alone a
//       sufficient publication edge for the payload?
//
// Variants:
//   A = note as literally written (link under lock, CAS after; payload after CAS)
//   B = link+CAS both under the object lock; payload written BEFORE the release CAS
import java.util.ArrayDeque;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;

public final class Probe {

  static final long RUNNING = 0, BLOCKED = 1, READY = 2;

  static long pack(long st, long tok) { return st | (tok << 2); }
  static long st(long w) { return w & 3; }
  static long tok(long w) { return w >>> 2; }

  static final class Fib {
    final AtomicLong word = new AtomicLong(pack(RUNNING, 0));
    Object slot;              // "f.r[0]" -- plain, as the note's rule 1 requires
    long nextToken = 1;
  }

  static final class MV {
    final Object lock = new Object();
    boolean full;
    Object value;
    final ArrayDeque<Fib> takeQ = new ArrayDeque<>();
  }

  // Counters
  static final AtomicInteger lostByWaker = new AtomicInteger();   // P1: dequeued, CAS lost, value dropped
  static final AtomicInteger nullDelivery = new AtomicInteger();  // P2: READY observed with slot still null
  static final AtomicInteger delivered = new AtomicInteger();
  static final AtomicInteger takenDirect = new AtomicInteger();
  static final AtomicInteger putsDone = new AtomicInteger();

  static void pad(int n) { for (int i = 0; i < n; i++) { Thread.onSpinWait(); } }

  /** takeMVar under the modelled protocol. Returns the value or null if stranded. */
  static Object take(MV m, Fib f, boolean casUnderLock, int parkPad, long deadlineNanos) {
    long t;
    synchronized (m.lock) {
      if (m.full) {
        Object v = m.value;
        m.value = null;
        m.full = false;
        takenDirect.incrementAndGet();
        return v;
      }
      long prev = f.word.get();
      t = f.nextToken++;
      m.takeQ.addLast(f);
      if (casUnderLock) {
        f.word.compareAndSet(prev, pack(BLOCKED, t));
      }
    }
    if (!casUnderLock) {
      pad(parkPad);                                   // the return through Dispatcher/Scheduler
      long prev = f.word.get();
      if (st(prev) == RUNNING) {
        f.word.compareAndSet(prev, pack(BLOCKED, t));
      }
    }
    // The fiber's capability waits for READY (models "dequeue from the run queue").
    while (st(f.word.get()) != READY) {
      if (System.nanoTime() > deadlineNanos) { return null; }   // stranded
      Thread.onSpinWait();
    }
    Object v = f.slot;                                 // plain read after the acquire
    if (v == null) { nullDelivery.incrementAndGet(); }
    f.slot = null;
    f.word.set(pack(RUNNING, tok(f.word.get())));
    return v;
  }

  /** putMVar under the modelled protocol. */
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
              putsDone.incrementAndGet();
              return;
            }
            taker.slot = null;
          } else {
            if (taker.word.compareAndSet(w, pack(READY, tok(w)))) {
              pad(handoffPad);
              taker.slot = v;                          // note line 67/90 order
              delivered.incrementAndGet();
              putsDone.incrementAndGet();
              return;
            }
          }
        }
        // "A stale token loses and does nothing: no payload store, no queue
        //  removal retry that delivers, no ready."  The fiber is already out of
        //  takeQ and the value has nowhere to go.
        lostByWaker.incrementAndGet();
        putsDone.incrementAndGet();
        return;
      }
      if (!m.full) {
        m.full = true;
        m.value = v;
        putsDone.incrementAndGet();
        return;
      }
      // MVar full, no taker: a real putter would block; the probe drops the
      // round (counted as neither delivered nor lost).
    }
  }

  static void run(String name, boolean casUnderLock, boolean payloadBeforeCas,
                  int parkPad, int handoffPad, int takers, int putters, int rounds)
      throws Exception {
    lostByWaker.set(0); nullDelivery.set(0); delivered.set(0);
    takenDirect.set(0); putsDone.set(0);
    MV m = new MV();
    CountDownLatch go = new CountDownLatch(1);
    Thread[] ts = new Thread[takers + putters];
    AtomicInteger stranded = new AtomicInteger();
    for (int i = 0; i < takers; i++) {
      final Fib f = new Fib();
      ts[i] = new Thread(() -> {
        try { go.await(); } catch (InterruptedException e) { return; }
        for (int k = 0; k < rounds; k++) {
          long dl = System.nanoTime() + 3_000_000L;
          Object v = take(m, f, casUnderLock, parkPad, dl);
          if (v == null) { stranded.incrementAndGet(); }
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
    for (Thread t : ts) { t.join(60_000); }
    System.out.printf(
        "%-34s casUnderLock=%-5s payloadBeforeCas=%-5s | lostByWaker=%-6d nullDelivery=%-6d "
        + "stranded=%-6d delivered=%d directTake=%d puts=%d%n",
        name, casUnderLock, payloadBeforeCas, lostByWaker.get(), nullDelivery.get(),
        stranded.get(), delivered.get(), takenDirect.get(), putsDone.get());
  }

  public static void main(String[] args) throws Exception {
    int rounds = args.length > 0 ? Integer.parseInt(args[0]) : 20000;
    System.out.println("== P1: park order (link under lock, CAS after) ==");
    run("A note-literal, no pad",      false, false, 0,  0, 4, 4, rounds);
    run("A note-literal, pad=64",      false, false, 64, 0, 4, 4, rounds);
    run("B CAS under lock, no pad",    true,  false, 0,  0, 4, 4, rounds);
    run("B CAS under lock, pad=64",    true,  false, 64, 0, 4, 4, rounds);
    System.out.println("== P2: payload after the token CAS ==");
    run("A payload after CAS, pad=0",  true,  false, 0,  0,  4, 4, rounds);
    run("A payload after CAS, pad=32", true,  false, 0,  32, 4, 4, rounds);
    run("B payload before CAS, pad=0", true,  true,  0,  0,  4, 4, rounds);
    run("B payload before CAS, pad=32",true,  true,  0,  32, 4, 4, rounds);
  }
}
