// SPDX-License-Identifier: Apache-2.0
// Scratch model of WAIT-WAKE-PROTOCOL-OPTIONS-r2.md rules. Not repository code.
// Models the SPECIFICATION, not jvm/rts. Real platform threads.
//
// Variants:
//   OPT2        - one RTS lock, r2 WD-3 order (payload before publish)
//   OPT2_PLAIN  - identical, but every field plain (no volatile / no release)
//                 -> measures the RC-4 objection: can the harness fail for a JMM reason?
//   OPT4_DROP   - r2 WD-1.3 literally: foreign carrier does NOT write the fiber;
//                 it posts MessageWakeup(f,v); owner writes the register.
//                 Owner drops the message if the target is no longer BLOCKED.
//   OPT4_RETURN - same, but the owner returns an undeliverable value to the MVar.
//   OPT4_GHC    - GHC's actual rule (PrimOps.cmm stg_putMVarzh): the putter writes
//                 the blocked taker's payload UNDER THE MVAR LOCK, then posts a
//                 wakeup message. The take is irrevocable once performed.
import java.util.*;
import java.util.concurrent.*;
import java.util.concurrent.atomic.*;
import java.util.concurrent.locks.LockSupport;

public final class Model {

  enum V { OPT2, OPT2_PLAIN, OPT4_DROP, OPT4_RETURN, OPT4_GHC }

  // ---- counters -----------------------------------------------------------
  static final class Counters {
    final AtomicLong put = new AtomicLong();       // values handed to the protocol
    final AtomicLong taken = new AtomicLong();     // values delivered to a taker
    final AtomicLong nullDeliver = new AtomicLong();
    final AtomicLong dupDeliver = new AtomicLong();
    final AtomicLong lostValue = new AtomicLong(); // value dropped by the protocol
    final AtomicLong readyOfDone = new AtomicLong();
    final AtomicLong doubleEnqueue = new AtomicLong();
    final AtomicLong inv2Violation = new AtomicLong(); // BLOCKED(t) but in no wait structure
    final AtomicLong stranded = new AtomicLong();
    final Set<Long> seen = ConcurrentHashMap.newKeySet();
  }

  // ---- fiber --------------------------------------------------------------
  static final int RUNNING = 0, BLOCKED = 1, READY = 2, DONE = 3, CANCELLED = 4;

  static final class Fiber {
    final int id;
    final int cap;
    // volatile in every variant except OPT2_PLAIN, where plainState/plainReg are used
    volatile int state = RUNNING;
    volatile Object reg;
    int plainState = RUNNING;
    Object plainReg;
    Object token;            // identity token, fresh at every RUNNING->BLOCKED
    volatile boolean pendingAsync;
    volatile Thread carrier;
    final boolean plain;

    Fiber(int id, int cap, boolean plain) { this.id = id; this.cap = cap; this.plain = plain; }

    int st() { return plain ? plainState : state; }
    void st(int s) { if (plain) plainState = s; else state = s; }
    Object rg() { return plain ? plainReg : reg; }
    void rg(Object o) { if (plain) plainReg = o; else reg = o; }
  }

  // ---- messages (Option 4) ------------------------------------------------
  static final class Msg {
    static final int WAKEUP = 0, THROWTO = 1;
    final int kind; final Fiber target; final Object value; final Object token;
    Msg(int k, Fiber t, Object v, Object tok) { kind = k; target = t; value = v; token = tok; }
  }

  // ---- shared state -------------------------------------------------------
  final V variant;
  final Counters c = new Counters();
  final Object rtsLock = new Object();            // Option 2
  final Object mvarLock = new Object();           // Option 1/4 per-object lock
  final ArrayDeque<Fiber> takeQ = new ArrayDeque<>();
  Object cell;                                    // MVar payload
  final List<ConcurrentLinkedQueue<Msg>> inbox = new ArrayList<>();
  final Set<Fiber> onRunq = ConcurrentHashMap.newKeySet();
  volatile boolean stop;
  final int ncaps;

  Model(V v, int ncaps) {
    this.variant = v; this.ncaps = ncaps;
    for (int i = 0; i < ncaps; i++) inbox.add(new ConcurrentLinkedQueue<>());
  }

  boolean opt4() { return variant == V.OPT4_DROP || variant == V.OPT4_RETURN || variant == V.OPT4_GHC; }
  Object lock() { return variant == V.OPT2 || variant == V.OPT2_PLAIN ? rtsLock : mvarLock; }

  // ---- the one ready() chokepoint (r2 WD-10: refuses DONE) ----------------
  void ready(Fiber f) {
    if (f.st() == DONE) { c.readyOfDone.incrementAndGet(); return; }
    if (!onRunq.add(f)) c.doubleEnqueue.incrementAndGet();
    LockSupport.unpark(f.carrier);
  }
  void dequeued(Fiber f) { onRunq.remove(f); }

  // ---- delivery accounting ------------------------------------------------
  void deliver(Fiber f, Object v) {
    if (v == null) { c.nullDeliver.incrementAndGet(); return; }
    if (!c.seen.add((Long) v)) c.dupDeliver.incrementAndGet();
    c.taken.incrementAndGet();
  }

  // ---- put ----------------------------------------------------------------
  void put(Object v) {
    Fiber woken = null; Object handed = null;
    synchronized (lock()) {
      Fiber t = takeQ.pollFirst();
      if (t == null) {
        if (cell == null) { cell = v; return; }
        // cell full and nobody waiting: this model's putter retries instead of blocking
        woken = null;
      } else {
        // r2 WD-2: a fiber is in the queue iff BLOCKED(t); the waker holds the lock
        if (t.st() != BLOCKED) { c.inv2Violation.incrementAndGet(); }
        switch (variant) {
          case OPT2, OPT2_PLAIN -> {
            // r2 WD-3: payload first, then publish runnable; both under the lock
            t.rg(v); t.st(READY); deliver(t, v); ready(t);
            return;
          }
          case OPT4_GHC -> {
            // GHC stg_putMVarzh: PerformTake into the blocked TSO's stack under the
            // MVar lock, then tryWakeupThread. The take is done; only scheduling is a message.
            t.rg(v); deliver(t, v);
            post(t, new Msg(Msg.WAKEUP, t, null, t.token));
            return;
          }
          default -> { // OPT4_DROP / OPT4_RETURN: r2 WD-1.3, foreign carrier writes nothing
            woken = t; handed = v;
          }
        }
      }
    }
    if (woken != null) post(woken, new Msg(Msg.WAKEUP, woken, handed, woken.token));
    else {
      // cell was full: spin-retry (bounded by the caller)
      while (!stop) {
        synchronized (lock()) { if (cell == null) { cell = v; return; } }
        Thread.onSpinWait();
      }
      c.lostValue.incrementAndGet();
    }
  }

  void post(Fiber f, Msg m) { inbox.get(f.cap).add(m); LockSupport.unpark(ownerThreads[f.cap]); }

  // ---- take ---------------------------------------------------------------
  /** Returns the value, or null if the take was cancelled by an async exception. */
  Object take(Fiber f) {
    synchronized (lock()) {
      if (cell != null) { Object v = cell; cell = null; deliver(f, v); return v; }
      // r2 WD-2: link AND the RUNNING->BLOCKED transition, one action, under the lock
      f.token = new Object();
      f.st(BLOCKED);
      takeQ.addLast(f);
    }
    // ... the window r2 does not name: the carrier is still unwinding to the dispatcher
    while (true) {
      int s = f.st();
      if (s == READY) { dequeued(f); Object v = f.rg(); f.st(RUNNING); return v; }
      if (s == CANCELLED) { dequeued(f); f.st(RUNNING); return null; }
      if (stop) return null;
      LockSupport.parkNanos(200_000L);
    }
  }

  // ---- throwTo (always a message to the owner, r2 WD-5) -------------------
  void throwTo(Fiber f) { post(f, new Msg(Msg.THROWTO, f, null, null)); }

  // ---- owner capability loop ---------------------------------------------
  Thread[] ownerThreads;

  void ownerLoop(int cap) {
    ConcurrentLinkedQueue<Msg> q = inbox.get(cap);
    while (!stop) {
      Msg m = q.poll();
      if (m == null) { LockSupport.parkNanos(100_000L); continue; }
      apply(m);
    }
    Msg m;
    while ((m = q.poll()) != null) apply(m);
  }

  void apply(Msg m) {
    Fiber f = m.target;
    if (m.kind == Msg.WAKEUP) {
      if (variant == V.OPT4_GHC) {
        // payload already in place; only the scheduling transition remains
        synchronized (lock()) {
          if (f.st() == BLOCKED && f.token == m.token) { f.st(READY); ready(f); return; }
        }
        // target already cancelled/finished but the take was performed: still must run
        if (f.st() == CANCELLED || f.st() == DONE) c.lostValue.incrementAndGet();
        return;
      }
      // r2 WD-1.3: the owner performs the register write on its own carrier
      synchronized (lock()) {
        if (f.st() == BLOCKED && f.token == m.token) {
          f.rg(m.value); deliver(f, m.value); f.st(READY); ready(f); return;
        }
      }
      // undeliverable: r2 gives no rule here
      if (variant == V.OPT4_DROP) { c.lostValue.incrementAndGet(); }
      else { // OPT4_RETURN: give the value back, which needs the MVar lock again
        Object v = m.value;
        while (!stop) {
          Fiber t2 = null;
          synchronized (lock()) {
            t2 = takeQ.pollFirst();
            if (t2 == null) { if (cell == null) { cell = v; return; } }
            else if (t2.st() != BLOCKED) { c.inv2Violation.incrementAndGet(); }
          }
          if (t2 != null) { post(t2, new Msg(Msg.WAKEUP, t2, v, t2.token)); return; }
          Thread.onSpinWait();
        }
        c.lostValue.incrementAndGet();
      }
      return;
    }
    // THROWTO: cancel the wait if the target is interruptible, under the blocker's lock
    synchronized (lock()) {
      if (f.st() == READY || f.st() == DONE) { f.pendingAsync = true; return; } // r2 WD-10 READY rule
      if (f.st() == BLOCKED) {
        boolean removed = takeQ.remove(f);
        if (!removed) {
          // Blocker.cancel -> "lost": the wait already completed but the owner has
          // not applied it yet. r2's invariant 2 says this state cannot exist.
          c.inv2Violation.incrementAndGet();
          f.pendingAsync = true;
          return;
        }
        f.st(CANCELLED); LockSupport.unpark(f.carrier);
      }
    }
  }

  // ---- scenario -----------------------------------------------------------
  static final class Result { long put, taken, nullD, dupD, lost, rod, de, inv2, strand; }

  Result run(int nput, int ntake, int rounds, boolean withKiller) throws Exception {
    ownerThreads = new Thread[ncaps];
    List<Thread> all = new ArrayList<>();
    if (opt4()) {
      for (int i = 0; i < ncaps; i++) {
        final int cap = i;
        ownerThreads[i] = new Thread(() -> ownerLoop(cap), "owner-" + i);
        ownerThreads[i].setDaemon(true);
      }
    } else {
      for (int i = 0; i < ncaps; i++) { ownerThreads[i] = Thread.currentThread(); }
    }

    AtomicLong seq = new AtomicLong(1);
    CountDownLatch go = new CountDownLatch(1);
    List<Fiber> takers = new ArrayList<>();
    for (int i = 0; i < ntake; i++) takers.add(new Fiber(i, i % ncaps, variant == V.OPT2_PLAIN));

    for (int i = 0; i < nput; i++) {
      Thread t = new Thread(() -> {
        try { go.await(); } catch (InterruptedException e) { return; }
        for (int r = 0; r < rounds; r++) { long v = seq.getAndIncrement(); c.put.incrementAndGet(); put(v); }
      }, "put-" + i);
      all.add(t);
    }
    for (Fiber f : takers) {
      Thread t = new Thread(() -> {
        f.carrier = Thread.currentThread();
        try { go.await(); } catch (InterruptedException e) { return; }
        int budget = rounds * nput / Math.max(1, ntake) + rounds;
        for (int r = 0; r < budget && !stop; r++) take(f);
      }, "take-" + f.id);
      all.add(t);
    }
    if (withKiller) {
      Thread k = new Thread(() -> {
        try { go.await(); } catch (InterruptedException e) { return; }
        Random rnd = new Random(42);
        while (!stop) {
          Fiber f = takers.get(rnd.nextInt(takers.size()));
          if (f.st() == BLOCKED) throwTo(f);
          Thread.onSpinWait();
        }
      }, "killer");
      k.setDaemon(true); all.add(k);
    }

    if (opt4()) for (Thread t : ownerThreads) t.start();
    for (Thread t : all) t.start();
    go.countDown();

    long deadline = System.nanoTime() + 25_000_000_000L;
    for (Thread t : all) {
      if (t.getName().equals("killer")) continue;
      long left = deadline - System.nanoTime();
      t.join(Math.max(1, left / 1_000_000L));
    }
    stop = true;
    for (Thread t : all) { LockSupport.unpark(t); t.join(500); }
    if (opt4()) for (Thread t : ownerThreads) { LockSupport.unpark(t); t.join(500); }

    // quiescence: any taker still BLOCKED with a value available is stranded
    synchronized (lock()) {
      for (Fiber f : takers) if (f.st() == BLOCKED && cell != null) c.stranded.incrementAndGet();
    }

    Result res = new Result();
    res.put = c.put.get(); res.taken = c.taken.get(); res.nullD = c.nullDeliver.get();
    res.dupD = c.dupDeliver.get(); res.lost = c.lostValue.get(); res.rod = c.readyOfDone.get();
    res.de = c.doubleEnqueue.get(); res.inv2 = c.inv2Violation.get(); res.strand = c.stranded.get();
    return res;
  }

  public static void main(String[] args) throws Exception {
    int rounds = args.length > 0 ? Integer.parseInt(args[0]) : 4000;
    System.out.printf("jvm=%s os=%s/%s rounds=%d%n",
        System.getProperty("java.version"), System.getProperty("os.name"),
        System.getProperty("os.arch"), rounds);
    System.out.println();
    System.out.printf("%-13s %-8s %7s %7s %6s %6s %6s %6s %6s %6s %6s%n",
        "variant", "killer", "put", "taken", "null", "dup", "lost", "rdyDN", "dblEQ", "inv2", "strnd");
    for (V v : V.values()) {
      for (boolean killer : new boolean[] { false, true }) {
        Model m = new Model(v, 2);
        Result r = m.run(4, 4, rounds, killer);
        System.out.printf("%-13s %-8s %7d %7d %6d %6d %6d %6d %6d %6d %6d%n",
            v, killer ? "yes" : "no", r.put, r.taken, r.nullD, r.dupD, r.lost, r.rod, r.de, r.inv2, r.strand);
      }
    }
  }
}
