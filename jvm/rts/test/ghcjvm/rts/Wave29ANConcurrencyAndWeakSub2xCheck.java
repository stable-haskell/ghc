// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 29AN standalone check: single-capability concurrency and weak
 * finalizer fast paths must stay under 2.0x with exact semantics.
 *
 * <p>Covers single-waiter and multi-waiter FIFO MVar ping-pong plus
 * throwTo cancellation while parked, 1/2/8-TVar StmTxn commit/retry/orElse
 * conservation (the 2-TVar shape runs the single-capability inline commit),
 * ByteArrayOps atomicRead/cas/fetchAdd conservation including the int32
 * cover fast path and its exact fallbacks, and Weak create/deRef/explicit-
 * finalize idempotence in the foreignptr-finalize round shape.
 */
public final class Wave29ANConcurrencyAndWeakSub2xCheck {
  private Wave29ANConcurrencyAndWeakSub2xCheck() {}

  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name + ": " + detail);
    }
  }

  // ------------------------------------------------------------ fixtures

  private static Fiber unqueued(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.remove(f);
    }
    return f;
  }

  private static Fiber parked(Scheduler s, Capability cap) {
    Fiber f = unqueued(s, cap.id);
    f.next = ContinueResume.frame();
    f.mountedCap = cap;
    return f;
  }

  private static final Info BOX_INFO =
      Info.constructor("Wave29AN.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static final FailCode ACT_BODY = new FailCode();

  private static final Info ACT_FUN =
      Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "wave29an-act", 0, 0, 1, 0, 0);

  private static Pap act() {
    return Pap.ofFunction(ACT_FUN);
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during wave29an check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Fiber bareFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  // ------------------------------------------------------------ MVar

  /** Single-waiter ping-pong: every step is a take-park plus a put-wake. */
  private static void mvarPingpong(Scheduler s, Capability cap) {
    MVar ma = new MVar();
    Fiber taker = parked(s, cap);
    Fiber putter = parked(s, cap);
    final int rounds = 200;
    for (int k = 0; k < 5; k++) {
      // A woken fiber is READY; the dispatcher would re-run it as RUNNING.
      taker.state = FiberState.RUNNING;
      taker.mountedCap = cap;
      if (ma.take(taker) != Abi.BLOCK) {
        check("mvar.pingpong-warmup-park", false, "round " + k);
        return;
      }
      putter.r[1] = k;
      if (ma.put(putter) != Abi.CONTINUE) {
        check("mvar.pingpong-warmup-put", false, "round " + k);
        return;
      }
      s.caps.get(0).drainInbox();
    }
    long allocBefore = MVar.waiterAllocations();
    boolean overflowBefore = ma.hasOverflowDequeForTest();
    boolean ok = true;
    for (int k = 5; k < rounds; k++) {
      taker.state = FiberState.RUNNING;
      taker.mountedCap = cap;
      if (ma.take(taker) != Abi.BLOCK) {
        ok = false;
        break;
      }
      putter.r[1] = k;
      if (ma.put(putter) != Abi.CONTINUE) {
        ok = false;
        break;
      }
      s.caps.get(0).drainInbox();
      if (taker.state != FiberState.READY || !Integer.valueOf(k).equals(taker.r[0])) {
        ok = false;
        break;
      }
    }
    check("mvar.pingpong-rounds", ok, "take-park/put-wake cycle broke");
    check("mvar.pingpong-final", Integer.valueOf(rounds - 1).equals(taker.r[0]),
        "got " + taker.r[0]);
    check("mvar.pingpong-no-overflow-deque", !ma.hasOverflowDequeForTest(),
        "single waiter spilled to a deque");
    check("mvar.pingpong-overflow-stable", overflowBefore == ma.hasOverflowDequeForTest(),
        "overflow flag changed mid-run");
    check("mvar.pingpong-alloc-stable", MVar.waiterAllocations() == allocBefore,
        "waiter allocs grew by " + (MVar.waiterAllocations() - allocBefore));
  }

  /** Four-MVar ring: the token visits every slot in order. */
  private static void mvarRing(Scheduler s, Capability cap) {
    final int slots = 4;
    final int hops = 60;
    List<MVar> ring = new ArrayList<>();
    for (int i = 0; i < slots; i++) {
      ring.add(new MVar());
    }
    Fiber taker = parked(s, cap);
    Fiber putter = parked(s, cap);
    putter.r[1] = 0;
    boolean seeded = ring.get(0).put(putter) == Abi.CONTINUE;
    check("mvar.ring-seed", seeded, "seed put refused");
    boolean ok = seeded;
    int v = 0;
    for (int h = 0; h < hops && ok; h++) {
      MVar inbox = ring.get(h % slots);
      MVar outbox = ring.get((h + 1) % slots);
      taker.mountedCap = cap;
      if (inbox.take(taker) != Abi.CONTINUE) {
        ok = false;
        break;
      }
      v = (Integer) taker.r[0];
      if (v != h) {
        ok = false;
        break;
      }
      taker.r[1] = v + 1;
      if (outbox.put(taker) != Abi.CONTINUE) {
        ok = false;
        break;
      }
    }
    check("mvar.ring-hops", ok, "token lost at v=" + v);
    check("mvar.ring-final", v == hops - 1, "got " + v);
  }

  /** Two parked takers are served FIFO across two puts. */
  private static void mvarFifo(Scheduler s, Capability cap) {
    MVar m = new MVar();
    Fiber older = parked(s, cap);
    Fiber newer = parked(s, cap);
    check("mvar.fifo-older-parks", m.take(older) == Abi.BLOCK, "older take");
    check("mvar.fifo-newer-parks", m.take(newer) == Abi.BLOCK, "newer take");
    Fiber p1 = parked(s, cap);
    p1.r[1] = "A";
    check("mvar.fifo-put-a", m.put(p1) == Abi.CONTINUE, "put A");
    Fiber p2 = parked(s, cap);
    p2.r[1] = "B";
    check("mvar.fifo-put-b", m.put(p2) == Abi.CONTINUE, "put B");
    s.caps.get(0).drainInbox();
    check("mvar.fifo-order",
        older.state == FiberState.READY
            && newer.state == FiberState.READY
            && "A".equals(older.r[0])
            && "B".equals(newer.r[0]),
        "older=" + older.r[0] + " newer=" + newer.r[0]);
  }

  /** A throwTo cancel while parked removes the waiter; the next put continues. */
  private static void mvarCancel(Scheduler s, Capability cap) {
    MVar m = new MVar();
    Fiber taker = parked(s, cap);
    check("mvar.cancel-park", m.take(taker) == Abi.BLOCK, "take did not park");
    Object token = taker.waitToken;
    check("mvar.cancel-token", token != null, "no wait token published");
    CancelResult lost = m.cancel(taker, new Object());
    check("mvar.cancel-wrong-token-lost", lost == CancelResult.LOST, "got " + lost);
    CancelResult removed = m.cancel(taker, token);
    check("mvar.cancel-removed", removed == CancelResult.REMOVED, "got " + removed);
    Fiber putter = parked(s, cap);
    putter.r[1] = "V";
    check("mvar.cancel-put-continues", m.put(putter) == Abi.CONTINUE,
        "put parked behind a cancelled waiter");
    s.caps.get(0).drainInbox();
    Fiber taker2 = parked(s, cap);
    check("mvar.cancel-retake", m.take(taker2) == Abi.CONTINUE
        && "V".equals(taker2.r[0]), "got " + taker2.r[0]);
    Fiber stranger = parked(s, cap);
    check("mvar.cancel-stranger-false", !m.cancel(stranger), "unparked cancel removed");
  }

  // ------------------------------------------------------------ STM

  /** Exact-2-TVar single-capability commits conserve funds. */
  private static void stmTwoTvar(Scheduler s, Capability cap) {
    check("stm.single-cap", RtsSwitchPoints.isSingleCapability(), "not single-cap");
    Fiber f = s.newFiber(0);
    TVar a = Stm.newTVar(0, StmTxn.NO_TRACE);
    TVar b = Stm.newTVar(0, StmTxn.NO_TRACE);
    boolean ok = true;
    final int transfers = 300;
    for (int k = 0; k < transfers; k++) {
      f.mountedCap = cap;
      StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
      int av = (Integer) txn.read(a);
      txn.write(a, av + 1);
      int bv = (Integer) txn.read(b);
      txn.write(b, bv + 1);
      if (txn.finish(f, false) != StmTxn.Outcome.COMMITTED) {
        ok = false;
        break;
      }
    }
    check("stm.two-committed", ok, "a transfer aborted");
    check("stm.two-conserved",
        Integer.valueOf(transfers).equals(a.readRaw())
            && Integer.valueOf(transfers).equals(b.readRaw()),
        "a=" + a.readRaw() + " b=" + b.readRaw());
    // A mid-flight version bump must abort the 2-TVar commit.
    f.mountedCap = cap;
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    txn.read(a);
    txn.read(b);
    TVar.Snapshot snap = a.snapshot();
    List<TVar.Watch> deferred = new ArrayList<>();
    a.commitLock.lock();
    try {
      a.applyWriteLocked(snap.version, -1, deferred);
    } finally {
      a.commitLock.unlock();
    }
    txn.write(a, 999);
    check("stm.two-stale-aborts", txn.finish(f, false) == StmTxn.Outcome.ABORTED,
        "stale 2-TVar commit won");
  }

  /** 1-TVar and 8-TVar (overflow) commits conserve values. */
  private static void stmOneEight(Scheduler s) {
    List<String> t = new ArrayList<>();
    Fiber f = s.newFiber(0);
    TVar one = Stm.newTVar(0, t);
    StmTxn single = new StmTxn(t);
    single.write(one, 7);
    check("stm.one-committed", single.finish(f, false) == StmTxn.Outcome.COMMITTED,
        "1-TVar abort");
    check("stm.one-value", Integer.valueOf(7).equals(one.readRaw()), "got " + one.readRaw());
    List<TVar> eight = new ArrayList<>();
    for (int i = 0; i < 8; i++) {
      eight.add(Stm.newTVar(0, t));
    }
    StmTxn wide = new StmTxn(t);
    for (int i = 0; i < 8; i++) {
      wide.write(eight.get(i), i + 1);
    }
    check("stm.eight-committed", wide.finish(f, false) == StmTxn.Outcome.COMMITTED,
        "8-TVar abort");
    boolean ok = true;
    for (int i = 0; i < 8; i++) {
      if (!Integer.valueOf(i + 1).equals(eight.get(i).readRaw())) {
        ok = false;
      }
    }
    check("stm.eight-values", ok, "overflow write lost");
  }

  /** orElse picks the live branch; double retry parks and wakes. */
  private static void stmOrElseRetry(Scheduler s) {
    List<String> t = new ArrayList<>();
    Fiber f = s.newFiber(0);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    StmTxn.Outcome picked =
        Stm.orElse(
            f,
            t,
            txn -> {
              txn.read(a);
              Stm.retry();
            },
            txn -> txn.write(b, 7));
    check("stm.orelse-right",
        picked == StmTxn.Outcome.COMMITTED && Integer.valueOf(7).equals(b.readRaw()),
        "out=" + picked + " b=" + b.readRaw());
    List<String> t2 = new ArrayList<>();
    Fiber g = s.newFiber(0);
    TVar c = Stm.newTVar(0, t2);
    StmTxn.Outcome both =
        Stm.orElse(
            g,
            t2,
            txn -> {
              txn.read(c);
              Stm.retry();
            },
            txn -> {
              txn.read(c);
              Stm.retry();
            });
    check("stm.orelse-both-retry", both == StmTxn.Outcome.RETRY && g.blockedOn == c,
        "out=" + both);
    Fiber w = s.newFiber(0);
    Stm.atomically(w, t2, txn -> txn.write(c, 1));
    s.caps.get(g.capId).drainInbox();
    check("stm.retry-wake", g.blockedOn == null && t2.contains("stm-wake"),
        "blockedOn=" + g.blockedOn);
  }

  // ------------------------------------------------------------ ByteArray

  /** Word lanes plus the int32 cover, fallbacks, and contention. */
  private static void byteArrayAtomics() {
    ByteArray cell = ByteArrayOps.newByteArray(8);
    ByteArrayOps.atomicWriteWord(cell, 0, 0L);
    check("atomic.read", ByteArrayOps.atomicReadWord(cell, 0) == 0L, "nonzero cell");
    check("atomic.cas-win", ByteArrayOps.casWord(cell, 0, 0L, 41L) == 0L, "bad witness");
    check("atomic.cas-miss", ByteArrayOps.casWord(cell, 0, 0L, 1L) == 41L, "bad witness");
    check("atomic.fetch-add", ByteArrayOps.fetchAddWord(cell, 0, 9L) == 41L, "bad old");
    check("atomic.add-value", ByteArrayOps.atomicReadWord(cell, 0) == 50L, "bad sum");
    // Int32 cover: low lane, high-lane isolation, sign extension.
    ByteArrayOps.atomicWriteWord(cell, 0, 0x00000002_00000001L);
    check("atomic.cas32-low",
        ByteArrayOps.casInt32(cell, 0, 1L, 7L) == 1L, "low-lane cas lost");
    check("atomic.cas32-neighbor",
        ByteArrayOps.atomicReadWord(cell, 0) == 0x00000002_00000007L, "high lane clobbered");
    check("atomic.cas32-high",
        ByteArrayOps.casInt32(cell, 1, 2L, 9L) == 2L, "high-lane cas lost");
    check("atomic.cas32-pair",
        ByteArrayOps.atomicReadWord(cell, 0) == 0x00000009_00000007L, "lanes crossed");
    ByteArrayOps.atomicWriteWord(cell, 0, 0x00000000_FFFFFFFFL);
    check("atomic.cas32-sign",
        ByteArrayOps.casInt32(cell, 0, 5L, 6L) == -1L, "witness not sign-extended");
    check("atomic.cas32-miss-pure",
        ByteArrayOps.atomicReadWord(cell, 0) == 0x00000000_FFFFFFFFL, "miss stored");
    // Exact fallbacks: frozen refusal and sub-word bounds reproduce the
    // locked-path verdict instead of the cover verdict.
    ByteArray frozen = ByteArrayOps.freeze(cell);
    boolean frozenRefused = false;
    try {
      ByteArrayOps.casInt32(frozen, 0, 1L, 2L);
    } catch (IllegalStateException expected) {
      frozenRefused = true;
    }
    check("atomic.cas32-frozen", frozenRefused, "frozen cas admitted");
    ByteArray small = ByteArrayOps.newByteArray(4);
    ByteArrayOps.writeInt32(small, 0, 123L);
    check("atomic.cas32-small",
        ByteArrayOps.casInt32(small, 0, 123L, 124L) == 123L, "4-byte cell cover lost");
    check("atomic.cas32-small-value", ByteArrayOps.asInt32(small, 0) == 124L, "bad store");
    boolean oobRefused = false;
    try {
      ByteArrayOps.casInt32(small, 1, 0L, 1L);
    } catch (IndexOutOfBoundsException expected) {
      oobRefused = true;
    }
    check("atomic.cas32-oob", oobRefused, "past-end cas admitted");
    // Contention conservation on the word lane.
    ByteArray shared = ByteArrayOps.newByteArray(8);
    ByteArrayOps.atomicWriteWord(shared, 0, 0L);
    final int threads = 4;
    final int adds = 1000;
    CountDownLatch go = new CountDownLatch(1);
    AtomicReference<Throwable> failure = new AtomicReference<>();
    List<Thread> workers = new ArrayList<>();
    for (int i = 0; i < threads; i++) {
      Thread worker =
          new Thread(
              () -> {
                try {
                  go.await();
                  for (int k = 0; k < adds; k++) {
                    ByteArrayOps.fetchAddWord(shared, 0, 1L);
                  }
                } catch (Throwable e) {
                  failure.compareAndSet(null, e);
                }
              });
      worker.setDaemon(true);
      workers.add(worker);
      worker.start();
    }
    go.countDown();
    boolean joined = true;
    for (Thread worker : workers) {
      try {
        worker.join(30_000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        joined = false;
      }
    }
    check("atomic.contention-joined", joined && failure.get() == null,
        String.valueOf(failure.get()));
    check("atomic.contention-sum",
        ByteArrayOps.atomicReadWord(shared, 0) == (long) threads * adds,
        "got " + ByteArrayOps.atomicReadWord(shared, 0));
  }

  // ------------------------------------------------------------ Weak

  /** ForeignPtr round shape: create, attach one C finalizer, finalize exactly once. */
  private static void weakFinalize() {
    Weak.resetForTest();
    Fiber f = bareFiber();
    Con key = box("k");
    Con val = box("v");
    Pap action = act();
    int mkSt = Weak.mk(f, key, val, action);
    check("weak.mk", mkSt == Abi.RETURN && f.r[0] instanceof Weak, "status=" + mkSt);
    Weak w = (Weak) f.r[0];
    check("weak.registry", Weak.registrySize() == 1, "size=" + Weak.registrySize());
    Addr release = LibdwDisabled.poolReleaseAddress();
    check("weak.addc",
        Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w) == Abi.RETURN
            && f.w[0] == 1,
        "w0=" + f.w[0]);
    check("weak.single-count", w.cFinalizerCount() == 1, "count=" + w.cFinalizerCount());
    check("weak.deref-live",
        Weak.deRef(f, w) == Abi.RETURN && f.w[0] == 1 && f.r[0] == val, "w0=" + f.w[0]);
    check("weak.finalize-action",
        Weak.finalizeExplicit(f, w) == Abi.RETURN && f.w[0] == 1 && f.r[0] == action,
        "w0=" + f.w[0]);
    check("weak.finalize-idempotent",
        Weak.finalizeExplicit(f, w) == Abi.RETURN
            && f.w[0] == 0
            && f.r[0] == Weak.DUMMY,
        "second finalize won");
    check("weak.deref-dead",
        Weak.deRef(f, w) == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY,
        "dead deref live");
    check("weak.swept", Weak.registrySize() == 0, "size=" + Weak.registrySize());
    // A second attach spills the scalar into newest-first deque order.
    Weak.resetForTest();
    Fiber g = bareFiber();
    check("weak.mk-nofin",
        Weak.mkNoFinalizer(g, box("k2"), box("v2")) == Abi.RETURN
            && g.r[0] instanceof Weak,
        "mkNoFinalizer refused");
    Weak w2 = (Weak) g.r[0];
    Addr free = LibdwDisabled.backtraceFreeAddress();
    Weak.addC(g, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w2);
    Weak.addC(g, free, Addr.nullAddr(), 0L, Addr.nullAddr(), w2);
    List<Weak.CFinalizer> peek = Weak.peekCFinalizers(w2);
    check("weak.spill-order",
        peek.size() == 2 && peek.get(0).fp == free && peek.get(1).fp == release,
        "size=" + peek.size());
    check("weak.spill-finalize",
        Weak.finalizeExplicit(g, w2) == Abi.RETURN
            && g.w[0] == 0
            && g.r[0] == Weak.DUMMY
            && Weak.registrySize() == 0,
        "w0=" + g.w[0]);
  }

  /** Repeated allocate/finalize rounds never grow the registry. */
  private static void weakRounds() {
    Weak.resetForTest();
    Fiber f = bareFiber();
    Addr release = LibdwDisabled.poolReleaseAddress();
    boolean ok = true;
    for (int k = 0; k < 50; k++) {
      if (Weak.mkNoFinalizer(f, box("k"), box("v")) != Abi.RETURN) {
        ok = false;
        break;
      }
      Weak w = (Weak) f.r[0];
      if (Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w) != Abi.RETURN
          || Weak.finalizeExplicit(f, w) != Abi.RETURN
          || f.w[0] != 0) {
        ok = false;
        break;
      }
    }
    check("weak.rounds", ok, "a finalize round failed");
    check("weak.rounds-swept", Weak.registrySize() == 0, "size=" + Weak.registrySize());
    check("weak.no-pass", !Weak.isPendingPass(), "rounds armed a pass");
  }

  // ------------------------------------------------------------ main

  /** Entry point; prints the Wave 29AN summary line. */
  public static void main(String[] args) {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    Capability cap = s.caps.get(0);
    stmTwoTvar(s, cap);
    stmOneEight(s);
    stmOrElseRetry(s);
    mvarPingpong(s, cap);
    mvarRing(s, cap);
    mvarFifo(s, cap);
    mvarCancel(s, cap);
    byteArrayAtomics();
    weakFinalize();
    weakRounds();
    int failed = FAILURES.size();
    System.out.println(
        "Wave29ANConcurrencyAndWeakSub2xCheck: " + passed + " passed, " + failed + " failed");
    if (failed != 0) {
      for (String failure : FAILURES) {
        System.out.println("FAIL " + failure);
      }
      System.exit(1);
    }
  }
}
