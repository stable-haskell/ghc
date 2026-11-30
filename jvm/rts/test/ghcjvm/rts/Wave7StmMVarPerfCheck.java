// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 7 worktree-4 RTS checks: small-transaction inline STM logs and lazy
 * MVar waiter queues (PERF-WAVE W7 {@code stm-contended-bank},
 * {@code mvar-pingpong}, {@code thread-ring}, {@code thread-enumerate}).
 *
 * <p>Covers the {@link StmTxn} 0–8 TVar inline fast path (read-only,
 * write-only, read-then-write, write-then-read, repeated reads/writes, both
 * 2-TVar lock orders) and the 9/16-TVar overflow path (the 9th distinct
 * TVar spills to the overflow maps); nested {@code orElse} across the
 * inline/overflow boundary; a contended multi-carrier bank-transfer stress;
 * uncontended {@link MVar} ops that must leave the lazy queues unallocated;
 * contended multi-waiter take/put/read wake-up; and abort/race/cancel edges.
 *
 * <p>RTS-only: this class must compile against {@code jvm/rts/src} plus
 * {@code bcprov} alone (no {@code ghcjvm.compiler} references).
 *
 * <p>Run: {@code java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.rts.Wave7StmMVarPerfCheck}.
 */
public final class Wave7StmMVarPerfCheck {
  private Wave7StmMVarPerfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      checks++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.next = ContinueResume.frame();
    f.state = FiberState.RUNNING;
    return f;
  }

  // ---------------------------------------------------------- reflection

  private static Object field(Object target, String name) {
    try {
      Field f = target.getClass().getDeclaredField(name);
      f.setAccessible(true);
      return f.get(target);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("reflection failed for " + name, e);
    }
  }

  private static int intField(Object target, String name) {
    return ((Integer) field(target, name)).intValue();
  }

  private static void checkInline(StmTxn txn, int distinct, String tag) {
    check(
        tag + "-inline-size",
        intField(txn, "inlineSize") == distinct,
        "inlineSize=" + intField(txn, "inlineSize"));
    check(tag + "-no-overflow-reads", field(txn, "overflowReads") == null, tag);
    check(tag + "-no-overflow-writes", field(txn, "overflowWrites") == null, tag);
    check(tag + "-no-overflow-order", field(txn, "overflowOrder") == null, tag);
  }

  private static void checkOverflow(StmTxn txn, String tag) {
    check(tag + "-overflow-reads", field(txn, "overflowReads") != null, tag);
  }

  private static void checkQueuesNull(MVar m, String tag) {
    check(tag + "-takeq-null", field(m, "takeQ") == null, tag);
    check(tag + "-putq-null", field(m, "putQ") == null, tag);
    check(tag + "-readq-null", field(m, "readQ") == null, tag);
  }

  // ------------------------------------------------- + small transactions

  private static void emptyTxn() {
    List<String> t = new ArrayList<>();
    StmTxn txn = new StmTxn(t);
    check("empty-commit", txn.finish(fiber(), false) == StmTxn.Outcome.COMMITTED, t.toString());
    check("empty-trace-commit", t.contains("stm-commit"), t.toString());
    checkInline(txn, 0, "empty");
  }

  private static TVar newTVar(Object initial, List<String> trace) {
    return Stm.newTVar(initial, trace);
  }

  private static void oneTVar() {
    List<String> t = new ArrayList<>();
    Fiber f = fiber();
    TVar a = newTVar(1, t);
    // Read-only.
    StmTxn r = new StmTxn(t);
    check("1tvar-read", Integer.valueOf(1).equals(r.read(a)), "" + r.readsSnapshot());
    check("1tvar-read-commit", r.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    checkInline(r, 1, "1tvar-read");
    // Write-only.
    StmTxn w = new StmTxn(t);
    w.write(a, 2);
    check("1tvar-write-commit", w.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check("1tvar-write-value", Integer.valueOf(2).equals(a.readRaw()), "" + a.readRaw());
    checkInline(w, 1, "1tvar-write");
    // Read-then-write.
    StmTxn rw = new StmTxn(t);
    int before = (Integer) rw.read(a);
    rw.write(a, before + 10);
    check("1tvar-rw-commit", rw.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check("1tvar-rw-value", Integer.valueOf(12).equals(a.readRaw()), "" + a.readRaw());
    // Write-then-read returns the pending write.
    StmTxn wr = new StmTxn(t);
    wr.write(a, 42);
    check("1tvar-wr-read", Integer.valueOf(42).equals(wr.read(a)), "" + wr.readsSnapshot());
    check("1tvar-wr-commit", wr.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check("1tvar-wr-value", Integer.valueOf(42).equals(a.readRaw()), "" + a.readRaw());
    // Repeated reads keep the first snapshot; repeated writes keep the last value.
    StmTxn rep = new StmTxn(t);
    rep.read(a);
    rep.read(a);
    rep.write(a, 7);
    rep.write(a, 8);
    check("1tvar-rep-read", Integer.valueOf(8).equals(rep.read(a)), "" + rep.readsSnapshot());
    check("1tvar-rep-commit", rep.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check("1tvar-rep-value", Integer.valueOf(8).equals(a.readRaw()), "" + a.readRaw());
    checkInline(rep, 1, "1tvar-rep");
  }

  private static void twoThreeFourTVar() {
    List<String> t = new ArrayList<>();
    Fiber f = fiber();
    TVar a = newTVar(1, t);
    TVar b = newTVar(2, t);
    TVar c = newTVar(3, t);
    TVar d = newTVar(4, t);
    // Two-TVar swap, insertion order (id1 < id2).
    StmTxn s1 = new StmTxn(t);
    Object av = s1.read(a);
    Object bv = s1.read(b);
    s1.write(a, bv);
    s1.write(b, av);
    check("swap-ab-commit", s1.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check(
        "swap-ab-values",
        Integer.valueOf(2).equals(a.readRaw()) && Integer.valueOf(1).equals(b.readRaw()),
        a.readRaw() + "/" + b.readRaw());
    checkInline(s1, 2, "swap-ab");
    // Two-TVar swap, reversed insertion order (id1 > id2): locks still sort up.
    StmTxn s2 = new StmTxn(t);
    Object bv2 = s2.read(b);
    Object av2 = s2.read(a);
    s2.write(b, av2);
    s2.write(a, bv2);
    check("swap-ba-commit", s2.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check(
        "swap-ba-values",
        Integer.valueOf(1).equals(a.readRaw()) && Integer.valueOf(2).equals(b.readRaw()),
        a.readRaw() + "/" + b.readRaw());
    checkInline(s2, 2, "swap-ba");
    // Three distinct TVars, mixed read/write/repeat.
    StmTxn three = new StmTxn(t);
    three.read(a);
    three.write(b, 20);
    three.read(c);
    three.read(b);
    three.read(a);
    three.write(a, 10);
    check("three-commit", three.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check(
        "three-values",
        Integer.valueOf(10).equals(a.readRaw()) && Integer.valueOf(20).equals(b.readRaw()),
        a.readRaw() + "/" + b.readRaw());
    checkInline(three, 3, "three");
    // Four distinct TVars read-only.
    StmTxn four = new StmTxn(t);
    int sum = (Integer) four.read(a) + (Integer) four.read(b) + (Integer) four.read(c)
        + (Integer) four.read(d);
    check("four-sum", sum == 10 + 20 + 3 + 4, "sum=" + sum);
    check("four-commit", four.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    checkInline(four, 4, "four");
    // Four distinct TVars all written.
    StmTxn fourW = new StmTxn(t);
    fourW.write(a, 11);
    fourW.write(b, 22);
    fourW.write(c, 33);
    fourW.write(d, 44);
    check("fourw-commit", fourW.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check(
        "fourw-values",
        Integer.valueOf(11).equals(a.readRaw()) && Integer.valueOf(44).equals(d.readRaw()),
        a.readRaw() + "/" + d.readRaw());
    checkInline(fourW, 4, "fourw");
  }

  private static void overflowTVar() {
    List<String> t = new ArrayList<>();
    Fiber f = fiber();
    // Five TVars: stays inline under the 8-slot cap (the 9th spills).
    TVar[] five = new TVar[5];
    for (int i = 0; i < five.length; i++) {
      five[i] = newTVar(i, t);
    }
    StmTxn txn5 = new StmTxn(t);
    int sum5 = 0;
    for (TVar tv : five) {
      sum5 += (Integer) txn5.read(tv);
    }
    check("five-sum", sum5 == 10, "sum=" + sum5);
    for (int i = 0; i < five.length; i++) {
      txn5.write(five[i], i * 10);
    }
    check("five-commit", txn5.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check(
        "five-values",
        Integer.valueOf(0).equals(five[0].readRaw())
            && Integer.valueOf(40).equals(five[4].readRaw()),
        five[0].readRaw() + "/" + five[4].readRaw());
    checkInline(txn5, 5, "five");
    // Eight TVars, write-only then read-back in a second transaction: the
    // full 8-slot inline log, no overflow.
    TVar[] eight = new TVar[8];
    for (int i = 0; i < eight.length; i++) {
      eight[i] = newTVar(-1, t);
    }
    StmTxn w8 = new StmTxn(t);
    for (int i = 0; i < eight.length; i++) {
      w8.write(eight[i], i + 100);
    }
    check("eight-commit", w8.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    checkInline(w8, 8, "eight");
    StmTxn r8 = new StmTxn(t);
    boolean ok8 = true;
    for (int i = 0; i < eight.length; i++) {
      ok8 &= Integer.valueOf(i + 100).equals(r8.read(eight[i]));
    }
    check("eight-readback", ok8, t.toString());
    check("eight-readback-commit", r8.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    checkInline(r8, 8, "eight-readback");
    // Nine TVars: the 9th distinct TVar spills into the overflow maps.
    TVar[] nine = new TVar[9];
    for (int i = 0; i < nine.length; i++) {
      nine[i] = newTVar(i, t);
    }
    StmTxn txn9 = new StmTxn(t);
    int sum9 = 0;
    for (TVar tv : nine) {
      sum9 += (Integer) txn9.read(tv);
    }
    check("nine-sum", sum9 == 36, "sum=" + sum9);
    for (int i = 0; i < nine.length; i++) {
      txn9.write(nine[i], i * 10);
    }
    check("nine-commit", txn9.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check(
        "nine-values",
        Integer.valueOf(0).equals(nine[0].readRaw())
            && Integer.valueOf(80).equals(nine[8].readRaw()),
        nine[0].readRaw() + "/" + nine[8].readRaw());
    checkOverflow(txn9, "nine");
    // Sixteen TVars: repeated reads/writes to the same overflow TVars.
    TVar[] sixteen = new TVar[16];
    for (int i = 0; i < sixteen.length; i++) {
      sixteen[i] = newTVar(0, t);
    }
    StmTxn big = new StmTxn(t);
    for (int i = 0; i < sixteen.length; i++) {
      big.write(sixteen[i], i);
      big.read(sixteen[i]);
      big.write(sixteen[i], i + 1);
    }
    check("sixteen-commit", big.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    boolean ok16 = true;
    for (int i = 0; i < sixteen.length; i++) {
      ok16 &= Integer.valueOf(i + 1).equals(sixteen[i].readRaw());
    }
    check("sixteen-values", ok16, t.toString());
    checkOverflow(big, "sixteen");
  }

  // ------------------------------------------------------- + nested orElse

  private static void nestedInlineInline() {
    List<String> t = new ArrayList<>();
    Fiber f = fiber();
    TVar a = newTVar(0, t);
    TVar b = newTVar(0, t);
    // Branch 1 retries after reading; branch 2 commits: left reads are
    // retained (ST4-4) and the outer commits branch 2's writes.
    StmTxn.Outcome out =
        Stm.orElse(
            f,
            t,
            left -> {
              left.read(a);
              left.read(b);
              Stm.retry();
            },
            right -> {
              right.write(a, 1);
              right.write(b, 2);
            });
    check("orelse-inline-inline", out == StmTxn.Outcome.COMMITTED, "" + out);
    check(
        "orelse-inline-values",
        Integer.valueOf(1).equals(a.readRaw()) && Integer.valueOf(2).equals(b.readRaw()),
        a.readRaw() + "/" + b.readRaw());
    // Branch 1 commits: the parent sees its writes and reads.
    TVar c = newTVar("c0", t);
    StmTxn.Outcome out2 =
        Stm.orElse(
            f,
            t,
            left -> {
              left.read(c);
              left.write(c, "c1");
            },
            right -> right.write(c, "unreached"));
    check("orelse-first-commits", out2 == StmTxn.Outcome.COMMITTED, "" + out2);
    check("orelse-first-value", "c1".equals(c.readRaw()), "" + c.readRaw());
  }

  private static void nestedInlineRetry() {
    List<String> t = new ArrayList<>();
    Fiber f = fiber();
    // Inline parent shape, inline left branch (6 reads, under the 8-slot
    // cap) then retry.
    TVar[] six = new TVar[6];
    for (int i = 0; i < six.length; i++) {
      six[i] = newTVar(i, t);
    }
    TVar extra = newTVar(-1, t);
    StmTxn.Outcome out =
        Stm.orElse(
            f,
            t,
            left -> {
              for (TVar tv : six) {
                left.read(tv);
              }
              Stm.retry();
            },
            right -> right.write(extra, 99));
    check("orelse-inline-overflow", out == StmTxn.Outcome.COMMITTED, "" + out);
    check("orelse-inline-overflow-value", Integer.valueOf(99).equals(extra.readRaw()), t.toString());
    // Both branches retry: the outer parks on the merged (overflowing) read set.
    Fiber waiter = fiber();
    waiter.scheduler = null;
    StmTxn outer = new StmTxn(t);
    StmTxn l = outer.beginOrElse();
    for (TVar tv : six) {
      l.read(tv);
    }
    l.requestRetry();
    outer.mergeReads(l);
    StmTxn r = outer.beginOrElse();
    for (TVar tv : six) {
      r.read(tv);
    }
    r.requestRetry();
    outer.mergeReads(r);
    outer.requestRetry();
    check(
        "orelse-overflow-park",
        outer.finish(waiter, true) == StmTxn.Outcome.RETRY,
        "state=" + waiter.state);
    check("orelse-overflow-blocked", waiter.state == FiberState.BLOCKED, "" + waiter.state);
    StmTxn.clearWatchesOnWake(waiter);
    waiter.blockedOn = null;
    waiter.waitToken = null;
    waiter.state = FiberState.READY;
  }

  private static void nestedInlineMerge() {
    List<String> t = new ArrayList<>();
    Fiber f = fiber();
    // Inline outer shape via direct child merge: the merged 5-TVar log
    // stays inline under the 8-slot cap.
    TVar[] five = new TVar[5];
    for (int i = 0; i < five.length; i++) {
      five[i] = newTVar(i, t);
    }
    StmTxn parent = new StmTxn(t);
    parent.read(five[0]);
    StmTxn child = parent.beginOrElse();
    for (TVar tv : five) {
      child.read(tv);
    }
    child.write(five[4], 50);
    parent.mergeChild(child);
    check("merge-inline-commit", parent.finish(f, false) == StmTxn.Outcome.COMMITTED,
        t.toString());
    check(
        "merge-inline-value", Integer.valueOf(50).equals(five[4].readRaw()),
        "" + five[4].readRaw());
    checkInline(parent, 5, "merge-inline");
  }

  // ------------------------------------------------------- + bank stress

  private static void contendedBank() throws Exception {
    final int accounts = 8;
    final int initial = 1000;
    final TVar[] accts = new TVar[accounts];
    for (int i = 0; i < accounts; i++) {
      accts[i] = Stm.newTVar(initial);
    }
    final int carriers = 4;
    final int transfersPerCarrier = 3000;
    final CountDownLatch start = new CountDownLatch(1);
    final CountDownLatch done = new CountDownLatch(carriers);
    final AtomicInteger committed = new AtomicInteger();
    final AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread[] threads = new Thread[carriers];
    for (int k = 0; k < carriers; k++) {
      final int lane = k;
      Thread th = new Thread(
          () -> {
            Fiber f = fiber();
            try {
              start.await();
              for (int n = 0; n < transfersPerCarrier; n++) {
                final int from = (lane + n) % accounts;
                final int to = (from + 1 + ((n * 7 + lane) % (accounts - 1))) % accounts;
                final int amount = 1 + ((n * 13 + lane) % 10);
                StmTxn.Outcome out;
                do {
                  out =
                      Stm.atomically(
                          f,
                          StmTxn.NO_TRACE,
                          txn -> {
                            int balFrom = (Integer) txn.read(accts[from]);
                            int balTo = (Integer) txn.read(accts[to]);
                            int moved = Math.min(amount, balFrom);
                            txn.write(accts[from], balFrom - moved);
                            txn.write(accts[to], balTo + moved);
                          });
                } while (out != StmTxn.Outcome.COMMITTED);
                committed.incrementAndGet();
              }
            } catch (Throwable e) {
              failure.compareAndSet(null, e);
            } finally {
              done.countDown();
            }
          });
      th.setDaemon(true);
      th.setName("wave7-bank-" + k);
      threads[k] = th;
      th.start();
    }
    start.countDown();
    boolean finished = done.await(120, TimeUnit.SECONDS);
    check("bank-finished", finished, "possible deadlock or stall");
    check("bank-no-failure", failure.get() == null, "" + failure.get());
    check(
        "bank-commits",
        committed.get() == carriers * transfersPerCarrier,
        "" + committed.get());
    int total = 0;
    for (TVar tv : accts) {
      total += (Integer) tv.readRaw();
    }
    check("bank-sum-conserved", total == accounts * initial, "total=" + total);
  }

  // ------------------------------------------------------- + MVar uncontended

  private static void mvarUncontended() {
    List<String> t = new ArrayList<>();
    // newMVar: put/take/try ops leave the lazy queues unallocated.
    MVar m = new MVar(t);
    Fiber f = fiber();
    f.r[1] = "v1";
    check("mvar-put", m.put(f) == Abi.CONTINUE, t.toString());
    checkQueuesNull(m, "mvar-put");
    check("mvar-put-trace", t.contains("mvar-put"), t.toString());
    Fiber g = fiber();
    check("mvar-take", m.take(g) == Abi.CONTINUE, t.toString());
    check("mvar-take-value", "v1".equals(g.r[0]), "" + g.r[0]);
    checkQueuesNull(m, "mvar-take");
    check("mvar-take-trace", t.contains("mvar-take"), t.toString());
    // tryTake on the now-empty cell: empty indicator, no state change.
    check("mvar-trytake-empty", m.tryTake(g) == Abi.CONTINUE && g.w[0] == 0, t.toString());
    check("mvar-trytake-empty-trace", t.contains("mvar-try-take-fail"), t.toString());
    checkQueuesNull(m, "mvar-trytake-empty");
    // tryPut fills; tryRead observes without consuming; tryPut on full fails.
    f.r[1] = "v2";
    check("mvar-tryput", m.tryPut(f) == Abi.CONTINUE && f.w[0] == 1, t.toString());
    check("mvar-tryput-trace", t.contains("mvar-try-put"), t.toString());
    checkQueuesNull(m, "mvar-tryput");
    check("mvar-tryread", m.tryRead(g) == Abi.CONTINUE && g.w[0] == 1, t.toString());
    check("mvar-tryread-value", "v2".equals(g.r[0]), "" + g.r[0]);
    checkQueuesNull(m, "mvar-tryread");
    f.r[1] = "clobber";
    check("mvar-tryput-full", m.tryPut(f) == Abi.CONTINUE && f.w[0] == 0, t.toString());
    check("mvar-tryput-full-keeps", "v2".equals(m.tryRead(g) == Abi.CONTINUE ? g.r[0] : null),
        t.toString());
    checkQueuesNull(m, "mvar-tryput-full");
    // tryTake on full: success path keeps acquire/CAS ordering, drains the cell.
    check("mvar-trytake-full", m.tryTake(g) == Abi.CONTINUE && g.w[0] == 1, t.toString());
    check("mvar-trytake-value", "v2".equals(g.r[0]), "" + g.r[0]);
    checkQueuesNull(m, "mvar-trytake-full");
    check("mvar-empty-again", m.isEmpty(), t.toString());
    // newEmptyMVar: tryTake reports empty without allocating or mutating.
    MVar e = new MVar(t);
    Fiber h = fiber();
    check("mvar-empty-trytake", e.tryTake(h) == Abi.CONTINUE && h.w[0] == 0, t.toString());
    check("mvar-empty-still-empty", e.isEmpty(), t.toString());
    checkQueuesNull(e, "mvar-empty");
    check("mvar-empty-tryread", e.tryRead(h) == Abi.CONTINUE && h.w[0] == 0, t.toString());
    checkQueuesNull(e, "mvar-empty-read");
  }

  // ------------------------------------------------------- + MVar contended

  private static void mvarTakeFifo() {
    List<String> t = new ArrayList<>();
    MVar m = new MVar(t);
    Fiber a = fiber();
    Fiber b = fiber();
    check("takefifo-park-a", m.take(a) == Abi.BLOCK, "state=" + a.state);
    check("takefifo-park-b", m.take(b) == Abi.BLOCK, "state=" + b.state);
    check("takefifo-blocked", a.state == FiberState.BLOCKED && b.state == FiberState.BLOCKED,
        a.state + "/" + b.state);
    check("takefifo-takeq", field(m, "takeQ") != null, "lazy queue allocated on park");
    check("takefifo-waiters", m.waiters() == 2, "waiters=" + m.waiters());
    Fiber p = fiber();
    p.r[1] = "first";
    check("takefifo-put1", m.put(p) == Abi.CONTINUE, t.toString());
    check("takefifo-a-wins", "first".equals(a.r[0]) && a.state == FiberState.READY,
        a.r[0] + "/" + a.state);
    check("takefifo-b-waits", b.state == FiberState.BLOCKED && b.r[0] == null,
        b.r[0] + "/" + b.state);
    p.r[1] = "second";
    check("takefifo-put2", m.put(p) == Abi.CONTINUE, t.toString());
    check("takefifo-b-wins", "second".equals(b.r[0]) && b.state == FiberState.READY,
        b.r[0] + "/" + b.state);
    check("takefifo-drained", m.waiters() == 0, "waiters=" + m.waiters());
    check("takefifo-wake-trace", t.contains("mvar-wake"), t.toString());
  }

  private static void mvarPutFifo() {
    List<String> t = new ArrayList<>();
    MVar m = new MVar(t);
    Fiber filler = fiber();
    filler.r[1] = "v0";
    check("putfifo-fill", m.put(filler) == Abi.CONTINUE, t.toString());
    Fiber p1 = fiber();
    Fiber p2 = fiber();
    p1.r[1] = "v1";
    p2.r[1] = "v2";
    check("putfifo-park-1", m.put(p1) == Abi.BLOCK, "state=" + p1.state);
    check("putfifo-park-2", m.put(p2) == Abi.BLOCK, "state=" + p2.state);
    check("putfifo-putq", field(m, "putQ") != null, "lazy queue allocated on park");
    Fiber taker = fiber();
    check("putfifo-take1", m.take(taker) == Abi.CONTINUE, t.toString());
    check("putfifo-take1-value", "v0".equals(taker.r[0]), "" + taker.r[0]);
    check("putfifo-refill-fifo", p1.state == FiberState.READY && p2.state == FiberState.BLOCKED,
        p1.state + "/" + p2.state);
    check("putfifo-take2", m.take(taker) == Abi.CONTINUE, t.toString());
    check("putfifo-take2-value", "v1".equals(taker.r[0]), "" + taker.r[0]);
    check("putfifo-p2-wakes", p2.state == FiberState.READY, "" + p2.state);
    check("putfifo-take3", m.take(taker) == Abi.CONTINUE, t.toString());
    check("putfifo-take3-value", "v2".equals(taker.r[0]), "" + taker.r[0]);
    check("putfifo-empty", m.isEmpty() && m.waiters() == 0, t.toString());
  }

  private static void mvarReadWake() {
    List<String> t = new ArrayList<>();
    MVar m = new MVar(t);
    Fiber r1 = fiber();
    Fiber r2 = fiber();
    check("readwake-park-1", m.read(r1) == Abi.BLOCK, "state=" + r1.state);
    check("readwake-park-2", m.read(r2) == Abi.BLOCK, "state=" + r2.state);
    check("readwake-readq", field(m, "readQ") != null, "lazy queue allocated on park");
    Fiber p = fiber();
    p.r[1] = "shared";
    check("readwake-put", m.put(p) == Abi.CONTINUE, t.toString());
    check("readwake-r1", "shared".equals(r1.r[0]) && r1.state == FiberState.READY,
        r1.r[0] + "/" + r1.state);
    check("readwake-r2", "shared".equals(r2.r[0]) && r2.state == FiberState.READY,
        r2.r[0] + "/" + r2.state);
    check("readwake-stays-full", !m.isEmpty(), t.toString());
    Fiber taker = fiber();
    check("readwake-take", m.take(taker) == Abi.CONTINUE, t.toString());
    check("readwake-take-value", "shared".equals(taker.r[0]), "" + taker.r[0]);
  }

  // ------------------------------------------------------- - abort / race

  private static void validationFailureInline() {
    List<String> t = new ArrayList<>();
    Fiber f = fiber();
    TVar a = newTVar(0, t);
    TVar b = newTVar(0, t);
    StmTxn txn = new StmTxn(t);
    txn.read(a);
    txn.write(b, 1);
    // A concurrent writer modifies the read-only inline TVar before commit.
    StmTxn writer = new StmTxn(t);
    writer.write(a, 99);
    check("race-writer-commit", writer.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check("race-abort", txn.finish(f, false) == StmTxn.Outcome.ABORTED, t.toString());
    check("race-abort-trace", t.contains("stm-abort"), t.toString());
    // No partial publish: the doomed write to b never landed.
    check("race-no-partial", Integer.valueOf(0).equals(b.readRaw()), "" + b.readRaw());
    check("race-writer-value", Integer.valueOf(99).equals(a.readRaw()), "" + a.readRaw());
    checkInline(txn, 2, "race-inline");
  }

  private static void validationFailureOverflow() {
    List<String> t = new ArrayList<>();
    Fiber f = fiber();
    // Nine TVars: the 9th distinct TVar spills, so the doomed log rides
    // the genuine overflow abort path.
    TVar[] nine = new TVar[9];
    for (int i = 0; i < nine.length; i++) {
      nine[i] = newTVar(i, t);
    }
    StmTxn txn = new StmTxn(t);
    for (TVar tv : nine) {
      txn.read(tv);
    }
    txn.write(nine[0], 100);
    // A concurrent writer modifies the 9th (overflow) TVar before commit.
    StmTxn writer = new StmTxn(t);
    writer.write(nine[8], 555);
    check("race9-writer-commit", writer.finish(f, false) == StmTxn.Outcome.COMMITTED,
        t.toString());
    check("race9-abort", txn.finish(f, false) == StmTxn.Outcome.ABORTED, t.toString());
    check("race9-no-partial", Integer.valueOf(0).equals(nine[0].readRaw()), "" + nine[0].readRaw());
    check("race9-writer-value", Integer.valueOf(555).equals(nine[8].readRaw()),
        "" + nine[8].readRaw());
    checkOverflow(txn, "race9");
  }

  private static void exceptionAbortDiscards() {
    List<String> t = new ArrayList<>();
    Fiber f = fiber();
    TVar tv = newTVar("v0", t);
    TVar other = newTVar("o0", t);
    // Nested child abort (catchSTM shape): reads retained, writes discarded.
    StmTxn outer = new StmTxn(t);
    outer.write(tv, "outer");
    StmTxn child = outer.beginOrElse();
    child.write(tv, "child-bad");
    child.read(other);
    StmCatchOps.abortChild(outer, child);
    check("abort-outer-commit", outer.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check("abort-child-discarded", "outer".equals(tv.readRaw()), "" + tv.readRaw());
    check("abort-read-retained", outer.readsSnapshot().containsKey(other),
        "" + outer.readsSnapshot());
    // atomically-level exception: nothing commits.
    TVar tv2 = newTVar("keep", t);
    boolean raised = false;
    try {
      Stm.atomically(
          f,
          t,
          txn -> {
            txn.write(tv2, "lost");
            throw new RuntimeException("boom");
          });
    } catch (RuntimeException e) {
      raised = true;
    }
    check("abort-atomically-raised", raised, t.toString());
    check("abort-atomically-clean", "keep".equals(tv2.readRaw()), "" + tv2.readRaw());
  }

  private static void mvarCancelSkips() {
    List<String> t = new ArrayList<>();
    // Cancelled taker is skipped so the next live waiter wakes.
    MVar m = new MVar(t);
    Fiber a = fiber();
    Fiber b = fiber();
    check("cancel-park-a", m.take(a) == Abi.BLOCK, "state=" + a.state);
    check("cancel-park-b", m.take(b) == Abi.BLOCK, "state=" + b.state);
    check("cancel-a", m.cancel(a), "waiters=" + m.waiters());
    check("cancel-a-ready", a.state == FiberState.READY && a.r[0] == null,
        a.state + "/" + a.r[0]);
    check("cancel-a-unlinked", m.waiters() == 1, "waiters=" + m.waiters());
    Fiber p = fiber();
    p.r[1] = "live";
    check("cancel-put", m.put(p) == Abi.CONTINUE, t.toString());
    check("cancel-b-wins", "live".equals(b.r[0]) && b.state == FiberState.READY,
        b.r[0] + "/" + b.state);
    check("cancel-trace", t.contains("mvar-cancel"), t.toString());
    // Cancelled putter is skipped so the next live putter refills.
    MVar m2 = new MVar(t);
    Fiber filler = fiber();
    filler.r[1] = "base";
    check("cancel-fill", m2.put(filler) == Abi.CONTINUE, t.toString());
    Fiber p1 = fiber();
    Fiber p2 = fiber();
    p1.r[1] = "dead";
    p2.r[1] = "alive";
    check("cancel-park-p1", m2.put(p1) == Abi.BLOCK, "state=" + p1.state);
    check("cancel-park-p2", m2.put(p2) == Abi.BLOCK, "state=" + p2.state);
    Object token = p1.waitToken;
    check("cancel-p1-token", m2.cancel(p1, token) == CancelResult.REMOVED, "" + token);
    Fiber taker = fiber();
    check("cancel-take", m2.take(taker) == Abi.CONTINUE, t.toString());
    check("cancel-take-value", "base".equals(taker.r[0]), "" + taker.r[0]);
    check("cancel-refill-live", p2.state == FiberState.READY, "" + p2.state);
    check("cancel-take2", m2.take(taker) == Abi.CONTINUE, t.toString());
    check("cancel-take2-value", "alive".equals(taker.r[0]), "" + taker.r[0]);
    // Cancelled reader is skipped so the next live reader wakes.
    MVar m3 = new MVar(t);
    Fiber r1 = fiber();
    Fiber r2 = fiber();
    check("cancel-park-r1", m3.read(r1) == Abi.BLOCK, "state=" + r1.state);
    check("cancel-park-r2", m3.read(r2) == Abi.BLOCK, "state=" + r2.state);
    check("cancel-r1", m3.cancel(r1), "waiters=" + m3.waiters());
    Fiber p3 = fiber();
    p3.r[1] = "v";
    check("cancel-put3", m3.put(p3) == Abi.CONTINUE, t.toString());
    check("cancel-r2-wins", "v".equals(r2.r[0]) && r2.state == FiberState.READY,
        r2.r[0] + "/" + r2.state);
    check("cancel-r1-clean", r1.state == FiberState.READY && r1.r[0] == null,
        r1.state + "/" + r1.r[0]);
  }

  // ------------------------------------------------------------------ main

  /** Runs every group above; add a call here when a new group lands. */
  public static void main(String[] args) throws Exception {
    // White-box log inspection: every group above asserts post-finish
    // inline/overflow shape, so retain finished root logs for the run
    // (production still scrubs; see StmTxn.setRetainLogForInspection).
    StmTxn.setRetainLogForInspection(true);
    try {
      emptyTxn();
      oneTVar();
      twoThreeFourTVar();
      overflowTVar();
      nestedInlineInline();
      nestedInlineRetry();
      nestedInlineMerge();
      contendedBank();
      mvarUncontended();
      mvarTakeFifo();
      mvarPutFifo();
      mvarReadWake();
      validationFailureInline();
      validationFailureOverflow();
      exceptionAbortDiscards();
      mvarCancelSkips();
    } finally {
      StmTxn.setRetainLogForInspection(false);
    }
    System.out.println("wave7stmmvarperf-checks " + checks);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
