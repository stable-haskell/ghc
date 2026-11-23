// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 29Z-P3 direct-concurrency + catch checks: the Track-1 slice (contended
 * {@code StmTxn} pre-lock scan, {@code MutVar} RTS entry points backing the
 * new {@code JvmDirectWorkerLowering} lanes) plus the uncontended
 * {@code MVar}, pooled {@code Fiber} bank, and raise-wrapper-reuse fast paths
 * the slice relies on.
 *
 * <ul>
 *   <li>{@code MutVar}: {@code read}/{@code write}/{@code getAndSet} round-trip
 *       (exact entry points the direct lowering emits: checkcast +
 *       invokevirtual with the {@code MutVarFamily} shapes).</li>
 *   <li>{@code StmTxn}: a 2-TVar inline commit succeeds and publishes; a
 *       1-TVar inline commit whose read snapshot was invalidated by an
 *       intervening commit aborts ({@code ABORTED}) without publishing —
 *       the contended pre-lock scan and the authoritative locked validation
 *       agree, and single-capability success behavior is unchanged.</li>
 *   <li>{@code MVar}: 2,000 uncontended {@code put}/{@code take} pairs leave
 *       the waiter queues ({@code takeQ}/{@code putQ}/{@code readQ})
 *       unallocated (null), allocate zero waiter nodes, return the cell to
 *       the flat word, and deliver every payload.</li>
 *   <li>{@code StackBankPool}: empty acquire misses; a default-sized release
 *       is retained with its ref bank scrubbed; acquire returns the identical
 *       arrays; wrong-sized releases are declined; retention is bounded by
 *       {@code MAX_PAIRS}.</li>
 *   <li>Raise reuse: {@code wrapUserException} (the cell {@code RaiseOps}
 *       delegates to) returns the identical wrapper for the identical payload
 *       and a fresh wrapper carrying the right payload otherwise.</li>
 * </ul>
 *
 * <p>Pure in-process RTS check, mode-agnostic.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29ZP3DirectConcurrencyAndCatchCheck}.
 */
public final class Wave29ZP3DirectConcurrencyAndCatchCheck {
  private Wave29ZP3DirectConcurrencyAndCatchCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  // ------------------------------------------------------- MutVar entry points

  private static void mutvarEntryPoints() {
    MutVar mv = new MutVar(null);
    check("p3-mutvar-read-null", mv.read() == null);
    mv.write("a");
    check("p3-mutvar-read", "a".equals(mv.read()));
    Object prev = mv.getAndSet("b");
    check("p3-mutvar-swap-prev", "a".equals(prev), String.valueOf(prev));
    check("p3-mutvar-swap-cur", "b".equals(mv.read()));
    mv.write(null);
    check("p3-mutvar-null", mv.read() == null);
  }

  // ------------------------------------------------------- StmTxn inline commits

  private static void stmInlineCommit() {
    List<String> trace = new ArrayList<>();
    TVar a = new TVar("a0", trace);
    TVar b = new TVar("b0", trace);
    StmTxn t = new StmTxn(trace);
    Object ra = t.read(a);
    Object rb = t.read(b);
    check("p3-stm-read", "a0".equals(ra) && "b0".equals(rb), ra + "/" + rb);
    t.write(a, "a1");
    Fiber f = fiber();
    check("p3-stm-commit", t.finish(f, false) == StmTxn.Outcome.COMMITTED);
    check("p3-stm-published", "a1".equals(a.readRaw()) && "b0".equals(b.readRaw()),
        a.readRaw() + "/" + b.readRaw());
  }

  private static void stmDoomedInlineAbort() {
    List<String> trace = new ArrayList<>();
    TVar a = new TVar("a0", trace);
    Fiber f = fiber();
    StmTxn t1 = new StmTxn(trace);
    t1.read(a);
    StmTxn t2 = new StmTxn(trace);
    t2.write(a, "a2");
    check("p3-stm-rival-commit", t2.finish(f, false) == StmTxn.Outcome.COMMITTED);
    // t1's snapshot is now stale: the commit must abort (pre-lock scan and
    // locked validation agree) and must not publish t1's write.
    t1.write(a, "a1");
    check("p3-stm-doomed-aborts", t1.finish(f, false) == StmTxn.Outcome.ABORTED);
    check("p3-stm-doomed-clean", "a2".equals(a.readRaw()), String.valueOf(a.readRaw()));
  }

  // ------------------------------------------------------- MVar uncontended

  private static Object mvarField(MVar m, String name) throws Exception {
    Field f = MVar.class.getDeclaredField(name);
    f.setAccessible(true);
    return f.get(m);
  }

  private static void mvarUncontendedNoQueues() throws Exception {
    MVar m = new MVar();
    check("p3-mvar-new-lazy",
        mvarField(m, "takeQ") == null
            && mvarField(m, "putQ") == null
            && mvarField(m, "readQ") == null);
    long allocsBefore = MVar.waiterAllocations();
    Fiber f = fiber();
    Object v = new Object();
    boolean flow = true;
    for (int i = 0; i < 2000; i++) {
      f.r[1] = v;
      if (m.put(f) != Abi.CONTINUE) {
        flow = false;
        break;
      }
      if (m.take(f) != Abi.CONTINUE || f.r[0] != v) {
        flow = false;
        break;
      }
    }
    check("p3-mvar-pingpong", flow);
    check("p3-mvar-no-waiter-alloc", MVar.waiterAllocations() == allocsBefore,
        "before=" + allocsBefore + " after=" + MVar.waiterAllocations());
    check("p3-mvar-queues-null",
        mvarField(m, "takeQ") == null
            && mvarField(m, "putQ") == null
            && mvarField(m, "readQ") == null);
    Object state = mvarField(m, "state");
    check("p3-mvar-flat", !"Contended".equals(state.getClass().getSimpleName()),
        state.getClass().getSimpleName());
    check("p3-mvar-empty", m.isEmpty());
  }

  // ------------------------------------------------------- StackBankPool

  private static void bankPoolScrubReuse() {
    StackBankPool pool = new StackBankPool();
    check("p3-pool-miss", pool.acquire() == null);
    int n = Fiber.INITIAL_BANK_SLOTS;
    long[] ws = new long[n];
    Object[] rs = new Object[n];
    Object o0 = new Object();
    Object oN = new Object();
    rs[0] = o0;
    rs[n - 1] = oN;
    check("p3-pool-release", pool.release(ws, rs, n));
    check("p3-pool-retained", pool.pooledPairs() == 1);
    check("p3-pool-scrubbed", rs[0] == null && rs[n - 1] == null);
    StackBankPool.BankPair p = pool.acquire();
    check("p3-pool-reuse", p != null && p.ws() == ws && p.rs() == rs);
    check("p3-pool-wrong-size", !pool.release(new long[n * 2], new Object[n * 2]));
    for (int i = 0; i < StackBankPool.MAX_PAIRS; i++) {
      pool.release(new long[n], new Object[n]);
    }
    check("p3-pool-bounded", pool.pooledPairs() == StackBankPool.MAX_PAIRS);
    check("p3-pool-overflow", !pool.release(new long[n], new Object[n]));
  }

  // ------------------------------------------------------- raise wrapper reuse

  private static void raiseWrapperReuse() {
    Fiber f = fiber();
    Object p = new Object();
    HsException w1 = f.wrapUserException(p);
    HsException w2 = f.wrapUserException(p);
    check("p3-raise-reuse", w1 == w2);
    check("p3-raise-payload", w1.payload() == p);
    Object q = new Object();
    HsException w3 = f.wrapUserException(q);
    check("p3-raise-fresh", w3 != w1 && w3.payload() == q);
    // Re-raising the original payload caches one fresh wrapper, then reuses it.
    HsException w4 = f.wrapUserException(p);
    check("p3-raise-recache", w4 != w1 && w4.payload() == p && f.wrapUserException(p) == w4);
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    boolean fast = Boolean.getBoolean("ghcjvm.allowUserFfi")
        || Boolean.getBoolean("ghcjvm.fastRuntime");
    System.out.println("w29zp3-mode fast=" + fast);
    mutvarEntryPoints();
    stmInlineCommit();
    stmDoomedInlineAbort();
    mvarUncontendedNoQueues();
    bankPoolScrubReuse();
    raiseWrapperReuse();
    System.out.println("w29zp3-checks " + checks + " failures=" + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " Wave29ZP3 checks failed");
    }
  }
}
