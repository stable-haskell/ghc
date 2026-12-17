// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 305 slot-04 triad: STM TVar watch queue, MutVar CAS/modify family,
 * AtomicStorage gate, AtomicNandOps/NandResume witness handling, and the
 * AtomicallyFrame/AtomicallyResume/AtomicallyRestartFrame reserve ordering.
 *
 * <p>Legs: {@code reg-} (fail before the fix), {@code pos-} (valid general
 * paths), {@code neg-} (adverse inputs fail closed). Harness: one
 * {@code ok <leg>} line per leg, nonzero exit on any failure.
 */
public final class TvarMutVarW305Check {
  private TvarMutVarW305Check() {}

  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void leg(String name, Runnable body) {
    try {
      body.run();
      passed++;
      System.out.println("ok " + name);
    } catch (Throwable t) {
      FAILURES.add(name);
      System.out.println("FAIL " + name + ": " + t);
    }
  }

  private static void yes(boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError(detail);
    }
  }

  private static void same(Object a, Object b, String detail) {
    if (a != b) {
      throw new AssertionError(detail + " (identity mismatch)");
    }
  }

  private static boolean refuses(Class<? extends Throwable> type, Runnable body) {
    try {
      body.run();
      return false;
    } catch (Throwable t) {
      return type.isInstance(t);
    }
  }

  // --- Shared fixtures -------------------------------------------------

  private static final class PadCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      f.popR();
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return PAD_INFO;
    }
  }

  private static final PadCode PAD_CODE = new PadCode();
  private static final Info PAD_INFO =
      Info.block(PAD_CODE, 0, Abi.RETURN_POINT, "<w305-pad>", 0, 0, 0, 0);

  /** A fiber whose logical reference depth is exactly its stack limit. */
  private static Fiber fullFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.INITIAL_STACK, false);
    for (int i = 0; i < Abi.INITIAL_STACK; i++) {
      yes(f.reserve(0, 1), "fill reserve " + i + ": " + f.faultMessage());
      f.pushInfo(PAD_INFO);
    }
    yes(f.stackDepthRefs() == Abi.INITIAL_STACK, "depth=" + f.stackDepthRefs());
    yes(f.raised == null, "raised set during fill");
    return f;
  }

  private static Fiber roomyFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static final Info IHASH_INFO = Info.constructor("<w305-I#>", 3001, new byte[0]);
  private static final Info STREF_INFO =
      Info.constructor("<w305-STRef>", 3002, new byte[] {Abi.REP_REF});
  private static final Info PAIR_INFO =
      Info.constructor("<w305-pair>", 3003, new byte[] {Abi.REP_REF, Abi.REP_REF});

  private static Con.W1 boxed(long v) {
    return new Con.W1(IHASH_INFO, v);
  }

  private static final class Fn extends Code {
    int entered;
    private final Info fun =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "<w305-fn>", 0, 1, 1, 0, 0);

    Pap pap() {
      return Pap.ofFunction(fun);
    }

    @Override
    public int run(int label, Fiber f) {
      entered++;
      f.takeR(0);
      f.r[0] = new Con.R2(PAIR_INFO, boxed(1), boxed(2));
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return fun;
    }
  }

  private static WaitEdge watchOn(TVar tv, Fiber f, long token) {
    WaitEdge edge =
        new WaitEdge(WaitEdge.Kind.STM_RETRY, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, tv, f, token);
    tv.watch(f, edge);
    return edge;
  }

  // --- Regression legs (fail on the pre-fix tree) ----------------------

  private static void regAtomicallyResumeReserve() {
    Fiber other = roomyFiber();
    StmTxn parent = StmTxn.acquire(other, StmTxn.NO_TRACE);
    Fiber f = fullFiber();
    f.currentTxn = parent;
    int status = AtomicallyResume.reenter(f, parent, new Object());
    yes(status == Abi.RAISE, "status=" + status + " fault=" + f.faultMessage());
    same(f.currentTxn, parent, "reserve failure clobbered currentTxn");
  }

  private static void regMutVarStrictReserve() {
    Object old = boxed(7);
    MutVar mv = new MutVar(old);
    Fn fn = new Fn();
    Con ref = new Con.R1(STREF_INFO, mv);
    Fiber f = fullFiber();
    int status = MutVar.modifyStrictEnter(f, ref, fn.pap(), STREF_INFO, PAIR_INFO);
    yes(status == MutVar.STRICT_FALLBACK, "status=" + status);
    same(mv.read(), old, "reserve failure still installed the strict thunk");
    yes(fn.entered == 0, "function entered=" + fn.entered);
  }

  private static void regTVarNullDeferred() {
    Object val = boxed(1);
    TVar tv = new TVar(val, StmTxn.NO_TRACE);
    Fiber watcher = roomyFiber();
    watchOn(tv, watcher, 4242L);
    long ver = tv.version();
    tv.commitLock.lock();
    try {
      boolean refused =
          refuses(IllegalStateException.class, () -> tv.publishWriteLocked(ver, boxed(2), null));
      yes(refused, "null deferred with a live watcher was not refused");
    } finally {
      tv.commitLock.unlock();
    }
    yes(tv.version() == ver, "version advanced despite refusal: " + tv.version());
    yes(tv.snapshot().value == val, "value published despite refusal");
    yes(tv.waitEdges().size() == 1, "watcher lost: " + tv.waitEdges().size());
    yes(tv.hasWatchers(), "census cleared despite refusal");
  }

  // --- Positive legs -----------------------------------------------------

  private static void posMutVarCasFamily() {
    Object a = boxed(1);
    Object b = boxed(2);
    Object c = boxed(3);
    MutVar mv = new MutVar(a);
    yes(mv.cas(a, b), "cas identical refused");
    same(mv.read(), b, "cas store");
    yes(mv.casStatus(b, c) == 0, "casStatus success");
    same(mv.read(), c, "casStatus store");
    same(mv.compareAndExchange(c, a), c, "compareAndExchange witness");
    same(mv.read(), a, "compareAndExchange store");
    same(mv.getAndSet(b), a, "getAndSet witness");
    same(mv.read(), b, "getAndSet store");
    mv.write(c);
    same(mv.read(), c, "write/read");
  }

  private static void posModifyShapes() {
    Fn fn = new Fn();
    Object old = boxed(10);
    MutVar mv = new MutVar(old);
    Object[] two = MutVar.modify2(mv, fn.pap());
    same(two[0], old, "modify2 old");
    yes(two[1] instanceof Thunk, "modify2 result not a thunk");
    Thunk installed = (Thunk) mv.read();
    yes(installed != null && installed != two[1], "modify2 must install selector over z");
    yes(fn.entered == 0, "modify2 entered function");

    MutVar mv2 = new MutVar(old);
    Object[] one = MutVar.modify(mv2, fn.pap());
    same(one[0], old, "modify old");
    same(mv2.read(), one[1], "modify must install z itself");
    yes(fn.entered == 0, "modify entered function");
  }

  private static void posModifyContention() {
    MutVar mv = new MutVar(boxed(0));
    Fn fn = new Fn();
    Object fnValue = fn.pap();
    int perThread = 150;
    AtomicInteger wins = new AtomicInteger();
    AtomicReference<Throwable> failure = new AtomicReference<>();
    CountDownLatch ready = new CountDownLatch(2);
    CountDownLatch start = new CountDownLatch(1);
    Runnable worker =
        () -> {
          ready.countDown();
          try {
            if (!start.await(2, TimeUnit.SECONDS)) {
              throw new AssertionError("start timeout");
            }
            int done = 0;
            long attempts = 0;
            while (done < perThread && attempts < 1_000_000) {
              attempts++;
              Object[] out = MutVar.modifyStrictAttempt(mv, fnValue);
              if (out == null) {
                continue;
              }
              if (out[0] == null || !(out[0] instanceof Con.W1 || out[0] instanceof Thunk)) {
                throw new AssertionError("bad old: " + out[0]);
              }
              done++;
              wins.incrementAndGet();
            }
            if (done != perThread) {
              throw new AssertionError("bounded attempts exhausted at " + done);
            }
          } catch (Throwable t) {
            failure.compareAndSet(null, t);
          }
        };
    Thread t1 = new Thread(worker, "w305-modify-1");
    Thread t2 = new Thread(worker, "w305-modify-2");
    t1.setDaemon(true);
    t2.setDaemon(true);
    t1.start();
    t2.start();
    try {
      yes(ready.await(2, TimeUnit.SECONDS), "workers not ready");
      start.countDown();
      t1.join(10_000);
      t2.join(10_000);
      yes(!t1.isAlive() && !t2.isAlive(), "workers exceeded bounded join");
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new AssertionError("interrupted", e);
    }
    yes(failure.get() == null, "worker failure: " + failure.get());
    yes(wins.get() == 2 * perThread, "wins=" + wins.get());
    yes(mv.read() instanceof Thunk, "final cell not an installed thunk");
  }

  private static void posTVarCommitDrains() {
    TVar tv = new TVar(boxed(1), StmTxn.NO_TRACE);
    Fiber watcher = roomyFiber();
    WaitEdge edge = watchOn(tv, watcher, 99L);
    yes(tv.waitEdges().size() == 1 && tv.hasWatchers(), "watch not registered");
    long ver = tv.version();
    List<TVar.Watch> deferred = new ArrayList<>();
    tv.commitLock.lock();
    try {
      yes(tv.applyWriteLocked(ver, boxed(2), deferred), "apply refused at current version");
    } finally {
      tv.commitLock.unlock();
    }
    yes(deferred.size() == 1, "drained=" + deferred.size());
    yes(tv.version() == ver + 1, "version=" + tv.version());
    yes(tv.snapshot().value instanceof Con.W1 w && w.w0 == 2L, "value not published");
    yes(!tv.hasWatchers() && tv.waitEdges().isEmpty(), "queue residue after drain");
    yes(!tv.cancelWatch(watcher, 99L), "stale cancel after drain accepted");
    yes(edge.state() == WaitEdge.State.BLOCKED, "drain must not settle edge: " + edge.state());
  }

  private static void posNandResumeSign() {
    ByteArray a = ByteArrayOps.newByteArray(8);
    long live = 0x80000000000000F0L;
    long operand = 0xF00000000000000FL;
    ByteArrayOps.atomicWriteWord(a, 0, live);
    yes(ByteArrayOps.atomicReadWord(a, 0) == live, "setup store");
    Info frame = NandResume.arrayFrame();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.r[0] = a;
    f.w[0] = operand;
    f.w[1] = 0;
    f.w[2] = 0L; // stale witness guess
    int first = frame.code.run(frame.label, f);
    yes(first == Abi.YIELD, "first status=" + first);
    yes(f.w[2] == live, "witness not reseeded: " + Long.toHexString(f.w[2]));
    same(f.r[0], a, "carrier lost across yield");
    yes(ByteArrayOps.atomicReadWord(a, 0) == live, "loss stored something");
    int second = frame.code.run(frame.label, f);
    yes(second == Abi.RETURN, "second status=" + second);
    yes(f.w[0] == live, "OLD witness=" + Long.toHexString(f.w[0]));
    yes(ByteArrayOps.atomicReadWord(a, 0) == ~(live & operand), "NAND store wrong");
    yes(f.r[0] == null, "carrier retained after RETURN");
  }

  private static void posAtomicallyPush() {
    Fiber f = roomyFiber();
    Fn fn = new Fn();
    StmTxn before = f.currentTxn;
    yes(AtomicallyFrame.push(f, fn.pap()), "push refused on roomy fiber");
    yes(f.currentTxn != null && f.currentTxn != before, "fresh txn not installed");
    yes(f.topInfo() == AtomicallyFrame.frame(), "top=" + f.topInfo());
    yes(AtomicallyResume.isAtomicallyResume(AtomicallyFrame.frame()) == false, "frame confusion");
  }

  private static void posAtomicStorageGate() {
    try (NativeSegment seg = new NativeSegment(8)) {
      Object gate = new Object();
      AtomicStorage storage = new AtomicStorage(seg.segment(), gate);
      same(storage.envelope(), seg.segment(), "envelope identity");
      same(storage.gate(), gate, "gate identity");
    }
  }

  // --- Negative legs -----------------------------------------------------

  private static void negCasDistinctEqual() {
    String held = new String("k");
    String expect = new String("k");
    MutVar mv = new MutVar(held);
    yes(!mv.cas(expect, boxed(1)), "cas matched equal-but-distinct");
    yes(mv.casStatus(expect, boxed(1)) == 1, "casStatus matched equal-but-distinct");
    same(mv.compareAndExchange(expect, boxed(1)), held, "compareAndExchange witness");
    same(mv.read(), held, "cell swapped on equal-but-distinct expect");
  }

  private static void negCancelStaleToken() {
    TVar tv = new TVar(boxed(1), StmTxn.NO_TRACE);
    Fiber watcher = roomyFiber();
    watchOn(tv, watcher, 7L);
    yes(!tv.cancelWatch(watcher, 8L), "unknown token cancelled");
    yes(tv.waitEdges().size() == 1 && tv.hasWatchers(), "stale cancel mutated queue");
    yes(tv.cancelWatch(watcher, 7L), "correct token refused");
    yes(!tv.hasWatchers() && tv.waitEdges().isEmpty(), "census residue");
    yes(!tv.cancelWatch(watcher, 7L), "double cancel accepted");
    yes(!tv.cancelWatch(roomyFiber(), 7L), "foreign fiber cancel accepted");
  }

  private static void negNullRefusals() {
    yes(refuses(NullPointerException.class, () -> new TVar(boxed(1), null)), "null trace");
    yes(refuses(IllegalArgumentException.class, () -> new AtomicStorage(null, new Object())),
        "null envelope");
    try (NativeSegment seg = new NativeSegment(8)) {
      yes(refuses(IllegalArgumentException.class, () -> new AtomicStorage(seg.segment(), null)),
          "null gate");
    }
    yes(refuses(IllegalStateException.class, () -> AtomicNandOps.addr(null, 1L, 0L)), "null Addr");
  }

  private static void negNandLossNoStore() {
    ByteArray a = ByteArrayOps.newByteArray(8);
    long live = 0x0123456789ABCDEFL;
    ByteArrayOps.atomicWriteWord(a, 0, live);
    long witness = AtomicNandOps.array(a, 0, -1L, 0L);
    yes(witness == live, "witness=" + Long.toHexString(witness));
    yes(ByteArrayOps.atomicReadWord(a, 0) == live, "loss stored something");
    yes(refuses(IllegalArgumentException.class, () -> AtomicNandOps.array(null, 0, 1L, 0L)),
        "null array");
    yes(refuses(IndexOutOfBoundsException.class, () -> AtomicNandOps.array(a, -1, 1L, 0L)),
        "negative index");
  }

  public static void main(String[] args) {
    leg("reg-atomically-resume-reserve-keeps-parent", TvarMutVarW305Check::regAtomicallyResumeReserve);
    leg("reg-mutvar-strict-reserve-keeps-cell", TvarMutVarW305Check::regMutVarStrictReserve);
    leg("reg-tvar-null-deferred-refused-before-publish", TvarMutVarW305Check::regTVarNullDeferred);
    leg("pos-mutvar-cas-family", TvarMutVarW305Check::posMutVarCasFamily);
    leg("pos-modify-shapes", TvarMutVarW305Check::posModifyShapes);
    leg("pos-modify-contention", TvarMutVarW305Check::posModifyContention);
    leg("pos-tvar-commit-drains", TvarMutVarW305Check::posTVarCommitDrains);
    leg("pos-nand-resume-sign", TvarMutVarW305Check::posNandResumeSign);
    leg("pos-atomically-push", TvarMutVarW305Check::posAtomicallyPush);
    leg("pos-atomic-storage-gate", TvarMutVarW305Check::posAtomicStorageGate);
    leg("neg-cas-distinct-equal", TvarMutVarW305Check::negCasDistinctEqual);
    leg("neg-cancel-stale-token", TvarMutVarW305Check::negCancelStaleToken);
    leg("neg-null-refusals", TvarMutVarW305Check::negNullRefusals);
    leg("neg-nand-loss-no-store", TvarMutVarW305Check::negNandLossNoStore);
    System.out.println("TvarMutVarW305 " + passed + " ok, failures=" + FAILURES);
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
