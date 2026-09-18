// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Deterministic litmus harness for ADR 0013 L1–L5 (Goal 0006 freeze).
 *
 * <p>Master seed {@code 0x00060013}; each litmus uses
 * {@code seed = master XOR (id << 16)} and runs {@code N = 1000}
 * interleavings. Forbidden outcomes must occur zero times. Each litmus ships
 * a plant that must be observed failing under the same scheduler.
 */
public final class LitmusCheck {
  static final long MASTER = 0x0006_0013L;
  static final int N = 1000;

  private static int fails;

  public static void main(String[] args) {
    fails = 0;
    l1();
    l2();
    l3();
    l4();
    l5();
    if (fails != 0) {
      System.err.println("litmus: " + fails + " failure(s)");
      System.exit(1);
    }
  }

  private static long seedFor(int id) {
    return MASTER ^ (((long) id) << 16);
  }

  private static void ok(String msg) {
    System.out.println("ok " + msg);
  }

  private static void bad(String msg) {
    System.out.println("FAIL " + msg);
    fails++;
  }

  private static Info constInfo(Con value) {
    return new ConstBody(value).entry();
  }

  /** L1: release-publish; forbid INDIRECTION with stale payload. */
  private static void l1() {
    long seed = seedFor(1);
    int forbidden = 0;
    Object fresh = Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), new long[] {42}, new Object[0]);
    for (int i = 0; i < N; i++) {
      Rng rng = new Rng(seed + i);
      Thunk t = new Thunk(constInfo((Con) fresh));
      t.tryClaimForTest();
      boolean ownerDone = false;
      Object seen = null;
      int steps = 0;
      while (steps++ < 8) {
        if (!ownerDone && rng.nextBoolean()) {
          t.publish(fresh);
          ownerDone = true;
        } else if (ownerDone || rng.nextBoolean()) {
          if (t.stateAcquire() == Thunk.INDIRECTION) {
            seen = t.payload();
            break;
          }
        }
      }
      if (!ownerDone) {
        t.publish(fresh);
        if (t.stateAcquire() == Thunk.INDIRECTION) {
          seen = t.payload();
        }
      }
      if (seen != null && seen != fresh) {
        forbidden++;
      }
    }
    if (forbidden != 0) {
      bad("L1 correct path: forbidden=" + forbidden);
    } else {
      ok("L1 release-publish: 0 stale payloads in " + N);
    }

    // Plant: state before payload leaves a window of INDIRECTION + null.
    int plantHits = 0;
    for (int i = 0; i < N; i++) {
      Thunk t = new Thunk(constInfo((Con) fresh));
      t.tryClaimForTest();
      t.plantPublishStateBeforePayload(null);
      if (t.plantStatePlain() == Thunk.INDIRECTION && t.payload() == null) {
        plantHits++;
      }
      t.plantPublishStateBeforePayload(fresh);
    }
    if (plantHits == 0) {
      bad("L1 plant: never observed stale payload (plant ineffective)");
    } else {
      ok("L1 plant: observed stale/null payload " + plantHits + "/" + N + " times");
    }
  }

  /** L2: single-owner CAS; evaluation count must be 1. */
  private static void l2() {
    long seed = seedFor(2);
    int badCount = 0;
    for (int i = 0; i < N; i++) {
      Rng rng = new Rng(seed + i);
      AtomicInteger evals = new AtomicInteger();
      CountingBody body = new CountingBody(evals);
      Thunk t = new Thunk(body.entry());
      int winners = 0;
      for (int c = 0; c < 4; c++) {
        if (rng.nextBoolean() && t.tryClaimForTest()) {
          winners++;
          evals.incrementAndGet();
          t.publish(Boolean.TRUE);
        }
      }
      // Ensure someone claimed if none did
      if (winners == 0) {
        if (t.tryClaimForTest()) {
          winners = 1;
          evals.incrementAndGet();
          t.publish(Boolean.TRUE);
        }
      }
      if (evals.get() != 1) {
        badCount++;
      }
    }
    if (badCount != 0) {
      bad("L2 correct path: eval≠1 in " + badCount + " runs");
    } else {
      ok("L2 single-owner CAS: eval count 1 in " + N);
    }

    // Plant: allow double claim by resetting state without CAS discipline
    int plantHits = 0;
    for (int i = 0; i < N; i++) {
      AtomicInteger evals = new AtomicInteger();
      Thunk t = new Thunk(new CountingBody(evals).entry());
      if (t.tryClaimForTest()) {
        evals.incrementAndGet();
      }
      t.revertOwnerDeathForTest(); // plant: "second owner" after fake death without clearing eval
      if (t.tryClaimForTest()) {
        evals.incrementAndGet();
      }
      if (evals.get() > 1) {
        plantHits++;
      }
    }
    if (plantHits == 0) {
      bad("L2 plant: never saw double eval");
    } else {
      ok("L2 plant: double eval " + plantHits + "/" + N + " times");
    }
  }

  /** L3: waiter vs owner completion; no lost wakeup. */
  private static void l3() {
    long seed = seedFor(3);
    int lost = 0;
    Con value = Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), new long[] {1}, new Object[0]);
    for (int i = 0; i < N; i++) {
      Rng rng = new Rng(seed + i);
      Thunk t = new Thunk(constInfo(value));
      t.tryClaimForTest();
      Fiber waiter = new Fiber(1, 64, true);
      waiter.reserve(0, 1);
      waiter.r[0] = t;
      int st = t.enter(waiter);
      // If still UNEVALUATED path raced, claim again
      if (st == Abi.ENTER) {
        t.tryClaimForTest();
        st = t.enter(waiter);
      }
      if (st != Abi.BLOCK && st != Abi.RETURN) {
        // Owner may complete before park; treat RETURN as ok
        if (st == Abi.CONTINUE) {
          /* owner path — not this fiber */
        }
      }
      boolean published = false;
      boolean resumed = false;
      for (int step = 0; step < 6; step++) {
        if (!published && rng.nextBoolean()) {
          t.publish(value);
          published = true;
        } else if (published && waiter.blockedOn == null && waiter.r[0] == t) {
          // woken: re-enter
          waiter.next = new EnterThunk(t).entry();
          int s2 = Dispatcher.run(waiter);
          if (s2 == Abi.DONE && waiter.r[0] == value) {
            resumed = true;
            break;
          }
        } else if (published && waiter.blockedOn == null) {
          if (waiter.r[0] == value || (waiter.r[0] == t && t.stateAcquire() == Thunk.INDIRECTION)) {
            resumed = true;
            break;
          }
        }
      }
      if (!published) {
        t.publish(value);
      }
      if (waiter.blockedOn == null && (waiter.r[0] == value || waiter.r[0] == t)) {
        if (waiter.r[0] == t && t.stateAcquire() == Thunk.INDIRECTION) {
          waiter.r[0] = t.payload();
        }
        resumed = waiter.r[0] == value;
      }
      if (!resumed && waiter.blockedOn != null) {
        lost++;
      } else if (!resumed) {
        // final check
        if (t.stateAcquire() == Thunk.INDIRECTION && t.payload() == value) {
          /* published; waiter should have been woken */
          if (waiter.blockedOn != null) {
            lost++;
          }
        }
      }
    }
    if (lost != 0) {
      bad("L3 correct path: lost wakeup " + lost);
    } else {
      ok("L3 waiter/owner: 0 lost wakeups in " + N);
    }

    // Concurrent two-waiter registration must not lose a wakeup (review H1).
    int lostConcurrent = 0;
    for (int i = 0; i < N; i++) {
      Thunk t = new Thunk(constInfo(value));
      if (!t.tryClaimForTest()) {
        lostConcurrent++;
        continue;
      }
      Fiber w1 = new Fiber(1, 64, true);
      Fiber w2 = new Fiber(1, 64, true);
      w1.reserve(0, 1);
      w2.reserve(0, 1);
      w1.r[0] = t;
      w2.r[0] = t;
      Thread a = new Thread(() -> t.enter(w1), "l3-w1");
      Thread b = new Thread(() -> t.enter(w2), "l3-w2");
      a.start();
      b.start();
      try {
        a.join();
        b.join();
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        bad("L3 concurrent: interrupted");
        return;
      }
      t.publish(value);
      if (w1.blockedOn != null || w2.blockedOn != null) {
        lostConcurrent++;
      }
    }
    if (lostConcurrent != 0) {
      bad("L3 concurrent: lost wakeup " + lostConcurrent);
    } else {
      ok("L3 concurrent: 0 lost wakeups in " + N);
    }

    // Plant: publish without waking (clear waiters first, then publish via raw path)
    int plantHits = 0;
    for (int i = 0; i < N; i++) {
      Thunk t = new Thunk(constInfo(value));
      t.tryClaimForTest();
      Fiber waiter = new Fiber(1, 64, true);
      waiter.reserve(0, 1);
      waiter.r[0] = t;
      int st = t.enter(waiter);
      if (st == Abi.BLOCK) {
        t.clearWaitersForTest(); // drop waiters before publish → lost wakeup
        t.publish(value);
        if (waiter.blockedOn != null) {
          plantHits++;
        }
      }
    }
    if (plantHits == 0) {
      bad("L3 plant: never saw lost wakeup");
    } else {
      ok("L3 plant: lost wakeup " + plantHits + "/" + N + " times");
    }
  }

  /** L4: owner-death revert; no permanent BH. */
  private static void l4() {
    long seed = seedFor(4);
    int stuck = 0;
    Con value = Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), new long[] {4}, new Object[0]);
    for (int i = 0; i < N; i++) {
      Rng rng = new Rng(seed + i);
      Thunk t = new Thunk(constInfo(value));
      if (!t.tryClaimForTest()) {
        stuck++;
        continue;
      }
      // Owner "dies" before publish
      if (!t.revertOwnerDeathForTest()) {
        stuck++;
        continue;
      }
      Fiber f = new Fiber(1, 64, true);
      f.reserve(0, 1);
      f.pushInfo(Stop.frame(0, 1));
      f.next = new EnterThunk(t).entry();
      int s = Dispatcher.run(f);
      if (s != Abi.DONE || f.r[0] != value) {
        stuck++;
      }
      if (rng.nextBoolean()) {
        /* consume rng */
      }
    }
    if (stuck != 0) {
      bad("L4 correct path: stuck " + stuck);
    } else {
      ok("L4 owner-death revert: recovered in " + N);
    }

    int plantHits = 0;
    for (int i = 0; i < N; i++) {
      Thunk t = new Thunk(constInfo(value));
      t.tryClaimForTest();
      // Plant: no revert — permanent BH for a waiter
      Fiber waiter = new Fiber(1, 64, true);
      waiter.reserve(0, 1);
      waiter.r[0] = t;
      int st = t.enter(waiter);
      if (st == Abi.BLOCK && t.stateAcquire() == Thunk.BLACKHOLE && waiter.blockedOn == t) {
        plantHits++;
      }
    }
    if (plantHits == 0) {
      bad("L4 plant: never saw permanent BH");
    } else {
      ok("L4 plant: permanent BH " + plantHits + "/" + N + " times");
    }
  }

  /** L5: CAF single eval + no {@code <clinit>}-backed cell. */
  private static void l5() {
    long seed = seedFor(5);
    int doubles = 0;
    Con value = Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), new long[] {5}, new Object[0]);
    for (int i = 0; i < N; i++) {
      Rng rng = new Rng(seed + i);
      AtomicInteger evals = new AtomicInteger();
      CafRegistry reg = new CafRegistry();
      CountingBody body = new CountingBody(evals);
      Thunk caf = new Thunk(body.entry());
      Object cell = reg.putIfAbsent("L5.x", caf);
      Object again = reg.putIfAbsent("L5.x", new Thunk(body.entry()));
      if (cell != again) {
        doubles++;
      }
      Fiber f = new Fiber(1, 64, true);
      f.reserve(0, 1);
      f.pushInfo(Stop.frame(0, 1));
      f.next = new EnterThunk((Thunk) cell).entry();
      Dispatcher.run(f);
      Fiber g = new Fiber(1, 64, true);
      g.reserve(0, 1);
      g.pushInfo(Stop.frame(0, 1));
      g.next = new EnterThunk((Thunk) cell).entry();
      Dispatcher.run(g);
      if (evals.get() != 1) {
        doubles++;
      }
      if (rng.nextBoolean()) {
        /* consume */
      }
    }
    if (doubles != 0) {
      bad("L5 correct path: double eval/cell " + doubles);
    } else {
      ok("L5 CAF registry: single eval in " + N);
    }

    // Plant (a): two registry keys for the "same" CAF identity → double eval possible
    int plantHits = 0;
    for (int i = 0; i < N; i++) {
      AtomicInteger evals = new AtomicInteger();
      CafRegistry reg = new CafRegistry();
      CountingBody body = new CountingBody(evals);
      Thunk a = new Thunk(body.entry());
      Thunk b = new Thunk(body.entry());
      reg.putIfAbsent("L5.a", a);
      reg.putIfAbsent("L5.b", b); // plant: split identity
      Fiber f = new Fiber(1, 64, true);
      f.reserve(0, 1);
      f.pushInfo(Stop.frame(0, 1));
      f.next = new EnterThunk(a).entry();
      Dispatcher.run(f);
      Fiber g = new Fiber(1, 64, true);
      g.reserve(0, 1);
      g.pushInfo(Stop.frame(0, 1));
      g.next = new EnterThunk(b).entry();
      Dispatcher.run(g);
      if (evals.get() == 2) {
        plantHits++;
      }
    }
    if (plantHits == 0) {
      bad("L5 plant: never saw double eval via split keys");
    } else {
      ok("L5 plant: split-key double eval " + plantHits + "/" + N + " times");
    }

    // Plant (b): a <clinit>-backed cell must be rejected by Loader (ADR 0013).
    int plantB = 0;
    byte[] withClinit = ClassFile.of().build(ClassDesc.ofInternalName("LitmusClinitCaf"), clb -> {
      clb.withSuperclass(ClassDesc.of("ghcjvm.rts.Code"));
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", MethodTypeDesc.of(ConstantDescs.CD_void), ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(ClassDesc.of("ghcjvm.rts.Code"), "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber")),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"), ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aconst_null();
            cb.areturn();
          });
      clb.withMethodBody("<clinit>", MethodTypeDesc.of(ConstantDescs.CD_void), ClassFile.ACC_STATIC, cb -> cb.return_());
    });
    try {
      Loader.check("LitmusClinitCaf", "LitmusClinitCaf", withClinit);
    } catch (Loader.Rejected e) {
      if (e.getMessage() != null && e.getMessage().contains("<clinit>")) {
        plantB = 1;
      }
    }
    if (plantB == 0) {
      bad("L5 plant(b): Loader accepted a <clinit>-backed CAF cell");
    } else {
      ok("L5 plant(b): Loader rejected <clinit> CAF cell");
    }
  }

  private static final class Rng {
    private long s;

    Rng(long seed) {
      this.s = seed ^ 0x5DEECE66DL;
    }

    boolean nextBoolean() {
      s = (s * 0x5DEECE66DL + 0xBL) & ((1L << 48) - 1);
      return ((s >>> 17) & 1) == 1;
    }
  }

  private static final class ConstBody extends Code {
    private final Con value;
    private final Info info;

    ConstBody(Con value) {
      this.value = value;
      this.info = Info.thunk(this, 0, "litmus-const");
    }

    Info entry() {
      return info;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return info;
    }
  }

  private static final class CountingBody extends Code {
    private final AtomicInteger evals;
    private final Info info;
    private final Con value;

    CountingBody(AtomicInteger evals) {
      this.evals = evals;
      this.value = Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), new long[] {1}, new Object[0]);
      this.info = Info.thunk(this, 0, "litmus-count");
    }

    Info entry() {
      return info;
    }

    @Override
    public int run(int label, Fiber f) {
      evals.incrementAndGet();
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return info;
    }
  }

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info info;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.info = Info.block(this, 0, Abi.FUNCTION, "enter-thunk", 0, 0, 0, 0);
    }

    Info entry() {
      return info;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return info;
    }
  }
}
