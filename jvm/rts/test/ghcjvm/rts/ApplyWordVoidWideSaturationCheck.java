// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

/**
 * A saturated PAP outside the scalar direct-call shapes must reach
 * the register path even while another thread holds RtsLock.LOCK.
 * Each leg uses a fresh function, below the specialization threshold.
 * Done has no direct entry, so only the register transfer can debit
 * fuel, and only in fast mode.
 */
public final class ApplyWordVoidWideSaturationCheck {
  private ApplyWordVoidWideSaturationCheck() {}

  private static int failures;

  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg);
    if (!ok) {
      failures++;
    }
  }

  private static void check(String leg, boolean ok, Object detail) {
    check(leg, ok);
    if (!ok) {
      System.out.println("  detail: " + detail);
    }
  }

  private static final class Done extends Code {
    final Info self;

    Done(String name, int w, int r, int arity) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, w, r, arity, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static boolean fastRuntime() {
    return Boolean.getBoolean("ghcjvm.allowUserFfi")
        || Boolean.getBoolean("ghcjvm.fastRuntime");
  }

  /** Fuel after one register-tail saturation in the launch mode in effect. */
  private static long fuelAfterRegisterTail(long fuel0) {
    return fastRuntime() ? fuel0 - 1 : fuel0;
  }

  private static boolean msgHas(Fiber f, String needle) {
    String m = f.faultMessage();
    return m != null && m.contains(needle);
  }

  private static Info papInfo(String name) {
    return Info.block(new Done(name, 0, 0, 0), 0, Abi.PAP, name, 0, 0, 0, 0);
  }

  private static byte[] reps(int words, int refs) {
    byte[] reps = new byte[words + refs];
    for (int i = 0; i < words; i++) {
      reps[i] = Abi.REP_INT;
    }
    for (int i = words; i < reps.length; i++) {
      reps[i] = Abi.REP_REF;
    }
    return reps;
  }

  private static Object[] refs9() {
    return new Object[] {"r0", "r1", "r2", "r3", "r4", "r5", "r6", "r7", "r8"};
  }

  /** Captured 4W+9R pap against a 5W+9R two-formal function (arityLeft 2). */
  private static Pap wideWordPap(Done fun) {
    return Pap.ofN(papInfo(fun.self.name + "-pap"), fun.self,
        new long[] {10L, 20L, 30L, 40L}, refs9(), reps(4, 9), 2);
  }

  public static void main(String[] args) throws Throwable {
    System.out.println("mode fastRuntime=" + fastRuntime());
    lockRegressionLeg();
    wideLegs();
    negativeLegs();
    if (failures != 0) {
      System.out.println("apply-wordvoid-wide FAIL " + failures);
      System.exit(1);
    }
    System.out.println("apply-wordvoid-wide PASS");
  }

  private static void lockRegressionLeg() throws InterruptedException {
    Done fun = new Done("wide-reg", 5, 9, 2);
    Pap pap = wideWordPap(fun);
    Fiber f = fiber();
    int[] status = {Integer.MIN_VALUE};
    Throwable[] error = {null};
    // Signal before applying, without taking the lock held by the parent.
    CountDownLatch attempting = new CountDownLatch(1);
    Thread worker = new Thread(() -> {
      attempting.countDown();
      try {
        status[0] = Apply.applyWordVoid(f, pap, 50L);
      } catch (Throwable t) {
        error[0] = t;
      }
    });
    boolean finishedWhileHeld;
    // Sample termination before releasing the monitor. A worker
    // waiting in hasPendingAsync cannot finish while we own it.
    synchronized (RtsLock.LOCK) {
      worker.start();
      boolean attempted = attempting.await(10L, TimeUnit.SECONDS);
      if (attempted) {
        worker.join(10000L);
      }
      finishedWhileHeld = attempted && !worker.isAlive();
    }
    worker.join(10000L);
    check("reg-wide-wordvoid-no-lock-poll",
        finishedWhileHeld && error[0] == null && status[0] == Abi.CONTINUE
            && f.next == fun.self && f.w[4] == 50L && "r8".equals(f.r[8]),
        "finished=" + finishedWhileHeld + " status=" + status[0] + " error=" + error[0]);
  }

  private static void wideLegs() {
    Done fun = new Done("wide-word", 5, 9, 2);
    Fiber f1 = fiber();
    long fuel1 = f1.fuel;
    int s1 = Apply.applyWordVoid(f1, wideWordPap(fun), 50L);
    check("pos-wide-wordvoid-saturates", s1 == Abi.CONTINUE && f1.next == fun.self
        && f1.w[0] == 10L && f1.w[1] == 20L && f1.w[2] == 30L && f1.w[3] == 40L
        && f1.w[4] == 50L && "r0".equals(f1.r[0]) && "r8".equals(f1.r[8])
        && f1.fuel == fuelAfterRegisterTail(fuel1),
        "status=" + s1 + " fuel=" + f1.fuel + " fuel0=" + fuel1
            + " fast=" + fastRuntime() + " fault=" + f1.faultMessage());

    Done funR = new Done("wide-ref", 4, 9, 2);
    Pap papR = Pap.ofN(papInfo("wide-ref-pap"), funR.self,
        new long[] {10L, 20L, 30L, 40L},
        new Object[] {"r0", "r1", "r2", "r3", "r4", "r5", "r6", "r7"},
        reps(4, 8), 2);
    Fiber f2 = fiber();
    int s2 = Apply.applyRefVoid(f2, papR, "r8");
    check("pos-wide-refvoid-saturates", s2 == Abi.CONTINUE && f2.next == funR.self
        && f2.w[3] == 40L && "r0".equals(f2.r[0]) && "r8".equals(f2.r[8]),
        "status=" + s2 + " fault=" + f2.faultMessage());

    Done funN = new Done("narrow-word", 2, 1, 2);
    Pap papN = Pap.ofW1R1(papInfo("narrow-word-pap"), funN.self, 7L, "cap",
        new byte[] {Abi.REP_INT, Abi.REP_REF}, 2);
    Fiber f3 = fiber();
    long fuel3 = f3.fuel;
    int s3 = Apply.applyWordVoid(f3, papN, 42L);
    check("pos-narrow-wordvoid-saturates", s3 == Abi.CONTINUE && f3.next == funN.self
        && f3.w[0] == 7L && f3.w[1] == 42L && "cap".equals(f3.r[0])
        && f3.fuel == fuelAfterRegisterTail(fuel3),
        "status=" + s3 + " fuel=" + f3.fuel + " fuel0=" + fuel3
            + " fast=" + fastRuntime() + " fault=" + f3.faultMessage());
  }

  private static void negativeLegs() {
    Done funBad = new Done("wide-badlanes", 5, 8, 2);
    Fiber f1 = fiber();
    int s1 = Apply.applyWordVoid(f1, wideWordPap(funBad), 50L);
    check("neg-wide-lane-mismatch-faults", s1 == Abi.FAULT && f1.stackDepthRefs() == 0
        && msgHas(f1, "malformed PAP"), "status=" + s1 + " fault=" + f1.faultMessage());

    Done funN = new Done("narrow-checking", 2, 1, 2);
    Pap papN = Pap.ofW1R1(papInfo("narrow-checking-pap"), funN.self, 7L, "cap",
        new byte[] {Abi.REP_INT, Abi.REP_REF}, 2);
    Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
    f2.w[2] = 99L;
    f2.w[3] = 98L;
    f2.r[1] = "stale";
    int s2 = Apply.applyWordVoid(f2, papN, 42L);
    check("neg-checking-narrow-clears-lanes", s2 == Abi.CONTINUE && f2.next == funN.self
        && f2.w[0] == 7L && f2.w[1] == 42L && f2.w[2] == 0L && f2.w[3] == 0L
        && "cap".equals(f2.r[0]) && f2.r[1] == null,
        "status=" + s2 + " fault=" + f2.faultMessage());

    Done funA = new Done("narrow-async", 2, 1, 2);
    Pap papA = Pap.ofW1R1(papInfo("narrow-async-pap"), funA.self, 7L, "cap",
        new byte[] {Abi.REP_INT, Abi.REP_REF}, 2);
    Fiber f3 = fiber();
    f3.deliveringAsync = true;
    int s3 = Apply.applyWordVoid(f3, papA, 42L);
    check("neg-delivering-async-register-enters", s3 == Abi.CONTINUE && f3.next == funA.self
        && f3.w[0] == 7L && f3.w[1] == 42L && "cap".equals(f3.r[0]),
        "status=" + s3 + " fault=" + f3.faultMessage());
  }
}
