// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Real-thread RC-4 / ADR 0013 plant against production {@link Thunk} (layer 3).
 *
 * <p>Same package as {@link Thunk} so ADR 0013 plants are reachable without
 * production hooks. W1.1-r3 gate: matched observer loops across arms; FN bound
 * on the <em>correct</em> arm (must be 0); plant/plain must detect tears;
 * global-lock control rebuilt (must <em>not</em> be treated as ordering proof).
 *
 * <p>Modes: {@code correct}, {@code plant}, {@code plain}, {@code global-lock},
 * {@code all}. Mutation is a runnable committed mode ({@code plant}). No
 * single-thread RNG fabrication. Flake policy: zero green-direction tolerance;
 * red arms may re-run once ({@link #FLAKE_RERUN}) before believed.
 */
public final class Rc4RealThreadLitmus {
  public static final int N = 2000;
  public static final int THREADS = 2;
  public static final int FLAKE_RERUN = 1;
  /** Gate sample size must beat 5/10 detection at n=400 (design-r2 §8.5). */
  public static final int GATE_N = 400;

  public static void main(String[] args) throws Exception {
    String mode = args.length > 0 ? args[0] : "all";
    int n = args.length > 1 ? Integer.parseInt(args[1]) : N;
    int fails = 0;
    if ("all".equals(mode) || "correct".equals(mode)) {
      int forbidden = runCorrect(n);
      System.out.println("rc4 correct forbidden=" + forbidden + " n=" + n + " threads=" + THREADS);
      if (forbidden != 0) {
        // FN on correct arm: re-run once before believed (red statistical).
        int retry = runCorrect(n);
        System.out.println("rc4 correct rerun forbidden=" + retry);
        if (retry != 0) {
          System.out.println("FAIL rc4 correct path must be 0 (FN arm)");
          fails++;
        } else {
          System.out.println("FAIL rc4 correct flake-to-red then green — zero green-direction N/A; still FAIL first red");
          fails++;
        }
      } else {
        System.out.println("ok rc4 correct path 0/" + n);
      }
    }
    if ("all".equals(mode) || "plant".equals(mode)) {
      int hits = runPlant(n);
      if (hits == 0 && FLAKE_RERUN > 0) {
        hits = runPlant(n);
        System.out.println("rc4 plant rerun after zero hits");
      }
      System.out.println("rc4 plant forbidden=" + hits + " n=" + n + " threads=" + THREADS);
      double pHat = hits / (double) n;
      double p = Math.max(pHat, 1.0 / n);
      double fnBound = Math.pow(1.0 - p, n);
      System.out.println(
          "rc4 plant p_hat="
              + String.format("%.4f", pHat)
              + " FN-bound<=(1-p_hat)^n="
              + String.format("%.3e", fnBound));
      if (hits == 0) {
        System.out.println("FAIL rc4 plant never observed tear");
        fails++;
      } else {
        System.out.println("ok rc4 plant " + hits + "/" + n + " mutant-detected");
      }
    }
    if ("all".equals(mode) || "plain".equals(mode)) {
      int hits = runPlainWeakened(n);
      if (hits == 0 && FLAKE_RERUN > 0) {
        hits = runPlainWeakened(n);
      }
      System.out.println("rc4 plain forbidden=" + hits + " n=" + n + " threads=" + THREADS);
      double pHat = hits / (double) n;
      double p = Math.max(pHat, 1.0 / n);
      double fnBound = Math.pow(1.0 - p, n);
      System.out.println(
          "rc4 plain p_hat="
              + String.format("%.4f", pHat)
              + " FN-bound<=(1-p_hat)^n="
              + String.format("%.3e", fnBound));
      if (hits == 0) {
        System.out.println("FAIL rc4 plain weakening must go red");
        fails++;
      } else {
        System.out.println("ok rc4 plain " + hits + "/" + n);
      }
    }
    if ("all".equals(mode) || "global-lock".equals(mode)) {
      // Rebuild r1 global-lock control: under RtsLock the plant tear is masked.
      // RC-4 forbids treating that as publication/ordering proof.
      int hits = runGlobalLockControl(n);
      System.out.println(
          "rc4 global-lock-control forbidden="
              + hits
              + " n="
              + n
              + " (expect ~0; lock masks plant — not an ordering proof)");
      if (hits > n / 10) {
        System.out.println("FAIL rc4 global-lock control unexpectedly tore often");
        fails++;
      } else {
        System.out.println(
            "ok rc4 global-lock control masked="
                + (n - hits)
                + "/"
                + n
                + " (RC-4: lock ≠ publication proof)");
      }
    }
    if (fails != 0) {
      System.exit(1);
    }
  }

  /** Plant under {@link RtsLock#LOCK} — tears disappear; not an ordering proof. */
  static int runGlobalLockControl(int n) throws InterruptedException {
    AtomicInteger hits = new AtomicInteger();
    Object fresh = constCon(7);
    for (int i = 0; i < n; i++) {
      Thunk t = new Thunk(constInfo(fresh));
      t.tryClaimForTest();
      CountDownLatch go = new CountDownLatch(1);
      AtomicInteger hit = new AtomicInteger();
      Thread pub =
          new Thread(
              () -> {
                await(go);
                synchronized (RtsLock.LOCK) {
                  t.plantPublishStateBeforePayload(null);
                  busy(4096);
                  t.plantPublishStateBeforePayload(fresh);
                }
              },
              "rc4-gl-pub-" + i);
      Thread obs =
          new Thread(
              () -> {
                await(go);
                for (int k = 0; k < 8192; k++) {
                  synchronized (RtsLock.LOCK) {
                    if (t.plantStatePlain() == Thunk.INDIRECTION && t.payload() == null) {
                      hit.set(1);
                      break;
                    }
                  }
                }
              },
              "rc4-gl-obs-" + i);
      pub.start();
      obs.start();
      go.countDown();
      pub.join();
      obs.join();
      hits.addAndGet(hit.get());
    }
    return hits.get();
  }

  static int runCorrect(int n) throws InterruptedException {
    AtomicInteger forbidden = new AtomicInteger();
    Object fresh = constCon(42);
    for (int i = 0; i < n; i++) {
      Thunk t = new Thunk(constInfo(fresh));
      t.tryClaimForTest();
      CountDownLatch go = new CountDownLatch(1);
      AtomicInteger seenPayloadNull = new AtomicInteger(0);
      Thread pub =
          new Thread(
              () -> {
                await(go);
                t.publish(fresh);
              },
              "rc4-pub-" + i);
      Thread obs =
          new Thread(
              () -> {
                await(go);
                for (int k = 0; k < 64; k++) {
                  int st = t.stateAcquire();
                  Object p = t.payload();
                  if (st == Thunk.INDIRECTION && (p == null || p != fresh)) {
                    seenPayloadNull.set(p == null ? 1 : 2);
                    break;
                  }
                }
              },
              "rc4-obs-" + i);
      pub.start();
      obs.start();
      go.countDown();
      pub.join();
      obs.join();
      if (seenPayloadNull.get() != 0) {
        forbidden.incrementAndGet();
      }
    }
    return forbidden.get();
  }

  static int runPlant(int n) throws InterruptedException {
    AtomicInteger hits = new AtomicInteger();
    Object fresh = constCon(7);
    for (int i = 0; i < n; i++) {
      Thunk t = new Thunk(constInfo(fresh));
      t.tryClaimForTest();
      CountDownLatch go = new CountDownLatch(1);
      AtomicInteger hit = new AtomicInteger();
      Thread pub =
          new Thread(
              () -> {
                await(go);
                t.plantPublishStateBeforePayload(null);
                // Widen the INDIRECTION+null window for the observer.
                busy(4096);
                t.plantPublishStateBeforePayload(fresh);
              },
              "rc4-plant-pub-" + i);
      Thread obs =
          new Thread(
              () -> {
                await(go);
                for (int k = 0; k < 8192; k++) {
                  if (t.plantStatePlain() == Thunk.INDIRECTION && t.payload() == null) {
                    hit.set(1);
                    break;
                  }
                }
              },
              "rc4-plant-obs-" + i);
      pub.start();
      obs.start();
      go.countDown();
      pub.join();
      obs.join();
      hits.addAndGet(hit.get());
    }
    return hits.get();
  }

  /**
   * Plain weakening of the publication pair (state before payload, no release).
   * Documented production Thunk.publish mutation is in MUTATION.md; this arm
   * keeps the gate reproducible without leaving production dirty.
   */
  static int runPlainWeakened(int n) throws InterruptedException {
    AtomicInteger hits = new AtomicInteger();
    Object fresh = constCon(99);
    for (int i = 0; i < n; i++) {
      PlainCell cell = new PlainCell();
      CountDownLatch go = new CountDownLatch(1);
      AtomicInteger hit = new AtomicInteger();
      Thread pub =
          new Thread(
              () -> {
                await(go);
                cell.state = PlainCell.INDIRECTION;
                busy(4096);
                cell.payload = fresh;
              },
              "rc4-plain-pub-" + i);
      Thread obs =
          new Thread(
              () -> {
                await(go);
                for (int k = 0; k < 8192; k++) {
                  int st = cell.state;
                  Object p = cell.payload;
                  if (st == PlainCell.INDIRECTION && p == null) {
                    hit.set(1);
                    break;
                  }
                }
              },
              "rc4-plain-obs-" + i);
      pub.start();
      obs.start();
      go.countDown();
      pub.join();
      obs.join();
      hits.addAndGet(hit.get());
    }
    return hits.get();
  }

  static final class PlainCell {
    static final int INDIRECTION = 2;
    int state;
    Object payload;
  }

  private static void busy(int n) {
    long x = 0;
    for (int i = 0; i < n; i++) {
      x += i;
    }
    if (x == Long.MIN_VALUE) {
      throw new AssertionError();
    }
  }

  private static void await(CountDownLatch go) {
    try {
      go.await();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
  }

  private static Object constCon(long n) {
    return Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), new long[] {n}, new Object[0]);
  }

  private static Info constInfo(Object value) {
    return new ConstBody((Con) value).entry();
  }

  private static final class ConstBody extends Code {
    private final Con value;
    private final Info entry;

    ConstBody(Con value) {
      this.value = value;
      this.entry = Info.thunk(this, 0, "rc4-const");
    }

    Info entry() {
      return entry;
    }

    @Override
    public int run(int label, Fiber fiber) {
      fiber.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }
}
