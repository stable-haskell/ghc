// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.lang.management.ThreadInfo;
import java.lang.management.ThreadMXBean;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Word atomics must share the borrowed Addr's allocation gate (Goal 0024,
 * adopted narrow-Addr contract; see {@link AtomicStorage}). A Pin alone cannot
 * exclude an Addr narrow CAS between its cover read and compare-and-exchange.
 *
 * <p>The exclusion checks hold the actual storage gate and observe the worker
 * blocked on that exact monitor. They do not infer exclusion from a delay.
 * The main thread never calls a Pin-taking operation while holding the gate:
 * the worker deliberately acquires Pin before waiting for the gate.
 */
public final class MixedAtomicStorageGateCheck {
  private static final long WAIT_MILLIS = 2_000;
  private static final ThreadMXBean THREADS = ManagementFactory.getThreadMXBean();
  private static final long INITIAL = 0x1122334455667788L;

  private MixedAtomicStorageGateCheck() {}

  @FunctionalInterface
  private interface WordOperation {
    long run(ByteArray array);
  }

  private record WordCase(
      String name, WordOperation operation, boolean hasWitness, long stored) {}

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
  }

  /** Join only after releasing the gate, preserving Pin -> gate lock order. */
  private static void join(Thread worker) throws InterruptedException {
    worker.join(WAIT_MILLIS);
    if (worker.isAlive()) {
      worker.interrupt();
      throw new AssertionError(worker.getName() + " exceeded bounded join");
    }
  }

  /** True only for a worker blocked on the gate currently owned by this thread. */
  private static boolean awaitGateOrCompletion(
      Thread worker, CountDownLatch completed, Object gate) {
    long deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(WAIT_MILLIS);
    while (System.nanoTime() < deadline) {
      ThreadInfo info = THREADS.getThreadInfo(worker.threadId());
      if (info != null
          && info.getThreadState() == Thread.State.BLOCKED
          && info.getLockOwnerId() == Thread.currentThread().threadId()
          && info.getLockInfo() != null
          && info.getLockInfo().getIdentityHashCode() == System.identityHashCode(gate)) {
        return true;
      }
      if (completed.getCount() == 0) {
        return false;
      }
      Thread.yield();
    }
    throw new AssertionError(worker.getName() + " neither reached the gate nor completed");
  }

  private static boolean gateExclusion(WordCase row) throws InterruptedException {
    ByteArray array = ByteArrayOps.newPinnedByteArray(8);
    array.atomicWriteWord(0, INITIAL);
    Addr contents = ByteArrayOps.mutableByteArrayContents(array);
    NativeSegment borrowedOwner = (NativeSegment) contents.owner;
    Object gate = borrowedOwner.atomicStorage().gate();
    CountDownLatch started = new CountDownLatch(1);
    CountDownLatch completed = new CountDownLatch(1);
    AtomicLong witness = new AtomicLong();
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread worker = new Thread(() -> {
      started.countDown();
      try {
        witness.set(row.operation().run(array));
      } catch (Throwable thrown) {
        failure.set(thrown);
      } finally {
        completed.countDown();
      }
    }, "mixed-gate-" + row.name());
    worker.setDaemon(true);
    boolean blocked;
    try {
      synchronized (gate) {
        worker.start();
        check(row.name() + " worker did not start",
            started.await(WAIT_MILLIS, TimeUnit.MILLISECONDS));
        blocked = awaitGateOrCompletion(worker, completed, gate);
        // No ByteArray/Pin access here: a gated worker already holds Pin.
      }
    } finally {
      join(worker);
    }
    if (failure.get() != null) {
      throw new AssertionError(row.name() + " worker failed", failure.get());
    }
    if (row.hasWitness()) {
      check(row.name() + " witness after gate release", witness.get() == INITIAL);
    }
    check(row.name() + " ByteArray store after gate release",
        array.atomicReadWord(0) == row.stored());
    check(row.name() + " borrowed Addr store after gate release",
        borrowedOwner.getLong(0) == row.stored());
    System.out.println("ok mixed atomic: " + row.name() + " witness/store; gate="
        + (blocked ? "BLOCKED" : "BYPASSED"));
    return blocked;
  }

  private static void allWordEntryPoints() throws InterruptedException {
    long andMask = 0x00FF00FF00FF00FFL;
    long orMask = 0xF000F000F000F000L;
    WordCase[] rows = {
      new WordCase("atomicReadWord", a -> a.atomicReadWord(0), true, INITIAL),
      new WordCase("atomicWriteWord", a -> {
        a.atomicWriteWord(0, ~INITIAL);
        return 0;
      }, false, ~INITIAL),
      new WordCase("fetchAddWord", a -> a.fetchAddWord(0, 9), true, INITIAL + 9),
      new WordCase("fetchSubWord", a -> a.fetchSubWord(0, 9), true, INITIAL - 9),
      new WordCase("fetchAndWord", a -> a.fetchAndWord(0, andMask), true, INITIAL & andMask),
      new WordCase("fetchOrWord", a -> a.fetchOrWord(0, orMask), true, INITIAL | orMask),
      new WordCase("fetchXorWord", a -> a.fetchXorWord(0, -1L), true, ~INITIAL),
    };
    List<String> bypassed = new ArrayList<>();
    for (WordCase row : rows) {
      if (!gateExclusion(row)) {
        bypassed.add(row.name());
      }
    }
    check("ByteArray operations bypassed borrowed Addr storage gate: " + bypassed,
        bypassed.isEmpty());
  }

  /**
   * Both workers modify one 32-bit cover: fetchAdd changes its low 24 bits,
   * while narrow CAS increments byte 3 modulo 256. Their independent lanes
   * give exact witnesses and a final value even across narrow-lane wrap.
   */
  private static void mixedFetchAddAndNarrowCas() throws InterruptedException {
    final int iterations = 1_000;
    ByteArray array = ByteArrayOps.newPinnedByteArray(8);
    Addr contents = ByteArrayOps.mutableByteArrayContents(array);
    NativeSegment borrowedOwner = (NativeSegment) contents.owner;
    Addr narrowLane = borrowedOwner.addr(3);
    CountDownLatch ready = new CountDownLatch(2);
    CountDownLatch start = new CountDownLatch(1);
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Runnable fetch = () -> {
      for (int i = 0; i < iterations; i++) {
        long witness = array.fetchAddWord(0, 1);
        check("mixed fetchAdd witness " + i,
            (witness & 0x00FFFFFFL) == i && (witness >>> 32) == 0);
      }
    };
    Runnable narrow = () -> {
      for (int i = 0; i < iterations; i++) {
        long witness = NarrowAddrCasOps.casWord8(narrowLane, i & 0xFF, (i + 1) & 0xFF);
        check("mixed narrow CAS witness " + i, witness == (i & 0xFF));
      }
    };
    Thread first = mixedWorker("mixed-fetchAdd", fetch, ready, start, failure);
    Thread second = mixedWorker("mixed-narrow-CAS", narrow, ready, start, failure);
    first.start();
    second.start();
    try {
      check("mixed workers did not become ready", ready.await(WAIT_MILLIS, TimeUnit.MILLISECONDS));
      start.countDown();
    } finally {
      start.countDown();
      try {
        join(first);
      } finally {
        join(second);
      }
    }
    if (failure.get() != null) {
      throw new AssertionError("mixed fetchAdd/narrow CAS worker failed", failure.get());
    }
    long expected = ((iterations & 0xFFL) << 24) | iterations;
    check("mixed final ByteArray value", array.atomicReadWord(0) == expected);
    check("mixed final borrowed Addr value", borrowedOwner.getLong(0) == expected);
    System.out.println("ok mixed atomic: fetchAdd/narrow CAS exact witnesses and final value ("
        + iterations + " operations each)");
  }

  private static Thread mixedWorker(
      String name, Runnable action, CountDownLatch ready, CountDownLatch start,
      AtomicReference<Throwable> failure) {
    Thread worker = new Thread(() -> {
      ready.countDown();
      try {
        check(name + " start timed out", start.await(WAIT_MILLIS, TimeUnit.MILLISECONDS));
        action.run();
      } catch (Throwable thrown) {
        failure.compareAndSet(null, thrown);
      }
    }, name);
    worker.setDaemon(true);
    return worker;
  }

  public static void main(String[] args) throws InterruptedException {
    allWordEntryPoints();
    mixedFetchAddAndNarrowCas();
    System.out.println("MixedAtomicStorageGateCheck: PASS");
  }
}
