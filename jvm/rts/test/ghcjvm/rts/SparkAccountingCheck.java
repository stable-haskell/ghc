// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/** Bounded concurrent publication and spark-accounting checks. */
public final class SparkAccountingCheck {
  private static final int CAPS = 2;
  private static final int EACH = 128;
  private static final int TOTAL = CAPS * EACH;
  private static int checks;

  private SparkAccountingCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during spark-accounting check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Thunk liveThunk(String name) {
    return new Thunk(Info.thunk(new FailCode(), 0, name));
  }

  private static void await(CountDownLatch latch, String name) {
    try {
      if (!latch.await(3, TimeUnit.SECONDS)) {
        throw new AssertionError(name + " timed out");
      }
    } catch (InterruptedException interrupted) {
      Thread.currentThread().interrupt();
      throw new AssertionError(name + " interrupted", interrupted);
    }
  }

  private static Thread startWorker(
      String name,
      CountDownLatch ready,
      CountDownLatch start,
      CountDownLatch done,
      AtomicReference<Throwable> failure,
      Runnable work) {
    Thread thread = new Thread(() -> {
      ready.countDown();
      try {
        await(start, name + " start");
        work.run();
      } catch (Throwable problem) {
        failure.compareAndSet(null, problem);
      } finally {
        done.countDown();
      }
    }, name);
    thread.setDaemon(true);
    thread.start();
    return thread;
  }

  private static boolean reapWorkers(
      List<Thread> workers, AtomicReference<Throwable> failure) {
    boolean interrupted = false;
    long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(8);
    for (Thread worker : workers) {
      while (worker.isAlive()) {
        long remaining = deadline - System.nanoTime();
        if (remaining <= 0) {
          break;
        }
        try {
          long millis = Math.max(1L, TimeUnit.NANOSECONDS.toMillis(remaining));
          worker.join(millis);
        } catch (InterruptedException problem) {
          interrupted = true;
          failure.compareAndSet(null, new AssertionError("worker cleanup interrupted", problem));
          break;
        }
      }
    }
    boolean allStopped = workers.stream().noneMatch(Thread::isAlive);
    if (!allStopped) {
      for (Thread worker : workers) {
        if (worker.isAlive()) {
          worker.interrupt();
        }
      }
      long cleanupDeadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(1);
      for (Thread worker : workers) {
        while (worker.isAlive()) {
          long remaining = cleanupDeadline - System.nanoTime();
          if (remaining <= 0) {
            break;
          }
          try {
            long millis = Math.max(1L, TimeUnit.NANOSECONDS.toMillis(remaining));
            worker.join(millis);
          } catch (InterruptedException problem) {
            interrupted = true;
            failure.compareAndSet(null, new AssertionError("worker cleanup interrupted", problem));
            break;
          }
        }
      }
      allStopped = workers.stream().noneMatch(Thread::isAlive);
    }
    if (interrupted) {
      Thread.currentThread().interrupt();
    }
    return allStopped;
  }

  private static void consumeUntilEmpty(
      SparkPool pool,
      int cap,
      CountDownLatch producersDone,
      Map<SparkPool.Spark, Boolean> consumed) {
    long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(7);
    while (System.nanoTime() < deadline) {
      if (Thread.currentThread().isInterrupted()) {
        return;
      }
      SparkPool.Spark spark = SparkPrimopOps.getSpark(pool, cap);
      if (spark != null) {
        synchronized (consumed) {
          if (consumed.put(spark, Boolean.TRUE) != null) {
            throw new AssertionError("spark consumed more than once");
          }
        }
      } else if (producersDone.getCount() == 0 && pendingTotal(pool) == 0) {
        return;
      } else {
        Thread.yield();
      }
    }
    throw new AssertionError("consumer did not drain sparks");
  }

  private static int count(List<String> trace, String event) {
    int found = 0;
    for (String item : trace) {
      if (event.equals(item)) {
        found++;
      }
    }
    return found;
  }

  private static void concurrentPublication() {
    List<String> trace = Collections.synchronizedList(new ArrayList<>());
    SparkPool pool = new SparkPool(CAPS, trace);
    CountDownLatch ready = new CountDownLatch(4);
    CountDownLatch start = new CountDownLatch(1);
    CountDownLatch producersDone = new CountDownLatch(CAPS);
    CountDownLatch done = new CountDownLatch(4);
    AtomicReference<Throwable> failure = new AtomicReference<>();
    List<SparkPool.Spark> published = new java.util.concurrent.CopyOnWriteArrayList<>();
    Map<SparkPool.Spark, Boolean> consumed = new IdentityHashMap<>();
    List<Thread> workers = new ArrayList<>();

    boolean terminated;
    try {
      for (int cap = 0; cap < CAPS; cap++) {
        final int producerCap = cap;
        workers.add(startWorker("spark-producer-" + cap, ready, start, done, failure, () -> {
          try {
            for (int i = 0; i < EACH; i++) {
              SparkPool.Spark spark = pool.create(
                  producerCap, liveThunk("spark-" + producerCap + "-" + i));
              published.add(spark);
            }
          } finally {
            producersDone.countDown();
          }
        }));
      }

      for (int cap = 0; cap < CAPS; cap++) {
        final int consumerCap = cap;
        workers.add(startWorker("spark-consumer-" + cap, ready, start, done, failure,
            () -> consumeUntilEmpty(pool, consumerCap, producersDone, consumed)));
      }

      await(ready, "spark workers ready");
      start.countDown();
      for (int observation = 0; observation < 128 && done.getCount() != 0; observation++) {
        List<Integer> pending = pool.pendingAll();
        check("pendingAll shape", pending.size() == CAPS);
        for (int cap = 0; cap < CAPS; cap++) {
          check("pending nonnegative", pending.get(cap) >= 0 && pool.pending(cap) >= 0);
        }
        check("volatile counters nonnegative",
            pool.created >= 0 && pool.converted >= 0 && pool.fizzled >= 0 && pool.stolen >= 0);
        for (SparkPool.Spark spark : published) {
          check("status readable during observation", spark.status != null);
        }
        Thread.yield();
      }
    } catch (Throwable problem) {
      failure.compareAndSet(null, problem);
    } finally {
      start.countDown();
      terminated = reapWorkers(workers, failure);
    }
    check("workers terminated", terminated);
    if (failure.get() != null) {
      throw new AssertionError("spark worker/observer failed", failure.get());
    }
    check("workers completed", done.getCount() == 0);

    List<Integer> pending = pool.pendingAll();
    int pendingCount = pending.stream().mapToInt(Integer::intValue).sum();
    check("all created identities consumed", consumed.size() == TOTAL);
    check("created count", pool.created == TOTAL && published.size() == TOTAL);
    check("all consumed sparks converted", pool.converted == TOTAL && pool.fizzled == 0);
    check("quiescent dispositions", pool.created == pendingCount + pool.converted + pool.fizzled);
    check("steals counted separately", pool.stolen >= 0 && pool.stolen <= pool.created);
    synchronized (consumed) {
      for (SparkPool.Spark spark : consumed.keySet()) {
        check("consumed status", spark.status == SparkPool.Status.CONVERTED);
      }
    }
    synchronized (trace) {
      check("concurrent create trace", count(trace, "spark-create") == TOTAL);
      check("concurrent convert trace", count(trace, "spark-convert") == TOTAL);
      check("concurrent steal trace", count(trace, "spark-steal") == pool.stolen);
      check("no concurrent fizzle trace", count(trace, "spark-fizzle") == 0);
    }
  }

  private static void concurrentMixedLiveAndFizzle() {
    List<String> trace = Collections.synchronizedList(new ArrayList<>());
    SparkPool pool = new SparkPool(CAPS, trace);
    List<SparkPool.Spark> late = new ArrayList<>();
    List<SparkPool.Spark> live = new ArrayList<>();
    for (int i = 0; i < EACH / 2; i++) {
      Thunk expired = liveThunk("mixed-expired-" + i);
      late.add(pool.create(0, expired));
      expired.publish("evaluated before consumers start");
      live.add(pool.create(1, liveThunk("mixed-live-" + i)));
    }

    CountDownLatch ready = new CountDownLatch(CAPS);
    CountDownLatch start = new CountDownLatch(1);
    CountDownLatch producersDone = new CountDownLatch(0);
    CountDownLatch done = new CountDownLatch(CAPS);
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Map<SparkPool.Spark, Boolean> consumed = new IdentityHashMap<>();
    List<Thread> workers = new ArrayList<>();
    boolean terminated;
    try {
      for (int cap = 0; cap < CAPS; cap++) {
        final int consumerCap = cap;
        workers.add(startWorker("spark-mixed-consumer-" + cap, ready, start, done, failure,
            () -> consumeUntilEmpty(pool, consumerCap, producersDone, consumed)));
      }
      await(ready, "mixed spark workers ready");
      start.countDown();
      for (int observation = 0; observation < 128 && done.getCount() != 0; observation++) {
        List<Integer> pending = pool.pendingAll();
        check("mixed pendingAll shape", pending.size() == CAPS);
        check("mixed fizzle counter visible", pool.fizzled >= 0);
        Thread.yield();
      }
    } catch (Throwable problem) {
      failure.compareAndSet(null, problem);
    } finally {
      start.countDown();
      terminated = reapWorkers(workers, failure);
    }
    check("mixed workers terminated", terminated);
    if (failure.get() != null) {
      throw new AssertionError("mixed spark worker/observer failed", failure.get());
    }
    check("mixed workers completed", done.getCount() == 0);
    check("mixed live identities consumed", consumed.size() == live.size());
    for (SparkPool.Spark spark : live) {
      check("mixed live status", spark.status == SparkPool.Status.CONVERTED);
    }
    for (SparkPool.Spark spark : late) {
      check("mixed fizzled status", spark.status == SparkPool.Status.FIZZLED);
    }
    List<Integer> pending = pool.pendingAll();
    int pendingCount = pending.stream().mapToInt(Integer::intValue).sum();
    check("mixed exact disposition counts", pool.created == EACH
        && pool.converted == EACH / 2 && pool.fizzled == EACH / 2 && pendingCount == 0);
    check("mixed disposition accounting", pool.created == pendingCount + pool.converted + pool.fizzled);
    check("mixed steals remain event count", pool.stolen >= 0 && pool.stolen <= pool.created);
    synchronized (trace) {
      check("mixed create trace", count(trace, "spark-create") == EACH);
      check("mixed turn trace", count(trace, "spark-convert") == EACH);
      check("mixed fizzle remains trace silent", count(trace, "spark-fizzle") == 0);
      check("mixed steal trace", count(trace, "spark-steal") == pool.stolen);
    }
  }

  private static void stealThenFizzleAccounting() {
    List<String> trace = Collections.synchronizedList(new ArrayList<>());
    SparkPool pool = new SparkPool(CAPS, trace);
    Thunk expired = liveThunk("stolen-late-fizzle");
    SparkPool.Spark spark = pool.create(0, expired);
    expired.publish("evaluated before steal");
    check("steal-fizzle discarded", SparkPrimopOps.getSpark(pool, 1) == null);
    check("steal-fizzle status", spark.status == SparkPool.Status.FIZZLED);
    check("steal-fizzle separate event", pool.stolen == 1 && pool.fizzled == 1
        && pool.converted == 0 && pool.created == 1);
    synchronized (trace) {
      check("steal-fizzle trace residual", trace.equals(
          List.of("spark-create", "spark-steal", "spark-convert")));
    }
  }

  private static int pendingTotal(SparkPool pool) {
    return pool.pendingAll().stream().mapToInt(Integer::intValue).sum();
  }

  private static void lateFizzleReclassification() {
    List<String> trace = Collections.synchronizedList(new ArrayList<>());
    SparkPool pool = new SparkPool(1, trace);
    Thunk thunk = liveThunk("late-fizzle");
    SparkPool.Spark spark = pool.create(0, thunk);
    thunk.publish("evaluated after creation");
    check("late fizzle skipped", SparkPrimopOps.getSpark(pool, 0) == null);
    check("late fizzle status", spark.status == SparkPool.Status.FIZZLED);
    check("late fizzle counts", pool.created == 1 && pool.converted == 0 && pool.fizzled == 1);
    check("late fizzle accounting stable", SparkPrimopOps.getSpark(pool, 0) == null
        && pool.converted == 0 && pool.fizzled == 1);
    try {
      pool.reclassifyFizzled(spark);
      throw new AssertionError("late fizzle reclassified twice");
    } catch (IllegalStateException expected) {
      check("late fizzle reclassification once", pool.converted == 0 && pool.fizzled == 1);
    }
    synchronized (trace) {
      check("late fizzle trace preserved", trace.equals(List.of("spark-create", "spark-convert")));
    }
  }

  private static void directFizzleBoundary() {
    List<String> trace = Collections.synchronizedList(new ArrayList<>());
    SparkPool pool = new SparkPool(1, trace);
    SparkPool.Spark spark = pool.create(0, liveThunk("direct-fizzle"));
    SparkPool.Spark returned = pool.turn(0, 0, true);
    check("direct fizzle returns spark", returned == spark);
    check("direct fizzle status", spark.status == SparkPool.Status.FIZZLED);
    check("direct fizzle counts", pool.created == 1 && pool.converted == 0 && pool.fizzled == 1);
    synchronized (trace) {
      check("direct fizzle trace preserved",
          trace.equals(List.of("spark-create", "spark-fizzle")));
    }
  }

  public static void main(String[] args) {
    concurrentPublication();
    concurrentMixedLiveAndFizzle();
    lateFizzleReclassification();
    stealThenFizzleAccounting();
    directFizzleBoundary();
    System.out.println("spark-accounting-checks " + checks);
  }
}
