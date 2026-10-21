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
      workers.add(startWorker("spark-consumer-" + cap, ready, start, done, failure, () -> {
        long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(7);
        while (System.nanoTime() < deadline) {
          SparkPool.Spark spark = SparkPrimopOps.getSpark(pool, consumerCap);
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
      }));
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
        check("volatile status visible", spark.status != null);
      }
      Thread.yield();
    }
    for (Thread worker : workers) {
      try {
        worker.join(1000);
      } catch (InterruptedException interrupted) {
        Thread.currentThread().interrupt();
        throw new AssertionError("spark worker join interrupted", interrupted);
      }
      check("worker terminated", !worker.isAlive());
    }
    if (failure.get() != null) {
      throw new AssertionError("spark worker failed", failure.get());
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
    lateFizzleReclassification();
    directFizzleBoundary();
    System.out.println("spark-accounting-checks " + checks);
  }
}
