// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Staged witness, dud, order, fizzle-skip, and refusal checks for the
 * {@code par#} / {@code spark#} / {@code getSpark#} / {@code numSparks#}
 * seam ({@link SparkPrimopOps}). Standalone plain {@code main}: staged
 * only, coordinator-owned wiring decides family admission.
 */
public final class SparkPrimopCheck {
  private static int checks;

  private SparkPrimopCheck() {}

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private static void refuses(String name, Runnable action, Class<? extends Throwable> type) {
    try {
      action.run();
      throw new AssertionError(name + " admitted");
    } catch (Throwable failure) {
      if (!type.isInstance(failure)) {
        throw new AssertionError(name, failure);
      }
      checks++;
    }
  }

  /** Never-entered body for sparked thunks (mirrors the WeakCheck stub). */
  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during spark-primop check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Thunk liveThunk(String name) {
    return new Thunk(Info.thunk(new FailCode(), 0, name));
  }

  private static void parPushesLive() {
    List<String> trace = new ArrayList<>();
    SparkPool pool = new SparkPool(2, trace);
    Thunk thunk = liveThunk("par-live");
    check("par-returns-one", SparkPrimopOps.par(pool, 0, thunk) == 1L);
    check("par-pushes-local", SparkPrimopOps.numSparks(pool, 0) == 1L);
    check("par-leaves-other-cap", SparkPrimopOps.numSparks(pool, 1) == 0L);
    check("par-created-count", pool.created == 1);
    check("par-trace-create", trace.contains("spark-create"));
  }

  private static void parDuds() {
    List<String> trace = new ArrayList<>();
    SparkPool pool = new SparkPool(2, trace);
    check("par-value-dud-returns-one", SparkPrimopOps.par(pool, 0, "value") == 1L);
    check("par-value-dud-no-push", SparkPrimopOps.numSparks(pool, 0) == 0L);
    Thunk done = liveThunk("par-done");
    done.publish("result");
    check("par-evaluated-dud-returns-one", SparkPrimopOps.par(pool, 0, done) == 1L);
    check("par-evaluated-dud-no-push", SparkPrimopOps.numSparks(pool, 0) == 0L);
    check("par-duds-unrecorded", pool.created == 0 && trace.isEmpty());
  }

  private static void parCapValidation() {
    SparkPool pool = new SparkPool(2, new ArrayList<>());
    check("par-dud-skips-pool", SparkPrimopOps.par(pool, 9, "value") == 1L);
    refuses("par-live-bad-cap", () -> SparkPrimopOps.par(pool, 9, liveThunk("par-bad")),
        IndexOutOfBoundsException.class);
    refuses("par-live-negative-cap", () -> SparkPrimopOps.par(pool, -1, liveThunk("par-neg")),
        IndexOutOfBoundsException.class);
  }

  private static void sparkIdentity() {
    SparkPool pool = new SparkPool(2, new ArrayList<>());
    Thunk thunk = liveThunk("spark-arg");
    check("spark-returns-arg", SparkPrimopOps.spark(pool, 1, thunk) == thunk);
    check("spark-pushes", SparkPrimopOps.numSparks(pool, 1) == 1L);
    Object value = "plain";
    check("spark-dud-returns-arg", SparkPrimopOps.spark(pool, 0, value) == value);
    check("spark-dud-no-push", SparkPrimopOps.numSparks(pool, 0) == 0L);
    refuses("spark-live-bad-cap", () -> SparkPrimopOps.spark(pool, 7, liveThunk("spark-bad")),
        IndexOutOfBoundsException.class);
  }

  private static void numSparksCounts() {
    SparkPool pool = new SparkPool(2, new ArrayList<>());
    SparkPrimopOps.par(pool, 0, liveThunk("n0"));
    SparkPrimopOps.par(pool, 0, liveThunk("n1"));
    SparkPrimopOps.par(pool, 1, liveThunk("n2"));
    check("num-sparks-local", SparkPrimopOps.numSparks(pool, 0) == 2L);
    check("num-sparks-other", SparkPrimopOps.numSparks(pool, 1) == 1L);
    refuses("num-sparks-bad-cap", () -> SparkPrimopOps.numSparks(pool, 2),
        IndexOutOfBoundsException.class);
  }

  private static void getSparkHitFifo() {
    List<String> trace = new ArrayList<>();
    SparkPool pool = new SparkPool(2, trace);
    Thunk first = liveThunk("fifo-a");
    Thunk second = liveThunk("fifo-b");
    SparkPrimopOps.par(pool, 0, first);
    SparkPrimopOps.par(pool, 0, second);
    SparkPool.Spark one = SparkPrimopOps.getSpark(pool, 0);
    check("getspark-hit-oldest-first", one != null && one.thunk == first);
    check("getspark-hit-converted", one.status == SparkPool.Status.CONVERTED);
    SparkPool.Spark two = SparkPrimopOps.getSpark(pool, 0);
    check("getspark-second", two != null && two.thunk == second);
    check("getspark-at-most-once", SparkPrimopOps.getSpark(pool, 0) == null);
    check("getspark-converted-count", pool.converted == 2);
    check("getspark-trace-convert", trace.contains("spark-convert"));
  }

  private static void getSparkStealOrder() {
    SparkPool pool = new SparkPool(3, new ArrayList<>());
    Thunk onOne = liveThunk("victim-one");
    Thunk onTwo = liveThunk("victim-two");
    SparkPrimopOps.par(pool, 1, onOne);
    SparkPrimopOps.par(pool, 2, onTwo);
    SparkPool.Spark first = SparkPrimopOps.getSpark(pool, 0);
    check("getspark-victim-one-first", first != null && first.thunk == onOne);
    SparkPool.Spark second = SparkPrimopOps.getSpark(pool, 0);
    check("getspark-victim-two-next", second != null && second.thunk == onTwo);
    check("getspark-victims-drained", SparkPrimopOps.getSpark(pool, 0) == null);
    check("getspark-stolen-count", pool.stolen == 2);
  }

  private static void getSparkSkipsTurnFizzle() {
    List<String> trace = new ArrayList<>();
    SparkPool pool = new SparkPool(2, trace);
    Thunk stale = liveThunk("turn-stale");
    SparkPrimopOps.par(pool, 0, stale);
    stale.publish("evaluated-after-spark");
    Thunk live = liveThunk("turn-live");
    SparkPrimopOps.par(pool, 0, live);
    SparkPool.Spark hit = SparkPrimopOps.getSpark(pool, 0);
    check("getspark-skips-fizzled", hit != null && hit.thunk == live);
    check("getspark-fizzle-counted", stale.stateAcquire() == Thunk.INDIRECTION
        && pool.fizzled == 1);
    check("getspark-converted-net", pool.converted == 1);
    check("getspark-drained", SparkPrimopOps.getSpark(pool, 0) == null);
  }

  private static void getSparkEmptyAndCaps() {
    List<String> trace = new ArrayList<>();
    SparkPool pool = new SparkPool(2, trace);
    check("getspark-empty-null", SparkPrimopOps.getSpark(pool, 1) == null);
    check("getspark-empty-quiet", trace.isEmpty() && pool.converted == 0 && pool.fizzled == 0);
    refuses("getspark-bad-cap", () -> SparkPrimopOps.getSpark(pool, 2),
        IndexOutOfBoundsException.class);
    refuses("getspark-negative-cap", () -> SparkPrimopOps.getSpark(pool, -1),
        IndexOutOfBoundsException.class);
  }

  private static void fizzlePredicate() {
    check("fizzled-value", SparkPrimopOps.fizzled("value"));
    check("fizzled-null", SparkPrimopOps.fizzled(null));
    Thunk live = liveThunk("pred-live");
    check("fizzled-live-thunk", !SparkPrimopOps.fizzled(live));
    Thunk done = liveThunk("pred-done");
    done.publish("result");
    check("fizzled-indirection", SparkPrimopOps.fizzled(done));
    Thunk claimed = liveThunk("pred-claimed");
    check("fizzled-claim-setup", claimed.tryClaimForTest());
    check("fizzled-blackhole", SparkPrimopOps.fizzled(claimed));
    claimed.revertBlackhole();
    check("fizzled-reverted-live", !SparkPrimopOps.fizzled(claimed));
  }

  private static void nullRefusals() {
    SparkPool pool = new SparkPool(1, new ArrayList<>());
    Thunk thunk = liveThunk("null-refusal");
    refuses("par-null-pool", () -> SparkPrimopOps.par(null, 0, thunk),
        NullPointerException.class);
    refuses("par-null-payload", () -> SparkPrimopOps.par(pool, 0, null),
        NullPointerException.class);
    refuses("spark-null-pool", () -> SparkPrimopOps.spark(null, 0, thunk),
        NullPointerException.class);
    refuses("spark-null-payload", () -> SparkPrimopOps.spark(pool, 0, null),
        NullPointerException.class);
    refuses("getspark-null-pool", () -> SparkPrimopOps.getSpark(null, 0),
        NullPointerException.class);
    refuses("numsparks-null-pool", () -> SparkPrimopOps.numSparks(null, 0),
        NullPointerException.class);
  }

  public static void main(String[] args) {
    parPushesLive();
    parDuds();
    parCapValidation();
    sparkIdentity();
    numSparksCounts();
    getSparkHitFifo();
    getSparkStealOrder();
    getSparkSkipsTurnFizzle();
    getSparkEmptyAndCaps();
    fizzlePredicate();
    nullRefusals();
    System.out.println("spark-primop-checks " + checks);
  }
}
