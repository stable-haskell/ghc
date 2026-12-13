// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Each scheduler snapshots its grace at creation. Property mutations must leave
 * future trips unchanged. Detached and embedded fibers retain their 300 KiB.
 */
public final class AllocLimitGraceSchedulerCheck {
  private AllocLimitGraceSchedulerCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void refuses(
      String name, Class<? extends RuntimeException> type, Runnable action) {
    try {
      action.run();
    } catch (RuntimeException e) {
      check(name, type.isInstance(e), "got " + e);
      return;
    }
    check(name, false, "accepted (no refusal)");
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during alloc-limit grace check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Info dummyInfo() {
    return Info.blockWithFormal(new NeverCode(), 0, Abi.FUNCTION, "alloc-grace-dummy",
        0, 0, 0, 0, 0);
  }

  private static void withGraceProperty(String value, Runnable body) {
    String prev = System.getProperty(JarMain.ALLOC_LIMIT_GRACE_PROPERTY);
    try {
      if (value == null) {
        System.clearProperty(JarMain.ALLOC_LIMIT_GRACE_PROPERTY);
      } else {
        System.setProperty(JarMain.ALLOC_LIMIT_GRACE_PROPERTY, value);
      }
      body.run();
    } finally {
      if (prev == null) {
        System.clearProperty(JarMain.ALLOC_LIMIT_GRACE_PROPERTY);
      } else {
        System.setProperty(JarMain.ALLOC_LIMIT_GRACE_PROPERTY, prev);
      }
    }
  }

  /** Arm a root fiber on {@code s}, trip it, and pin the reset value. */
  private static void tripOn(String name, Scheduler s, long expected) {
    Fiber f = s.newRoot(0, 1000, 64, false, dummyInfo(), false);
    f.allocLimitEnabled = true;
    f.allocCounter.set(-1L);
    f.refreshPollFlags();
    int rc = Dispatcher.pollAsync(f, "alloc-grace-check");
    check(name + ":raises", rc == Abi.RAISE, "rc=" + rc);
    check(name + ":reset", f.allocCounter.get() == expected,
        "counter=" + f.allocCounter.get());
  }

  private static void embeddedAndDetached() {
    withGraceProperty(null, () -> {
      Scheduler legacy = new Scheduler(1);
      check("embedded:legacy-grace", legacy.allocLimitGrace == 300L * 1024L,
          "grace=" + legacy.allocLimitGrace);
      tripOn("embedded", legacy, 300L * 1024L);
    });
    withGraceProperty("102400", () -> {
      // Even a set packaged property never moves an embedded scheduler.
      tripOn("embedded:property-ignored", new Scheduler(1), 300L * 1024L);
    });
    // Detached fiber (no owning scheduler): the B3 pin, 300 KiB.
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    f.allocLimitEnabled = true;
    f.allocCounter.set(-1L);
    f.refreshPollFlags();
    int rc = Dispatcher.pollAsync(f, "alloc-grace-detached");
    check("detached:raises", rc == Abi.RAISE, "rc=" + rc);
    check("detached:reset-300k", f.allocCounter.get() == 300L * 1024L,
        "counter=" + f.allocCounter.get());
  }

  private static void configured() {
    tripOn("configured:100k", new Scheduler(1, 100L * 1024L), 100L * 1024L);
    tripOn("configured:explicit-300k", new Scheduler(1, 300L * 1024L), 300L * 1024L);
    Scheduler s = new Scheduler(1, 100L * 1024L);
    withGraceProperty("999999488", () -> tripOn("configured:property-mutated", s, 100L * 1024L));
    withGraceProperty("garbage", () -> tripOn("configured:property-garbage", s, 100L * 1024L));
  }

  private static void resolver() {
    withGraceProperty(null, () -> check("resolver:unset-100k",
        JarMain.resolveAllocLimitGrace() == 100L * 1024L, "wrong default"));
    withGraceProperty("102401", () -> check("resolver:block-round-down",
        JarMain.resolveAllocLimitGrace() == 100L * 1024L, "not block-rounded"));
    withGraceProperty("4096", () -> check("resolver:one-block",
        JarMain.resolveAllocLimitGrace() == 4096L, "wrong minimum"));
    withGraceProperty(" 307200 ", () -> check("resolver:trimmed-digits",
        JarMain.resolveAllocLimitGrace() == 307200L, "wrong value"));
    for (String bad : List.of("", "   ", "+102400", "-102400", "102400x", "9".repeat(5500), "4095")) {
      refuses("resolver:invalid:" + bad.length(), IllegalStateException.class,
          () -> withGraceProperty(bad, JarMain::resolveAllocLimitGrace));
    }
  }

  private static void constructorNegatives() {
    refuses("ctor:zero-refused", IllegalArgumentException.class, () -> new Scheduler(1, 0L));
    refuses("ctor:negative-refused", IllegalArgumentException.class,
        () -> new Scheduler(1, -4096L));
  }

  public static void main(String[] args) {
    embeddedAndDetached();
    configured();
    resolver();
    constructorNegatives();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("alloc-limit-grace-scheduler-cases " + passed);
  }
}
