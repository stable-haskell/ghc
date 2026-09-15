// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;

/**
 * Checks of what the live-extent scan reaches and what it costs (Goal 0005,
 * finding F7), run from a plain main. Each stale slot is planted by moving the
 * stack pointer back through reflection, as a defective pop would. Prints one
 * line per check and exits 1 if any fails. Driven by
 * tests/goal0005/test_live_extent_scan.py.
 */
public final class LiveExtentScan {
  private LiveExtentScan() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static final int DEPTH = 200_000;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** A Code whose only block returns DONE. */
  private static final class Done extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "done", 0, 0, 0, 0);
    }
  }

  private static Field field(String name) throws ReflectiveOperationException {
    Field f = Fiber.class.getDeclaredField(name);
    f.setAccessible(true);
    return f;
  }

  private static Fiber pushed(int n) {
    Fiber f = new Fiber(1, Math.max(n, 16), true);
    f.reserve(0, n);
    for (int k = 0; k < n; k++) {
      f.pushR("slot " + k);
    }
    return f;
  }

  public static void main(String[] args) throws ReflectiveOperationException {
    Info entry = new Done().info(0);
    Field rsp = field("rsp");
    Field rhw = field("rhw");
    Field rs = field("rs");

    Fiber one = pushed(1);
    rsp.setInt(one, 0);
    String v1 = one.liveExtentViolation(entry);
    check("a stale slot above the stack pointer is detected", v1 != null && v1.contains("slot 0 above 0"),
        String.valueOf(v1));

    Fiber later = pushed(2);
    String pass1 = later.liveExtentViolation(entry);
    later.popR();
    later.popR();
    String pass2 = later.liveExtentViolation(entry);
    later.reserve(0, 1);
    later.pushR("later");
    rsp.setInt(later, 0);
    String v2 = later.liveExtentViolation(entry);
    check("a stale slot pushed after a passing check is detected",
        pass1 == null && pass2 == null && v2 != null && v2.contains("slot 0 above 0"), pass1 + " / " + pass2 + " / " + v2);

    Fiber three = pushed(3);
    rsp.setInt(three, 1);
    String v3 = three.liveExtentViolation(entry);
    check("the first stale slot is named", v3 != null && v3.contains("slot 1 above 1"), String.valueOf(v3));

    Fiber deep = pushed(DEPTH);
    long scanned = 0;
    long full = 0;
    String violation = null;
    for (int d = 0; d < DEPTH; d++) {
      int sp = rsp.getInt(deep);
      scanned += Math.max(0, rhw.getInt(deep) - sp);
      full += ((Object[]) rs.get(deep)).length - sp;
      String v = deep.liveExtentViolation(entry);
      if (v != null && violation == null) {
        violation = v;
      }
      deep.popR();
    }
    check("a deep unwind passes every check", violation == null && deep.liveExtentViolation(entry) == null,
        String.valueOf(violation));
    // The bound is the high-water mark: a slot written above it without a push
    // (only reflection can) is not scanned, so the count above is what a check reads.
    ((Object[]) rs.get(deep))[DEPTH - 1] = "beyond";
    boolean bounded = deep.liveExtentViolation(entry) == null;
    check("a deep unwind scans at most two slots per push", scanned <= 2L * DEPTH && bounded,
        scanned + " slots for " + DEPTH + " pushes; scan stops at the mark: " + bounded);
    check("control: the scan to the array's length covers at least 1000 times as many slots",
        full >= 1000L * Math.max(1, scanned), full + " against " + scanned);

    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
