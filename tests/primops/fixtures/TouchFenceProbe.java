// SPDX-License-Identifier: Apache-2.0
import ghcjvm.rts.Thunk;
import java.lang.ref.WeakReference;

/**
 * TOUCH-TT-1 fence-observation probe (fixture for {@code test_touch_fence.py}).
 *
 * <p>Each mode prints one marker line and exits 0 on success, 1 on failure:
 *
 * <ul>
 *   <li>{@code control}: negative control. An object held only weakly must
 *       be observed cleared within the GC loop, proving the harness can
 *       observe death (guards against a vacuous survival pass).
 *   <li>{@code fence}: the fenced strong root must survive 20 explicit
 *       collections with the fence executed after every one.
 *   <li>{@code nulledge}: {@code touch(null)} is a silent no-op.
 *   <li>{@code carriers}: every carrier shape the compiler passes on the
 *       reference lane passes through the fence undisturbed.
 * </ul>
 */
public final class TouchFenceProbe {
  private TouchFenceProbe() {}

  private static void gcPressure() {
    byte[] pressure = new byte[1 << 20];
    if (pressure.length != (1 << 20)) {
      throw new AssertionError("pressure mis-sized");
    }
  }

  private static int control() {
    WeakReference<Object> witness = new WeakReference<>(new Object());
    for (int rounds = 0; rounds < 20; rounds++) {
      System.gc();
      gcPressure();
      if (witness.get() == null) {
        System.out.println("CONTROL-CLEARED:" + rounds);
        return 0;
      }
    }
    System.out.println("CONTROL-STUCK:20");
    return 1;
  }

  private static int fence() {
    Object pinned = new Object();
    WeakReference<Object> witness = new WeakReference<>(pinned);
    for (int i = 0; i < 20; i++) {
      System.gc();
      gcPressure();
      Thunk.touch(pinned);
      if (witness.get() != pinned) {
        System.out.println("FENCE-LOST:" + i);
        return 1;
      }
    }
    Thunk.touch(pinned);
    if (witness.get() != pinned) {
      System.out.println("FENCE-LOST:final");
      return 1;
    }
    System.out.println("FENCE-HELD:20");
    return 0;
  }

  private static int nulledge() {
    try {
      Thunk.touch(null);
    } catch (RuntimeException e) {
      System.out.println("NULL-THREW:" + e);
      return 1;
    }
    System.out.println("NULL-OK");
    return 0;
  }

  private static int carriers() {
    Object box = Integer.valueOf(1000);
    Object text = "touch";
    Object vec = new Object[4];
    Object blob = new byte[8];
    Thunk.touch(box);
    Thunk.touch(text);
    Thunk.touch(vec);
    Thunk.touch(blob);
    boolean ok = box.equals(Integer.valueOf(1000)) && text == "touch"
        && ((Object[]) vec).length == 4 && ((byte[]) blob).length == 8;
    System.out.println(ok ? "CARRIERS-OK" : "CARRIERS-DISTURBED");
    return ok ? 0 : 1;
  }

  public static void main(String[] args) {
    int rc;
    switch (args[0]) {
      case "control" -> rc = control();
      case "fence" -> rc = fence();
      case "nulledge" -> rc = nulledge();
      case "carriers" -> rc = carriers();
      default -> throw new IllegalArgumentException(args[0]);
    }
    if (rc != 0) {
      System.exit(rc);
    }
  }
}
