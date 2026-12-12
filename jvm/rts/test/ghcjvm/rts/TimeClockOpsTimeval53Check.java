// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/** Triad for TimeClockOps.gettimeofday (pinned time-1.15 CTimeval).
 * Regression: no real gettimeofday leg existed (only clock_gettime/getres).
 * Positive: REALTIME fills 16B timeval, errno preserved, null/nullAddr tz,
 * non-decreasing, nonzero-base no-overrun. Negative: non-null tz/bad spans
 * fail closed REFUSED before downcall (bytes+errno untouched); downcall
 * failures surface REFUSED, never bare FFM IllegalStateException.
 * Pins: timeval 16, sec@0 w8, usec@8 (Darwin w4, Linux w8). Not run here. */
public final class TimeClockOpsTimeval53Check {
  private TimeClockOpsTimeval53Check() {}
  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) { passed++; } else { FAILURES.add(name); }
  }
  private interface Throwing { void run(); }
  private static void checkRefused(String name, Throwing body, String discriminant) {
    String msg = null;
    try { body.run(); } catch (IllegalStateException | IndexOutOfBoundsException e) {
      msg = String.valueOf(e.getMessage());
    }
    check(name, msg != null && msg.startsWith("REFUSED") && msg.contains(discriminant),
        String.valueOf(msg));
  }
  public static void main(String[] args) {
    System.out.println("info os.name=" + System.getProperty("os.name")
        + " os.arch=" + System.getProperty("os.arch"));
    layoutPins();
    visibility();
    gettimeofdayLegs();
    refusalLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("time-clock-ops-timeval53-cases " + passed);
  }
  private static void layoutPins() {
    var d = TimeClockOps.layoutFor("Darwin", "aarch64");
    var l = TimeClockOps.layoutFor("Linux", "x86_64");
    check("layout.darwin-timeval-pins", d.timevalSize == 16 && d.tvSecOff == 0
        && d.tvSecWidth == 8 && d.tvUsecOff == 8 && d.tvUsecWidth == 4, d.name);
    check("layout.linux-timeval-pins", l.timevalSize == 16 && l.tvSecOff == 0
        && l.tvSecWidth == 8 && l.tvUsecOff == 8 && l.tvUsecWidth == 8, l.name);
  }
  private static void visibility() {
    boolean facade = false;
    for (var m : TimeClockOps.class.getMethods()) {
      if (m.getName().equals("gettimeofday")
          && m.getDeclaringClass() == TimeClockOps.class) { facade = true; }
    }
    check("visibility.gettimeofday-public", facade, "gettimeofday must be public");
    check("visibility.selectors-confined",
        !isPublic("layout") && !isPublic("layoutFor"), "selectors must stay package-private");
  }
  private static boolean isPublic(String name) {
    try { TimeClockOps.class.getMethod(name); return true; }
    catch (NoSuchMethodException e) { return false; }
  }
  private static boolean validTimeval(long sec, int usec) {
    return sec > 0 && usec >= 0 && usec < 1_000_000;
  }
  private static void gettimeofdayLegs() {
    try (NativeSegment seg = new NativeSegment(32)) {
      DeviceErrno.set(4242);
      int rc = TimeClockOps.gettimeofday(seg.addr(0), Addr.nullAddr());
      long sec = seg.getLong(0);
      int usec = seg.getInt(8);
      check("regression.gettimeofday-fills-timeval-nulladdr-tz",
          rc == 0 && validTimeval(sec, usec), "rc=" + rc + " sec=" + sec + " usec=" + usec);
      check("gettimeofday.errno-preserved-on-success", DeviceErrno.get() == 4242,
          "errno=" + DeviceErrno.get());
      int rc2 = TimeClockOps.gettimeofday(seg.addr(16), null);
      long sec2 = seg.getLong(16);
      int usec2 = seg.getInt(24);
      boolean mono = sec2 > sec || (sec2 == sec && usec2 >= usec);
      check("gettimeofday.java-null-tz-non-decreasing",
          rc2 == 0 && mono && validTimeval(sec2, usec2),
          "rc2=" + rc2 + " sec2=" + sec2 + " usec2=" + usec2);
      check("gettimeofday.first-span-untouched-by-second",
          seg.getLong(0) == sec && seg.getInt(8) == usec, "first span mutated");
    }
    try (NativeSegment seg = new NativeSegment(32)) {
      for (int i = 0; i < 16; i++) { seg.setByte(i, (byte) 0x5a); }
      int rc = TimeClockOps.gettimeofday(seg.addr(16), Addr.nullAddr());
      boolean head = true;
      for (int i = 0; i < 16; i++) { head &= seg.getByte(i) == (byte) 0x5a; }
      check("gettimeofday.nonzero-base-no-overrun", rc == 0 && head
          && validTimeval(seg.getLong(16), seg.getInt(24)),
          "rc=" + rc + " headIntact=" + head);
    }
    try (NativeSegment seg = new NativeSegment(16)) {
      int rc = TimeClockOps.clockGettime(0, seg.addr(0));
      check("positive.clockGettime-still-works-after-wrap-fix",
          rc == 0 && TimeClockOps.clockGetres(0, seg.addr(0)) == 0, "rc=" + rc);
    }
  }
  private static void refusalLegs() {
    try (NativeSegment seg = new NativeSegment(32)) {
      seg.setByte(0, (byte) 0x33);
      DeviceErrno.set(7);
      checkRefused("negative.native-tz-refused",
          () -> TimeClockOps.gettimeofday(seg.addr(0), seg.addr(16)), "timezone must be null");
      check("negative.native-tz-no-mutation-no-errno-publish",
          seg.getByte(0) == (byte) 0x33 && DeviceErrno.get() == 7,
          "byte0=" + seg.getByte(0) + " errno=" + DeviceErrno.get());
      checkRefused("negative.pure-nonzero-tz-refused",
          () -> TimeClockOps.gettimeofday(seg.addr(0), Addr.pure(8L)), "timezone must be null");
      checkRefused("negative.null-out", () -> TimeClockOps.gettimeofday(null, null), "null Addr");
      checkRefused("negative.pure-out",
          () -> TimeClockOps.gettimeofday(Addr.nullAddr(), null), "native Addr");
    }
    try (NativeSegment tiny = new NativeSegment(15)) {
      checkRefused("negative.short-timeval-span",
          () -> TimeClockOps.gettimeofday(tiny.addr(0), null), "timeval span");
    }
    NativeSegment ro = NativeSegment.readOnlyBytes(new byte[16]);
    checkRefused("negative.read-only-timeval",
        () -> TimeClockOps.gettimeofday(Addr.nativeAddr(ro, 0), null), "read-only");
    NativeSegment doomed = new NativeSegment(16);
    Addr dead = doomed.addr(0);
    doomed.close();
    checkRefused("negative.closed-owner-timeval",
        () -> TimeClockOps.gettimeofday(dead, null), "closed");
    checkRefused("negative.closed-owner-clock-refused-prefix",
        () -> TimeClockOps.clockGettime(0, dead), "closed");
  }
}
