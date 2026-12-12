// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.*;

/** Triad for TimeClockOps.clockGettime/clockGetres (pinned time-1.15 CTimespec).
 * Regression: no real clock_gettime/getres leg existed. Positive: REALTIME fills
 * 16B, res positive sub-second, errno preserved. Negative: bad spans/clock/os fail
 * closed. Pins: timespec 16, sec@0/nsec@8 w8, CLOCK_REALTIME=0 both LP64. Not run here. */
public final class TimeClockOps52Check {
  private TimeClockOps52Check() {}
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
  private interface Throwing {
    void run();
  }
  private static void checkRefused(String name, Throwing body, String discriminant) {
    String msg = null;
    try {
      body.run();
    } catch (IllegalStateException | IndexOutOfBoundsException e) {
      msg = String.valueOf(e.getMessage());
    }
    boolean ok = msg != null && msg.startsWith("REFUSED") && msg.contains(discriminant);
    check(name, ok, String.valueOf(msg));
  }
  public static void main(String[] args) {
    System.out.println("info os.name=" + System.getProperty("os.name")
        + " os.arch=" + System.getProperty("os.arch"));
    layoutPins();
    visibility();
    clockGettimeLegs();
    clockGetresLegs();
    refusalLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("time-clock-ops52-cases " + passed);
  }
  private static void layoutPins() {
    var d = TimeClockOps.layoutFor("Darwin", "aarch64");
    var l = TimeClockOps.layoutFor("Linux", "x86_64");
    check("layout.darwin-pins", d.timespecSize == 16 && d.tvSecOff == 0
        && d.tvSecWidth == 8 && d.tvNsecOff == 8 && d.tvNsecWidth == 8
        && d.clockRealtime == 0, d.name);
    check("layout.linux-pins", l.timespecSize == 16 && l.tvSecOff == 0
        && l.tvSecWidth == 8 && l.tvNsecOff == 8 && l.tvNsecWidth == 8
        && l.clockRealtime == 0, l.name);
    check("hs-clock-realtime-pin", TimeClockOps.hsClockRealtime() == TimeClockOps.layout().clockRealtime, "HS_CLOCK_REALTIME");
    checkRefused("layout.refuse-windows", () -> TimeClockOps.layoutFor("Windows 11", "amd64"), "no pinned");
    checkRefused("layout.refuse-arch", () -> TimeClockOps.layoutFor("Linux", "riscv64"), "no pinned");
    checkRefused("layout.refuse-null-os", () -> TimeClockOps.layoutFor(null, "aarch64"), "no pinned");
  }
  private static void visibility() {
    boolean facade = true;
    for (String name : new String[] {"clockGettime", "clockGetres", "hsClockRealtime"}) {
      boolean found = false;
      for (var m : TimeClockOps.class.getMethods()) {
        if (m.getName().equals(name) && m.getDeclaringClass() == TimeClockOps.class) {
          found = true;
        }
      }
      facade &= found;
    }
    check("visibility.facade-public", facade, "clockGettime/clockGetres/hsClockRealtime must be public");
    check("visibility.selectors-confined",
        !isPublic("layout") && !isPublic("layoutFor"), "selectors must stay package-private");
  }
  private static boolean isPublic(String name) {
    try { TimeClockOps.class.getMethod(name); return true; }
    catch (NoSuchMethodException e) { return false; }
  }
  private static boolean validTimespec(long sec, long nsec) {
    return sec >= 0 && nsec >= 0 && nsec < 1_000_000_000L;
  }
  private static void clockGettimeLegs() {
    try (NativeSegment seg = new NativeSegment(32)) {
      DeviceErrno.set(4242);
      int rc = TimeClockOps.clockGettime(TimeClockOps.hsClockRealtime(), seg.addr(0));
      long sec = seg.getLong(0);
      long nsec = seg.getLong(8);
      check("regression.clockGettime-realtime-fills-timespec",
          rc == 0 && validTimespec(sec, nsec) && sec > 0,
          "rc=" + rc + " sec=" + sec + " nsec=" + nsec);
      check("clockGettime.errno-preserved-on-success", DeviceErrno.get() == 4242,
          "errno=" + DeviceErrno.get());
      int rc2 = TimeClockOps.clockGettime(0, seg.addr(16));
      long sec2 = seg.getLong(16);
      long nsec2 = seg.getLong(24);
      boolean mono = sec2 > sec || (sec2 == sec && nsec2 >= nsec);
      check("clockGettime.non-decreasing", rc2 == 0 && mono && validTimespec(sec2, nsec2),
          "rc2=" + rc2 + " sec2=" + sec2 + " nsec2=" + nsec2);
    }
    try (NativeSegment seg = new NativeSegment(16 + 16)) {
      for (int i = 0; i < 16; i++) { seg.setByte(i, (byte) 0x5a); }
      int rc = TimeClockOps.clockGettime(0, seg.addr(16));
      boolean head = true;
      for (int i = 0; i < 16; i++) { head &= seg.getByte(i) == (byte) 0x5a; }
      check("clockGettime.nonzero-base-no-overrun", rc == 0 && head
          && validTimespec(seg.getLong(16), seg.getLong(24)),
          "rc=" + rc + " headIntact=" + head);
    }
  }
  private static void clockGetresLegs() {
    try (NativeSegment seg = new NativeSegment(16)) {
      DeviceErrno.set(4242);
      int rc = TimeClockOps.clockGetres(TimeClockOps.hsClockRealtime(), seg.addr(0));
      long sec = seg.getLong(0);
      long nsec = seg.getLong(8);
      check("regression.clockGetres-realtime-positive-subsecond",
          rc == 0 && sec >= 0 && nsec >= 0 && nsec < 1_000_000_000L && (sec + nsec) > 0,
          "rc=" + rc + " sec=" + sec + " nsec=" + nsec);
      check("clockGetres.errno-preserved-on-success", DeviceErrno.get() == 4242,
          "errno=" + DeviceErrno.get());
    }
  }
  private static void refusalLegs() {
    try (NativeSegment seg = new NativeSegment(16)) {
      seg.setByte(0, (byte) 0x33);
      DeviceErrno.set(7);
      int rc = TimeClockOps.clockGettime(Integer.MAX_VALUE, seg.addr(0));
      check("negative.bad-clock-id-einval", rc == -1
          && DeviceErrno.get() == DeviceErrno.EINVAL && seg.getByte(0) == (byte) 0x33,
          "rc=" + rc + " errno=" + DeviceErrno.get());
      checkRefused("negative.null-addr", () -> TimeClockOps.clockGettime(0, null), "null Addr");
      checkRefused("negative.pure-addr", () -> TimeClockOps.clockGettime(0, Addr.nullAddr()), "native Addr");
      checkRefused("negative.getres-null-addr", () -> TimeClockOps.clockGetres(0, null), "null Addr");
    }
    try (NativeSegment tiny = new NativeSegment(15)) {
      checkRefused("negative.short-span", () -> TimeClockOps.clockGettime(0, tiny.addr(0)), "timespec span");
    }
    NativeSegment ro = NativeSegment.readOnlyBytes(new byte[16]);
    checkRefused("negative.read-only", () -> TimeClockOps.clockGettime(0, Addr.nativeAddr(ro, 0)), "read-only");
    NativeSegment doomed = new NativeSegment(16);
    Addr dead = doomed.addr(0);
    doomed.close();
    checkRefused("negative.closed-owner", () -> TimeClockOps.clockGettime(0, dead), "closed");
  }
}
