// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/** Triad for PosixTimesOps.time/times/clocksPerSecond (pinned unix-2.8.8.0
 * System.Posix.Time / Process.Common). Regression: no real time/times leg
 * existed. Positive: time(NULL) and native-span agree, times fills 32B tms,
 * CLOCKS_PER_SEC=1000000 both profiles, errno preserved. Negative: bad
 * spans/profiles fail closed REFUSED before downcall (bytes+errno untouched).
 * Pins: time_t 8, tms 32 (4x clock_t w8), CLOCKS_PER_SEC 1000000. Not run here. */
public final class PosixTimesOps54Check {
  private PosixTimesOps54Check() {}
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
    timeLegs();
    timesLegs();
    refusalLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-times-ops54-cases " + passed);
  }
  private static void layoutPins() {
    var d = PosixTimesOps.layoutFor("Darwin", "aarch64");
    var l = PosixTimesOps.layoutFor("Linux", "x86_64");
    check("layout.darwin-pins", d.timeSize == 8 && d.tmsSize == 32
        && d.clocksPerSec == 1000000L, d.name);
    check("layout.linux-pins", l.timeSize == 8 && l.tmsSize == 32
        && l.clocksPerSec == 1000000L, l.name);
    check("clocksPerSecond-pin", PosixTimesOps.clocksPerSecond()
        == PosixTimesOps.layout().clocksPerSec, "CLOCKS_PER_SEC");
    checkRefused("layout.refuse-windows",
        () -> PosixTimesOps.layoutFor("Windows 11", "amd64"), "no pinned");
    checkRefused("layout.refuse-arch",
        () -> PosixTimesOps.layoutFor("Linux", "riscv64"), "no pinned");
    checkRefused("layout.refuse-null-os",
        () -> PosixTimesOps.layoutFor(null, "aarch64"), "no pinned");
  }
  private static void visibility() {
    boolean facade = true;
    for (String name : new String[] {"time", "times", "clocksPerSecond"}) {
      boolean found = false;
      for (var m : PosixTimesOps.class.getMethods()) {
        if (m.getName().equals(name) && m.getDeclaringClass() == PosixTimesOps.class) {
          found = true;
        }
      }
      facade &= found;
    }
    check("visibility.facade-public", facade, "time/times/clocksPerSecond must be public");
    check("visibility.selectors-confined",
        !isPublic("layout") && !isPublic("layoutFor"), "selectors must stay package-private");
    DeviceErrno.set(4242);
    check("clocksPerSecond.errno-preserved",
        PosixTimesOps.clocksPerSecond() == 1000000L && DeviceErrno.get() == 4242,
        "errno=" + DeviceErrno.get());
  }
  private static boolean isPublic(String name) {
    try { PosixTimesOps.class.getMethod(name); return true; }
    catch (NoSuchMethodException e) { return false; }
  }
  private static void timeLegs() {
    DeviceErrno.set(4242);
    long nullSec = PosixTimesOps.time(Addr.nullAddr());
    check("regression.time-nulladdr-positive", nullSec > 0
        && PosixTimesOps.time(null) > 0, "sec=" + nullSec);
    check("time.errno-preserved-on-success", DeviceErrno.get() == 4242,
        "errno=" + DeviceErrno.get());
    try (NativeSegment seg = new NativeSegment(16)) {
      for (int i = 0; i < 8; i++) { seg.setByte(i, (byte) 0x5a); }
      long rc = PosixTimesOps.time(seg.addr(8));
      check("time.native-span-written-no-overrun", rc > 0 && rc == seg.getLong(8)
          && seg.getByte(0) == (byte) 0x5a, "rc=" + rc + " stored=" + seg.getLong(8));
    }
  }
  private static void timesLegs() {
    try (NativeSegment seg = new NativeSegment(32)) {
      DeviceErrno.set(4242);
      long rc = PosixTimesOps.times(seg.addr(0));
      boolean fields = true;
      for (int i = 0; i < 4; i++) { fields &= seg.getLong(i * 8L) >= 0; }
      check("regression.times-fills-tms", rc >= 0 && fields,
          "rc=" + rc + " utime=" + seg.getLong(0));
      check("times.errno-preserved-on-success", DeviceErrno.get() == 4242,
          "errno=" + DeviceErrno.get());
    }
    try (NativeSegment seg = new NativeSegment(16 + 32)) {
      for (int i = 0; i < 16; i++) { seg.setByte(i, (byte) 0x5a); }
      long rc = PosixTimesOps.times(seg.addr(16));
      boolean head = true;
      for (int i = 0; i < 16; i++) { head &= seg.getByte(i) == (byte) 0x5a; }
      check("times.nonzero-base-no-overrun", rc >= 0 && head && seg.getLong(16) >= 0,
          "rc=" + rc + " headIntact=" + head);
    }
  }
  private static void refusalLegs() {
    try (NativeSegment seg = new NativeSegment(32)) {
      seg.setByte(0, (byte) 0x33);
      DeviceErrno.set(7);
      checkRefused("negative.times-nulladdr", () -> PosixTimesOps.times(Addr.nullAddr()), "native Addr");
      check("negative.refusal-errno-untouched", DeviceErrno.get() == 7
          && seg.getByte(0) == (byte) 0x33, "errno=" + DeviceErrno.get());
      checkRefused("negative.times-null", () -> PosixTimesOps.times(null), "null Addr");
      checkRefused("negative.time-pure-nonzero", () -> PosixTimesOps.time(Addr.pure(8L)), "native Addr");
    }
    try (NativeSegment tiny = new NativeSegment(7)) {
      checkRefused("negative.time-short-span", () -> PosixTimesOps.time(tiny.addr(0)), "time span");
    }
    try (NativeSegment tiny = new NativeSegment(31)) {
      checkRefused("negative.times-short-span", () -> PosixTimesOps.times(tiny.addr(0)), "tms span");
    }
    NativeSegment ro32 = NativeSegment.readOnlyBytes(new byte[32]);
    checkRefused("negative.times-read-only",
        () -> PosixTimesOps.times(Addr.nativeAddr(ro32, 0)), "read-only");
    NativeSegment ro8 = NativeSegment.readOnlyBytes(new byte[8]);
    checkRefused("negative.time-read-only",
        () -> PosixTimesOps.time(Addr.nativeAddr(ro8, 0)), "read-only");
    NativeSegment doomed = new NativeSegment(32);
    Addr dead = doomed.addr(0);
    doomed.close();
    checkRefused("negative.closed-owner", () -> PosixTimesOps.times(dead), "closed");
  }
}
