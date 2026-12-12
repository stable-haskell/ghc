// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Triad for {@link CpuTimeOps#clockTicks()}/{@link CpuTimeOps#getRUsage(int, Addr)}
 * (pinned RUsage.hsc). Regression: no real tick/rusage leg existed. Positive:
 * live sysconf ticks &gt; 0, RUSAGE_SELF fills 144 bytes in range, errno preserved.
 * Negative: bad who/profile/spans fail closed. Pins header-derived (Darwin:
 * tv_usec w4, _SC_CLK_TCK=3; Linux: w8, =2); no tick hardcoded. Not run here.
 */
public final class CpuTimeOps49Check {
  private CpuTimeOps49Check() {}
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
    clockTicksLegs();
    getRUsageLegs();
    refusalLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("cpu-time-ops49-cases " + passed);
  }
  private static void layoutPins() {
    var d = CpuTimeOps.layoutFor("Darwin", "aarch64");
    var l = CpuTimeOps.layoutFor("Linux", "x86_64");
    check("layout.darwin-pins", d.rusageSize == 144 && d.tvSecWidth == 8
        && d.tvUsecOff == 8 && d.tvUsecWidth == 4 && d.scClkTck == 3, d.name);
    check("layout.linux-pins", l.rusageSize == 144 && l.tvSecWidth == 8
        && l.tvUsecOff == 8 && l.tvUsecWidth == 8 && l.scClkTck == 2, l.name);
    check("layout.cross-width-differs", d.tvUsecWidth != l.tvUsecWidth,
        "tv_usec widths must differ (no reinterpretation)");
    checkRefused("layout.refuse-windows",
        () -> CpuTimeOps.layoutFor("Windows 11", "amd64"), "no pinned");
    checkRefused("layout.refuse-arch-null",
        () -> CpuTimeOps.layoutFor("Linux", "riscv64"), "no pinned");
    checkRefused("layout.refuse-null-os",
        () -> CpuTimeOps.layoutFor(null, "aarch64"), "no pinned");
  }
  private static void visibility() {
    boolean facade = true;
    for (String name : new String[] {"clockTicks", "getRUsage"}) {
      boolean found = false;
      for (var m : CpuTimeOps.class.getMethods()) {
        if (m.getName().equals(name) && m.getDeclaringClass() == CpuTimeOps.class) {
          found = true;
        }
      }
      facade &= found;
    }
    check("visibility.facade-public", facade, "clockTicks/getRUsage must be public");
    check("visibility.selectors-confined",
        !isPublic("layout") && !isPublic("layoutFor"), "selectors must stay package-private");
  }
  private static boolean isPublic(String name) {
    try { CpuTimeOps.class.getMethod(name); return true; }
    catch (NoSuchMethodException e) { return false; }
  }
  private static void clockTicksLegs() {
    DeviceErrno.set(4242);
    long ticks = CpuTimeOps.clockTicks();
    check("regression.clockTicks-positive", ticks > 0, "ticks=" + ticks);
    check("clockTicks.errno-preserved-on-success", DeviceErrno.get() == 4242,
        "errno=" + DeviceErrno.get());
  }
  private static long readUsec(NativeSegment seg, long base, CpuTimeOps.Layout layout) {
    long at = base + layout.tvUsecOff;
    return layout.tvUsecWidth == 4 ? seg.getInt(at) & 0xffff_ffffL : seg.getLong(at);
  }
  private static void getRUsageLegs() {
    var layout = CpuTimeOps.layout();
    int size = (int) layout.rusageSize;
    try (NativeSegment seg = new NativeSegment(size)) {
      DeviceErrno.set(4242);
      int rc = CpuTimeOps.getRUsage(CpuTimeOps.RUSAGE_SELF, seg.addr(0));
      long uSec = seg.getLong(0);
      long uUsec = readUsec(seg, 0, layout);
      long sSec = seg.getLong(16);
      long sUsec = readUsec(seg, 16, layout);
      boolean ok = rc == 0 && uSec >= 0 && uUsec >= 0 && uUsec < 1_000_000
          && sSec >= 0 && sUsec >= 0 && sUsec < 1_000_000;
      check("regression.getRUsage-self-fills-timevals", ok,
          "rc=" + rc + " u=" + uSec + "." + uUsec + " s=" + sSec + "." + sUsec);
      check("getRUsage.errno-preserved-on-success", DeviceErrno.get() == 4242,
          "errno=" + DeviceErrno.get());
    }
    try (NativeSegment seg = new NativeSegment(16 + size)) {
      for (int i = 0; i < 16; i++) { seg.setByte(i, (byte) 0x5a); }
      int rc = CpuTimeOps.getRUsage(0, seg.addr(16));
      boolean head = true;
      for (int i = 0; i < 16; i++) { head &= seg.getByte(i) == (byte) 0x5a; }
      check("getRUsage.nonzero-base-no-overrun", rc == 0 && head && seg.getLong(16) >= 0,
          "rc=" + rc + " headIntact=" + head);
    }
  }
  private static void refusalLegs() {
    int size = (int) CpuTimeOps.layout().rusageSize;
    try (NativeSegment seg = new NativeSegment(size)) {
      seg.setByte(0, (byte) 0x33);
      DeviceErrno.set(7);
      int rc = CpuTimeOps.getRUsage(-1, seg.addr(0));
      check("negative.who-not-self-einval", rc == -1
          && DeviceErrno.get() == DeviceErrno.EINVAL && seg.getByte(0) == (byte) 0x33,
          "rc=" + rc + " errno=" + DeviceErrno.get());
      checkRefused("negative.null-addr", () -> CpuTimeOps.getRUsage(0, null), "null Addr");
      checkRefused("negative.pure-addr",
          () -> CpuTimeOps.getRUsage(0, Addr.nullAddr()), "native Addr");
    }
    try (NativeSegment tiny = new NativeSegment(size - 1)) {
      checkRefused("negative.short-span",
          () -> CpuTimeOps.getRUsage(0, tiny.addr(0)), "rusage span");
    }
    NativeSegment ro = NativeSegment.readOnlyBytes(new byte[size]);
    checkRefused("negative.read-only",
        () -> CpuTimeOps.getRUsage(0, Addr.nativeAddr(ro, 0)), "read-only");
    NativeSegment doomed = new NativeSegment(size);
    Addr dead = doomed.addr(0);
    doomed.close();
    checkRefused("negative.closed-owner", () -> CpuTimeOps.getRUsage(0, dead), "closed");
  }
}
