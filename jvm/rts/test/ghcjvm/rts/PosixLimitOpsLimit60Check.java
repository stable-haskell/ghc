// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/** Triad for PosixLimitOps.getrlimit/setrlimit (pinned unix-2.8.8.0
 * System.Posix.Resource). Regression: both capi unsafe wrappers were
 * refused. Positive: getrlimit fills the pinned 16B struct rlimit
 * (cur@0, max@8) with no overrun and errno preserved; layout pins
 * 16/0/8 on both profiles. Negative: invalid resource answers -1
 * with EINVAL and untouched span (the ONLY setrlimit shapes run
 * here - no real limit is ever changed); bad spans/profiles refuse
 * REFUSED before any downcall. Not run here. */
public final class PosixLimitOpsLimit60Check {
  private PosixLimitOpsLimit60Check() {}
  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) { passed++; } else { FAILURES.add(name); }
  }
  private interface Throwing { void run(); }
  private static void checkRefused(String name, Throwing body, String discriminant) {
    String msg = null;
    try { body.run(); } catch (IllegalStateException e) {
      msg = String.valueOf(e.getMessage());
    }
    check(name, msg != null && msg.startsWith("REFUSED") && msg.contains(discriminant),
        String.valueOf(msg));
  }
  public static void main(String[] args) {
    PosixFdOps.selectNativeProfile();
    layoutPins();
    visibility();
    getLegs();
    invalidResourceLegs();
    refusalLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-limit-ops-limit60-cases " + passed);
  }
  private static void layoutPins() {
    var d = PosixLimitOps.layoutFor("Darwin", "aarch64");
    var l = PosixLimitOps.layoutFor("Linux", "x86_64");
    check("layout.darwin-pins", d.rlimSize == 16 && d.curOffset == 0
        && d.maxOffset == 8, d.name);
    check("layout.linux-pins", l.rlimSize == 16 && l.curOffset == 0
        && l.maxOffset == 8, l.name);
    checkRefused("layout.refuse-windows",
        () -> PosixLimitOps.layoutFor("Windows 11", "amd64"), "no pinned");
    checkRefused("layout.refuse-arch",
        () -> PosixLimitOps.layoutFor("Linux", "riscv64"), "no pinned");
    checkRefused("layout.refuse-null-os",
        () -> PosixLimitOps.layoutFor(null, "aarch64"), "no pinned");
  }
  private static void visibility() {
    boolean facade = true;
    for (String name : new String[] {"getrlimit", "setrlimit"}) {
      boolean found = false;
      for (var m : PosixLimitOps.class.getMethods()) {
        if (m.getName().equals(name) && m.getDeclaringClass() == PosixLimitOps.class) {
          found = true;
        }
      }
      facade &= found;
    }
    check("visibility.facade-public", facade, "getrlimit/setrlimit must be public");
    check("visibility.selectors-confined",
        !isPublic("layout") && !isPublic("layoutFor"), "selectors must stay package-private");
  }
  private static boolean isPublic(String name) {
    try { PosixLimitOps.class.getMethod(name); return true; }
    catch (NoSuchMethodException e) { return false; }
  }
  private static void getLegs() {
    int valid = -1;
    try (NativeSegment probe = new NativeSegment(16)) {
      for (int r = 0; r < 32 && valid < 0; r++) {
        if (PosixLimitOps.getrlimit(r, probe.addr(0)) == 0) { valid = r; }
      }
    }
    check("regression.getrlimit-valid-resource", valid >= 0, "valid=" + valid);
    if (valid < 0) { return; }
    try (NativeSegment seg = new NativeSegment(48)) {
      for (int i = 0; i < 16; i++) { seg.setByte(i, (byte) 0x5a); }
      for (int i = 16; i < 48; i++) { seg.setByte(i, (byte) 0x5a); }
      DeviceErrno.set(4242);
      int rc = PosixLimitOps.getrlimit(valid, seg.addr(16));
      long cur = seg.getLong(16);
      long max = seg.getLong(24);
      boolean head = true;
      for (int i = 0; i < 16; i++) { head &= seg.getByte(i) == (byte) 0x5a; }
      boolean tail = true;
      for (int i = 32; i < 48; i++) { tail &= seg.getByte(i) == (byte) 0x5a; }
      check("getrlimit.fills-rlimit-no-overrun", rc == 0 && head && tail
          && (cur != 0x5a5a5a5a5a5a5a5aL || max != 0x5a5a5a5a5a5a5a5aL),
          "rc=" + rc + " cur=" + cur + " max=" + max);
      check("getrlimit.errno-preserved-on-success", DeviceErrno.get() == 4242,
          "errno=" + DeviceErrno.get());
    }
  }
  private static void invalidResourceLegs() {
    try (NativeSegment seg = new NativeSegment(16)) {
      for (int i = 0; i < 16; i++) { seg.setByte(i, (byte) 0x33); }
      DeviceErrno.set(7);
      int grc = PosixLimitOps.getrlimit(-1, seg.addr(0));
      boolean untouchedG = seg.getLong(0) == 0x3333333333333333L;
      check("negative.getrlimit-invalid-resource-einval", grc == -1
          && DeviceErrno.get() == DeviceErrno.EINVAL && untouchedG,
          "rc=" + grc + " errno=" + DeviceErrno.get());
      DeviceErrno.set(7);
      int src = PosixLimitOps.setrlimit(-1, seg.addr(0));
      boolean untouchedS = seg.getLong(0) == 0x3333333333333333L;
      check("negative.setrlimit-invalid-resource-einval", src == -1
          && DeviceErrno.get() == DeviceErrno.EINVAL && untouchedS,
          "rc=" + src + " errno=" + DeviceErrno.get());
    }
  }
  private static void refusalLegs() {
    DeviceErrno.set(7);
    checkRefused("negative.getrlimit-null", () -> PosixLimitOps.getrlimit(0, null), "null Addr");
    check("negative.refusal-errno-untouched", DeviceErrno.get() == 7,
        "errno=" + DeviceErrno.get());
    checkRefused("negative.getrlimit-nulladdr",
        () -> PosixLimitOps.getrlimit(0, Addr.nullAddr()), "native Addr");
    checkRefused("negative.getrlimit-pure-nonzero",
        () -> PosixLimitOps.getrlimit(0, Addr.pure(8L)), "native Addr");
    checkRefused("negative.setrlimit-null", () -> PosixLimitOps.setrlimit(0, null), "null Addr");
    try (NativeSegment tiny = new NativeSegment(15)) {
      checkRefused("negative.getrlimit-short-span",
          () -> PosixLimitOps.getrlimit(0, tiny.addr(0)), "rlimit span");
      checkRefused("negative.setrlimit-short-span",
          () -> PosixLimitOps.setrlimit(0, tiny.addr(0)), "rlimit span");
    }
    NativeSegment ro = NativeSegment.readOnlyBytes(new byte[16]);
    checkRefused("negative.getrlimit-read-only",
        () -> PosixLimitOps.getrlimit(0, Addr.nativeAddr(ro, 0)), "read-only");
    NativeSegment doomed = new NativeSegment(16);
    Addr dead = doomed.addr(0);
    doomed.close();
    checkRefused("negative.getrlimit-closed-owner",
        () -> PosixLimitOps.getrlimit(0, dead), "closed");
  }
}
