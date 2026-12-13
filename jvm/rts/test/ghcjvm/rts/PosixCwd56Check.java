// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/** Triad for PosixCwdOps.getcwd (pinned unix-2.8.8.0 System.Posix.Directory
 * ccall unsafe static getcwd(addr, word64, void#) -> addr). Regression: the
 * old leg ignored the size lane and answered through a JDK string. Positive:
 * libc writes the live cwd into the caller span at base/offset/exact-fit,
 * answers the same Addr, preserves errno. Negative: over-span/unsigned-huge
 * sizes, null/non-native/read-only/closed buffers refuse REFUSED with bytes
 * and errno untouched; size 0 and too-small sizes take the exact C NULL path
 * (ERANGE for short buffers, EINVAL for a zero size). */
public final class PosixCwd56Check {
  private PosixCwd56Check() {}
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
    PosixFdOps.selectNativeProfile();
    System.out.println("info os.name=" + System.getProperty("os.name")
        + " os.arch=" + System.getProperty("os.arch"));
    visibility();
    positiveLegs();
    nullReturnLegs();
    refusalLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-cwd56-cases " + passed);
  }
  private static void visibility() {
    boolean found = false;
    for (var m : PosixCwdOps.class.getMethods()) {
      found |= m.getName().equals("getcwd")
          && m.getDeclaringClass() == PosixCwdOps.class
          && m.getReturnType() == Addr.class;
    }
    check("visibility.facade-public", found, "getcwd(Addr,long)Addr must be public");
  }
  private static String sliceString(NativeSegment seg, long base) {
    return seg.segment().getString(base, StandardCharsets.UTF_8);
  }
  private static void positiveLegs() {
    try (NativeSegment seg = new NativeSegment(4096)) {
      seg.setByte(4000, (byte) 0x5a);
      DeviceErrno.set(4242);
      Addr buf = seg.addr(0);
      Addr out = PosixCwdOps.getcwd(buf, 4096L);
      String cwd = sliceString(seg, 0);
      check("regression.getcwd-writes-live-cwd", out == buf && cwd.startsWith("/")
          && cwd.length() > 1 && seg.getByte(cwd.length()) == 0,
          "cwd=" + cwd);
      check("positive.errno-preserved-on-success", DeviceErrno.get() == 4242,
          "errno=" + DeviceErrno.get());
      long tail = cwd.length() + 1L;
      check("positive.no-overrun-past-nul", seg.getByte(4000) == (byte) 0x5a,
          "byte=" + seg.getByte(4000));
      try (NativeSegment exact = new NativeSegment(tail)) {
        Addr exactOut = PosixCwdOps.getcwd(exact.addr(0), tail);
        check("positive.exact-fit-size", exactOut != null
            && exactOut.token == 0L && sliceString(exact, 0).equals(cwd),
            "tail=" + tail);
      }
      try (NativeSegment wide = new NativeSegment(8192)) {
        for (int i = 0; i < 16; i++) { wide.setByte(i, (byte) 0x5a); }
        Addr o2 = PosixCwdOps.getcwd(wide.addr(16), 4096L);
        boolean head = true;
        for (int i = 0; i < 16; i++) { head &= wide.getByte(i) == (byte) 0x5a; }
        check("positive.nonzero-token-no-overrun", o2.token == 16L && head
            && sliceString(wide, 16).equals(cwd), "headIntact=" + head);
      }
    }
  }
  private static void nullReturnLegs() {
    try (NativeSegment seg = new NativeSegment(4096)) {
      Addr scratch = PosixCwdOps.getcwd(seg.addr(0), 4096L);
      String cwd = sliceString(seg, 0);
      check("positive.setup-cwd-known", scratch.token == 0L && cwd.startsWith("/"),
          "cwd=" + cwd);
      long len = cwd.length();
      DeviceErrno.set(4242);
      Addr small = PosixCwdOps.getcwd(seg.addr(0), len);
      check("negative.too-small-ERANGE-nulladdr", small == Addr.nullAddr()
          && DeviceErrno.get() == 34, "errno=" + DeviceErrno.get());
      DeviceErrno.set(4242);
      Addr zero = PosixCwdOps.getcwd(seg.addr(0), 0L);
      check("negative.zero-size-EINVAL-nulladdr", zero == Addr.nullAddr()
          && DeviceErrno.get() == DeviceErrno.EINVAL, "errno=" + DeviceErrno.get());
    }
  }
  private static void refusalLegs() {
    try (NativeSegment seg = new NativeSegment(64)) {
      seg.setByte(0, (byte) 0x33);
      DeviceErrno.set(7);
      checkRefused("negative.over-span-size",
          () -> PosixCwdOps.getcwd(seg.addr(0), 4096L), "exceeds buffer span");
      checkRefused("negative.unsigned-huge-size",
          () -> PosixCwdOps.getcwd(seg.addr(0), -1L), "exceeds buffer span");
      checkRefused("negative.size-past-token-remainder",
          () -> PosixCwdOps.getcwd(seg.addr(32), 33L), "exceeds buffer span");
      check("negative.refusals-errno-and-bytes-untouched", DeviceErrno.get() == 7
          && seg.getByte(0) == (byte) 0x33, "errno=" + DeviceErrno.get());
      checkRefused("negative.null-java", () -> PosixCwdOps.getcwd(null, 16L), "null Addr");
      checkRefused("negative.nulladdr-buffer",
          () -> PosixCwdOps.getcwd(Addr.nullAddr(), 0L), "native Addr");
      checkRefused("negative.pure-buffer",
          () -> PosixCwdOps.getcwd(Addr.pure(8L), 16L), "native Addr");
      checkRefused("negative.static-buffer",
          () -> PosixCwdOps.getcwd(Addr.staticBytes(new byte[16]), 16L), "native Addr");
    }
    NativeSegment ro = NativeSegment.readOnlyBytes(new byte[64]);
    checkRefused("negative.read-only-buffer",
        () -> PosixCwdOps.getcwd(Addr.nativeAddr(ro, 0), 64L), "read-only");
    NativeSegment doomed = new NativeSegment(64);
    Addr dead = doomed.addr(0);
    doomed.close();
    checkRefused("negative.closed-owner",
        () -> PosixCwdOps.getcwd(dead, 64L), "closed");
  }
}
