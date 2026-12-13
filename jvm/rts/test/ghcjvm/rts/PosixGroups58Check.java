// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.ArrayList;
import java.util.List;
/** Triad for PosixGroupsOps.getgroups (pinned unix-2.8.8.0
 * System.Posix.User c_getgroups: CInt -> Ptr CGid -> CInt, called
 * (0, nullPtr) to size then into allocaArray). Regression: no real
 * getgroups leg existed. Positive: sizing count agrees with the
 * buffered fill, fills are deterministic, errno preserved on
 * success (and a too-small buffer answers -1/EINVAL when the host
 * has >1 group), nonzero aligned bases write in-span only.
 * Negative: bad spans/profiles/sizes fail closed REFUSED before
 * downcall (buffer bytes and errno untouched); no setgroups leg is
 * exercised. Not run here (integrator-run). */
public final class PosixGroups58Check {
  private PosixGroups58Check() {}
  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) { passed++; } else { FAILURES.add(name); }
  }
  private interface Throwing { void run() throws Exception; }
  private static void checkRefused(String name, Throwing body, String discriminant) {
    String msg = null;
    try { body.run(); } catch (IllegalStateException e) {
      msg = String.valueOf(e.getMessage());
    } catch (Exception e) {
      msg = "wrong-exception: " + e;
    }
    check(name, msg != null && msg.startsWith("REFUSED") && msg.contains(discriminant),
        String.valueOf(msg));
  }
  private static void fill(NativeSegment seg, long off, long len, byte v) {
    for (long i = 0; i < len; i++) { seg.setByte(off + i, v); } }
  private static boolean allBytes(NativeSegment seg, long off, long len, byte v) {
    for (long i = 0; i < len; i++) { if (seg.getByte(off + i) != v) { return false; } }
    return true;
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    sizingLegs();
    bufferedLegs();
    refusalLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-groups58-cases " + passed);
  }
  private static void sizingLegs() {
    DeviceErrno.set(4242);
    int sized = PosixGroupsOps.getgroups(0, Addr.nullAddr());
    check("regression.zero-null-sizes", sized >= 0 && DeviceErrno.get() == 4242
        && PosixGroupsOps.getgroups(0, null) == sized
        && PosixGroupsOps.getgroups(0, Addr.nullAddr()) == sized,
        "sized=" + sized + " errno=" + DeviceErrno.get());
    try (NativeSegment seg = new NativeSegment(64)) {
      fill(seg, 0, 64, (byte) 0x5a);
      int rc = PosixGroupsOps.getgroups(0, seg.addr(8));
      check("positive.zero-native-span-writes-nothing", rc == sized
          && allBytes(seg, 0, 64, (byte) 0x5a) && DeviceErrno.get() == 4242,
          "rc=" + rc);
    }
  }
  private static void bufferedLegs() {
    int sized = PosixGroupsOps.getgroups(0, Addr.nullAddr());
    try (NativeSegment seg = new NativeSegment(1032)) {
      fill(seg, 0, 1032, (byte) 0x5a);
      DeviceErrno.set(4242);
      int rc = PosixGroupsOps.getgroups(256, seg.addr(0));
      boolean idsOk = true;
      for (int i = 0; i < rc; i++) {
        int gid = seg.getInt(i * 4L);
        if (gid < 0) { idsOk = false; }
      }
      check("positive.buffered-fill-matches-sizing", rc == sized && idsOk
          && seg.getByte(rc * 4L) == (byte) 0x5a && DeviceErrno.get() == 4242,
          "rc=" + rc + " sized=" + sized + " errno=" + DeviceErrno.get());
      int[] first = new int[rc];
      for (int i = 0; i < rc; i++) { first[i] = seg.getInt(i * 4L); }
      int rc2 = PosixGroupsOps.getgroups(256, seg.addr(0));
      boolean same = rc2 == rc;
      for (int i = 0; i < rc && same; i++) { same = seg.getInt(i * 4L) == first[i]; }
      check("positive.refill-deterministic", same, "rc2=" + rc2);
      if (sized > 1) {
        DeviceErrno.set(4242);
        int small = PosixGroupsOps.getgroups(sized - 1, seg.addr(0));
        check("positive.too-small-minus1-einval", small == -1
            && DeviceErrno.get() == DeviceErrno.EINVAL,
            "rc=" + small + " errno=" + DeviceErrno.get());
      }
    }
    try (NativeSegment seg = new NativeSegment(1032)) {
      fill(seg, 0, 1032, (byte) 0x5a);
      int rc = PosixGroupsOps.getgroups(256, seg.addr(4));
      check("positive.nonzero-base-no-overrun", rc == sized
          && allBytes(seg, 0, 4, (byte) 0x5a)
          && seg.getByte(4 + rc * 4L) == (byte) 0x5a, "rc=" + rc);
    }
  }
  private static void refusalLegs() {
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0, 16, (byte) 0x33);
      DeviceErrno.set(7);
      checkRefused("negative.negative-size",
          () -> PosixGroupsOps.getgroups(-1, seg.addr(0)), "negative");
      checkRefused("negative.nulladdr-positive",
          () -> PosixGroupsOps.getgroups(1, Addr.nullAddr()), "native Addr");
      checkRefused("negative.java-null-positive",
          () -> PosixGroupsOps.getgroups(1, null), "null Addr");
      checkRefused("negative.pure-positive",
          () -> PosixGroupsOps.getgroups(1, Addr.pure(8L)), "native Addr");
      checkRefused("negative.short-span",
          () -> PosixGroupsOps.getgroups(5, seg.addr(0)), "list span");
      checkRefused("negative.span-past-end",
          () -> PosixGroupsOps.getgroups(1, seg.addr(4096)), "list span");
      checkRefused("negative.misaligned-token",
          () -> PosixGroupsOps.getgroups(1, seg.addr(2)), "aligned");
      check("negative.refusals-errno-and-bytes-untouched",
          DeviceErrno.get() == 7 && allBytes(seg, 0, 16, (byte) 0x33),
          "errno=" + DeviceErrno.get());
    }
    { NativeSegment ro = NativeSegment.readOnlyBytes(new byte[64]);
      checkRefused("negative.read-only-list",
          () -> PosixGroupsOps.getgroups(1, Addr.nativeAddr(ro, 0)), "read-only");
    }
    { NativeSegment dead = new NativeSegment(64);
      Addr deadList = dead.addr(0);
      dead.close();
      checkRefused("negative.closed-owner",
          () -> PosixGroupsOps.getgroups(1, deadList), "closed");
    }
  }
}
