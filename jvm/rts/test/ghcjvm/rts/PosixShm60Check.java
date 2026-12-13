// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.UUID;
/** Triad for PosixShmOps (pinned unix-2.8.8.0 System.Posix.SharedMem:
 * shm_open CString->CInt->CMode->IO CInt, shm_unlink CString->IO CInt,
 * both ccall unsafe, int32 results). Regression: no real shm leg
 * existed. Positive: a random UUID name probed WITHOUT O_CREAT
 * answers -1/ENOENT from open and unlink and creates nothing;
 * well-formed portable names pass the pure predicate. Negative:
 * malformed names answer -1/EINVAL before any downcall, pure/null/
 * closed carriers and out-of-lane modes refuse REFUSED with errno
 * untouched, unpinned ABI profiles refuse. No leg passes O_CREAT,
 * O_TRUNC or O_EXCL, so no host shared-memory object is ever
 * created or modified. Not run here (integrator-run). */
public final class PosixShm60Check {
  private PosixShm60Check() {}
  private static final int ENOENT = 2;
  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) { passed++; } else { FAILURES.add(name); }
  }
  private interface Throwing { void run() throws Exception; }
  private static void checkRefused(String name, Throwing body, String disc) {
    String msg = null;
    try { body.run(); } catch (IllegalStateException e) {
      msg = String.valueOf(e.getMessage());
    } catch (Exception e) { msg = "wrong-exception: " + e; }
    check(name, msg != null && msg.startsWith("REFUSED") && msg.contains(disc),
        String.valueOf(msg));
  }
  private static Addr cstr(NativeSegment seg, String s) {
    byte[] bs = s.getBytes(StandardCharsets.UTF_8);
    for (int i = 0; i < bs.length; i++) { seg.setByte(i, bs[i]); }
    seg.setByte(bs.length, (byte) 0);
    return seg.addr(0);
  }
  private static boolean einval(Addr name) {
    DeviceErrno.set(4242);
    int open = PosixShmOps.shm_open(name, 0, 0600);
    boolean ok = open == -1 && DeviceErrno.get() == DeviceErrno.EINVAL;
    DeviceErrno.set(4242);
    int unlink = PosixShmOps.shm_unlink(name);
    return ok && unlink == -1 && DeviceErrno.get() == DeviceErrno.EINVAL;
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    missingUuidLegs();
    malformedLegs();
    refusalLegs();
    abiLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-shm60-cases " + passed);
  }
  private static void missingUuidLegs() {
    // Darwin PSHMNAMLEN is 31. Keep 96 random bits within that bound.
    String missing = "/g37-" + UUID.randomUUID().toString().replace("-", "").substring(0, 24);
    try (NativeSegment seg = new NativeSegment(512)) {
      Addr name = cstr(seg, missing);
      DeviceErrno.set(4242);
      int open = PosixShmOps.shm_open(name, 0, 0600); // O_RDONLY, no O_CREAT
      check("positive.missing-uuid-open-enoent", open == -1
          && DeviceErrno.get() == ENOENT,
          "open=" + open + " errno=" + DeviceErrno.get());
      DeviceErrno.set(4242);
      int unlink = PosixShmOps.shm_unlink(name);
      check("positive.missing-uuid-unlink-enoent", unlink == -1
          && DeviceErrno.get() == ENOENT,
          "unlink=" + unlink + " errno=" + DeviceErrno.get());
      check("positive.portable-names",
          PosixShmOps.isPortableName(seg.segment(), 0, missing.length())
          && PosixShmOps.isPortableName(seg.segment(), 0, 5),
          "predicate");
    }
  }
  private static void malformedLegs() {
    String[] bad = {"", "/", "noslash", "/a/b", "/.", "/..", "/a" + (char) 1 + "b",
        "/" + "x".repeat(300)};
    try (NativeSegment seg = new NativeSegment(512)) {
      for (String s : bad) {
        check("negative.malformed[" + (s.length() > 16 ? s.length() + "B" : s) + "]",
            einval(cstr(seg, s)), "s=" + s);
      }
    }
  }
  private static void refusalLegs() {
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr good = cstr(seg, "/ghcjvm-shm60-ok");
      NativeSegment deadSeg = new NativeSegment(64);
      Addr dead = cstr(deadSeg, "/ghcjvm-shm60-ok");
      deadSeg.close();
      DeviceErrno.set(7);
      checkRefused("negative.pure-open",
          () -> PosixShmOps.shm_open(Addr.pure(8L), 0, 0600), "NATIVE Addr");
      checkRefused("negative.pure-unlink",
          () -> PosixShmOps.shm_unlink(Addr.pure(8L)), "NATIVE Addr");
      checkRefused("negative.nulladdr-open",
          () -> PosixShmOps.shm_open(Addr.nullAddr(), 0, 0600), "NATIVE Addr");
      checkRefused("negative.java-null-unlink",
          () -> PosixShmOps.shm_unlink(null), "null Addr");
      checkRefused("negative.closed-owner",
          () -> PosixShmOps.shm_unlink(dead), "closed");
      checkRefused("negative.mode-out-of-lane",
          () -> PosixShmOps.shm_open(good, 0, 65536L), "word16");
      check("negative.refusals-errno-untouched", DeviceErrno.get() == 7,
          "errno=" + DeviceErrno.get());
    }
  }
  private static void abiLegs() {
    check("positive.abi-profiles",
        PosixShmOps.profileFor("Mac OS X", "aarch64").equals(PosixShmOps.DARWIN64)
        && PosixShmOps.profileFor("Linux", "x86_64").equals(PosixShmOps.LINUX64),
        "profiles");
    checkRefused("negative.abi-null",
        () -> PosixShmOps.profileFor(null, "aarch64"), "null os/arch");
    checkRefused("negative.abi-windows",
        () -> PosixShmOps.profileFor("Windows 11", "amd64"), "no pinned");
    checkRefused("negative.abi-32bit",
        () -> PosixShmOps.profileFor("Mac OS X", "i386"), "no pinned");
  }
}
