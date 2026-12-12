// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.ArrayList;
import java.util.List;
/** Triad for PosixPathConfigOps.pathconf/fpathconf (pinned unix-2.8.8.0
 * getPathVar/getFdPathVar). Regression: ccall-unsafe pathconf/fpathconf
 * labels had no RTS leg. Positive: pathconf(".") and fpathconf(fd,".")
 * agree on _PC_NAME_MAX (Darwin 4, sys/unistd.h; Linux 3, glibc
 * bits/confname.h), errno preserved. Negative: kernel -1 publishes
 * errno (EINVAL/EBADF/ENOENT=2); bad Addr paths refuse REFUSED before
 * any downcall (bytes+errno intact). Not run here. */
public final class PosixPathConfig57Check {
  private PosixPathConfig57Check() {}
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
  private static int pcNameMax() {
    String os = System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT);
    if (os.contains("mac") || os.contains("darwin")) { return 4; }
    if (os.contains("linux")) { return 3; }
    return -1;
  }
  private static Addr dotPath(NativeSegment seg) {
    seg.setByte(0, (byte) '.');
    seg.setByte(1, (byte) 0);
    return seg.addr(0);
  }
  public static void main(String[] args) {
    System.out.println("info os.name=" + System.getProperty("os.name")
        + " os.arch=" + System.getProperty("os.arch"));
    profileRows();
    visibility();
    PosixFdOps.selectNativeProfile();
    positiveRows();
    kernelFailureRows();
    refusalRows();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-path-config57-cases " + passed);
  }
  private static void profileRows() {
    check("profile.darwin64", PosixPathConfigOps.profileFor("Mac OS X", "x86_64").equals("darwin64"), "");
    check("profile.linux64", PosixPathConfigOps.profileFor("Linux", "aarch64").equals("linux64"), "");
    checkRefused("profile.refuse-windows", () -> PosixPathConfigOps.profileFor("Windows 11", "amd64"), "no pinned LP64");
    checkRefused("profile.refuse-arch", () -> PosixPathConfigOps.profileFor("Linux", "x86"), "no pinned LP64");
    checkRefused("profile.refuse-null", () -> PosixPathConfigOps.profileFor(null, "amd64"), "null os/arch");
  }
  private static boolean isPublic(String name, Class<?>... args) {
    try { PosixPathConfigOps.class.getMethod(name, args); return true; }
    catch (NoSuchMethodException e) { return false; }
  }
  private static void visibility() {
    boolean facade = isPublic("pathconf", Addr.class, int.class) && isPublic("fpathconf", int.class, int.class) && isPublic("allBound");
    check("visibility.facade-public", facade, "pathconf/fpathconf/allBound must be public");
    check("visibility.selectors-confined", !isPublic("profile") && !isPublic("profileFor", String.class, String.class), "selectors package-private");
  }
  private static void positiveRows() {
    int nameMax = pcNameMax();
    check("pc-name-max.pinned", nameMax == 3 || nameMax == 4, "nameMax=" + nameMax);
    try {
      PosixFdOps.requireNativeAccess();
      check("native.access-granted", true, "");
    } catch (IllegalStateException e) {
      check("native.access-granted", false, String.valueOf(e.getMessage()));
      return;
    }
    check("native.all-bound", PosixPathConfigOps.allBound(), "a family symbol is unbound");
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr dot = dotPath(seg);
      DeviceErrno.set(DeviceErrno.EBADF);
      long byPath = PosixPathConfigOps.pathconf(dot, nameMax);
      check("regression.pathconf-dot-name-max", byPath > 0, "rc=" + byPath);
      check("pathconf.success-errno-preserved", DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
      int fd = PosixFdOps.open(dot, PosixFdOps.oRdonly(), 0L);
      check("positive.open-dot", fd >= 0, "fd=" + fd);
      if (fd >= 0) {
        long byFd = PosixPathConfigOps.fpathconf(fd, nameMax);
        PosixFdOps.close(fd);
        check("regression.fpathconf-agrees-pathconf", byFd == byPath && byFd > 0,
            "byFd=" + byFd + " byPath=" + byPath);
      }
      // Offset path slice: "." behind a 4-byte prefix still resolves.
      seg.setByte(4, (byte) '.');
      seg.setByte(5, (byte) 0);
      check("pathconf.nonzero-offset", PosixPathConfigOps.pathconf(seg.addr(4), nameMax) == byPath, "");
    }
  }
  private static void kernelFailureRows() {
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr dot = dotPath(seg);
      DeviceErrno.set(DeviceErrno.EBADF);
      long bogus = PosixPathConfigOps.pathconf(dot, Integer.MAX_VALUE);
      check("negative.pathconf-bogus-name", bogus == -1L
          && DeviceErrno.get() == DeviceErrno.EINVAL,
          "rc=" + bogus + " errno=" + DeviceErrno.get());
      seg.setByte(2, (byte) '/');
      String missing = "/nonexistent-posix-path-config57";
      for (int i = 0; i < missing.length(); i++) { seg.setByte(2 + i, (byte) missing.charAt(i)); }
      seg.setByte(2 + missing.length(), (byte) 0);
      DeviceErrno.set(DeviceErrno.EBADF);
      long noEnt = PosixPathConfigOps.pathconf(seg.addr(2), pcNameMax());
      check("negative.pathconf-missing-path", noEnt == -1L && DeviceErrno.get() == 2,
          "rc=" + noEnt + " errno=" + DeviceErrno.get());
      DeviceErrno.set(DeviceErrno.EINVAL);
      long badFd = PosixPathConfigOps.fpathconf(-1, pcNameMax());
      check("negative.fpathconf-bad-fd", badFd == -1L
          && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc=" + badFd + " errno=" + DeviceErrno.get());
    }
  }
  private static void refusalRows() {
    try (NativeSegment seg = new NativeSegment(8)) {
      for (int i = 0; i < 8; i++) { seg.setByte(i, (byte) '.'); }
      DeviceErrno.set(7);
      checkRefused("negative.pathconf-null", () -> PosixPathConfigOps.pathconf(null, pcNameMax()), "null Addr");
      checkRefused("negative.pathconf-nulladdr", () -> PosixPathConfigOps.pathconf(Addr.nullAddr(), pcNameMax()), "NATIVE Addr");
      checkRefused("negative.pathconf-pure", () -> PosixPathConfigOps.pathconf(Addr.pure(8L), pcNameMax()), "NATIVE Addr");
      checkRefused("negative.pathconf-no-nul", () -> PosixPathConfigOps.pathconf(seg.addr(0), pcNameMax()), "no NUL");
      checkRefused("negative.pathconf-at-end", () -> PosixPathConfigOps.pathconf(seg.addr(8), pcNameMax()), "no NUL");
      check("negative.refusals-errno-bytes-untouched",
          DeviceErrno.get() == 7 && seg.getByte(0) == (byte) '.',
          "errno=" + DeviceErrno.get());
    }
    NativeSegment doomed = new NativeSegment(8);
    Addr dead = doomed.addr(0);
    doomed.close();
    checkRefused("negative.pathconf-closed",
        () -> PosixPathConfigOps.pathconf(dead, pcNameMax()), "closed");
  }
}
