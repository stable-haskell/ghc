// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermission;
import java.util.Comparator;
import java.util.Set;

/**
 * {@link PosixOwnershipOps} checks (slot pathmut59): exact libc
 * {@code chown}/{@code lchown}/{@code fchown}/{@code fchmod} on temp
 * files only. Ownership legs run with the C {@code (uid_t)-1}/
 * {@code (gid_t)-1} no-change sentinel, so no user or group ever
 * changes; no symlink is created or traversed. Negative legs use a
 * closed descriptor, a missing path, and out-of-lane values that
 * refuse before any downcall.
 */
public final class PosixOwnership59Check {
  private PosixOwnership59Check() {}
  private static final long NO_CHANGE = 0xFFFF_FFFFL;
  private static final int ENOENT = 2;
  private static int passed, failed;
  private static Path tmp;
  private static NativeSegment seg;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    tmp = Files.createTempDirectory("posownership59");
    seg = new NativeSegment(4096);
    try {
      run("regression.chown-lchown-noop", PosixOwnership59Check::noopPath);
      run("positive.fchown-noop", PosixOwnership59Check::noopFd);
      run("positive.fchmod-bits", PosixOwnership59Check::chmodBits);
      run("negative.closed-fd-ebadf", PosixOwnership59Check::closedFd);
      run("negative.missing-enoent", PosixOwnership59Check::missing);
      run("negative.bounds-refused", PosixOwnership59Check::bounds);
      run("negative.structural-refused", PosixOwnership59Check::structural);
      PosixFdOps.selectNativeProfile();
      run("positive.all-bound", () -> req(PosixOwnershipOps.allBound(), "unbound leg"));
    } finally {
      seg.close();
      try (var w = Files.walk(tmp)) {
        w.sorted(Comparator.reverseOrder()).forEach(p -> p.toFile().delete());
      }
    }
    System.out.println("posownership59 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Addr path(String p) {
    byte[] b = p.getBytes(StandardCharsets.UTF_8);
    req(b.length + 1 <= seg.byteSize(), "path over segment");
    for (int i = 0; i < b.length; i++) seg.setByte(i, b[i]);
    seg.setByte(b.length, (byte) 0);
    return seg.addr(0);
  }
  private static Path file(String n) throws Throwable {
    Path p = tmp.resolve(n); Files.write(p, new byte[] {1}); return p;
  }
  private static int openRdOnly(Path p) {
    PosixFdOps.selectNativeProfile();
    int fd = PosixFdOps.open(path(p.toString()), 0L, 0L);
    req(fd >= 0, "open fd=" + fd);
    return fd;
  }
  private static void refused(Runnable r, String what) {
    try { r.run(); } catch (IllegalStateException e) {
      req(e.getMessage() != null && e.getMessage().startsWith("REFUSED:"), what + ": " + e);
      return;
    }
    throw new AssertionError(what + " not refused");
  }
  /** Regression: chown/lchown refused as unsupported foreign statics. */
  private static void noopPath() throws Throwable {
    Path p = file("noop.txt");
    req(PosixOwnershipOps.chown(path(p.toString()), NO_CHANGE, NO_CHANGE) == 0, "chown rc");
    req(PosixOwnershipOps.lchown(path(p.toString()), NO_CHANGE, NO_CHANGE) == 0, "lchown rc");
    req(Files.exists(p), "file gone");
  }
  private static void noopFd() throws Throwable {
    Path p = file("noopfd.txt");
    int fd = openRdOnly(p);
    try {
      req(PosixOwnershipOps.fchown(fd, NO_CHANGE, NO_CHANGE) == 0, "fchown rc");
    } finally { PosixFdOps.close(fd); }
  }
  private static void chmodBits() throws Throwable {
    Path p = file("mode.txt");
    int fd = openRdOnly(p);
    try {
      req(PosixOwnershipOps.fchmod(fd, 0600L) == 0, "fchmod rc");
    } finally { PosixFdOps.close(fd); }
    Set<PosixFilePermission> perms = Files.getPosixFilePermissions(p);
    req(perms.contains(PosixFilePermission.OWNER_READ)
        && perms.contains(PosixFilePermission.OWNER_WRITE)
        && !perms.contains(PosixFilePermission.GROUP_READ)
        && !perms.contains(PosixFilePermission.OTHERS_READ), "perms=" + perms);
  }
  private static void closedFd() throws Throwable {
    Path p = file("closed.txt");
    int fd = openRdOnly(p);
    PosixFdOps.close(fd);
    req(PosixOwnershipOps.fchown(fd, NO_CHANGE, NO_CHANGE) == -1
        && DeviceErrno.get() == DeviceErrno.EBADF, "fchown errno=" + DeviceErrno.get());
    req(PosixOwnershipOps.fchmod(fd, 0644L) == -1
        && DeviceErrno.get() == DeviceErrno.EBADF, "fchmod errno=" + DeviceErrno.get());
  }
  private static void missing() throws Throwable {
    Addr a = path(tmp.resolve("missing.txt").toString());
    req(PosixOwnershipOps.chown(a, NO_CHANGE, NO_CHANGE) == -1
        && DeviceErrno.get() == ENOENT, "chown errno=" + DeviceErrno.get());
    req(PosixOwnershipOps.lchown(a, NO_CHANGE, NO_CHANGE) == -1
        && DeviceErrno.get() == ENOENT, "lchown errno=" + DeviceErrno.get());
  }
  private static void bounds() throws Throwable {
    Path p = file("bounds.txt");
    Addr a = path(p.toString());
    refused(() -> PosixOwnershipOps.chown(a, 0x1_0000_0000L, NO_CHANGE), "uid lane");
    refused(() -> PosixOwnershipOps.chown(a, NO_CHANGE, -1L), "gid lane");
    refused(() -> PosixOwnershipOps.fchown(1L << 40, NO_CHANGE, NO_CHANGE), "fd lane");
    refused(() -> PosixOwnershipOps.fchmod(0L, 0x1_0000L), "mode lane");
    refused(() -> PosixOwnershipOps.fchmod(0L, -1L), "mode negative");
    req(Files.exists(p), "file gone");
  }
  private static void structural() throws Throwable {
    Path p = file("struct.txt");
    refused(() -> PosixOwnershipOps.chown(null, NO_CHANGE, NO_CHANGE), "null path");
    refused(() -> PosixOwnershipOps.lchown(Addr.pure(0L), NO_CHANGE, NO_CHANGE), "pure path");
    for (int i = 0; i < seg.byteSize(); i++) seg.setByte(i, (byte) 'x');
    refused(() -> PosixOwnershipOps.chown(seg.addr(0), NO_CHANGE, NO_CHANGE), "unterminated");
    req(Files.exists(p), "file gone");
  }
}
