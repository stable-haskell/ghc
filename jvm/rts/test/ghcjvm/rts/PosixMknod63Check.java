// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;

/**
 * {@link PosixNodeOps#mknod} checks (slot mknod63): a real libc
 * mknod creates a FIFO inside one temp directory; device types,
 * nonzero dev and bad spans refuse before any
 * downcall. Every filesystem effect stays in the temp directory;
 * refused cases create nothing anywhere.
 */
public final class PosixMknod63Check {
  private PosixMknod63Check() {}
  private static final int EEXIST = 17;
  private static final long S_IFMT = 0170000L;
  private static final long S_IFIFO = 0010000L;
  private static final long S_IFCHR = 0020000L;
  private static final long S_IFBLK = 0060000L;
  private static final long S_IFREG = 0100000L;
  private static int passed, failed;
  private static Path tmp;
  private static NativeSegment seg;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    PosixFdOps.selectNativeProfile();
    tmp = Files.createTempDirectory("mknod63");
    seg = new NativeSegment(4096);
    try {
      run("regression.fifo-in-temp", PosixMknod63Check::fifoTemp);
      run("positive.second-fifo", PosixMknod63Check::secondFifo);
      run("positive.existing-eexist", PosixMknod63Check::existing);
      run("negative.char-device", () -> refused(tmp.resolve("chr"), S_IFCHR | 0600L, 0L));
      run("negative.block-device-nonzero-dev",
          () -> refused(tmp.resolve("blk"), S_IFBLK | 0600L, 0x100L));
      run("negative.regular-type", () -> refused(tmp.resolve("reg"), S_IFREG | 0600L, 0L));
      run("negative.fifo-nonzero-dev", () -> refused(tmp.resolve("fd"), S_IFIFO | 0600L, 1L));
      run("regression.relative-path", PosixMknod63Check::relative);
      run("negative.structural", PosixMknod63Check::structural);
    } finally {
      seg.close();
      try (var w = Files.walk(tmp)) {
        w.sorted(Comparator.reverseOrder()).forEach(p -> p.toFile().delete());
      }
    }
    System.out.println("mknod63 passed=" + passed + " failed=" + failed);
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
  private static boolean isFifo(Path p) throws Throwable {
    Object mode = Files.getAttribute(p, "unix:mode");
    req(mode instanceof Integer, "unix:mode not Integer: " + mode);
    return (((Integer) mode).longValue() & S_IFMT) == S_IFIFO;
  }
  private static void expectRefused(Addr a, long mode, long dev, String what) {
    try {
      int rc = PosixNodeOps.mknod(a, mode, dev);
      throw new AssertionError(what + " fabricated rc=" + rc);
    } catch (IllegalStateException e) {
      req(e.getMessage() != null && e.getMessage().startsWith("REFUSED:"),
          what + " refusal shape: " + e.getMessage());
    }
  }
  private static void refused(Path p, long mode, long dev) {
    expectRefused(path(p.toString()), mode, dev, "mknod " + p.getFileName());
    req(!Files.exists(p), "refused case created " + p);
  }
  private static void fifoTemp() throws Throwable {
    Path p = tmp.resolve("fifo1");
    DeviceErrno.set(47);
    int rc = PosixNodeOps.mknod(path(p.toString()), S_IFIFO | 0600L, 0L);
    req(rc == 0, "rc=" + rc + " errno=" + DeviceErrno.get());
    req(DeviceErrno.get() == 47, "errno cell clobbered on success: " + DeviceErrno.get());
    req(Files.exists(p) && isFifo(p), p + " is not a FIFO");
  }
  private static void secondFifo() throws Throwable {
    Path p = tmp.resolve("fifo2");
    int rc = PosixNodeOps.mknod(path(p.toString()), S_IFIFO | 0644L, 0L);
    req(rc == 0 && Files.exists(p) && isFifo(p), "rc=" + rc + " p=" + p);
  }
  private static void existing() throws Throwable {
    Path p = tmp.resolve("fifo1");
    int rc = PosixNodeOps.mknod(path(p.toString()), S_IFIFO | 0600L, 0L);
    req(rc == -1, "existing path fabricated rc=" + rc);
    req(DeviceErrno.get() == EEXIST, "errno=" + DeviceErrno.get());
    req(isFifo(p), "original FIFO replaced");
  }
  private static void relative() throws Throwable {
    Path destination = tmp.resolve("relative-fifo");
    Path relative = Path.of("").toAbsolutePath().relativize(destination.toAbsolutePath());
    int rc = PosixNodeOps.mknod(path(relative.toString()), S_IFIFO | 0600L, 0L);
    req(rc == 0 && isFifo(destination), "relative FIFO failed: " + DeviceErrno.get());
  }
  private static void structural() throws Throwable {
    expectRefused(null, S_IFIFO | 0600L, 0L, "null Addr");
    expectRefused(path(tmp.resolve("wide").toString()), 65536L, 0L, "mode overflow");
    req(!Files.exists(tmp.resolve("wide")), "overflow created node");
    NativeSegment bare = new NativeSegment(4);
    try {
      for (int i = 0; i < 4; i++) bare.setByte(i, (byte) 'x');
      expectRefused(bare.addr(0), S_IFIFO | 0600L, 0L, "unterminated path");
    } finally { bare.close(); }
  }
}
