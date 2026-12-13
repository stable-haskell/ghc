// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
/** Triad for PosixReadlinkOps.readlink (pinned unix-2.8.8.0
 * System.Posix.Files c_readlink: CString -> CString -> CSize -> CInt).
 * Regression: no real readlink leg existed. Positive (tmp only):
 * symlink resolves unterminated, short buffer truncates at bufsiz,
 * errno preserved on success and published (ENOENT/EINVAL) on -1.
 * Negative: bad spans/profiles fail closed REFUSED before downcall
 * (buffer bytes and errno untouched). Not run here. */
public final class PosixReadlink57Check {
  private PosixReadlink57Check() {}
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
  private static Addr cstring(NativeSegment seg, long off, String s) {
    byte[] bytes = s.getBytes(StandardCharsets.UTF_8);
    for (int i = 0; i < bytes.length; i++) { seg.setByte(off + i, bytes[i]); }
    seg.setByte(off + bytes.length, (byte) 0);
    return seg.addr(off);
  }
  private static void fill(NativeSegment seg, long off, long len, byte v) {
    for (long i = 0; i < len; i++) { seg.setByte(off + i, v); } }
  private static boolean bytesEq(NativeSegment seg, long off, String s) {
    byte[] bytes = s.getBytes(StandardCharsets.UTF_8);
    for (int i = 0; i < bytes.length; i++) {
      if (seg.getByte(off + i) != bytes[i]) { return false; } }
    return true;
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    Path dir = Files.createTempDirectory("posix-readlink57");
    Path target = dir.resolve("target.txt");
    Path link = dir.resolve("link");
    Path regular = dir.resolve("regular");
    try {
      Files.writeString(target, "payload");
      Files.writeString(regular, "payload");
      Files.createSymbolicLink(link, Path.of("target.txt"));
      positiveLegs(link);
      errnoLegs(dir, regular);
      refusalLegs(link);
    } finally {
      Files.deleteIfExists(link);
      Files.deleteIfExists(target);
      Files.deleteIfExists(regular);
      Files.deleteIfExists(dir);
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-readlink57-cases " + passed);
  }
  private static void positiveLegs(Path link) {
    String path = link.toString();
    try (NativeSegment ps = new NativeSegment(4096);
         NativeSegment bs = new NativeSegment(64)) {
      Addr p = cstring(ps, 0, path);
      fill(bs, 0, 64, (byte) 0x5a);
      DeviceErrno.set(4242);
      int rc = PosixReadlinkOps.readlink(p, bs.addr(0), 64);
      check("regression.symlink-resolves-unterminated", rc == 10
          && bytesEq(bs, 0, "target.txt") && bs.getByte(10) == (byte) 0x5a, "rc=" + rc);
      check("positive.errno-preserved-on-success", DeviceErrno.get() == 4242,
          "errno=" + DeviceErrno.get());
      fill(bs, 0, 64, (byte) 0x5a);
      int shortRc = PosixReadlinkOps.readlink(p, bs.addr(0), 4);
      check("positive.short-buffer-truncates", shortRc == 4
          && bytesEq(bs, 0, "targ") && bs.getByte(4) == (byte) 0x5a
          && DeviceErrno.get() == 4242, "rc=" + shortRc);
    }
    try (NativeSegment ps = new NativeSegment(4096);
         NativeSegment bs = new NativeSegment(64)) {
      Addr p = cstring(ps, 5, path);
      fill(bs, 0, 64, (byte) 0x5a);
      int rc = PosixReadlinkOps.readlink(p, bs.addr(3), 16);
      boolean head = bs.getByte(0) == (byte) 0x5a && bs.getByte(2) == (byte) 0x5a;
      check("positive.nonzero-bases-no-overrun", rc == 10 && head
          && bytesEq(bs, 3, "target.txt"), "rc=" + rc + " head=" + head);
    }
  }
  private static void errnoLegs(Path dir, Path regular) {
    try (NativeSegment ps = new NativeSegment(4096);
         NativeSegment bs = new NativeSegment(64)) {
      DeviceErrno.set(4242);
      int missing = PosixReadlinkOps.readlink(
          cstring(ps, 0, dir.resolve("missing").toString()), bs.addr(0), 64);
      check("positive.missing-path-minus1-enoent", missing == -1
          && DeviceErrno.get() == 2, "rc=" + missing + " errno=" + DeviceErrno.get());
      DeviceErrno.set(4242);
      int notLink = PosixReadlinkOps.readlink(
          cstring(ps, 0, regular.toString()), bs.addr(0), 64);
      check("positive.regular-file-minus1-einval", notLink == -1
          && DeviceErrno.get() == 22, "rc=" + notLink + " errno=" + DeviceErrno.get());
    }
  }
  private static void refusalLegs(Path link) {
    String path = link.toString();
    try (NativeSegment ps = new NativeSegment(4096);
         NativeSegment bs = new NativeSegment(16)) {
      Addr p = cstring(ps, 0, path);
      fill(bs, 0, 16, (byte) 0x33);
      DeviceErrno.set(7);
      checkRefused("negative.short-buf-span", () -> PosixReadlinkOps.readlink(p, bs.addr(0), 17), "buf span");
      check("negative.refusal-errno-and-bytes-untouched", DeviceErrno.get() == 7
          && bs.getByte(0) == (byte) 0x33, "errno=" + DeviceErrno.get());
      checkRefused("negative.null-path", () -> PosixReadlinkOps.readlink(null, bs.addr(0), 16), "null Addr");
      checkRefused("negative.null-buf", () -> PosixReadlinkOps.readlink(p, null, 16), "null Addr");
      checkRefused("negative.nulladdr-path", () -> PosixReadlinkOps.readlink(Addr.nullAddr(), bs.addr(0), 16), "native Addr");
      checkRefused("negative.static-path", () -> PosixReadlinkOps.readlink(
          Addr.staticBytes(path.getBytes(StandardCharsets.UTF_8)), bs.addr(0), 16), "native Addr");
      checkRefused("negative.negative-bufsize", () -> PosixReadlinkOps.readlink(p, bs.addr(0), -1L), "bufsiz");
    }
    try (NativeSegment ps = new NativeSegment(8);
         NativeSegment bs = new NativeSegment(16)) {
      fill(ps, 0, 8, (byte) 'a');
      checkRefused("negative.unterminated-path", () -> PosixReadlinkOps.readlink(ps.addr(0), bs.addr(0), 16), "not NUL-terminated");
    }
    try (NativeSegment ps = new NativeSegment(4096)) {
      Addr p = cstring(ps, 0, path);
      NativeSegment ro = NativeSegment.readOnlyBytes(new byte[16]);
      checkRefused("negative.read-only-buf", () -> PosixReadlinkOps.readlink(p, Addr.nativeAddr(ro, 0), 16), "read-only");
    }
    try (NativeSegment ps = new NativeSegment(4096)) {
      Addr p = cstring(ps, 0, path);
      NativeSegment dead = new NativeSegment(16);
      Addr deadBuf = dead.addr(0);
      dead.close();
      checkRefused("negative.closed-buf-owner", () -> PosixReadlinkOps.readlink(p, deadBuf, 16), "closed");
    }
  }
}
