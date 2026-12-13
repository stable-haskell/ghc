// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
/** Temp-only PosixSpawnOps triad (process59): regression pipes+wait over
 * spawnProcessFd; positive dup/inherit streams with untouched out cells;
 * negative flags/env/group/close/bad-fd refusals, spawn failure, and
 * malformed spans. Only /bin/sh exit children, no network. */
public final class PosixSpawn59Check {
  private PosixSpawn59Check() {}
  private static void check(boolean ok, String msg) {
    if (!ok) throw new AssertionError("FAIL: " + msg);
  }
  private static void expectRefuse(String msg, Runnable body) {
    try { body.run(); } catch (IllegalStateException e) {
      check(e.getMessage() != null && e.getMessage().contains("REFUSED"), msg + ": REFUSED");
      return;
    }
    throw new AssertionError("FAIL: " + msg + ": expected refusal");
  }
  private static final class CString implements AutoCloseable {
    final NativeSegment seg; final Addr addr;
    CString(String s) {
      byte[] b = s.getBytes(StandardCharsets.UTF_8);
      seg = new NativeSegment(b.length + 1L);
      for (int i = 0; i < b.length; i++) seg.setByte(i, b[i]);
      addr = seg.addr(0L);
    }
    @Override public void close() { seg.close(); }
  }
  private static final class Fixture implements AutoCloseable {
    final List<CString> strs = new ArrayList<>();
    final NativeSegment argvSeg; final Addr argv;
    final NativeSegment outSeg = new NativeSegment(12L);
    final NativeSegment failedSeg = new NativeSegment(8L);
    Fixture(String... items) {
      for (String s : items) strs.add(new CString(s));
      argvSeg = new NativeSegment((items.length + 1L) * 8L);
      argv = argvSeg.addr(0L);
      for (int i = 0; i < items.length; i++) {
        OffAddrPointerOps.writeAddrOff(argv, i, strs.get(i).addr);
      }
      OffAddrPointerOps.writeAddrOff(argv, items.length, Addr.nullAddr());
      for (int s = 0; s < 3; s++) outSeg.setInt(s * 4L, -99);
      failedSeg.setLong(0L, 0x5BADL);
    }
    int outFd(int s) { return outSeg.getInt(s * 4L); }
    long failedPtr() { return failedSeg.getLong(0L); }
    int spawn(long in, long out, long err) { return call(argv, in, out, err, 0L); }
    int call(Addr av, long in, long outF, long err, long flags) {
      return PosixSpawnOps.runInteractiveProcess(av, Addr.nullAddr(), Addr.nullAddr(),
          in, outF, err, outSeg.addr(0L), outSeg.addr(4L), outSeg.addr(8L),
          Addr.nullAddr(), Addr.nullAddr(), flags, failedSeg.addr(0L));
    }
    @Override public void close() {
      argvSeg.close(); outSeg.close(); failedSeg.close();
      strs.forEach(CString::close);
    }
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    PosixTermOps.selectNativeProfile();
    SignalTerminal.selectNativeProfile();
    runTriad();
    System.out.println("PosixSpawn59Check: PASS (regression + positive + negative)");
  }
  private static void runTriad() {
    // Regression/positive: all-pipe spawn of /bin/sh, output + exit 7.
    try (Fixture f = new Fixture("/bin/sh", "-c", "printf hi; exit 7")) {
      int h = f.spawn(-1L, -1L, -1L);
      check(h > 0, "pipe spawn handle > 0 rc=" + h + " errno=" + DeviceErrno.get() + " phase=" + (h > 0 ? "ok" : CStringOps.decodeCString(f.failedSeg.addr(0L).readAddrOff(0L))));
      check(f.failedPtr() == 0L, "failedDoing cleared on success");
      check(f.outFd(0) >= 0 && f.outFd(1) >= 0 && f.outFd(2) >= 0, "parent ends published");
      check(PosixFdOps.close(f.outFd(0)) == 0, "close stdin write end");
      NativeSegment buf = new NativeSegment(16L);
      try {
        StringBuilder got = new StringBuilder();
        long n;
        while ((n = PosixFdOps.read(f.outFd(1), buf.addr(0L), 16L)) > 0) {
          for (long i = 0; i < n; i++) got.append((char) buf.getByte(i));
        }
        check(got.toString().equals("hi"), "stdout pipe bytes, got '" + got + "'");
      } finally { buf.close(); }
      check(DirectoryAndProcessOps.waitForProcess(h) == 7, "exit code 7 reaped");
      check(PosixFdOps.close(f.outFd(1)) == 0, "close stdout read end");
      check(PosixFdOps.close(f.outFd(2)) == 0, "close stderr read end");
    }
    // Positive: inherit fds (0,1,2); out cells untouched like C FINALISE.
    try (Fixture f = new Fixture("/bin/sh", "-c", "exit 3")) {
      int h = f.spawn(0L, 1L, 2L);
      check(h > 0, "inherit spawn handle > 0");
      check(f.outFd(0) == -99 && f.outFd(1) == -99 && f.outFd(2) == -99, "out cells untouched");
      check(DirectoryAndProcessOps.waitForProcess(h) == 3, "exit code 3 reaped");
    }
    // Negative: unsupported features refuse -1/EINVAL with failedDoing set.
    try (Fixture f = new Fixture("/bin/sh", "-c", "exit 0")) {
      check(f.call(f.argv, -1L, -1L, -1L, 1L) == -1, "flags refused");
      check(CStringOps.decodeCString(f.failedSeg.addr(0L).readAddrOff(0L))
          .equals("runInteractiveProcess: unsupported flags"), "failedDoing retains the reason");
      check(DeviceErrno.get() == 22 && f.failedPtr() != 0L, "flags EINVAL + failedDoing");
      check(f.outFd(0) == -99, "no pipe published on flags refusal");
      int env = PosixSpawnOps.runInteractiveProcess(f.argv, Addr.nullAddr(), f.argv,
          -1L, -1L, -1L, f.outSeg.addr(0L), f.outSeg.addr(4L), f.outSeg.addr(8L),
          Addr.nullAddr(), Addr.nullAddr(), 0L, f.failedSeg.addr(0L));
      check(env == -1 && DeviceErrno.get() == 22, "env refused EINVAL");
      int grp = PosixSpawnOps.runInteractiveProcess(f.argv, Addr.nullAddr(), Addr.nullAddr(),
          -1L, -1L, -1L, f.outSeg.addr(0L), f.outSeg.addr(4L), f.outSeg.addr(8L),
          f.argv, Addr.nullAddr(), 0L, f.failedSeg.addr(0L));
      check(grp == -1 && DeviceErrno.get() == 22, "childGroup refused EINVAL");
      check(f.spawn(-2L, -1L, -1L) == -1 && DeviceErrno.get() == 22, "close stream refused EINVAL");
      check(f.spawn(-3L, -1L, -1L) == -1 && DeviceErrno.get() == 9, "bad fd refused EBADF");
    }
    // Negative: missing program publishes ENOENT, no out cells written.
    try (Fixture f = new Fixture("/nonexistent-prog-process59")) {
      check(f.spawn(-1L, -1L, -1L) == -1, "missing program refused");
      check(DeviceErrno.get() == 2, "ENOENT published, got " + DeviceErrno.get());
      check(f.failedPtr() != 0L && f.outFd(1) == -99, "failedDoing set, out untouched");
    }
    // Negative: malformed spans refuse loudly before any spawn.
    try (Fixture f = new Fixture("/bin/sh", "-c", "exit 0")) {
      expectRefuse("static argv array", () -> f.call(Addr.staticBytes(new byte[24]), -1L, -1L, -1L, 0L));
      expectRefuse("null failedDoing", () -> PosixSpawnOps.runInteractiveProcess(
          f.argv, Addr.nullAddr(), Addr.nullAddr(), -1L, -1L, -1L,
          f.outSeg.addr(0L), f.outSeg.addr(4L), f.outSeg.addr(8L),
          Addr.nullAddr(), Addr.nullAddr(), 0L, Addr.nullAddr()));
      NativeSegment shortArr = new NativeSegment(8L);
      try {
        OffAddrPointerOps.writeAddrOff(shortArr.addr(0L), 0L, f.strs.get(0).addr);
        expectRefuse("unterminated argv array", () -> f.call(shortArr.addr(0L), -1L, -1L, -1L, 0L));
      } finally { shortArr.close(); }
    }
  }
}
