// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

/** W309 triad for PosixReadlink/Cwd/Groups, WaitStatus/ProcessWait and DlOps guards. */
public final class PosixCredWaitW309Check {
  private PosixCredWaitW309Check() {}
  private static int failures;
  private static Scheduler sched;

  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg);
    if (!ok) failures++;
  }
  private interface Body { void run() throws Throwable; }
  private static boolean refused(Body b, String needle) {
    try { b.run(); return false; }
    catch (Throwable e) {
      return e.getMessage() != null && e.getMessage().contains(needle);
    }
  }
  private static Addr cstr(NativeSegment seg, long off, String s) {
    byte[] b = s.getBytes(StandardCharsets.UTF_8);
    for (int i = 0; i < b.length; i++) seg.setByte(off + i, b[i]);
    seg.setByte(off + b.length, (byte) 0);
    return seg.addr(off);
  }
  private static String readCstr(NativeSegment seg, long off) {
    StringBuilder sb = new StringBuilder();
    for (long i = off; seg.getByte(i) != 0; i++) sb.append((char) seg.getByte(i));
    return sb.toString();
  }
  private static Fiber fiber() {
    Fiber f = sched.newFiber(0);
    f.next = ContinueResume.frame();
    return f;
  }

  public static void main(String[] args) throws Throwable {
    PosixFdOps.selectNativeProfile();
    PosixDlOps.selectNativeProfile();
    sched = new Scheduler(1);
    try {
      readlinkLegs();
      cwdLegs();
      groupsLegs();
      waitStatusLegs();
      processWaitLegs();
      dlLegs();
    } finally {
      sched.shutdown();
    }
    if (failures != 0) { System.out.println("w309 FAIL " + failures); System.exit(1); }
    System.out.println("PosixCredWaitW309Check: ok");
  }

  private static void readlinkLegs() throws Throwable {
    Path dir = Files.createTempDirectory("w309rl");
    Path link = dir.resolve("link");
    Files.createSymbolicLink(link, Path.of("some-target.txt"));
    String target = "some-target.txt";
    try (NativeSegment pathSeg = new NativeSegment(4096);
         NativeSegment bufSeg = new NativeSegment(4096)) {
      Addr p = cstr(pathSeg, 0, link.toString());
      for (int i = 0; i < 64; i++) bufSeg.setByte(i, (byte) 0x5a);
      DeviceErrno.set(4242);
      int rc = PosixReadlinkOps.readlink(p, bufSeg.addr(0), 64L);
      check("pos-readlink-full", rc == target.length() && DeviceErrno.get() == 4242
          && new String(bufSegBytes(bufSeg, rc)).equals(target));
      // POSIX: no NUL is written; sentinel byte after the count survives.
      check("pos-readlink-no-nul-written", bufSeg.getByte(rc) == (byte) 0x5a);
      int shortRc = PosixReadlinkOps.readlink(p, bufSeg.addr(128), 4L);
      check("pos-readlink-truncates-at-bufsize", shortRc == 4
          && new String(bufSegBytesAt(bufSeg, 128, 4)).equals("some"));
      DeviceErrno.set(7);
      check("reg-readlink-bufsize-int32-lane",
          refused(() -> PosixReadlinkOps.readlink(p, bufSeg.addr(0), 2147483648L), "int32")
          && DeviceErrno.get() == 7);
      check("neg-readlink-negative-bufsize",
          refused(() -> PosixReadlinkOps.readlink(p, bufSeg.addr(0), -1L), "bufsiz"));
      check("neg-readlink-short-span",
          refused(() -> PosixReadlinkOps.readlink(p, bufSeg.addr(4090), 64L), "buf span"));
      check("neg-readlink-null-path",
          refused(() -> PosixReadlinkOps.readlink(null, bufSeg.addr(0), 16L), "null Addr"));
      check("neg-readlink-nulladdr-path",
          refused(() -> PosixReadlinkOps.readlink(Addr.nullAddr(), bufSeg.addr(0), 16L), "native"));
      try (NativeSegment noNul = new NativeSegment(16)) {
        for (int i = 0; i < 16; i++) noNul.setByte(i, (byte) 'x');
        check("neg-readlink-unterminated-path",
            refused(() -> PosixReadlinkOps.readlink(noNul.addr(0), bufSeg.addr(0), 16L),
                "not NUL-terminated"));
      }
      NativeSegment ro = NativeSegment.readOnlyBytes(new byte[64]);
      check("neg-readlink-readonly-buf",
          refused(() -> PosixReadlinkOps.readlink(p, ro.addr(0), 16L), "read-only"));
    }
  }
  private static byte[] bufSegBytes(NativeSegment seg, int n) { return bufSegBytesAt(seg, 0, n); }
  private static byte[] bufSegBytesAt(NativeSegment seg, long off, int n) {
    byte[] b = new byte[n];
    for (int i = 0; i < n; i++) b[i] = seg.getByte(off + i);
    return b;
  }

  private static void cwdLegs() {
    try (NativeSegment seg = new NativeSegment(4096)) {
      Addr buf = seg.addr(0);
      DeviceErrno.set(4242);
      Addr ok = PosixCwdOps.getcwd(buf, 4096L);
      String cwd = readCstr(seg, 0);
      check("pos-getcwd-fit", ok == buf && cwd.startsWith("/") && DeviceErrno.get() == 4242);
      DeviceErrno.set(4242);
      Addr small = PosixCwdOps.getcwd(buf, cwd.length());
      check("reg-getcwd-erange-nulladdr", small == Addr.nullAddr() && DeviceErrno.get() == 34);
      Addr zero = PosixCwdOps.getcwd(buf, 0L);
      check("neg-getcwd-zero-size", zero == Addr.nullAddr()
          && DeviceErrno.get() == DeviceErrno.EINVAL);
      DeviceErrno.set(7);
      check("neg-getcwd-overspan",
          refused(() -> PosixCwdOps.getcwd(buf, 8192L), "exceeds buffer span")
          && DeviceErrno.get() == 7);
      check("neg-getcwd-hotbit-size",
          refused(() -> PosixCwdOps.getcwd(buf, -1L), "exceeds buffer span"));
      check("neg-getcwd-null-buf", refused(() -> PosixCwdOps.getcwd(null, 16L), "null Addr"));
      check("neg-getcwd-nulladdr-buf",
          refused(() -> PosixCwdOps.getcwd(Addr.nullAddr(), 0L), "native Addr"));
      NativeSegment ro = NativeSegment.readOnlyBytes(new byte[64]);
      check("neg-getcwd-readonly-buf",
          refused(() -> PosixCwdOps.getcwd(ro.addr(0), 64L), "read-only"));
    }
  }

  private static void groupsLegs() {
    int n = PosixGroupsOps.getgroups(0, Addr.nullAddr());
    check("pos-getgroups-sizing", n >= 0);
    try (NativeSegment seg = new NativeSegment(4096)) {
      int m = PosixGroupsOps.getgroups(Math.max(n, 1), seg.addr(0));
      check("pos-getgroups-fill", m == Math.max(n, 0) || n == 0);
      DeviceErrno.set(7);
      check("neg-getgroups-negative-size",
          refused(() -> PosixGroupsOps.getgroups(-1, Addr.nullAddr()), "negative")
          && DeviceErrno.get() == 7);
      check("neg-getgroups-intmax-span",
          refused(() -> PosixGroupsOps.getgroups(Integer.MAX_VALUE, seg.addr(0)), "outside"));
      check("neg-getgroups-misaligned",
          refused(() -> PosixGroupsOps.getgroups(1, seg.addr(1)), "aligned"));
      check("neg-getgroups-null-list-positive",
          refused(() -> PosixGroupsOps.getgroups(1, Addr.nullAddr()), "native Addr"));
      NativeSegment ro = NativeSegment.readOnlyBytes(new byte[64]);
      check("neg-getgroups-readonly",
          refused(() -> PosixGroupsOps.getgroups(1, ro.addr(0)), "read-only"));
      NativeSegment dead = new NativeSegment(64);
      Addr deadAddr = dead.addr(0);
      dead.close();
      check("neg-getgroups-closed-owner",
          refused(() -> PosixGroupsOps.getgroups(1, deadAddr), "closed"));
    }
  }

  private static void waitStatusLegs() {
    for (boolean d : new boolean[] {true, false}) {
      String p = d ? "darwin" : "linux";
      check("pos-wait-" + p + "-exited", WaitStatusOps.wifExitedOn(d, 0x300) == 1
          && WaitStatusOps.wExitStatusOn(d, 0x300) == 3
          && WaitStatusOps.wifSignaledOn(d, 0x300) == 0);
      check("pos-wait-" + p + "-signaled-core", WaitStatusOps.wifSignaledOn(d, 0x89) == 1
          && WaitStatusOps.wTermSigOn(d, 0x89) == 9
          && WaitStatusOps.wCoreDumpOn(d, 0x89) == 128
          && WaitStatusOps.wifExitedOn(d, 0x89) == 0);
      check("pos-wait-" + p + "-stopped20", WaitStatusOps.wifStoppedOn(d, 0x147f) == 1
          && WaitStatusOps.wStopSigOn(d, 0x147f) == 20
          && WaitStatusOps.wifSignaledOn(d, 0x147f) == 0);
    }
    check("pos-wait-darwin-continued-not-stopped",
        WaitStatusOps.wifStoppedOn(true, 0x137f) == 0);
    check("pos-wait-linux-continued-not-stopped",
        WaitStatusOps.wifStoppedOn(false, 0xffff) == 0
        && WaitStatusOps.wifSignaledOn(false, 0xffff) == 0
        && WaitStatusOps.wifExitedOn(false, 0xffff) == 0);
    check("neg-wait-unknown-os",
        refused(() -> WaitStatusOps.darwinFor("Windows 11"), "REFUSED"));
    boolean nullRefused = false;
    try { WaitStatusOps.darwinFor(null); }
    catch (IllegalArgumentException e) { nullRefused = true; }
    check("neg-wait-null-os", nullRefused);
  }

  private static void processWaitLegs() {
    Fiber f = fiber();
    DeviceErrno.set(4242);
    int rc = ProcessWaitOps.waitpid(f, 0L, Addr.nullAddr(), 0L);
    check("neg-waitpid-selector-einval", rc == Abi.CONTINUE && f.w[0] == -1
        && DeviceErrno.get() == DeviceErrno.EINVAL);
    rc = ProcessWaitOps.waitpid(f, 5L, Addr.nullAddr(), 0x40L);
    check("neg-waitpid-badopt-einval", rc == Abi.CONTINUE && f.w[0] == -1
        && DeviceErrno.get() == DeviceErrno.EINVAL);
    rc = ProcessWaitOps.waitpid(f, 1L << 33, Addr.nullAddr(), 0L);
    check("neg-waitpid-pid-lane-einval", rc == Abi.CONTINUE && f.w[0] == -1
        && DeviceErrno.get() == DeviceErrno.EINVAL);
    rc = ProcessWaitOps.waitForProcess(f, 0L, Addr.nullAddr());
    check("neg-waitforprocess-handle-ebadf", rc == Abi.CONTINUE && f.w[0] == -1
        && DeviceErrno.get() == DeviceErrno.EBADF);
  }

  private static void dlLegs() {
    Fiber f = fiber();
    DeviceErrno.set(4242);
    Addr sym = PosixDlOps.dlsym(f, Addr.nullAddr(), Addr.nullAddr());
    check("reg-dlsym-null-symbol-ordinary-null", sym == Addr.nullAddr()
        && DeviceErrno.get() == DeviceErrno.EINVAL);
    String err = CStringOps.decodeCString(PosixDlOps.dlerror(f));
    check("pos-dlsym-null-symbol-dlerror", err.contains("NULL symbol"));
    Addr sym2 = PosixDlOps.dlsym(f, Addr.nullAddr(), null);
    check("reg-dlsym-java-null-symbol", sym2 == Addr.nullAddr());
    try (NativeSegment seg = new NativeSegment(4096)) {
      Addr symName = cstr(seg, 0, "strlen");
      NativeSegment fake = new NativeSegment(8);
      check("neg-dlsym-forged-handle",
          refused(() -> PosixDlOps.dlsym(fiber(), fake.addr(0), symName), "REFUSED"));
      fake.close();
      NativeSegment dead = new NativeSegment(8);
      Addr deadAddr = dead.addr(0);
      dead.close();
      check("neg-dlsym-closed-handle",
          refused(() -> PosixDlOps.dlsym(fiber(), deadAddr, symName), "REFUSED"));
      Fiber fc = fiber();
      check("neg-dlclose-null-fault",
          PosixDlOps.dlcloseSafe(fc, Addr.nullAddr()) == Abi.FAULT);
    }
  }
}
