// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.concurrent.locks.LockSupport;
/** Safe realpath checks (path56), mirroring {@link SafeIoCheck}: regression
 * (safe row queues off-capability), positive NATIVE/STATIC resolution into
 * the caller buffer, negative errno + structural FAULT triad. */
public final class SafeRealpath56Check {
  private SafeRealpath56Check() {}
  private static int total = 0, failed = 0;
  private static void check(String n, boolean c, String d) {
    total++; if (c) { System.out.println("ok " + n); }
    else { failed++; System.out.println("FAIL " + n + " :: " + d); }
  }
  private static Fiber parkable(Fiber f) { f.next = ContinueResume.frame(); return f; }
  private static int laneSize() { synchronized (RtsLock.LOCK) { return SafeIoOps.LANE.requests.size(); } }
  private static MessageSafeIoComplete findMsg(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      for (Message m : s.caps.get(0).inbox) {
        if (m instanceof MessageSafeIoComplete c && c.target() == f) { return c; }
      }
      return null;
    }
  }
  private static MessageSafeIoComplete awaitMsg(Scheduler s, Fiber f) {
    long end = System.nanoTime() + 5_000_000_000L;
    for (;;) {
      MessageSafeIoComplete c = findMsg(s, f);
      if (c != null || System.nanoTime() - end >= 0L) { return c; }
      LockSupport.parkNanos(5_000_000L);
    }
  }
  private static Object staged(Fiber f) { return f.parkR0 != null ? f.parkR0 : f.r[0]; }
  private static void finish(Scheduler s) {
    SafeIoOps.detach(s);
    synchronized (RtsLock.LOCK) { s.caps.get(0).inbox.removeIf(m -> m instanceof MessageSafeIoComplete); }
    check("lane.empty", laneSize() == 0, "lane=" + laneSize());
  }
  private static NativeSegment cseg(String s) {
    NativeSegment seg = new NativeSegment(s.length() + 1);
    byte[] b = (s + "\0").getBytes(StandardCharsets.UTF_8);
    for (int i = 0; i < b.length; i++) { seg.setByte(i, b[i]); }
    return seg;
  }
  private static String segStr(NativeSegment seg, int n) {
    byte[] b = new byte[n];
    for (int i = 0; i < n; i++) { b[i] = seg.getByte(i); }
    String s = new String(b, StandardCharsets.UTF_8);
    int z = s.indexOf('\0');
    return z < 0 ? s : s.substring(0, z);
  }
  private static void positive(Path file, String want, boolean statik) {
    String tag = statik ? "staticpath" : "nativepath";
    Scheduler s = new Scheduler(1);
    NativeSegment buf = new NativeSegment(4096);
    NativeSegment pseg = statik ? null : cseg(file.toString());
    try {
      Addr path = statik ? Addr.staticBytes((file.toString() + "\0").getBytes(StandardCharsets.UTF_8)) : pseg.addr(0);
      Addr bufAddr = buf.addr(0);
      Fiber f = parkable(s.newFiber(0));
      int rc = SafeIoOps.realpathSafe(f, path, bufAddr);
      check(tag + ".blocks", rc == Abi.BLOCK, "rc=" + rc);
      check(tag + ".parked-edge", f.waitToken instanceof WaitEdge e && e.kind == WaitEdge.Kind.FD_WRITE && e.resource == SafeIoOps.LANE, "token=" + f.waitToken);
      MessageSafeIoComplete c = awaitMsg(s, f);
      check(tag + ".completes", c != null && c.result() == 0L && c.errno() == 0 && c.failureText() == null, c == null ? "none" : "result=" + c.result());
      check(tag + ".addr-slot0", staged(f) == bufAddr, "staged=" + staged(f));
      check(tag + ".bytes", segStr(buf, 4096).equals(want), segStr(buf, 4096));
      check(tag + ".leases", NativeOpLease.leasedCount(buf) == 0 && (pseg == null || NativeOpLease.leasedCount(pseg) == 0), "stuck");
      finish(s);
    } finally {
      buf.close();
      if (pseg != null) { pseg.close(); }
      s.shutdown();
    }
  }
  private static void errnoCase(String tag, Addr path, int bufSize, int wantErrno, NativeSegment pseg) {
    Scheduler s = new Scheduler(1);
    NativeSegment buf = new NativeSegment(bufSize);
    try {
      Fiber f = parkable(s.newFiber(0));
      int rc = SafeIoOps.realpathSafe(f, path, buf.addr(0));
      check(tag + ".blocks", rc == Abi.BLOCK, "rc=" + rc);
      MessageSafeIoComplete c = awaitMsg(s, f);
      check(tag + ".errno", c != null && c.result() == -1L && c.errno() == wantErrno && c.failureText() == null, c == null ? "none" : "result=" + c.result() + " errno=" + c.errno());
      check(tag + ".addr-null", staged(f) == Addr.nullAddr(), "staged=" + staged(f));
      check(tag + ".leases", NativeOpLease.leasedCount(buf) == 0 && (pseg == null || NativeOpLease.leasedCount(pseg) == 0), "stuck");
      finish(s);
    } finally {
      buf.close();
      if (pseg != null) { pseg.close(); }
      s.shutdown();
    }
  }
  private static void faultCase(String name, Fiber f, int rc, NativeSegment seg) {
    String msg = f.faultMessage();
    check(name + ".fault", rc == Abi.FAULT && msg != null && msg.startsWith("REFUSED:"), "rc=" + rc + " msg=" + msg); check(name + ".no-park", f.state != FiberState.BLOCKED && f.blockedOn == null, "state=" + f.state);
    check(name + ".no-lease", seg == null || NativeOpLease.leasedCount(seg) == 0, "stuck");
  }
  private static void runAll() throws Throwable {
    Path dir = Files.createTempDirectory("safe-realpath56");
    Path file = dir.resolve("leaf.txt");
    Files.createFile(file);
    try {
      String want = file.toRealPath().toString();
      positive(file, want, false);
      positive(file, want, true);
      NativeSegment missing = cseg(dir + "/missing-safe-realpath56");
      errnoCase("err.missing", missing.addr(0), 4096, 2, missing);
      missing.close();
      NativeSegment empty = cseg("");
      errnoCase("err.empty", empty.addr(0), 4096, DeviceErrno.EINVAL, empty);
      empty.close();
      NativeSegment p2 = cseg(file.toString());
      errnoCase("err.smallbuf", p2.addr(0), 8, 34, p2);
      p2.close();
      Scheduler s = new Scheduler(1);
      NativeSegment buf = new NativeSegment(64);
      NativeSegment pseg = cseg(file.toString());
      try {
        Addr bufAddr = buf.addr(0);
        Addr pathAddr = pseg.addr(0);
        Fiber f1 = parkable(s.newFiber(0));
        faultCase("struct.null-buf", f1, SafeIoOps.realpathSafe(f1, pathAddr, null), buf);
        Fiber f2 = parkable(s.newFiber(0));
        faultCase("struct.pure-path", f2, SafeIoOps.realpathSafe(f2, Addr.nullAddr(), bufAddr), buf);
        NativeSegment ro = NativeSegment.readOnlyCString(new byte[] {1, 2, 3, 4});
        Fiber f3 = parkable(s.newFiber(0));
        faultCase("struct.readonly-buf", f3, SafeIoOps.realpathSafe(f3, pathAddr, ro.addr(0)), ro);
        // readOnlyCString is borrowed storage.
        boolean npe = false;
        try { SafeIoOps.realpathSafe(null, pathAddr, bufAddr); }
        catch (NullPointerException e) { npe = true; }
        check("struct.null-fiber-npe", npe, "accepted null fiber");
        finish(s);
      } finally {
        buf.close();
        pseg.close();
        s.shutdown();
      }
    } finally {
      Files.deleteIfExists(file);
      Files.deleteIfExists(dir);
    }
    System.out.println("SafeRealpath56Check: " + (total - failed) + "/" + total + " ok");
    if (failed != 0) { throw new AssertionError(failed + " failures"); }
  }
  public static void main(String[] args) throws Throwable { runAll(); }
}
