// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.concurrent.locks.LockSupport;

/** PosixDlOps dlfix65 triad: opaque dlsym labels, absolute pinning,
 * checked flags, ordinary -1 double-close, auto-scope dlerror copies. */
public final class PosixDlOpsDlfix65Check {
  private PosixDlOpsDlfix65Check() {}
  private static int passed, failed;
  private static Scheduler s;
  private static NativeSegment seg;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    PosixDlOps.selectNativeProfile();
    s = new Scheduler(1);
    seg = new NativeSegment(4096);
    try {
      run("regression.system-symbol-refused", PosixDlOpsDlfix65Check::systemRefused);
      run("positive.strlen-token-opaque", PosixDlOpsDlfix65Check::strlenToken);
      run("positive.pinned-absolute-and-flags", PosixDlOpsDlfix65Check::pinnedAndFlags);
      run("negative.bad-flags", PosixDlOpsDlfix65Check::badFlags);
      run("regression.double-close-sequential", PosixDlOpsDlfix65Check::doubleClose);
      run("negative.concurrent-double-close", PosixDlOpsDlfix65Check::concurrentClose);
      run("negative.dlerror-capture-lifetime", PosixDlOpsDlfix65Check::errorLifetime);
    } finally { seg.close(); s.shutdown(); }
    System.out.println("dlfix65 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static boolean darwin() { return PosixLibcLookup.isDarwinOs(System.getProperty("os.name", "")); }
  private static Fiber parkable() { Fiber f = s.newFiber(0); req(s.takeNext(s.caps.get(0)) == f, "initial dispatch"); f.state = FiberState.RUNNING; f.next = ContinueResume.frame(); return f; }
  private static Addr strAt(long off, String text) {
    byte[] b = text.getBytes(StandardCharsets.UTF_8);
    req(off + b.length + 1 <= 4096, "string over segment");
    for (int i = 0; i < b.length; i++) seg.setByte(off + i, b[i]);
    seg.setByte(off + b.length, (byte) 0);
    return seg.addr(off);
  }
  private static String approvedName() { return darwin() ? "libSystem.B.dylib" : "libc.so.6"; }
  private static MessageSafeIoComplete await(Fiber f, int rc) {
    req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
    long deadline = System.nanoTime() + 5_000_000_000L;
    MessageSafeIoComplete c = null;
    while (c == null) {
      synchronized (RtsLock.LOCK) {
        for (Message m : s.caps.get(0).inbox)
          if (m instanceof MessageSafeIoComplete x && x.target() == f) c = x;
        if (c != null) s.caps.get(0).inbox.remove(c);
      }
      if (c == null) {
        req(System.nanoTime() - deadline < 0L, "no completion in 5s");
        LockSupport.parkNanos(5_000_000L);
      }
    }
    req(c.token() == f.waitToken, "token mismatch");
    s.applyInboxMessage(s.caps.get(0), c); req(s.takeNext(s.caps.get(0)) == f, "wake"); f.state = FiberState.RUNNING;
    req(f.faultMessage() == null, "fiber faulted: " + f.faultMessage());
    return c;
  }
  private static Addr opened(MessageSafeIoComplete c, Fiber f) {
    req(c.result() == 0L, "open result=" + c.result());
    Object staged = f.readHandoffRef0();
    req(staged instanceof Addr, "staged ref=" + staged);
    return (Addr) staged;
  }
  private static Addr openApproved(Fiber f) {
    return opened(await(f, PosixDlOps.dlopenSafe(f, strAt(0, approvedName()), 1L)), f);
  }
  private static void closeOk(Addr h) { Fiber f = parkable();
    req(await(f, PosixDlOps.dlcloseSafe(f, h)).result() == 0L, "close not 0"); }
  private static void systemRefused() {
    Addr handle = openApproved(parkable());
    try {
      Fiber f = parkable();
      Addr sym = PosixDlOps.dlsym(f, handle, strAt(512, "system"));
      req(sym.equals(Addr.nullAddr()), "system resolved: " + sym);
      String err = CStringOps.decodeCString(PosixDlOps.dlerror(f));
      req(err.contains("system") && err.contains("not approved"), "dlerror=" + err);
      Fiber g = parkable();
      Addr viaDefault = PosixDlOps.dlsym(g, PosixDlOps.rtldDefault(), strAt(512, "popen"));
      req(viaDefault.equals(Addr.nullAddr()), "popen via RTLD_DEFAULT resolved");
    } finally { closeOk(handle); }
  }
  private static void strlenToken() {
    Addr handle = openApproved(parkable());
    try {
      Addr sym = PosixDlOps.dlsym(parkable(), handle, strAt(512, "strlen"));
      req(!sym.equals(Addr.nullAddr()), "strlen resolved to NULL");
      req(CStringOps.decodeCString(sym).isEmpty(), "token leaked native bytes");
      req(PosixDlOps.dlcloseSafe(parkable(), sym) == Abi.FAULT, "token closed as handle");
    } finally { closeOk(handle); }
  }
  private static void pinnedAndFlags() {
    java.util.List<String> pins = PosixDlOps.pinnedPathsFor(approvedName());
    req(!pins.isEmpty(), "no pinned provider for basename");
    for (String p : pins)
      req(p.startsWith("/") && p.endsWith("/" + approvedName()), "unpinned/bad path: " + p);
    req(PosixDlOps.pinnedPathsFor("/tmp/libc.so.6").isEmpty()
        && PosixDlOps.pinnedPathsFor("../libc.so.6").isEmpty(), "unpinned path pinned");
    String os = System.getProperty("os.name", "");
    req(PosixDlOps.isApprovedFlags(0, os) && PosixDlOps.isApprovedFlags(1, os), "good flags refused");
    req(!PosixDlOps.isApprovedFlags(3, os) && !PosixDlOps.isApprovedFlags(0x10000, os)
        && !PosixDlOps.isApprovedFlags(-1, os), "bad flags approved");
    req(PosixDlOps.isApprovedSymbol("strlen") && !PosixDlOps.isApprovedSymbol("system"), "symbol approval");
  }
  private static void badFlags() {
    Fiber f = parkable();
    MessageSafeIoComplete c = await(f,
        PosixDlOps.dlopenSafe(f, strAt(0, approvedName()), 0x10000L));
    req(c.result() == -1L, "bad-flags result=" + c.result());
    String err = CStringOps.decodeCString(PosixDlOps.dlerror(f));
    req(err.contains("flags"), "dlerror=" + err);
  }
  private static void doubleClose() {
    Addr handle = openApproved(parkable());
    closeOk(handle);
    Fiber f = parkable();
    MessageSafeIoComplete c = await(f, PosixDlOps.dlcloseSafe(f, handle));
    req(c.result() == -1L, "second close result=" + c.result());
    String err = CStringOps.decodeCString(PosixDlOps.dlerror(f));
    req(err.contains("already closed"), "dlerror=" + err);
  }
  private static void concurrentClose() {
    Addr handle = openApproved(parkable());
    Fiber a = parkable();
    Fiber b = parkable();
    int ra = PosixDlOps.dlcloseSafe(a, handle);
    int rb = PosixDlOps.dlcloseSafe(b, handle);
    long xa = await(a, ra).result();
    long xb = await(b, rb).result();
    req((xa == 0L && xb == -1L) || (xa == -1L && xb == 0L), "race results " + xa + "," + xb);
  }
  private static void errorLifetime() {
    Fiber f = parkable();
    for (int i = 0; i < 3; i++) {
      MessageSafeIoComplete c = await(f,
          PosixDlOps.dlopenSafe(f, strAt(0, "/tmp/not-approved.so"), 1L));
      req(c.result() == -1L, "capture " + i + " result=" + c.result());
      String err = CStringOps.decodeCString(PosixDlOps.dlerror(f));
      req(err.contains("not approved"), "capture " + i + " text=" + err);
      req(PosixDlOps.dlerror(f).equals(Addr.nullAddr()), "dlerror not cleared");
    }
  }
}
