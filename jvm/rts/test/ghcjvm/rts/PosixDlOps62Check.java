// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.concurrent.locks.LockSupport;

/** {@link PosixDlOps} checks (slot dlops62): restricted loader legs
 * queue on the safe lane; only approved libraries load; only registered opaque handles resolve; dlerror is captured on the operating thread into fiber-owned state. Temp segment only. */
public final class PosixDlOps62Check {
  private PosixDlOps62Check() {}
  private static int passed, failed;
  private static Scheduler s;
  private static NativeSegment seg;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    PosixDlOps.selectNativeProfile();
    s = new Scheduler(1);
    seg = new NativeSegment(4096);
    try {
      run("regression.unapproved-path", PosixDlOps62Check::unapprovedPath);
      run("positive.approved-open-dlsym-close", PosixDlOps62Check::approvedOpen);
      run("positive.sentinel-values", PosixDlOps62Check::sentinelValues);
      run("negative.forged-handle", PosixDlOps62Check::forgedHandle);
      run("negative.missing-symbol", PosixDlOps62Check::missingSymbol);
      run("negative.approved-shape", PosixDlOps62Check::approvedShape);
    } finally { seg.close(); s.shutdown(); }
    System.out.println("dlops62 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static boolean darwin() { return PosixLibcLookup.isDarwinOs(System.getProperty("os.name", "")); }
  private static Fiber parkable() { Fiber f = s.newFiber(0); f.next = ContinueResume.frame(); return f; }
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
      }
      if (c == null) {
        req(System.nanoTime() - deadline < 0L, "no completion in 5s");
        LockSupport.parkNanos(5_000_000L);
      }
    }
    req(c.token() == f.waitToken, "token mismatch");
    synchronized (RtsLock.LOCK) { s.caps.get(0).drainInbox(); }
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
  private static void unapprovedPath() {
    Fiber f = parkable();
    MessageSafeIoComplete c = await(f,
        PosixDlOps.dlopenSafe(f, strAt(0, "/tmp/not-approved.so"), 1L));
    req(c.result() == -1L, "unapproved result=" + c.result());
    String err = CStringOps.decodeCString(PosixDlOps.dlerror(f));
    req(err.contains("not approved"), "dlerror text=" + err);
    req(PosixDlOps.dlerror(f).equals(Addr.nullAddr()), "dlerror not cleared");
  }
  private static void approvedOpen() {
    Fiber f = parkable();
    Addr handle = openApproved(f);
    try {
      Addr sym = PosixDlOps.dlsym(parkable(), handle, strAt(512, "strlen"));
      req(!sym.equals(Addr.nullAddr()), "strlen resolved to NULL");
      req(sym.profile() == Addr.Profile.NATIVE, "strlen profile=" + sym.profile());
    } finally {
      Fiber fc = parkable();
      MessageSafeIoComplete cc = await(fc, PosixDlOps.dlcloseSafe(fc, handle));
      req(cc.result() == 0L && cc.failureText() == null, "close c=" + cc);
    }
    boolean refused = false;
    try {
      PosixDlOps.dlsym(parkable(), handle, strAt(512, "strlen"));
    } catch (IllegalStateException e) {
      refused = e.getMessage().startsWith("REFUSED:");
    }
    req(refused, "closed handle still resolved");
  }
  private static void sentinelValues() {
    String os = System.getProperty("os.name", "");
    req(PosixDlOps.rtldNextValueFor(os) == -1L, "RTLD_NEXT value");
    req(PosixDlOps.rtldDefaultValueFor(os) == (darwin() ? -2L : 0L), "RTLD_DEFAULT value");
    req(!PosixDlOps.rtldNext().equals(PosixDlOps.rtldDefault()), "sentinels alias");
  }
  private static void forgedHandle() {
    NativeSegment fake = new NativeSegment(8);
    try {
      boolean refused = false;
      try {
        PosixDlOps.dlsym(parkable(), fake.addr(0), strAt(512, "strlen"));
      } catch (IllegalStateException e) {
        refused = e.getMessage().startsWith("REFUSED:");
      }
      req(refused, "forged handle resolved");
      Fiber f = parkable();
      req(PosixDlOps.dlcloseSafe(f, fake.addr(0)) == Abi.FAULT
          && f.faultMessage().startsWith("REFUSED:"), "forged close not refused");
      req(PosixDlOps.dlcloseSafe(parkable(), PosixDlOps.rtldNext()) == Abi.FAULT,
          "sentinel close not refused");
      req(PosixDlOps.dlcloseSafe(parkable(), Addr.nullAddr()) == Abi.FAULT,
          "null close not refused");
    } finally {
      fake.close();
    }
  }
  private static void missingSymbol() {
    Addr handle = openApproved(parkable());
    try {
      Fiber f = parkable();
      Addr sym = PosixDlOps.dlsym(f, handle,
          strAt(512, "ghc_dlops62_no_such_symbol"));
      req(sym.equals(Addr.nullAddr()), "missing symbol=" + sym);
      String err = CStringOps.decodeCString(PosixDlOps.dlerror(f));
      req(err.contains("ghc_dlops62_no_such_symbol"), "dlerror text=" + err);
    } finally {
      Fiber fc = parkable();
      await(fc, PosixDlOps.dlcloseSafe(fc, handle));
    }
  }
  private static void approvedShape() {
    for (String ok : new String[] {"libc.so.6", "libSystem.B.dylib"})
      req(PosixDlOps.isApprovedLibrary(ok), ok);
    for (String bad : new String[] {"/tmp/libc.so.6", "../libc.so.6", "./libc.so.6", "", "libevil.so"})
      req(!PosixDlOps.isApprovedLibrary(bad), bad);
    req(!PosixDlOps.isApprovedLibrary(null), "null approved");
  }
}
