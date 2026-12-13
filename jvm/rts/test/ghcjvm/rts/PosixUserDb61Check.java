// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.locks.LockSupport;
/** PosixUserDbOps checks (slot dbjava61): safe *_r legs queue via submitNative; workers run genuine libc calls. No user info is printed. */
public final class PosixUserDb61Check {
  private PosixUserDb61Check() {}
  private static final int ERANGE = 34;
  private static final long EO = 1024L, BO = 2048L, RO = 4096L, BUFLEN = 1024L;
  private static int passed, failed;
  private static Scheduler s;
  private static NativeSegment seg;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    PosixFdOps.selectNativeProfile();
    s = new Scheduler(1); seg = new NativeSegment(8192);
    try {
      run("regression.direct-pwuid-registers-pointers", PosixUserDb61Check::directPwuid);
      run("positive.direct-grgid-members", PosixUserDb61Check::directGrgid);
      run("positive.scheduler-pwnam", PosixUserDb61Check::schedulerPwnam);
      run("negative.notfound-null-result", PosixUserDb61Check::notFound);
      run("negative.erange-short-buffer", PosixUserDb61Check::erange);
      run("negative.structural-faults-release-leases", PosixUserDb61Check::structural);
      run("negative.unterminated-name-direct", PosixUserDb61Check::unterminatedName);
    } finally { seg.close(); s.shutdown(); }
    System.out.println("dbjava61 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); } catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Addr entry() { return seg.addr(EO); }
  private static Addr buf() { return seg.addr(BO); }
  private static Addr result() { return seg.addr(RO); }
  private static Addr name(String n) {
    byte[] b = n.getBytes(StandardCharsets.UTF_8);
    for (int i = 0; i < b.length; i++) seg.setByte(i, b[i]);
    seg.setByte(b.length, (byte) 0); return seg.addr(0);
  }
  private static String cstr(Addr a) {
    req(a != null && a.profile() == Addr.Profile.NATIVE, "cstr non-native");
    StringBuilder sb = new StringBuilder();
    for (long i = a.token; i < seg.byteSize(); i++) {
      byte b = seg.getByte(i);
      if (b == 0) return sb.toString();
      sb.append((char) b);
    }
    throw new AssertionError("unterminated cstr");
  }
  private static PosixUserDbOps.UserDbJob job(PosixUserDbOps.Kind kind, long id, Addr name, long buflen) {
    List<NativeOpLease> leases = new ArrayList<>(4);
    if (kind.byName()) leases.add(NativeOpLease.acquireSpan(name, seg.byteSize() - name.token));
    leases.add(NativeOpLease.acquireSpan(entry(), kind.structSize()));
    leases.add(NativeOpLease.acquireSpan(buf(), buflen)); leases.add(NativeOpLease.acquireSpan(result(), 8L));
    return new PosixUserDbOps.UserDbJob(kind, id, name, entry(), buf(), buflen, result(), leases, "check");
  }
  private static void directPwuid() {
    long uid = PosixIdentityOps.getuid(); DeviceErrno.set(77);
    PosixUserDbOps.UserDbJob j = job(PosixUserDbOps.Kind.PWUID, uid, null, BUFLEN);
    try {
      req(j.run() == 0L && DeviceErrno.get() == 77, "pwuid rc/errno-preserved");
      req(result().readAddrOff(0L) != null && result().readAddrOff(0L).owner == seg && result().readAddrOff(0L).token == EO, "caller cell has entry");
      req((seg.getInt(EO + 16L) & 0xFFFFFFFFL) == uid, "pw_uid lane");
      long gecos = System.getProperty("os.name").startsWith("Mac") ? 5L : 3L;
      Addr nm = entry().readAddrOff(0L);
      req(nm.owner == seg && nm.token >= BO && nm.token < BO + BUFLEN, "pw_name in buffer span");
      req(!cstr(nm).isEmpty() && cstr(entry().readAddrOff(gecos)) != null, "pw_name/pw_gecos readable");
      req(cstr(entry().readAddrOff(gecos + 1L)).startsWith("/") && !cstr(entry().readAddrOff(gecos + 2L)).isEmpty(), "pw_dir/pw_shell");
    } finally { j.release(); } req(NativeOpLease.leasedCount(seg) == 0, "leases released");
  }
  private static void directGrgid() {
    long gid = PosixIdentityOps.getgid();
    PosixUserDbOps.UserDbJob j = job(PosixUserDbOps.Kind.GRGID, gid, null, BUFLEN);
    try {
      req(j.run() == 0L && result().readAddrOff(0L).token == EO, "grgid rc");
      req((seg.getInt(EO + 16L) & 0xFFFFFFFFL) == gid, "gr_gid lane");
      req(!cstr(entry().readAddrOff(0L)).isEmpty(), "gr_name readable");
      Addr mem = entry().readAddrOff(3L);
      if (mem.profile() == Addr.Profile.NATIVE) {
        boolean terminated = false;
        for (int i = 0; i < 64 && !terminated; i++) {
          Addr m = mem.readAddrOff(i);
          if (m.profile() != Addr.Profile.NATIVE) terminated = true; else req(!cstr(m).isEmpty(), "member");
        }
        req(terminated, "gr_mem terminated");
      }
    } finally { j.release(); }
    req(NativeOpLease.leasedCount(seg) == 0, "leases released");
  }
  private static Fiber parkable() { Fiber f = s.newFiber(0); f.next = ContinueResume.frame(); return f; }
  private static MessageSafeIoComplete await(Fiber f) {
    long deadline = System.nanoTime() + 5_000_000_000L; MessageSafeIoComplete c = null;
    while (c == null) {
      synchronized (RtsLock.LOCK) { for (Message m : s.caps.get(0).inbox) if (m instanceof MessageSafeIoComplete x && x.target() == f) c = x; }
      if (c == null) { req(System.nanoTime() - deadline < 0L, "no completion in 5s"); LockSupport.parkNanos(5_000_000L); }
    }
    SafeIoOps.detach(s);
    synchronized (RtsLock.LOCK) { s.caps.get(0).inbox.removeIf(m -> m instanceof MessageSafeIoComplete); }
    req(NativeOpLease.leasedCount(seg) == 0, "lease stuck"); return c;
  }
  private static void schedulerPwnam() {
    PosixUserDbOps.UserDbJob j = job(PosixUserDbOps.Kind.PWUID, PosixIdentityOps.getuid(), null, BUFLEN);
    String nm;
    try { req(j.run() == 0L, "seed lookup"); nm = cstr(entry().readAddrOff(0L)); } finally { j.release(); }
    Fiber f = parkable();
    int rc = PosixUserDbOps.getpwnam_rSafe(f, name(nm), entry(), buf(), BUFLEN, result());
    req(rc == Abi.BLOCK && f.state == FiberState.BLOCKED, "parked rc=" + rc);
    MessageSafeIoComplete c = await(f);
    req(c.result() == 0L && c.failureText() == null, "completion " + c.result());
    Addr a = result().readAddrOff(0L); req(a.owner == seg && a.token == EO, "result points to entry");
    req(!cstr(entry().readAddrOff(0L)).isEmpty(), "pw_name readable after scheduler");
  }
  private static void notFound() {
    PosixUserDbOps.UserDbJob j = job(PosixUserDbOps.Kind.PWUID, 0x3FFF_FFFFL, null, BUFLEN);
    try { req(j.run() == 0L && result().readAddrOff(0L) != null && result().readAddrOff(0L).token == 0L, "not-found nullAddr"); }
    finally { j.release(); }
  }
  private static void erange() {
    PosixUserDbOps.UserDbJob j = job(PosixUserDbOps.Kind.PWUID, PosixIdentityOps.getuid(), null, 8L);
    try {
      req(j.run() == ERANGE, "doubleAllocWhileERANGE needs the positive error number");
      req(j.resultAddr() == null, "no reference result for an int32 call");
    } finally { j.release(); }
  }
  private static void structural() {
    Fiber f1 = parkable(), f2 = parkable(), f3 = parkable(), f4 = parkable();
    req(PosixUserDbOps.getpwnam_rSafe(f1, null, entry(), buf(), BUFLEN, result()) == Abi.FAULT, "null name");
    req(PosixUserDbOps.getpwuid_rSafe(f2, PosixIdentityOps.getuid(), seg.addr(seg.byteSize() - PosixUserDbOps.PASSWD_SIZE + 8L), buf(), BUFLEN, result()) == Abi.FAULT, "short entry");
    req(PosixUserDbOps.getgrgid_rSafe(f3, PosixIdentityOps.getgid(), entry(), buf(), -1L, result()) == Abi.FAULT, "negative buflen");
    req(PosixUserDbOps.getpwuid_rSafe(f4, -1L, entry(), buf(), BUFLEN, result()) == Abi.FAULT, "uid lane");
    req(f1.faultMessage().startsWith("REFUSED:") && f4.faultMessage().startsWith("REFUSED:"), "fault text"); req(f1.state != FiberState.BLOCKED && f2.state != FiberState.BLOCKED && f3.state != FiberState.BLOCKED && f4.state != FiberState.BLOCKED, "nothing parked");
    req(NativeOpLease.leasedCount(seg) == 0, "no lease leaked");
  }
  private static void unterminatedName() {
    NativeSegment own = new NativeSegment(256);
    try {
      for (long i = 0; i < own.byteSize(); i++) own.setByte(i, (byte) 'x');
      Addr nm = own.addr(0), en = own.addr(128), bf = own.addr(200), rs = own.addr(248);
      List<NativeOpLease> leases = new ArrayList<>(4);
      leases.add(NativeOpLease.acquireSpan(nm, 256L)); leases.add(NativeOpLease.acquireSpan(en, PosixUserDbOps.PASSWD_SIZE));
      leases.add(NativeOpLease.acquireSpan(bf, 48L)); leases.add(NativeOpLease.acquireSpan(rs, 8L));
      PosixUserDbOps.UserDbJob j = new PosixUserDbOps.UserDbJob(PosixUserDbOps.Kind.PWNAM, 0L, nm, en, bf, 48L, rs, leases, "check");
      boolean refused = false;
      try { j.run(); } catch (IllegalStateException e) { refused = e.getMessage().startsWith("REFUSED:"); } req(refused, "unterminated name refused"); j.release(); req(NativeOpLease.leasedCount(own) == 0, "released");
    } finally { own.close(); }
  }
}
