// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.nio.file.attribute.PosixFilePermission;
import java.util.*;
/** W304 triad: POSIX dir/identity/userdb/uname/pid/session/temp errno+permission semantics vs upstream C. */
public final class PosixIdentityW304Check {
  private PosixIdentityW304Check() {}
  static int failures;
  static void ck(String n, boolean ok) { System.out.println((ok ? "ok " : "FAIL ") + n); if (!ok) failures++; }
  static void ck(String n, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + n + " [" + detail + "]"); if (!ok) failures++; }
  static NativeSegment seg(String s) {
    byte[] b = s.getBytes(StandardCharsets.UTF_8);
    NativeSegment g = new NativeSegment(b.length + 1L);
    for (int i = 0; i < b.length; i++) g.setByte(i, b[i]);
    g.setByte(b.length, (byte) 0); return g;
  }
  static String readCstr(NativeSegment g, long off) {
    StringBuilder sb = new StringBuilder();
    for (long i = off; i < g.byteSize(); i++) { byte b = g.getByte(i); if (b == 0) break; sb.append((char) (b & 0xff)); }
    return sb.toString();
  }
  static boolean refuses(Runnable r) {
    try { r.run(); return false; } catch (IllegalStateException e) { return e.getMessage() != null && e.getMessage().startsWith("REFUSED"); }
  }
  static boolean darwin() { String o = System.getProperty("os.name", ""); return o.contains("Mac") || o.contains("darwin") || o.contains("Darwin"); }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    Path dir = Files.createTempDirectory("w304");
    try { run(dir); } finally { deleteTree(dir); }
    System.out.println("failures=" + failures);
    if (failures != 0) System.exit(1);
    System.out.println("PosixIdentityW304Check: PASS (regression + positive + negative)");
  }
  static void run(Path dir) throws Exception {
    // ---- readdir EOF / closedir errno + idempotency refusal ----
    {
      Files.createFile(dir.resolve("a.txt"));
      NativeSegment out = new NativeSegment(8L);
      Addr d;
      try (NativeSegment p = seg(dir.toString())) { d = PosixDirOps.opendir(p.addr(0L)); }
      ck("pos-opendir", d != Addr.nullAddr());
      int rc;
      do { DeviceErrno.set(0); rc = PosixDirOps.readdir(d, out.addr(0L)); } while (rc == 0 && out.addr(0L).readAddrOff(0L) != Addr.nullAddr() && PosixDirOps.liveDirentCountForTest() == 0);
      // drain any live dirents then hit EOF explicitly
      while (out.addr(0L).readAddrOff(0L) != Addr.nullAddr()) { PosixDirOps.freeDirent(out.addr(0L).readAddrOff(0L)); DeviceErrno.set(0); PosixDirOps.readdir(d, out.addr(0L)); }
      int eofRc = darwin() ? 0 : -1;
      DeviceErrno.set(0);
      int erc = PosixDirOps.readdir(d, out.addr(0L));
      ck("reg-readdir-eof-null-errno0", erc == eofRc && out.addr(0L).readAddrOff(0L) == Addr.nullAddr() && DeviceErrno.get() == 0,
          "erc=" + erc + " errno=" + DeviceErrno.get());
      DeviceErrno.set(4242);
      ck("neg-double-closedir-refused-errno-preserved",
          PosixDirOps.closedir(d) == 0 && DeviceErrno.get() == 4242 && refuses(() -> PosixDirOps.closedir(d)) && DeviceErrno.get() == 4242,
          "errno=" + DeviceErrno.get());
      try (NativeSegment bad = seg(dir.resolve("nope").toString())) {
        DeviceErrno.set(0); Addr n = PosixDirOps.opendir(bad.addr(0L));
        ck("neg-opendir-enoent", n == Addr.nullAddr() && DeviceErrno.get() == 2, "errno=" + DeviceErrno.get());
      }
      out.close();
    }
    // ---- mkstemp/mkdtemp permissions + template refusals ----
    {
      Path f;
      try (NativeSegment t = seg(dir.resolve("tmpXXXXXX").toString())) {
        int fd = PosixTempOps.mkstemp(t.addr(0L));
        f = Path.of(readCstr(t, 0));
        ck("pos-mkstemp-mode0600", fd >= 0 && Files.isRegularFile(f)
            && Files.getPosixFilePermissions(f).equals(EnumSet.of(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE)),
            f + " " + (Files.exists(f) ? Files.getPosixFilePermissions(f) : "?"));
        if (fd >= 0) PosixFdOps.close(fd);
      }
      try (NativeSegment t = seg(dir.resolve("dXXXXXX").toString())) {
        Addr r = PosixTempOps.mkdtemp(t.addr(0L));
        Path dd = Path.of(readCstr(t, 0));
        ck("pos-mkdtemp-mode0700", r.owner == t.addr(0L).owner && r.token == 0L && Files.isDirectory(dd)
            && Files.getPosixFilePermissions(dd).equals(EnumSet.of(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE, PosixFilePermission.OWNER_EXECUTE)),
            dd + " " + (Files.exists(dd) ? Files.getPosixFilePermissions(dd) : "?"));
      }
      try (NativeSegment t = seg(dir.resolve("sXXXXXX.dat").toString())) {
        int fd = PosixTempOps.mkstemps(t.addr(0L), 4L);
        String nm = readCstr(t, 0);
        ck("pos-mkstemps-suffix", fd >= 0 && nm.endsWith(".dat") && Files.exists(Path.of(nm)), nm);
        if (fd >= 0) PosixFdOps.close(fd);
      }
      DeviceErrno.set(4242);
      boolean noX = false, nul = false;
      try (NativeSegment t = seg(dir.resolve("plain").toString())) { noX = refuses(() -> PosixTempOps.mkstemp(t.addr(0L))); }
      try (NativeSegment t = new NativeSegment(10L)) {
        t.setByte(0, (byte) 'a'); t.setByte(1, (byte) 'b'); t.setByte(2, (byte) 0);
        for (int i = 3; i < 9; i++) t.setByte(i, (byte) 'X');
        t.setByte(9, (byte) 0); nul = refuses(() -> PosixTempOps.mkstemp(t.addr(0L))); }
      ck("neg-temp-noX-embeddedNUL", noX && nul && DeviceErrno.get() == 4242 && !Files.exists(dir.resolve("plain")), "errno=" + DeviceErrno.get());
      try (NativeSegment t = seg(dir.resolve("missing").resolve("tXXXXXX").toString())) {
        DeviceErrno.set(0); int fd = PosixTempOps.mkstemp(t.addr(0L));
        ck("neg-mkstemp-enoent", fd == -1 && DeviceErrno.get() == 2, "fd=" + fd + " errno=" + DeviceErrno.get());
      }
      // relative template resolves in cwd (POSIX), then clean up
      try (NativeSegment t = seg("w304relXXXXXX")) {
        int fd = PosixTempOps.mkstemp(t.addr(0L));
        String nm = readCstr(t, 0); Path rel = Path.of(nm);
        boolean ok = fd >= 0 && Files.exists(rel);
        if (fd >= 0) PosixFdOps.close(fd);
        Files.deleteIfExists(rel);
        ck("pos-mkstemp-relative", ok, nm);
      }
    }
    // ---- getpwuid_r/getgrgid_r ERANGE retry + notfound ----
    {
      NativeSegment g = new NativeSegment(16384);
      try {
        PosixUserDbOps.UserDbJob small = job(g, PosixUserDbOps.Kind.PWUID, PosixIdentityOps.getuid(), null, 8L);
        long r1;
        try { r1 = small.run(); } finally { small.release(); }
        ck("reg-pwuid-erange", r1 == 34L, "rc=" + r1);
        PosixUserDbOps.UserDbJob big = job(g, PosixUserDbOps.Kind.PWUID, PosixIdentityOps.getuid(), null, 4096L);
        long r2;
        try { r2 = big.run(); } finally { big.release(); }
        Addr res = g.addr(8192L).readAddrOff(0L);
        ck("pos-pwuid-retry-found", r2 == 0L && res != null && res.profile() == Addr.Profile.NATIVE && res.token == 1024L
            && (g.getInt(1024L + 16L) & 0xFFFF_FFFFL) == PosixIdentityOps.getuid(), "rc=" + r2);
        PosixUserDbOps.UserDbJob nf = job(g, PosixUserDbOps.Kind.PWUID, 0x3FFF_FFFFL, null, 4096L);
        long r3;
        try { r3 = nf.run(); } finally { nf.release(); }
        ck("pos-pwuid-notfound-null", r3 == 0L && g.addr(8192L).readAddrOff(0L) == Addr.nullAddr(), "rc=" + r3);
        PosixUserDbOps.UserDbJob gs = job(g, PosixUserDbOps.Kind.GRGID, PosixIdentityOps.getgid(), null, 8L);
        long r4;
        try { r4 = gs.run(); } finally { gs.release(); }
        ck("reg-grgid-erange", r4 == 34L, "rc=" + r4);
      } finally { g.close(); }
    }
    // ---- uname fields + short-span refusal ----
    {
      long sz = unameSize();
      NativeSegment u = new NativeSegment(sz);
      try {
        ck("pos-uname-rc0", PosixUnameOps.uname(u.addr(0L)) == 0);
        String sys = readCstr(u, 0);
        long fs = PosixUnameOps.layout().fieldSize;
        String node = readCstr(u, fs), mach = readCstr(u, fs * 4);
        String wantSys = darwin() ? "Darwin" : "Linux";
        ck("pos-uname-fields", wantSys.equals(sys) && !node.isEmpty() && !mach.isEmpty(), sys + "/" + node + "/" + mach);
      } finally { u.close(); }
      NativeSegment s16 = new NativeSegment(16L);
      try {
        DeviceErrno.set(4242);
        ck("neg-uname-short-refused", refuses(() -> PosixUnameOps.uname(s16.addr(0L))) && DeviceErrno.get() == 4242);
      } finally { s16.close(); }
    }
    // ---- getgroups count=0 query vs fill ----
    {
      DeviceErrno.set(4242);
      int n0 = PosixGroupsOps.getgroups(0, Addr.nullAddr());
      ck("pos-getgroups-count0", n0 >= 0 && DeviceErrno.get() == 4242, "n=" + n0);
      NativeSegment span = new NativeSegment(64L);
      try {
        int n0s = PosixGroupsOps.getgroups(0, span.addr(0L));
        ck("pos-getgroups-count0-span", n0s == n0, "n0span=" + n0s);
        NativeSegment lst = new NativeSegment(Math.max(64L, (long) n0 * 4L));
        try {
          int nf = n0 == 0 ? PosixGroupsOps.getgroups(0, Addr.nullAddr()) : PosixGroupsOps.getgroups(Math.max(n0, 1), lst.addr(0L));
          ck("pos-getgroups-fill", nf >= 0 && (n0 == 0 || nf == n0), "nf=" + nf);
        } finally { lst.close(); }
      } finally { span.close(); }
      DeviceErrno.set(4242);
      ck("neg-getgroups-badsize", refuses(() -> PosixGroupsOps.getgroups(-1, Addr.nullAddr()))
          && refuses(() -> PosixGroupsOps.getgroups(4, Addr.nullAddr())) && DeviceErrno.get() == 4242);
    }
    // ---- pid / pgid / sysconf errno ----
    {
      int pid = PosixPidOps.getpid();
      ck("pos-getpid", pid > 0 && pid == (int) ProcessHandle.current().pid(), "pid=" + pid);
      int pp = PosixPidOps.getppid();
      ck("pos-getppid-agree", pp == PosixIdentityOps.getppid() && pp > 0, "ppid=" + pp);
      DeviceErrno.set(4242);
      int pg0 = PosixIdentityOps.getpgid(0);
      ck("pos-getpgid-self", pg0 > 0 && pg0 == PosixIdentityOps.getpgrp() && DeviceErrno.get() == 4242, "pgid=" + pg0);
      DeviceErrno.set(0);
      int bad = PosixIdentityOps.getpgid(-99999);
      ck("neg-getpgid-negative", bad == -1 && DeviceErrno.get() != 0, "errno=" + DeviceErrno.get());
      DeviceErrno.set(0);
      int dead = PosixIdentityOps.getpgid(999999);
      ck("neg-getpgid-esrch", dead == -1 && DeviceErrno.get() == 3, "errno=" + DeviceErrno.get());
      int name = PosixLibcLookup.scOpenMaxFor(System.getProperty("os.name", ""));
      DeviceErrno.set(4242);
      long lim = PosixIdentityOps.sysconf(name);
      ck("pos-sysconf-openmax", lim > 0 && DeviceErrno.get() == 4242, "lim=" + lim);
      DeviceErrno.set(0);
      long badSc = PosixIdentityOps.sysconf(-99999);
      ck("neg-sysconf-badname", badSc == -1L && DeviceErrno.get() == 22, "errno=" + DeviceErrno.get());
      ck("pos-ids-agree", PosixIdentityOps.getuid() == PosixPidOps.getuid() && PosixIdentityOps.getgid() == PosixPidOps.getgid(), "");
    }
    // ---- ownership / credential setter errno (non-mutating ids only) ----
    {
      DeviceErrno.set(0);
      int rc = PosixOwnershipOps.fchown(99999L, 0xFFFF_FFFFL, 0xFFFF_FFFFL);
      ck("neg-fchown-badf", rc == -1 && DeviceErrno.get() == 9, "errno=" + DeviceErrno.get());
      ck("neg-credential-id-lane", refuses(() -> PosixCredentialOps.setegid(0x1_0000_0000L))
          && refuses(() -> PosixCredentialOps.setgroups(-1, Addr.nullAddr())));
      DeviceErrno.set(4242);
      int eg = PosixCredentialOps.setegid(PosixIdentityOps.getegid());
      ck("pos-setegid-noop", eg == 0 && DeviceErrno.get() == 4242, "rc=" + eg);
    }
    // ---- setsid/getsid (last: mutates this probe process's session) ----
    {
      DeviceErrno.set(0);
      int s1 = PosixSessionOps.setsid();
      boolean firstOk = s1 == PosixPidOps.getpid();
      int e1 = DeviceErrno.get();
      ck("pos-setsid-or-eperm", firstOk || (s1 == -1 && e1 == 1), "s1=" + s1 + " errno=" + e1);
      if (firstOk) {
        DeviceErrno.set(0);
        int s2 = PosixSessionOps.setsid();
        ck("neg-setsid-again-eperm", s2 == -1 && DeviceErrno.get() == 1, "s2=" + s2 + " errno=" + DeviceErrno.get());
      }
      int sid = PosixSessionOps.getsid(0);
      ck("pos-getsid-self", sid > 0 && sid == PosixSessionOps.getsid(PosixPidOps.getpid()), "sid=" + sid);
      DeviceErrno.set(0);
      int badSid = PosixSessionOps.getsid(-99999);
      ck("neg-getsid-negative", badSid == -1 && DeviceErrno.get() != 0, "errno=" + DeviceErrno.get());
      DeviceErrno.set(0);
      int deadSid = PosixSessionOps.getsid(999999);
      ck("neg-getsid-esrch", deadSid == -1 && DeviceErrno.get() == 3, "errno=" + DeviceErrno.get());
    }
  }
  static long unameSize() { return PosixUnameOps.layout().utsnameSize; }
  static PosixUserDbOps.UserDbJob job(NativeSegment g, PosixUserDbOps.Kind kind, long id, Addr name, long buflen) {
    List<NativeOpLease> leases = new ArrayList<>(4);
    leases.add(NativeOpLease.acquireSpan(g.addr(1024L), kind.structSize()));
    leases.add(NativeOpLease.acquireSpan(g.addr(2048L), buflen));
    leases.add(NativeOpLease.acquireSpan(g.addr(8192L), 8L));
    return new PosixUserDbOps.UserDbJob(kind, id, name, g.addr(1024L), g.addr(2048L), buflen, g.addr(8192L), leases, "w304check");
  }
  static void deleteTree(Path p) throws Exception {
    if (p == null || !Files.exists(p)) return;
    try (var w = Files.walk(p)) { w.sorted(Comparator.reverseOrder()).forEach(x -> {
      try { Files.deleteIfExists(x); } catch (Exception e) { throw new IllegalStateException(e); } }); }
  }
}
