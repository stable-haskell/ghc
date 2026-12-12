#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w296-p04): closure-archive POSIX refusal burn-down.

Regression: __hscore_d_name, openpty, setgrent/setpwent, _NSGetEnviron,
geteuid/sysconf/getpgid, utimensat/lutimes/utime, dlopen had no RTS leg (the
spawn fd-scan even passed sysconf name 30 on both OSes). Now PosixLibcLookup
owns the pure per-OS rows and the four owned RTS classes bind them lazily
per symbol via explicit libraryLookup, never defaultLookup.
Positive (+): live ids match, getpgid/sysconf work, setgrent round-trips,
openpty opens, utimensat/utime stamp, lutimes stamps link only, dlopen loads.
Negative (-): unknown/null os probes fail closed, dead getpgid is -1, bad
utimensat flag is EINVAL, missing dlopen is 0, null out-params refuse.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/rts/src/ghcjvm/rts"; CLS = ROOT / ".build/jvm/rts"
PROBE = r"""
package ghcjvm.rts;
import java.lang.foreign.ValueLayout; import java.util.List;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.nio.file.attribute.*;
public final class W296Probe {
  static int bad;
  static void ck(String n, boolean ok) { System.out.println((ok ? "ok " : "FAIL ") + n); if (!ok) bad++; }
  static Addr pathAddr(String s) { byte[] r = s.getBytes(StandardCharsets.UTF_8);
    Addr p = MallocOps.malloc(r.length + 1L); var m = ((NativeSegment) p.owner).segment();
    for (int i = 0; i < r.length; i++) m.set(ValueLayout.JAVA_BYTE, p.token + i, r[i]);
    m.set(ValueLayout.JAVA_BYTE, p.token + r.length, (byte) 0); return p; }
  static Addr times2(long s1, long n1, long s2, long n2) { Addr p = MallocOps.malloc(32L);
    var m = ((NativeSegment) p.owner).segment();
    m.set(ValueLayout.JAVA_LONG, p.token, s1); m.set(ValueLayout.JAVA_LONG, p.token + 8, n1);
    m.set(ValueLayout.JAVA_LONG, p.token + 16, s2); m.set(ValueLayout.JAVA_LONG, p.token + 24, n2); return p; }
  static boolean refused(Runnable r) { try { r.run(); return false; }
    catch (IllegalStateException e) { return e.getMessage().startsWith("REFUSED"); } }
  public static void main(String[] a) throws Throwable {
    NativeBootstrap.selectNativeCritical();
    ck("pos-dname", PosixLibcLookup.dNameOffsetFor("Mac OS X") == 21 && PosixLibcLookup.dNameOffsetFor("Linux") == 19
        && DirectoryAndProcessOps.hscoreDName() == PosixLibcLookup.dNameOffsetFor(System.getProperty("os.name")));
    ck("pos-scopenmax-name", PosixLibcLookup.scOpenMaxFor("Darwin") == 5 && PosixLibcLookup.scOpenMaxFor("Linux") == 4
        && PosixLibcLookup.atSymlinkNofollowFor("Darwin") == 0x20 && PosixLibcLookup.atSymlinkNofollowFor("Linux") == 0x100);
    ck("pos-utime-sentinels", PosixLibcLookup.utimeNowFor("Darwin") == -1 && PosixLibcLookup.utimeOmitFor("Darwin") == -2
        && PosixLibcLookup.utimeNowFor("Linux") == (1 << 30) - 1 && PosixLibcLookup.utimeOmitFor("Linux") == (1 << 30) - 2);
    ck("pos-environ-spelling", PosixLibcLookup.environSymbolFor("Mac OS X").equals("_NSGetEnviron")
        && PosixLibcLookup.environIsFunctionFor("Darwin") && PosixLibcLookup.environSymbolFor("Linux").equals("environ")
        && !PosixLibcLookup.environIsFunctionFor("Linux"));
    ck("pos-pty-dlopen-rows", PosixLibcLookup.ptyCandidatesFor("Darwin").equals(List.of("/usr/lib/libSystem.B.dylib"))
        && PosixLibcLookup.ptyCandidatesFor("Linux").get(0).endsWith("libutil.so.1")
        && PosixLibcLookup.dlopenCandidatesFor("Linux").get(0).endsWith("libdl.so.2")
        && PosixLibcLookup.nixSiblingsFrom(List.of("/nix/store/abc123-glibc-2.42/lib/libc.so.6", "/lib64/libc.so.6"), "libutil.so.1").equals(List.of("/nix/store/abc123-glibc-2.42/lib/libutil.so.1")) && PosixLibcLookup.nixSiblingsFrom(null, "x").isEmpty());
    ck("neg-unknown-os-closed", PosixLibcLookup.dNameOffsetFor("Windows") == -1 && PosixLibcLookup.scOpenMaxFor(null) == -1
        && PosixLibcLookup.atSymlinkNofollowFor("") == -1 && PosixLibcLookup.environSymbolFor("Plan9").isEmpty()
        && PosixLibcLookup.ptyCandidatesFor(null).isEmpty() && PosixLibcLookup.dlopenCandidatesFor("Windows").isEmpty());
    ck("pos-ids", PosixPidOps.geteuid() == PosixPidOps.getuid() && PosixPidOps.getegid() == PosixPidOps.getgid()
        && PosixPidOps.geteuid() >= 0 && PosixPidOps.checkedId(-1) == 4294967295L);
    System.out.println("ids=" + PosixPidOps.getuid() + "," + PosixPidOps.geteuid() + "," + PosixPidOps.getgid() + "," + PosixPidOps.getegid());
    long pgid = PosixPidOps.getpgid(0L);
    ck("pos-getpgid", pgid > 0 && pgid == PosixPidOps.getpgid(PosixPidOps.getpid()));
    System.out.println("pgid=" + pgid + " pid=" + PosixPidOps.getpid());
    ck("pos-sysconf-openmax", PosixPidOps.sysconfOpenMax() > 0);     ck("pos-grent-pwent", PosixPidOps.setgrent() == 0 && PosixPidOps.setpwent() == 0
        && PosixPidOps.endgrent() == 0 && PosixPidOps.endpwent() == 0);
    ck("neg-getpgid-dead", PosixPidOps.getpgid(999999999L) == -1L); ck("neg-getpgid-lane", refused(() -> PosixPidOps.getpgid(3000000000L)));
    Addr env = DirectoryAndProcessOps.nsGetEnviron(); ck("pos-nsgetenviron", env != null && env.profile() == Addr.Profile.NATIVE);
    Path dir = Files.createTempDirectory("w296"); Path f = dir.resolve("t.dat"); Files.write(f, new byte[] {1});
    Addr pa = pathAddr(f.toString()); Addr tm = times2(1000000000L, 123L, 1000000000L, 456L);
    ck("pos-utimensat", PosixFdOps.utimensat(-100L, pa, tm, 0L) == 0
        && Files.readAttributes(f, BasicFileAttributes.class).lastModifiedTime().toMillis() == 1000000000000L);
    ck("neg-utimensat-flag", PosixFdOps.utimensat(-100L, pa, tm, 1L) == -1 && DeviceErrno.get() == DeviceErrno.EINVAL);
    ck("pos-utime-null", PosixFdOps.utime(pa, Addr.nullAddr()) == 0 && PosixFdOps.utimensat(-100L, pa, null, 0L) == 0);
    Path tgt = dir.resolve("tgt.dat"); Files.write(tgt, new byte[] {2}); Path lnk = dir.resolve("lnk"); Files.createSymbolicLink(lnk, tgt);
    ck("pos-lutimes-setup", DirectoryAndProcessOps.utimensatPath(tgt.toString(), 900000000000000000L, 900000000000000000L, true) == 0);
    ck("pos-lutimes", PosixFdOps.lutimes(pathAddr(lnk.toString()), tm) == 0
        && Files.readAttributes(tgt, BasicFileAttributes.class).lastModifiedTime().toMillis() == 900000000000L
        && Files.readAttributes(lnk, BasicFileAttributes.class, LinkOption.NOFOLLOW_LINKS).lastModifiedTime().toMillis() == 1000000000000L);
    ck("pos-lutimespath", DirectoryAndProcessOps.lutimesPath(lnk.toString(), 1100000000000000000L, 1100000000000000000L) == 0
        && Files.readAttributes(lnk, BasicFileAttributes.class, LinkOption.NOFOLLOW_LINKS).lastModifiedTime().toMillis() == 1100000000000L);
    ck("neg-lutimespath-missing", DirectoryAndProcessOps.lutimesPath(dir.resolve("nope").toString(), 0L, 0L) == -1);
    Addr mfd = MallocOps.malloc(4L); Addr sfd = MallocOps.malloc(4L);
    int orc = PosixTermOps.openpty(mfd, sfd, Addr.nullAddr(), Addr.nullAddr(), Addr.nullAddr());
    var mm = ((NativeSegment) mfd.owner).segment(); var sm = ((NativeSegment) sfd.owner).segment();
    int mf = mm.get(ValueLayout.JAVA_INT, mfd.token); int sf = sm.get(ValueLayout.JAVA_INT, sfd.token);
    ck("pos-openpty", orc == 0 && mf >= 0 && sf >= 0 && mf != sf);
    if (orc == 0) { PosixFdOps.close(mf); PosixFdOps.close(sf); }
    ck("neg-openpty-null-out", refused(() -> PosixTermOps.openpty(Addr.nullAddr(), sfd, null, null, null)));
    long handle = 0L;
    for (String cand : PosixLibcLookup.dlopenCandidates()) { handle = PosixFdOps.dlopen(pathAddr(cand), 1L); if (handle != 0L) break; }
    ck("pos-dlopen", handle != 0L);
    ck("neg-dlopen-missing", PosixFdOps.dlopen(pathAddr("/nonexistent-w296.so"), 1L) == 0L && DeviceErrno.get() != 0);
    ck("neg-dlopen-null", refused(() -> PosixFdOps.dlopen(Addr.nullAddr(), 1L)));
    if (bad != 0) { System.out.println("w296-probe FAIL " + bad); System.exit(1); }
    System.out.println("w296-probe PASS");
  }
}
"""
def _jdk() -> Path:
    home = os.environ.get("JAVA_HOME", "")
    if home and (Path(home) / "bin/java").is_file():
        return Path(home) / "bin/java"
    store = sorted(Path("/nix/store").glob("*temurin-bin-25*"))
    if store:
        return store[-1] / "bin/java"
    if shutil.which("java"):
        return Path(shutil.which("java"))
    raise unittest.SkipTest("no Temurin 25 JDK found")
class W296(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (CLS / "ghcjvm/rts/PosixPidOps.class").is_file():
            raise unittest.SkipTest("RTS classes absent; build RTS first (make rts-build-fast)")
        tmp = Path(tempfile.mkdtemp(prefix="w296-")); src = tmp / "W296Probe.java"; src.write_text(PROBE, encoding="utf-8")
        cls.out = _run_jar(src)
        p = subprocess.run([str(_jdk()), "--enable-native-access=ALL-UNNAMED", "-cp", f"{cls.out}:{CLS}:{ROOT}/.build/deps/bcprov-jdk18on-1.83.jar", "ghcjvm.rts.W296Probe"], capture_output=True, text=True, timeout=180, check=False)
        cls.stdout, cls.rc = p.stdout, p.returncode
    def test_regression_legs_exist_no_literal_sysconf30(self) -> None:
        need = {"PosixPidOps.java": ["geteuid", "getpgid", "sysconfOpenMax", "setgrent", "setpwent"],
                "PosixFdOps.java": ["utimensat", "lutimes", "utime(", "dlopen("],
                "PosixTermOps.java": ["openpty("], "DirectoryAndProcessOps.java": ["hscoreDName", "nsGetEnviron", "lutimesPath"]}
        for name, syms in need.items():
            text = (SRC / name).read_text(encoding="utf-8")
            for s in syms: self.assertIn(s, text, f"{name}:{s}")
        self.assertNotIn("invokeExact(30)", (SRC / "DirectoryAndProcessOps.java").read_text(encoding="utf-8"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_live_legs(self) -> None:
        self.assertEqual(self.rc, 0, self.stdout[-1500:])
        for leg in ("pos-dname", "pos-ids", "pos-getpgid", "pos-sysconf-openmax", "pos-grent-pwent", "pos-nsgetenviron", "pos-utimensat", "pos-lutimes", "pos-openpty", "pos-dlopen"):
            self.assertIn(f"ok {leg}", self.stdout)
        ids = [ln.split("=", 1)[1].split(",") for ln in self.stdout.splitlines() if ln.startswith("ids=")][0]
        self.assertEqual([int(x) for x in ids], [os.getuid(), os.geteuid(), os.getgid(), os.getegid()])
    def test_negative_fail_closed(self) -> None:
        for leg in ("neg-unknown-os-closed", "neg-getpgid-dead", "neg-getpgid-lane", "neg-utimensat-flag", "neg-dlopen-missing", "neg-dlopen-null", "neg-openpty-null-out"):
            self.assertIn(f"ok {leg}", self.stdout)
def _run_jar(src: Path) -> str:
    return str(cached_javac([src], classpath=[CLS], javac_bin=str(_jdk().parent / "javac"), timeout_s=300))
if __name__ == "__main__":
    unittest.main()
