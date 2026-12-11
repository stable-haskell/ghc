#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w286-p01): __hscore_open/__hscore_stat/lstat/access/umask/pipe/creat/chmod.
Regression: legs absent pre-fix. (+): real FFM round-trips. (-): null/wide/short/unterm/readonly refuse."""
from __future__ import annotations
import os, shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
PROBE = r"""
package ghcjvm.rts;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.*;
public final class W286P01Check {
  static int failures;
  static void check(String n, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + n); if (!ok) failures++;
  }
  static final List<Object> KEPT = new ArrayList<>();
  static Addr path(String s) {
    byte[] b = s.getBytes(StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(b.length + 1L); KEPT.add(seg);
    seg.segment().asSlice(0, b.length).copyFrom(MemorySegment.ofArray(b));
    return seg.addr(0);
  }
  static Addr buf(long n) { NativeSegment s = new NativeSegment(n); KEPT.add(s); return s.addr(0); }
  static void refused(String n, Runnable r) {
    try { r.run(); check(n, false); }
    catch (IllegalStateException e) { check(n, e.getMessage() != null && e.getMessage().contains("REFUSED")); }
    catch (Throwable t) { check(n + " wrong:" + t, false); }
  }
  static int perm(String p) throws Exception {
    int m = 0; for (java.nio.file.attribute.PosixFilePermission x : Files.getPosixFilePermissions(Path.of(p))) m |= switch (x) {
      case OWNER_READ -> 0400; case OWNER_WRITE -> 0200; case OWNER_EXECUTE -> 0100;
      case GROUP_READ -> 0040; case GROUP_WRITE -> 0020; case GROUP_EXECUTE -> 0010;
      case OTHERS_READ -> 0004; case OTHERS_WRITE -> 0002; case OTHERS_EXECUTE -> 0001; };
    return m;
  }
  public static void main(String[] a) throws Exception {
    PosixFdOps.selectNativeProfile();
    Path dir = Files.createTempDirectory("w286p01-");
    String f = dir.resolve("t.txt").toString();
    int cfd = PosixFdOps.creat(path(f), 0600L);
    check("creat-fd", cfd >= 0); check("creat-mode", perm(f) == 0600);
    check("creat-close", PosixFdOps.close(cfd) == 0);
    check("access-ok", PosixFdOps.access(path(f), PosixOpenFlags.F_OK) == 0
        && PosixFdOps.access(path(f), PosixOpenFlags.R_OK) == 0);
    check("access-missing-neg", PosixFdOps.access(path(f + ".no"), 0L) == -1 && DeviceErrno.get() == 2);
    check("chmod-ok", PosixFdOps.chmod(path(f), 0640L) == 0 && perm(f) == 0640);
    check("chmod-missing-neg", PosixFdOps.chmod(path(f + ".no"), 0640L) == -1);
    Addr sb = buf(PosixTermOps.statStructSize());
    check("stat-reg", PosixFdOps.stat(path(f), sb) == 0
        && PosixStatFieldsOps.sIsReg(PosixTermOps.statMode(sb)) == 1
        && (PosixTermOps.statMode(sb) & 0777) == 0640);
    check("stat-missing-neg", PosixFdOps.stat(path(f + ".no"), sb) == -1 && DeviceErrno.get() == 2);
    Files.createSymbolicLink(dir.resolve("lnk"), Path.of("t.txt"));
    Addr lb = buf(PosixTermOps.statStructSize());
    check("lstat-link", PosixFdOps.lstat(path(dir.resolve("lnk").toString()), lb) == 0
        && PosixStatFieldsOps.sIsLnk(PosixTermOps.statMode(lb)) == 1);
    check("stat-follows", PosixFdOps.stat(path(dir.resolve("lnk").toString()), lb) == 0
        && PosixStatFieldsOps.sIsReg(PosixTermOps.statMode(lb)) == 1);
    Addr pb = buf(8L);
    check("pipe-ok", PosixFdOps.pipe(pb) == 0);
    NativeSegment pseg = (NativeSegment) pb.owner;
    int rfd = pseg.segment().get(ValueLayout.JAVA_INT, pb.token);
    int wfd = pseg.segment().get(ValueLayout.JAVA_INT, pb.token + 4);
    byte[] xy = "xy".getBytes(StandardCharsets.UTF_8);
    NativeSegment wseg = new NativeSegment(2L); KEPT.add(wseg);
    wseg.segment().copyFrom(MemorySegment.ofArray(xy));
    check("pipe-roundtrip", PosixFdOps.write(wfd, wseg.addr(0), 2L) == 2L
        && PosixFdOps.read(rfd, wseg.addr(0), 2L) == 2L
        && wseg.segment().get(ValueLayout.JAVA_BYTE, 0L) == 'x');
    check("pipe-close", PosixFdOps.close(rfd) == 0 && PosixFdOps.close(wfd) == 0);
    long prev = PosixFdOps.umask(0022L);
    check("umask-set", prev >= 0 && PosixFdOps.umask(prev) == 0022L);
    String tf = dir.resolve("temp1").toString();
    long flags = (long) (PosixOpenFlags.O_RDWR | PosixOpenFlags.O_CREAT | PosixOpenFlags.O_EXCL);
    int ofd = PosixFdOps.open(path(tf), flags, 0600L);
    check("open-temp-excl", ofd >= 0); PosixFdOps.close(ofd);
    check("open-temp-exists-neg", PosixFdOps.open(path(tf), flags, 0600L) == -1 && DeviceErrno.get() == 17);
    check("const-access-modes", PosixOpenFlags.constantFor("Mac OS X", "R_OK") == 4
        && PosixOpenFlags.constantFor("Linux", "F_OK") == 0 && PosixOpenFlags.W_OK == 2 && PosixOpenFlags.X_OK == 1);
    refused("neg-stat-null-path", () -> PosixFdOps.stat(null, sb));
    refused("neg-stat-short-buf", () -> PosixFdOps.stat(path(f), buf(16L)));
    refused("neg-stat-readonly-buf", () -> PosixFdOps.stat(path(f), NativeSegment.readOnlyBytes(new byte[144]).addr(0)));
    refused("neg-access-wide-mode", () -> PosixFdOps.access(path(f), 1L << 32));
    refused("neg-chmod-wide-mode", () -> PosixFdOps.chmod(path(f), -(1L << 32)));
    refused("neg-creat-wide-mode", () -> PosixFdOps.creat(path(f + "x"), 1L << 32));
    refused("neg-umask-wide", () -> PosixFdOps.umask(1L << 32));
    refused("neg-pipe-short-buf", () -> PosixFdOps.pipe(buf(4L)));
    Addr unterminated = buf(3L);
    ((NativeSegment) unterminated.owner).segment().copyFrom(MemorySegment.ofArray(new byte[] {'a', 'b', 'c'}));
    refused("neg-access-no-nul", () -> PosixFdOps.access(unterminated, 0L));
    System.out.println(failures == 0 ? "W286-ALL-OK" : "FAILURES=" + failures);
    if (failures != 0) System.exit(1);
  }
}
"""
PINS = (("PosixFdOps.java", "public static int stat(Addr path, Addr buf)"),
        ("PosixFdOps.java", "public static int lstat(Addr path, Addr buf)"),
        ("PosixFdOps.java", "public static int access(Addr path, long mode)"),
        ("PosixFdOps.java", "public static int umask(long mask)"),
        ("PosixFdOps.java", "public static int pipe(Addr fds)"),
        ("PosixFdOps.java", "public static int creat(Addr path, long mode)"),
        ("PosixFdOps.java", "public static int chmod(Addr path, long mode)"),
        ("PosixOpenFlags.java", "public static int constantFor(String osName, String name)"),
        ("PosixStatFieldsOps.java", "public static int sIsLnk(long mode)"))
LEGS = ("creat-fd", "creat-mode", "creat-close", "access-ok", "access-missing-neg", "chmod-ok",
        "chmod-missing-neg", "stat-reg", "stat-missing-neg", "lstat-link", "stat-follows",
        "pipe-ok", "pipe-roundtrip", "pipe-close", "umask-set", "open-temp-excl",
        "open-temp-exists-neg", "const-access-modes", "neg-stat-null-path", "neg-stat-short-buf", "neg-stat-readonly-buf", "neg-access-wide-mode", "neg-chmod-wide-mode", "neg-creat-wide-mode", "neg-umask-wide", "neg-pipe-short-buf", "neg-access-no-nul")
def _env() -> dict[str, str]:
    bad = ("TOKEN", "SECRET", "PASSWORD", "PRIVATE", "CREDENTIAL", "AUTH")
    return {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in bad)} | {"LC_ALL": "C"}
class W286P01Triad(unittest.TestCase):
    def test_regression_pins_present(self) -> None:
        for name, pin in PINS:
            self.assertIn(pin, (RTS / name).read_text(encoding="utf-8"), f"{name}: {pin}")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_probe_legs(self) -> None:
        src_dir = ROOT / ".build" / "w286-p01-probe" / "ghcjvm" / "rts"
        src_dir.mkdir(parents=True, exist_ok=True)
        src = src_dir / "W286P01Check.java"
        src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([src, RTS / "PosixFdOps.java"],
                               extra_flags=("-Xlint:all", "-Werror", "--source-path", str(ROOT / "jvm" / "rts" / "src")))
        java = str(Path(os.environ["JAVA_HOME"]) / "bin" / "java") if os.environ.get("JAVA_HOME") else shutil.which("java")
        if not java: self.skipTest("no java")
        proc = subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-cp", str(classes), "ghcjvm.rts.W286P01Check"],
                              cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for leg in LEGS:
            with self.subTest(leg=leg): self.assertIn("ok " + leg, proc.stdout)
        self.assertIn("W286-ALL-OK", proc.stdout)
if __name__ == "__main__": unittest.main()
