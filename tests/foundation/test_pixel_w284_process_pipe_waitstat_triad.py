#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w284-s1b): process003/006/009/T251 + fileStatus.
Defects: exitValue() merges exit(128+n) with signal death; ignored
SIGHUP/SIGINT leak across exec; posix_spawn children inherit every
non-CLOEXEC fd (leaked pipe ends block EOF); NIO unix stat need not
bit-match pinned GHC struct-stat layouts. Fix: posix_spawnp with
addclose all fds>=3, SETSIGDEF all signals (Darwin 4/8, glibc 1/2),
empty mask; own waitpid via PosixPidOps.decodeWaitStatus; fstatat
struct-stat fileStatus. Regression: exit143==143 AND sigterm==-15;
ignored-HUP parent child dies -1. Positive: codes/terminate/poll,
pipe cat EOF, child fd list free of sentinel fds, cwd+env spawns,
fileStatus==NIO unix oracle. Negative: unknown/bad-fd/decode/file
refusals fail closed."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"; SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.lang.foreign.*; import java.nio.charset.StandardCharsets;
import java.nio.file.*; import java.util.*;
public final class W284Probe {
  static int failures;
  static void ck(String n, boolean ok) { System.out.println((ok?"ok ":"FAIL ")+n); if(!ok) failures++; }
  @SuppressWarnings("restricted") static java.lang.invoke.MethodHandle down(String n, FunctionDescriptor d) {
    return java.lang.foreign.Linker.nativeLinker().downcallHandle(java.lang.foreign.Linker.nativeLinker().defaultLookup().find(n).orElseThrow(), d); }
  static int[] pipe() throws Throwable { try (var a = Arena.ofConfined()) { MemorySegment b = a.allocate(8);
    int rc = (int) down("pipe", FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS)).invokeExact(b); if (rc != 0) throw new RuntimeException("pipe");
    return new int[]{b.get(ValueLayout.JAVA_INT,0), b.get(ValueLayout.JAVA_INT,4)}; } }
  static void closeFd(int fd) throws Throwable {
    int ignored = (int) down("close", FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT)).invokeExact(fd); }
  static void writeFd(int fd, String s) throws Throwable { try (var a = Arena.ofConfined()) {
    long ignored = (long) down("write", FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_LONG)).invokeExact(fd, a.allocateFrom(s), (long) s.length()); } }
  static String readAll(int fd) throws Throwable { StringBuilder sb = new StringBuilder();
    Thread t = new Thread(() -> { try (var a = Arena.ofConfined()) {
      var h = down("read", FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_LONG));
      MemorySegment b = a.allocate(8192);
      while (true) { long n = (long) h.invokeExact(fd, b, 8192L); if (n <= 0) break; sb.append(b.getString(0, StandardCharsets.UTF_8).substring(0, (int) n)); } } catch (Throwable e) { sb.append("ERR"); } });
    t.setDaemon(true); t.start(); t.join(8000); return t.isAlive() ? "TIMEOUT" : sb.toString(); }
  static int waitCode(String[] argv) { return DirectoryAndProcessOps.waitForProcess(DirectoryAndProcessOps.spawnProcess(argv, null)); }
  static boolean throwsIse(Runnable r) { try { r.run(); return false; } catch (IllegalStateException e) { return true; } }
  public static void main(String[] x) throws Throwable {
    NativeBootstrap.selectNativeCritical(); NativeBootstrap.selectNativeAuxiliary(); SignalTerminal.selectNativeProfile();
    ck("reg-exit143", waitCode(new String[]{"/bin/sh","-c","exit 143"}) == 143);
    ck("reg-sigterm", waitCode(new String[]{"/bin/sh","-c","kill -TERM $$"}) == -15);
    { var sig = down("signal", FunctionDescriptor.of(ValueLayout.ADDRESS, ValueLayout.JAVA_INT, ValueLayout.ADDRESS));
      MemorySegment p1 = (MemorySegment) sig.invokeExact(1, MemorySegment.ofAddress(1L));
      MemorySegment p2 = (MemorySegment) sig.invokeExact(2, MemorySegment.ofAddress(1L)); }
    ck("reg-hup-ignored-parent", waitCode(new String[]{"/bin/sh","-c","kill -HUP $$; exit 42"}) == -1);
    { long h = DirectoryAndProcessOps.spawnProcess(new String[]{"sleep","30"}, null); long pid = DirectoryAndProcessOps.getProcessPid(h);
      int killRc = PosixPidOps.kill(pid, 2);
      for (int i = 0; i < 200 && DirectoryAndProcessOps.processAlive(h) == 1; i++) Thread.sleep(10);
      boolean deadInt = DirectoryAndProcessOps.processAlive(h) == 0 && DirectoryAndProcessOps.getProcessExitCode(h) == -2;
      ck("reg-int-ignored-parent", killRc == 0 && deadInt);
      if (DirectoryAndProcessOps.processAlive(h) == 1) { DirectoryAndProcessOps.terminateProcess(h); DirectoryAndProcessOps.waitForProcess(h); } }
    ck("pos-exit0-42-255", waitCode(new String[]{"/bin/sh","-c","exit 0"}) == 0 && waitCode(new String[]{"/bin/sh","-c","exit 42"}) == 42 && waitCode(new String[]{"/bin/sh","-c","exit 255"}) == 255);
    ck("pos-sigkill", waitCode(new String[]{"/bin/sh","-c","kill -KILL $$"}) == -9);
    { long h = DirectoryAndProcessOps.spawnProcess(new String[]{"sleep","30"}, null);
      boolean poll = DirectoryAndProcessOps.getProcessExitCode(h) == -2 && DirectoryAndProcessOps.processAlive(h) == 1;
      boolean term = DirectoryAndProcessOps.terminateProcess(h) == 0; int rc = DirectoryAndProcessOps.waitForProcess(h);
      ck("pos-terminate-poll-cache", poll && term && rc == -15 && DirectoryAndProcessOps.waitForProcess(h) == rc && DirectoryAndProcessOps.processAlive(h) == 0); }
    { int[] ip = pipe(); int[] op = pipe();
      long h = DirectoryAndProcessOps.spawnProcessFd(new String[]{"cat"}, null, ip[0], op[1], -1);
      closeFd(ip[0]); closeFd(op[1]); writeFd(ip[1], "hello-pipe\n"); closeFd(ip[1]);
      String out = readAll(op[0]); closeFd(op[0]);
      ck("pos-pipe-cat-eof", h > 0 && out.equals("hello-pipe\n") && DirectoryAndProcessOps.waitForProcess(h) == 0); }
    { int[] sent = pipe(); int[] op = pipe();
      long h = DirectoryAndProcessOps.spawnProcessFd(new String[]{"/bin/sh","-c","/bin/ls -l /dev/fd"}, null, -1, op[1], -1);
      closeFd(op[1]); String out = readAll(op[0]); closeFd(op[0]); closeFd(sent[0]); closeFd(sent[1]); boolean leak = false;
      for (String line : out.split("\n")) { String t = line.trim();
        if (!t.isEmpty() && Character.isDigit(t.charAt(0))) { int fd = Integer.parseInt(t.split("\\s+")[0].replaceAll("[^0-9]",""));
          if (fd == sent[0] || fd == sent[1]) leak = true; } }
      ck("pos-fd-inherit-clean", h > 0 && !leak && !out.equals("TIMEOUT") && DirectoryAndProcessOps.waitForProcess(h) == 0); }
    { Path td = Files.createTempDirectory("w284cwd"); int[] op = pipe();
      long h = DirectoryAndProcessOps.spawnProcessFd(new String[]{"/bin/sh","-c","pwd"}, td.toString(), -1, op[1], -1);
      closeFd(op[1]); String out = readAll(op[0]); closeFd(op[0]);
      Map<String,String> env = new LinkedHashMap<>(Map.of("W284X","marker42"));
      if (System.getenv("PATH") != null) env.put("PATH", System.getenv("PATH"));
      int envRc = DirectoryAndProcessOps.waitForProcess(DirectoryAndProcessOps.spawnProcess(new String[]{"/bin/sh","-c","test \"$W284X\" = marker42"}, td.toString(), env));
      ck("pos-cwd-env", h > 0 && out.contains(td.toString()) && DirectoryAndProcessOps.waitForProcess(h) == 0 && envRc == 0); }
    { Path f = Files.createTempFile("w284fs", ".txt"); Files.writeString(f, "data");
      Path link = Path.of(f.toString() + ".link"); Files.deleteIfExists(link); Files.createSymbolicLink(link, f); boolean parity = true;
      for (String p : new String[]{f.toString(), f.getParent().toString(), "/dev/null"}) { var st = DirectoryAndProcessOps.fileStatus(p);
        Map<String,Object> m = Files.readAttributes(Path.of(p), "unix:*");
        parity &= st != null && st.device() == ((Number) m.get("dev")).longValue() && st.inode() == ((Number) m.get("ino")).longValue()
          && st.mode() == ((Number) m.get("mode")).intValue() && st.linkCount() == ((Number) m.get("nlink")).intValue()
          && st.size() == ((Number) m.get("size")).longValue()
          && Math.abs(st.modifiedMillis() - ((java.nio.file.attribute.FileTime) m.get("lastModifiedTime")).toMillis()) <= 2; }
      var lst = DirectoryAndProcessOps.fileStatus(link.toString()); var fst = DirectoryAndProcessOps.fileStatus(f.toString());
      ck("pos-filestatus-parity", parity && lst.isSymlink() && lst.mode() == fst.mode() && lst.inode() == fst.inode()); }
    ck("neg-unknown-handles", DirectoryAndProcessOps.waitForProcess(999999999L) == -1 && DirectoryAndProcessOps.getProcessExitCode(999999999L) == -1
        && DirectoryAndProcessOps.terminateProcess(999999999L) == -1 && DirectoryAndProcessOps.getProcessPid(999999999L) == -1 && DirectoryAndProcessOps.processAlive(999999999L) == -1);
    ck("neg-bad-fds", DirectoryAndProcessOps.spawnProcessFd(new String[]{"echo","x"}, null, -1, 9999, -1) == -1 && DirectoryAndProcessOps.spawnProcessFd(new String[]{"echo","x"}, null, -2, -1, -1) == -1);
    ck("neg-decode", PosixPidOps.decodeWaitStatus(PosixPidOps.encodeWaitStatusExited(143)) == 143
        && PosixPidOps.decodeWaitStatus(PosixPidOps.encodeWaitStatusSignaled(15, true)) == -15
        && throwsIse(() -> PosixPidOps.decodeWaitStatus(0x7f | (9 << 8))) && throwsIse(() -> PosixPidOps.encodeWaitStatusExited(256))
        && throwsIse(() -> PosixPidOps.encodeWaitStatusSignaled(0, false)) && throwsIse(() -> PosixPidOps.kill(2147483648L, 9)));
    ck("neg-filestatus", DirectoryAndProcessOps.fileStatus("/nonexistent-w284/x") == null && DirectoryAndProcessOps.fileStatus("a/../b") == null && DirectoryAndProcessOps.fileStatus("") == null);
    System.out.println("failures=" + failures); if (failures != 0) System.exit(1);
  }
}
"""
class W284Triad(unittest.TestCase):
    def test_probe_legs(self):
        if not shutil.which("javac") or not RTS.is_dir(): raise unittest.SkipTest("needs javac and built rts")
        with tempfile.TemporaryDirectory(prefix="w284-", dir="/tmp") as td:
            src = Path(td) / "W284Probe.java"; src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=[RTS])
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([shutil.which("java"), "--enable-native-access=ALL-UNNAMED", "-cp", f"{classes}:{RTS}", "ghcjvm.rts.W284Probe"], capture_output=True, text=True, timeout=180, env=env)
        self.assertEqual(out.returncode, 0, out.stdout[-1500:] + out.stderr[-500:])
        for leg in ("reg-exit143","reg-sigterm","reg-hup-ignored-parent","reg-int-ignored-parent","pos-pipe-cat-eof","pos-fd-inherit-clean","pos-filestatus-parity","neg-unknown-handles","neg-bad-fds","neg-decode","neg-filestatus"):
            self.assertIn(f"ok {leg}", out.stdout)
    def test_guards_present(self):
        pid = (SRC / "PosixPidOps.java").read_text(encoding="utf-8"); dop = (SRC / "DirectoryAndProcessOps.java").read_text(encoding="utf-8")
        for m in ("decodeWaitStatus", "encodeWaitStatusSignaled", "waitpidStatus"): self.assertIn(m, pid)
        for m in ("spawnPosix", "addclose", "SPAWN_SETSIGDEF", "fstatat", "tryReapPosix"): self.assertIn(m, dop)
if __name__ == "__main__": unittest.main()
