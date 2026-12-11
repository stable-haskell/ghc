#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w280-s1d: withFile dup/seek/lock/EOF + process env/cwd.

Regression: hDuplicateTo reopened the path (offset copied once, so a later
source write was overwritten; a FIFO dup blocked; a peek stayed stranded).
-: malformed env and NUL argv refuse closed pre-spawn; closed dup EBADF.
+: shared offset/chain, lock to last dup, FIFO peek moves and survives
a refused seek, env-replace marker, relative cwd vs live getcwd.
"""
from __future__ import annotations
import functools, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, resolve_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
SRCS = [RTS / "WithFileIoOps.java", RTS / "DirectoryAndProcessOps.java"]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
import java.nio.file.*; import java.util.*;
import ghcjvm.rts.DirectoryAndProcessOps; import ghcjvm.rts.WithFileIoOps;
import ghcjvm.rts.WithFileIoOps.*;
public final class Probe280 {
  static int fails = 0;
  interface Rx { void run() throws Exception; }
  static void ck(String n, boolean c) { System.out.println((c?"PASS ":"FAIL ")+n); if(!c) fails++; }
  static void ce(String n, int want, Rx r) { int got; try { r.run(); got=-1; }
    catch (IoError e) { got=e.errno(); } catch (Throwable t) { got=-99; } ck(n, got==want); }
  @SuppressWarnings("restricted") static boolean chdir(String p) throws Throwable {
    var lk = java.lang.foreign.Linker.nativeLinker();
    var mh = lk.downcallHandle(lk.defaultLookup().find("chdir").orElseThrow(),
      java.lang.foreign.FunctionDescriptor.of(java.lang.foreign.ValueLayout.JAVA_INT,
      java.lang.foreign.ValueLayout.ADDRESS));
    try (var ar = java.lang.foreign.Arena.ofConfined()) {
      return (int) mh.invoke(ar.allocateFrom(p, java.nio.charset.StandardCharsets.UTF_8)) == 0; } }
  static Handle fifoReader(Path dir, String name, String data) throws Exception {
    Path f = dir.resolve(name);
    new ProcessBuilder("/usr/bin/mkfifo", f.toString()).start().waitFor();
    Thread w = new Thread(() -> { try { Files.write(f, data.getBytes(java.nio.charset.StandardCharsets.UTF_8)); }
      catch (Exception e) { throw new RuntimeException(e); } });
    w.setDaemon(true); w.start();
    return WithFileIoOps.open(f.toString(), "ReadMode", true, false); }
  public static void main(String[] a) throws Throwable {
    Path dir = Path.of(a[0]);
    Path f = dir.resolve("dup.txt"); Files.writeString(f, "");
    Handle src = WithFileIoOps.open(f.toString(), "ReadWriteMode", true, false);
    Handle dst = WithFileIoOps.open(dir.resolve("t.txt").toString(), "WriteMode", true, false);
    Handle d2 = WithFileIoOps.open(dir.resolve("t2.txt").toString(), "WriteMode", true, false);
    WithFileIoOps.writeAllText(src, "AB"); WithFileIoOps.duplicateTo(src, dst);
    WithFileIoOps.writeAllText(src, "CD"); WithFileIoOps.writeAllText(dst, "EF");
    ck("dup-shared-offset", Files.readString(f).equals("ABCDEF"));
    WithFileIoOps.duplicateTo(dst, d2); WithFileIoOps.close(src); WithFileIoOps.close(dst);
    WithFileIoOps.writeAllText(d2, "G"); WithFileIoOps.close(d2);
    ck("dup-chain-last-writer", Files.readString(f).equals("ABCDEFG"));
    Handle r = WithFileIoOps.open(f.toString(), "ReadMode", false, false);
    Handle rd = WithFileIoOps.open(dir.resolve("t3.txt").toString(), "WriteMode", false, false);
    WithFileIoOps.duplicateTo(r, rd); WithFileIoOps.close(r);
    ce("lock-held-via-dup", 16, () -> WithFileIoOps.open(f.toString(), "WriteMode", false, false));
    WithFileIoOps.close(rd);
    Handle w = WithFileIoOps.open(f.toString(), "WriteMode", false, false);
    ck("lock-free-after-last-close", w != null); WithFileIoOps.close(w);
    Handle fr = fifoReader(dir, "a.fifo", "xyz");
    ck("fifo-isEof-peek", !WithFileIoOps.isEof(fr)); // peek one byte
    Handle fd = WithFileIoOps.open(dir.resolve("o.txt").toString(), "WriteMode", true, false);
    WithFileIoOps.duplicateTo(fr, fd);
    ck("fifo-dup-peek-moved", new String(WithFileIoOps.readAll(fd)).equals("xyz"));
    WithFileIoOps.close(fr); WithFileIoOps.close(fd);
    Handle fr2 = fifoReader(dir, "b.fifo", "ab");
    ck("fifo2-isEof-peek", !WithFileIoOps.isEof(fr2));
    ce("fifo-seek-refused", 29, () -> WithFileIoOps.seek(fr2, SeekMode.ABSOLUTE, 0));
    ck("fifo-peek-survives-seek", new String(WithFileIoOps.readAll(fr2)).equals("ab"));
    WithFileIoOps.close(fr2);
    ce("dup-closed-dst", 9, () -> WithFileIoOps.duplicateTo(fr2, fd));
    long envH = DirectoryAndProcessOps.spawnProcessInherit(
        new String[]{"/bin/sh", "-c", "printf \"%s\\n\" \"$W280_MARKER\""}, null,
        Map.of("W280_MARKER", "w280-ok", "PATH", "/usr/bin:/bin"));
    ck("env-spawn", envH > 0 && DirectoryAndProcessOps.waitForProcess(envH) == 0);
    Map<String, String> badVal = new HashMap<>(); badVal.put("K", null);
    ck("env-null-value-refused", DirectoryAndProcessOps.spawnProcess(
        new String[]{"/bin/true"}, null, badVal) == -1);
    ck("env-malformed-refused", DirectoryAndProcessOps.spawnProcess(
        new String[]{"/bin/true"}, null, Map.of("A=B", "x")) == -1
        && DirectoryAndProcessOps.spawnProcess(
        new String[]{"/bin/true"}, null, Map.of("K", "a\0b")) == -1);
    ck("argv-nul-refused", DirectoryAndProcessOps.spawnProcess(
        new String[]{"/bin/true\0x"}, null) == -1);
    Path live = dir.resolve("live"); Files.createDirectories(live.resolve("sub"));
    ck("chdir-live", chdir(live.toString())
        && DirectoryAndProcessOps.getcwd().endsWith("live"));
    long cwdH = DirectoryAndProcessOps.spawnProcessInherit(new String[]{"/bin/pwd"}, "sub");
    ck("relcwd-after-chdir", cwdH > 0 && DirectoryAndProcessOps.waitForProcess(cwdH) == 0);
    chdir(a[0]);
    ck("count-clean", WithFileIoOps.openHandleCountForTests() == 0);
    if (fails > 0) { System.out.println("PROBE-FAILURES=" + fails); System.exit(1); }
    System.out.println("PROBE-OK");
  }
}
"""
_RAW = [""]

@functools.lru_cache(maxsize=1)
def _probe() -> dict:
    out = {}
    with tempfile.TemporaryDirectory(prefix="w280s1d-") as tmp:
        src = Path(tmp) / "Probe280.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([*SRCS, src], classpath=[RTS_CLASSES], javac_bin=resolve_javac())
        work = Path(tmp) / "work"; work.mkdir()
        java = str(Path(resolve_javac()).parent / "java")
        run = subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-cp",
                              f"{classes}:{RTS_CLASSES}", "Probe280", str(work)],
                             capture_output=True, text=True, timeout=120, check=False)
        _RAW[0] = run.stdout + run.stderr
        assert run.returncode == 0, _RAW[0][-1500:]
        for line in run.stdout.splitlines():
            if line.startswith(("PASS ", "FAIL ")):
                out[line.split()[1]] = line.startswith("PASS")
    return out

class Triad(unittest.TestCase):
    def need(self, *names):
        out = _probe()
        for n in names: self.assertTrue(out.get(n), n)
    def test_regression(self):
        self.need("dup-shared-offset", "fifo-dup-peek-moved", "count-clean")
    def test_positive(self):
        self.need("dup-chain-last-writer", "lock-held-via-dup", "lock-free-after-last-close",
                  "fifo-isEof-peek", "fifo2-isEof-peek", "fifo-peek-survives-seek",
                  "env-spawn", "chdir-live", "relcwd-after-chdir")
        self.assertIn("w280-ok", _RAW[0])
        self.assertIn("live/sub", _RAW[0])
    def test_negative(self):
        self.need("fifo-seek-refused", "dup-closed-dst", "env-null-value-refused",
                  "env-malformed-refused", "argv-nul-refused")
    def test_source_pins(self):
        wf = (RTS / "WithFileIoOps.java").read_text(encoding="utf-8")
        dp = (RTS / "DirectoryAndProcessOps.java").read_text(encoding="utf-8")
        for sig in ("SharedChannel", "public static void duplicateTo"):
            self.assertIn(sig, wf)
        for sig in ("spawnProcessInherit(\n      String[] argv, String cwd, Map<String, String> env)",
                    "Note [Process env and cwd edges]"):
            self.assertIn(sig, dp)

if __name__ == "__main__":
    unittest.main()
