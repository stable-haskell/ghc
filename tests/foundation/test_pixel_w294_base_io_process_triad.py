#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w294-p06): Directory/Process/FileIO errno publication.

Regression: mkdir/rmdir/rename/link/symlink/chmod/access/utime/mkfifo
and the spawn legs returned -1 without publishing DeviceErrno, so
throwErrnoIfMinus1 read a STALE cell (Pixel rc=3/stderr on
mkdirExists, executablePath, T4012, process002/005/008/011);
readAllText silently replaced malformed UTF-8 with U+FFFD
(decodingerror002/encoding004 shape).
Positive: fresh ENOENT/EEXIST/ENOTDIR/EINVAL/EACCES per leg,
ENOTEMPTY platform value, posix_spawn rc published, strict decode
throws EILSEQ, valid text/fileSize/tell round-trips.
Negative: success preserves the cell exactly; bad spawn argv/cwd,
bad chmod/access modes, invalid-UTF8 write all refuse closed.
"""
from __future__ import annotations
import functools, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, resolve_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
FILES = ["DirectoryAndProcessOps.java", "WithFileIoOps.java"]
PROBE = r"""
package ghcjvm.rts;
import java.nio.file.Files; import java.nio.file.Path;
public final class W294Probe {
  static int fails = 0;
  static boolean darwin = System.getProperty("os.name","").startsWith("Mac");
  static void ck(String n, boolean ok) { System.out.println((ok?"PASS ":"FAIL ")+n); if(!ok) fails++; }
  static void sen() { DeviceErrno.set(99); }
  public static void main(String[] a) throws Exception {
    Path tmp = Files.createTempDirectory("w294");
    Path dir = tmp.resolve("d"); Files.createDirectory(dir);
    Path file = tmp.resolve("f.txt"); Files.writeString(file, "hello");
    String miss = tmp.resolve("missing").toString();
    sen(); ck("reg-mkdir-exists", DirectoryAndProcessOps.mkdir(dir.toString())==-1 && DeviceErrno.get()==17);
    sen(); ck("reg-rmdir-missing", DirectoryAndProcessOps.rmdir(miss)==-1 && DeviceErrno.get()==2);
    sen(); ck("reg-spawn-missing", DirectoryAndProcessOps.spawnProcess(new String[]{"/nonexistent/w294-prog"}, null)==-1 && DeviceErrno.get()==2);
    Path bad = tmp.resolve("bad.bin"); Files.write(bad, new byte[]{(byte)0xC3,(byte)0x28});
    boolean threw = false; int eilseq = darwin ? 92 : 84;
    try { var h = WithFileIoOps.open(bad.toString(), "ReadMode", true, false);
      WithFileIoOps.readAllText(h); WithFileIoOps.close(h); }
    catch (WithFileIoOps.IoError e) { threw = e.errno()==eilseq; }
    ck("reg-readalltext-eilseq", threw && DeviceErrno.get()==eilseq);
    sen(); ck("pos-mkdir-noparent", DirectoryAndProcessOps.mkdir(tmp.resolve("no/such").toString())==-1 && DeviceErrno.get()==2);
    sen(); ck("pos-rmdir-file", DirectoryAndProcessOps.rmdir(file.toString())==-1 && DeviceErrno.get()==20);
    Path ne = tmp.resolve("ne"); Files.createDirectory(ne); Files.writeString(ne.resolve("x"), "y");
    sen(); ck("pos-rmdir-nonempty", DirectoryAndProcessOps.rmdir(ne.toString())==-1 && DeviceErrno.get()==(darwin?66:39));
    sen(); ck("pos-rename-missing", DirectoryAndProcessOps.renamePath(miss, tmp.resolve("g").toString())==-1 && DeviceErrno.get()==2);
    sen(); ck("pos-link-exists", DirectoryAndProcessOps.linkPath(file.toString(), file.toString())==-1 && DeviceErrno.get()==17);
    sen(); ck("pos-symlink-exists", DirectoryAndProcessOps.symlinkPath("t", file.toString())==-1 && DeviceErrno.get()==17);
    sen(); ck("pos-chmod-missing", DirectoryAndProcessOps.chmodPath(miss, 0644)==-1 && DeviceErrno.get()==2);
    sen(); ck("pos-access-missing", DirectoryAndProcessOps.accessPath(miss, 0)==-1 && DeviceErrno.get()==2);
    sen(); ck("pos-utime-missing", DirectoryAndProcessOps.utimePath(miss, 0, 0)==-1 && DeviceErrno.get()==2);
    sen(); ck("pos-mkfifo-exists", DirectoryAndProcessOps.mkfifoPath(file.toString(), 0644)==-1 && DeviceErrno.get()==17);
    var hd = WithFileIoOps.open(file.toString(), "ReadMode", false, false);
    ck("pos-filesize-tell", WithFileIoOps.fileSize(hd)==5 && WithFileIoOps.readAll(hd).length==5 && WithFileIoOps.tell(hd)==5);
    WithFileIoOps.close(hd);
    sen(); ck("neg-mkdir-ok-preserves", DirectoryAndProcessOps.mkdir(tmp.resolve("nd").toString())==0 && DeviceErrno.get()==99);
    sen(); ck("neg-spawn-empty", DirectoryAndProcessOps.spawnProcess(new String[]{}, null)==-1 && DeviceErrno.get()==22);
    sen(); ck("neg-spawn-badcwd", DirectoryAndProcessOps.spawnProcess(new String[]{"/bin/true"}, miss)==-1 && DeviceErrno.get()==2);
    sen(); ck("neg-chmod-badmode", DirectoryAndProcessOps.chmodPath(file.toString(), 01000)==-1 && DeviceErrno.get()==22);
    sen(); ck("neg-access-badbits", DirectoryAndProcessOps.accessPath(file.toString(), 8)==-1 && DeviceErrno.get()==22);
    sen(); ck("neg-mkdir-empty", DirectoryAndProcessOps.mkdir("")==-1 && DeviceErrno.get()==22);
    boolean wthrew = false;
    try { var h = WithFileIoOps.open(tmp.resolve("w.txt").toString(), "WriteMode", false, false);
      WithFileIoOps.writeAllText(h, "bad\ud800text"); WithFileIoOps.close(h); }
    catch (WithFileIoOps.IoError e) { wthrew = e.errno()==eilseq; }
    ck("neg-write-surrogate", wthrew);
    if (fails > 0) { System.out.println("PROBE-FAILURES="+fails); System.exit(1); }
    System.out.println("PROBE-OK");
  }
}
"""
@functools.lru_cache(maxsize=1)
def _probe() -> dict:
    out = {}
    with tempfile.TemporaryDirectory(prefix="w294p06-") as tmp:
        src = Path(tmp) / "W294Probe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([SRC / f for f in FILES] + [src],
                               classpath=[RTS], javac_bin=resolve_javac())
        java = str(Path(resolve_javac()).parent / "java")
        run = subprocess.run([java, "--enable-native-access=ALL-UNNAMED",
                              "-cp", f"{classes}:{RTS}", "ghcjvm.rts.W294Probe"],
                             capture_output=True, timeout=120, check=False)
        assert run.returncode == 0, run.stdout[-1500:] + run.stderr[-1500:]
        for line in run.stdout.decode().splitlines():
            if line.startswith(("PASS ", "FAIL ")):
                out[line.split()[1]] = line.startswith("PASS")
    return out
class Triad(unittest.TestCase):
    def need(self, *names):
        out = _probe()
        for n in names: self.assertTrue(out.get(n), n)
    def test_regression(self):
        self.need("reg-mkdir-exists", "reg-rmdir-missing", "reg-spawn-missing",
                  "reg-readalltext-eilseq")
    def test_positive(self):
        self.need("pos-mkdir-noparent", "pos-rmdir-file", "pos-rmdir-nonempty",
                  "pos-rename-missing", "pos-link-exists", "pos-symlink-exists",
                  "pos-chmod-missing", "pos-access-missing", "pos-utime-missing",
                  "pos-mkfifo-exists", "pos-filesize-tell")
    def test_negative(self):
        self.need("neg-mkdir-ok-preserves", "neg-spawn-empty", "neg-spawn-badcwd",
                  "neg-chmod-badmode", "neg-access-badbits", "neg-mkdir-empty",
                  "neg-write-surrogate")
    def test_source_pins(self):
        d = (SRC / "DirectoryAndProcessOps.java").read_text(encoding="utf-8")
        self.assertIn("Errno publication on the -1 legs", d)
        w = (SRC / "WithFileIoOps.java").read_text(encoding="utf-8")
        self.assertIn("invalid byte sequence", w)
        self.assertNotIn("new String(raw, StandardCharsets.UTF_8), entry.binary", w)
if __name__ == "__main__":
    unittest.main()
