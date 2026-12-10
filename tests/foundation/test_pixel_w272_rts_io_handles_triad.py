#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w272 RTS IO handle lanes (base/tests/IO).

WithFileIoOps semantics from GHC base IO: hClose001 (write after
close illegal), hSeek001-004 (seek modes; append not seekable),
hSetBuffering003 (BlockBuffering size must be > 0), openFile003/005/007
(directory refusal; single-writer locking before truncation),
hDuplicateTo001 (dup target adopts source, survives its close),
hReady002 (readiness without consuming). Goldens: GHC/POSIX only.
"""
from __future__ import annotations
import functools, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, resolve_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "WithFileIoOps.java"
PROBE = r"""
import java.nio.file.Files; import java.nio.file.Path;
import ghcjvm.rts.WithFileIoOps;
import ghcjvm.rts.WithFileIoOps.*;
public final class Probe272 {
  static int fails = 0;
  interface Rx { void run() throws Exception; }
  static void ck(String n, boolean c, String d) {
    System.out.println((c ? "PASS " : "FAIL ") + n + " " + d); if (!c) fails++; }
  static void ce(String n, int want, Rx r) {
    int got; try { r.run(); got = -1; } catch (IoError e) { got = e.errno(); }
    catch (Throwable t) { got = -99; } ck(n, got == want, "errno=" + got); }
  public static void main(String[] a) throws Exception {
    Path dir = Path.of(a[0]);
    Path lf = dir.resolve("lock.txt");
    Handle w = WithFileIoOps.open(lf.toString(), "WriteMode", false, false);
    WithFileIoOps.writeAllText(w, "hello");
    ce("lock-write-write", 16, () -> WithFileIoOps.open(lf.toString(), "WriteMode", false, false));
    ce("lock-write-read", 16, () -> WithFileIoOps.open(lf.toString(), "ReadMode", false, false));
    WithFileIoOps.close(w);
    Handle r1 = WithFileIoOps.open(lf.toString(), "ReadMode", false, false);
    Handle r2 = WithFileIoOps.open(lf.toString(), "ReadMode", false, false);
    ce("lock-read-write", 16, () -> WithFileIoOps.open(lf.toString(), "WriteMode", false, false));
    WithFileIoOps.close(r1); WithFileIoOps.close(r2);
    ck("lock-content", Files.readString(lf).equals("hello"), Files.readString(lf));
    Path dd = dir.resolve("adir"); Files.createDirectory(dd);
    ce("dir-read", 21, () -> WithFileIoOps.open(dd.toString(), "ReadMode", false, false));
    ce("dir-write", 21, () -> WithFileIoOps.open(dd.toString(), "WriteMode", false, false));
    Path af = dir.resolve("app.txt"); Files.writeString(af, "abc");
    Handle ah = WithFileIoOps.open(af.toString(), "AppendMode", false, false);
    ck("append-not-seekable", !WithFileIoOps.isSeekable(ah), "false");
    ce("append-seek", 29, () -> WithFileIoOps.seek(ah, SeekMode.ABSOLUTE, 0));
    WithFileIoOps.close(ah);
    Handle ch = WithFileIoOps.open(dir.resolve("closed.txt").toString(), "WriteMode", false, false);
    WithFileIoOps.close(ch);
    ce("closed-write", 9, () -> WithFileIoOps.writeAllText(ch, "x"));
    ce("closed-seek", 9, () -> WithFileIoOps.seek(ch, SeekMode.ABSOLUTE, 0));
    ce("closed-ready", 9, () -> WithFileIoOps.ready(ch));
    Path sf = dir.resolve("seek.txt"); Files.writeString(sf, "abcdefghijklmnopqrstuvwxyz");
    Handle sh = WithFileIoOps.open(sf.toString(), "ReadMode", false, false);
    ck("seekable", WithFileIoOps.isSeekable(sh), "true");
    WithFileIoOps.seek(sh, SeekMode.FROM_END, -1);
    ck("seek-end", new String(WithFileIoOps.readAll(sh)).equals("z"), "z");
    WithFileIoOps.seek(sh, SeekMode.ABSOLUTE, 0); byte[] all = WithFileIoOps.readAll(sh);
    ck("seek-abs", all.length == 26 && all[10] == 'k', "k@10 len=" + all.length);
    WithFileIoOps.seek(sh, SeekMode.RELATIVE, 2);
    ck("seek-rel", WithFileIoOps.tell(sh) == 28, "pos=" + WithFileIoOps.tell(sh));
    WithFileIoOps.setBuffering(sh, BufferMode.BLOCK_BUFFERING, 2L);
    ck("buf-size", WithFileIoOps.getBufferChunkSize(sh) == 2L, "Just 2");
    WithFileIoOps.setBuffering(sh, BufferMode.BLOCK_BUFFERING, 0L);
    ck("buf-nothing", WithFileIoOps.getBufferChunkSize(sh) == 0L, "Nothing");
    WithFileIoOps.seek(sh, SeekMode.ABSOLUTE, 0);
    ck("ready-full", WithFileIoOps.ready(sh), "true");
    WithFileIoOps.readAll(sh);
    ck("ready-eof", !WithFileIoOps.ready(sh), "false");
    WithFileIoOps.close(sh);
    Path df = dir.resolve("dup.txt"); Path tf = dir.resolve("target.txt");
    Handle ds = WithFileIoOps.open(df.toString(), "WriteMode", false, false);
    Handle dt = WithFileIoOps.open(tf.toString(), "WriteMode", false, false);
    WithFileIoOps.writeAllText(ds, "AB"); WithFileIoOps.duplicateTo(ds, dt);
    WithFileIoOps.close(ds); WithFileIoOps.writeAllText(dt, "CD"); WithFileIoOps.close(dt);
    ck("dup-content", Files.readString(df).equals("ABCD"), Files.readString(df));
    ck("dup-target-empty", Files.readString(tf).isEmpty(), "empty");
    Handle nh = WithFileIoOps.open(dir.resolve("neg.txt").toString(), "ReadWriteMode", false, false);
    ce("buf-neg-size", 22, () -> WithFileIoOps.setBuffering(nh, BufferMode.BLOCK_BUFFERING, -3L));
    WithFileIoOps.close(nh);
    Handle nw = WithFileIoOps.open(dir.resolve("wonly.txt").toString(), "WriteMode", false, false);
    ce("ready-writeonly", 9, () -> WithFileIoOps.ready(nw));
    ce("dup-closed-dst", 9, () -> WithFileIoOps.duplicateTo(nw, ch));
    WithFileIoOps.duplicateTo(nw, nw); ck("dup-self-noop", true, "noop");
    WithFileIoOps.close(nw);
    ck("count-clean", WithFileIoOps.openHandleCountForTests() == 0, "clean");
    if (fails > 0) { System.out.println("PROBE-FAILURES=" + fails); System.exit(1); }
    System.out.println("PROBE-OK");
  }
}
"""

@functools.lru_cache(maxsize=1)
def _probe() -> dict:
    out = {}
    with tempfile.TemporaryDirectory(prefix="w272s3b-") as tmp:
        src = Path(tmp) / "Probe272.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([SRC, src], javac_bin=resolve_javac())
        work = Path(tmp) / "work"; work.mkdir()
        java = str(Path(resolve_javac()).parent / "java")
        run = subprocess.run([java, "-cp", str(classes), "Probe272", str(work)],
                             capture_output=True, text=True, timeout=120, check=False)
        assert run.returncode == 0, run.stdout[-1500:] + run.stderr[-1500:]
        for line in run.stdout.splitlines():
            if line.startswith(("PASS ", "FAIL ")):
                _, name, _d = line.split(" ", 2); out[name] = line.startswith("PASS")
    return out

class Triad(unittest.TestCase):
    def need(self, *names):
        out = _probe()
        for n in names: self.assertTrue(out.get(n), n)
    def test_regression(self):
        self.need("lock-write-write", "lock-content", "dir-read", "dir-write",
                  "append-seek", "closed-write", "closed-seek", "closed-ready")
    def test_positive(self):
        self.need("lock-read-write", "seekable", "seek-end", "seek-abs", "seek-rel",
                  "buf-size", "buf-nothing", "ready-full", "ready-eof",
                  "append-not-seekable", "dup-content", "dup-target-empty", "dup-self-noop")
    def test_negative(self):
        self.need("buf-neg-size", "ready-writeonly", "dup-closed-dst", "count-clean")
    def test_source_pins(self):
        text = SRC.read_text(encoding="utf-8")
        for sig in ("public static boolean isSeekable", "public static boolean ready",
                    "public static void duplicateTo", "public static long getBufferChunkSize",
                    "public enum BufferMode", "21", "EBUSY"):
            self.assertIn(sig, text, sig)

if __name__ == "__main__":
    unittest.main()
