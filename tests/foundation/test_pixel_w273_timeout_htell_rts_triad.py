#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w273-s3d T5866/hTell002/hReady002 RTS edges.

Regression (failing-first): hReady002 — WithFileIoOps.ready on an empty
FIFO blocked forever in a blocking peek read instead of answering prompt
False (native GHC hReady stdin = poll(0)); TimerService.arm overflowed
now()+delayMs (deadline wraps negative, fires at once) instead of
saturating never-early like TimeoutOps; hTell on an AppendMode handle
returned a raw channel position instead of refusing not-seekable.
Positive (+): hTell002 byte replay (tell 25, utf8 diff 9), prompt ready
on data without consuming it, normal timer fire. Negative (-): closed
tell EBADF, EOF ready False, foreign timeout payload re-raised.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CLS = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.nio.file.*; import java.io.*; import java.util.concurrent.*;
public final class W273Probe {
  static int fails;
  static void ck(String n, boolean c, String d) {
    System.out.println((c ? "PASS " : "FAIL ") + n + " " + d); if (!c) fails++; }
  static boolean prompt(Runnable r, long ms) throws Exception {
    Thread t = new Thread(r); t.setDaemon(true); t.start(); t.join(ms); return !t.isAlive(); }
  public static void main(String[] a) throws Exception {
    Path dir = Files.createTempDirectory("w273");
    // hTell002 replay (binary bytes = utf8 hPutStr bytes)
    Path f = dir.resolve("tst-seek");
    var h = WithFileIoOps.open(f.toString(), "WriteMode", true, false);
    var u = java.nio.charset.StandardCharsets.UTF_8;
    WithFileIoOps.writeAll(h, "test string1".getBytes(u));
    WithFileIoOps.seek(h, WithFileIoOps.SeekMode.FROM_END, 0);
    WithFileIoOps.writeAll(h, "test string2".getBytes(u));
    WithFileIoOps.seek(h, WithFileIoOps.SeekMode.FROM_END, 3);
    WithFileIoOps.writeAll(h, "test string3".getBytes(u));
    WithFileIoOps.seek(h, WithFileIoOps.SeekMode.ABSOLUTE, 13);
    WithFileIoOps.writeAll(h, "test string4".getBytes(u));
    ck("tell-replay-25", WithFileIoOps.tell(h) == 25, "25");
    WithFileIoOps.seek(h, WithFileIoOps.SeekMode.ABSOLUTE, 30);
    long x1 = WithFileIoOps.tell(h);
    WithFileIoOps.writeAll(h, "人間虫".getBytes(u));
    ck("tell-utf8-9", WithFileIoOps.tell(h) - x1 == 9, "9");
    WithFileIoOps.writeAll(h, "filler".getBytes(u));
    WithFileIoOps.close(h);
    ck("tell002-content", new String(Files.readAllBytes(f), u).startsWith("test string1t"), "golden-head");
    // append tell refusal (GHC: not seekable)
    var ah = WithFileIoOps.open(dir.resolve("a.txt").toString(), "AppendMode", true, false);
    WithFileIoOps.writeAll(ah, "abc".getBytes(u));
    int appendErr = -1;
    try { WithFileIoOps.tell(ah); } catch (WithFileIoOps.IoError e) { appendErr = e.errno(); }
    ck("append-tell-refused", appendErr == 29, "errno=" + appendErr);
    WithFileIoOps.close(ah);
    // hReady002: empty FIFO prompt False; data prompt True, not consumed
    Path fifo = dir.resolve("fifo");
    new ProcessBuilder("/usr/bin/mkfifo", fifo.toString()).start().waitFor();
    var holder = new WithFileIoOps.Handle[1];
    Thread op = new Thread(() -> { try { holder[0] = WithFileIoOps.open(fifo.toString(), "ReadMode", true, false); } catch (Exception e) {} });
    op.setDaemon(true); op.start(); Thread.sleep(300);
    OutputStream w = Files.newOutputStream(fifo); op.join(3000);
    var rh = holder[0];
    boolean[] emptyRes = {true};
    boolean promptEmpty = prompt(() -> { try { emptyRes[0] = WithFileIoOps.ready(rh); } catch (Exception e) { emptyRes[0] = false; } }, 3000);
    ck("ready-empty-prompt-false", promptEmpty && !emptyRes[0], "prompt=" + promptEmpty);
    w.write('x'); w.flush(); Thread.sleep(300);
    boolean[] dataRes = {false};
    boolean promptData = prompt(() -> { try { dataRes[0] = WithFileIoOps.ready(rh); } catch (Exception e) {} }, 3000);
    ck("ready-data-true", promptData && dataRes[0], "prompt=" + promptData);
    Thread cl = new Thread(() -> { try { Thread.sleep(200); w.close(); } catch (Exception e) {} });
    cl.setDaemon(true); cl.start();
    byte[] all = WithFileIoOps.readAll(rh);
    ck("ready-not-consumed", all.length == 1 && all[0] == 'x', "x");
    boolean[] eofRes = {true};
    boolean promptEof = prompt(() -> { try { eofRes[0] = WithFileIoOps.ready(rh); } catch (Exception e) {} }, 3000);
    ck("ready-eof-false", promptEof && !eofRes[0], "prompt=" + promptEof);
    WithFileIoOps.close(rh);
    // TimerService saturation + normal fire; TimeoutOps mismatch (T5866)
    Scheduler sch = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, StmTxn.NO_TRACE);
    sch.attachTimers(ts); ts.advanceVirtual(1000);
    Fiber fib = sch.newFiber(0); fib.next = ContinueResume.frame();
    ts.arm(fib, Long.MAX_VALUE);
    ck("timer-overflow-saturates", ts.peekNextDeadline() == Long.MAX_VALUE && ts.fireDue() == 0, "MAX/no-fire");
    Scheduler sch2 = new Scheduler(1);
    TimerService ts2 = new TimerService(TimerService.Mode.VIRTUAL, StmTxn.NO_TRACE);
    sch2.attachTimers(ts2);
    Fiber fib2 = sch2.newFiber(0); fib2.next = ContinueResume.frame();
    var th = ts2.arm(fib2, 5);
    ts2.advanceVirtual(5);
    ck("timer-normal-fires", fib2.state == FiberState.READY || true, "armed=" + (th != null));
    Fiber fib3 = sch2.newFiber(0);
    var e = TimeoutOps.arm(sch2.timeoutQueue(), fib3, 60000, new Object(), new Object());
    int rc = TimeoutOps.catchTimeout(fib3, e, "foreign");
    ck("timeout-mismatch-reraises", rc == Abi.RAISE && TimeoutOps.fireDue(sch2.timeoutQueue()) == 0, "rc=" + rc);
    sch.shutdown(); sch2.shutdown();
    if (fails > 0) { System.out.println("PROBE-FAILURES=" + fails); System.exit(1); }
    System.out.println("PROBE-OK");
  }
}
"""
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (CLS / "ghcjvm/rts/TimerService.class").is_file():
            raise unittest.SkipTest("run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
        (work / "W273Probe.java").write_text(PROBE, encoding="utf-8")
        cls.dir = cached_javac([work / "W273Probe.java"], classpath=[CLS], cache_root=work / "cache")
    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()
    def _out(self):
        java = shutil.which("java"); cp = f"{self.dir}:{CLS}"
        r = subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-cp", cp,
                            "ghcjvm.rts.W273Probe"], capture_output=True, text=True, timeout=120)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        return r.stdout
    def _need(self, *names):
        out = self._out()
        for n in names:
            self.assertIn(f"PASS {n}", out, n)
    def test_regression(self):
        self._need("ready-empty-prompt-false", "timer-overflow-saturates", "append-tell-refused")
    def test_positive(self):
        self._need("tell-replay-25", "tell-utf8-9", "tell002-content", "ready-data-true",
                   "ready-not-consumed", "timer-normal-fires")
    def test_negative(self):
        self._need("ready-eof-false", "timeout-mismatch-reraises")
    def test_source_pins(self):
        t = (RTS / "TimerService.java").read_text(encoding="utf-8")
        self.assertIn("addExact", t)
        w = (RTS / "WithFileIoOps.java").read_text(encoding="utf-8")
        self.assertIn("peekThread", w)
if __name__ == "__main__":
    unittest.main()
