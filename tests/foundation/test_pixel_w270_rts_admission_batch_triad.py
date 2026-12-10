#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w270-03: Admission/PosixFd/Weak/WithFileIo batch.
Regression (fail pre-fix): PosixFdOps had no pipe2 FFM leg (event-manager
pipe row refused at link); Weak.isHeapValue rejected PromptTag#/StablePtr
guest keys WeakTrace traces (weak001 shape); WithFileIoOps.fileSize on a
FIFO returned 0 (native GHC: inappropriate type / ESPIPE seek family).
Positive: pipe2 round-trip via PosixFdOps read/write, weak mk/deRef with
PromptTag key, regular-file fileSize. Negative: pipe2 bad flags EINVAL,
null/short Addr refused, non-heap weak key FAULT, fifo fileSize IoError.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
PROBE = r"""
package ghcjvm.rts;
import java.lang.foreign.*;
import java.nio.file.*;
public final class W270Probe {
  static int failures = 0;
  static void check(String n, boolean c, String d) {
    System.out.println((c ? "PASS " : "FAIL ") + n + " " + d); if (!c) failures++;
  }
  static final Object UNIT = new Con.C0(Info.constructor("W270.Unit", 1, new byte[0]));
  static final class PlainCode extends Code {
    public int run(int label, Fiber f) { return Abi.DONE; }
    public Info info(int label) { return null; }
  }
  static Addr mallocAddr(long n) { return MallocOps.malloc(n); }
  static int intAt(Addr p, long off) {
    return ((NativeSegment) p.owner).segment().get(ValueLayout.JAVA_INT, p.token + off);
  }
  public static void main(String[] args) throws Exception {
    Path dir = Path.of(args[0]);
    NativeBootstrap.selectNativeCritical();
    PosixFdOps.selectNativeProfile();
    // pipe2 positive: write "xy" on w, read back on r.
    Addr fds = mallocAddr(8L);
    int rc = PosixFdOps.pipe2(fds, 0L);
    int rfd = intAt(fds, 0L), wfd = intAt(fds, 4L);
    check("pipe2-rc", rc == 0 && rfd >= 0 && wfd >= 0 && rfd != wfd, "rc=" + rc + " r=" + rfd + " w=" + wfd);
    Addr buf = mallocAddr(4L);
    MemorySegment mem = ((NativeSegment) buf.owner).segment();
    mem.set(ValueLayout.JAVA_BYTE, buf.token, (byte) 'x');
    mem.set(ValueLayout.JAVA_BYTE, buf.token + 1, (byte) 'y');
    long wrote = PosixFdOps.write(wfd, buf, 2L);
    Addr out = mallocAddr(4L);
    long nread = PosixFdOps.read(rfd, out, 2L);
    MemorySegment omem = ((NativeSegment) out.owner).segment();
    String got = "" + (char) omem.get(ValueLayout.JAVA_BYTE, out.token)
        + (char) omem.get(ValueLayout.JAVA_BYTE, out.token + 1);
    check("pipe2-roundtrip", wrote == 2L && nread == 2L && got.equals("xy"), "wrote=" + wrote + " got=" + got);
    check("pipe2-close", PosixFdOps.close(rfd) == 0 && PosixFdOps.close(wfd) == 0, "closed");
    // pipe2 negative: unknown flag bit -> -1/EINVAL, no fds written.
    DeviceErrno.set(0);
    int bad = PosixFdOps.pipe2(fds, 16L);
    check("pipe2-badflags", bad == -1 && DeviceErrno.get() == 22, "rc=" + bad + " errno=" + DeviceErrno.get());
    try { PosixFdOps.pipe2(null, 0L); check("pipe2-null", false, "no-throw"); }
    catch (IllegalStateException e) { check("pipe2-null", true, "refused"); }
    try { PosixFdOps.pipe2(mallocAddr(4L), 0L); check("pipe2-short", false, "no-throw"); }
    catch (IllegalStateException e) { check("pipe2-short", true, "refused"); }
    MallocOps.free(fds); MallocOps.free(buf); MallocOps.free(out);
    // Weak positive: PromptTag# key (traced guest heap value).
    Weak.resetForTest();
    Fiber wf = new Fiber(Abi.DEFAULT_FUEL, 64, false); wf.pushInfo(Stop.frame(0, 1));
    Object act = Pap.ofFunction(Info.blockWithFormal(new PlainCode(), 0, Abi.FUNCTION, "w270-act", 0, 0, 1, 0, 0));
    Object tag = PromptTag.fresh();
    int mkSt = Weak.mk(wf, tag, UNIT, act);
    Object wk = mkSt == Abi.RETURN ? wf.r[0] : null;
    check("weak-prompttag-key", mkSt == Abi.RETURN && wk instanceof Weak, "st=" + mkSt);
    boolean derefOk = wk != null && Weak.deRef(wf, wk) == Abi.RETURN && wf.w[0] == 1 && wf.r[0] == UNIT;
    check("weak-prompttag-deref", derefOk, "deref");
    // Weak negative: plain JDK String key faults closed.
    Fiber nf = new Fiber(Abi.DEFAULT_FUEL, 64, false); nf.pushInfo(Stop.frame(0, 1));
    check("weak-string-key", Weak.mk(nf, "nope", UNIT, act) == Abi.FAULT, "fault");
    Weak.resetForTest();
    // WithFileIoOps positive: regular file size.
    Path txt = dir.resolve("s.txt"); Files.writeString(txt, "12345");
    var rh = WithFileIoOps.open(txt.toString(), "ReadMode", true, false);
    check("wf-filesize", WithFileIoOps.fileSize(rh) == 5L, "size=5");
    WithFileIoOps.close(rh);
    // WithFileIoOps negative: FIFO fileSize is not a silent 0 (native ESPIPE family).
    Path fifo = dir.resolve("f1");
    new ProcessBuilder("mkfifo", fifo.toString()).start().waitFor();
    Thread th = new Thread(() -> { try { Files.write(fifo, "ab".getBytes()); Thread.sleep(30000); } catch (Exception e) { } });
    th.setDaemon(true); th.start();
    var fh = WithFileIoOps.open(fifo.toString(), "ReadMode", true, false);
    try { long sz = WithFileIoOps.fileSize(fh); check("wf-fifo-filesize", false, "size=" + sz); }
    catch (WithFileIoOps.IoError e) { check("wf-fifo-filesize", e.errno() == 29, "errno=" + e.errno()); }
    WithFileIoOps.close(fh);
    check("wf-handles-closed", WithFileIoOps.openHandleCountForTests() == 0, "open=0");
    System.out.println(failures == 0 ? "PROBE-OK" : "PROBE-FAILURES=" + failures);
    if (failures > 0) System.exit(1);
  }
}
"""
def _run_probe() -> dict[str, str]:
    if not RTS_JAR.is_file(): raise unittest.SkipTest("missing RTS jar; run `make rts-build-fast`")
    java = shutil.which("java") or str(Path(os.environ.get("JAVA_HOME", "")) / "bin" / "java")
    if not Path(java).is_file(): raise unittest.SkipTest("no java on PATH")
    out: dict[str, str] = {}
    with tempfile.TemporaryDirectory(prefix="w270-probe-") as tmp:
        src = Path(tmp) / "W270Probe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([RTS_SRC / n for n in ("PosixFdOps.java", "Weak.java", "WithFileIoOps.java")] + [src], classpath=[RTS_JAR])
        work = Path(tmp) / "work"; work.mkdir()
        env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("SECRET", "TOKEN", "PASSWORD"))}
        run = subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xverify:all", "-cp", f"{classes}:{RTS_JAR}", "ghcjvm.rts.W270Probe", str(work)], capture_output=True, text=True, timeout=300, check=False, env=env)
        for line in run.stdout.splitlines():
            if line.startswith(("PASS ", "FAIL ")): out[line.split(" ", 2)[1]] = line
            elif line.strip() == "PROBE-OK": out["PROBE-OK"] = "ok"
        out["_rc"] = str(run.returncode); out["_stderr"] = run.stderr[-800:]
    return out
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None: cls.out = _run_probe()
    def _pass(self, n: str) -> None: self.assertTrue(self.out.get(n, "").startswith("PASS"), self.out.get(n))
    def test_probe_ok(self) -> None:
        self.assertEqual(self.out.get("_rc"), "0", self.out.get("_stderr")); self.assertIn("PROBE-OK", self.out)
    def test_regression(self) -> None:
        for n in ("pipe2-rc", "weak-prompttag-key", "wf-fifo-filesize"): self._pass(n)
    def test_positive(self) -> None:
        for n in ("pipe2-roundtrip", "pipe2-close", "weak-prompttag-deref", "wf-filesize"): self._pass(n)
    def test_negative(self) -> None:
        for n in ("pipe2-badflags", "pipe2-null", "pipe2-short", "weak-string-key", "wf-handles-closed"): self._pass(n)
if __name__ == "__main__": unittest.main()
