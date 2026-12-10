#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w277-s3c: trace stderr flush + process/fd cloexec.

Regression: PosixFdOps.write(2) bypassed DeviceWrite's stdout drain, so a
Debug.Trace.trace line (fd 2) overtook earlier buffered stdout in a merged
stream (trace001 ordering); pipe2's pipe(2) fallback ignored F_SETFD/F_GETFL
failures and returned success with ends lacking O_CLOEXEC/O_NONBLOCK;
process spawns forked beside buffered stdout (child inheriting fd 1
overtook parent bytes) and spawnProcessFd trusted closed redirect fds.
+: trace line flushed+newline-terminated, fd-2 write drains stdout, pipe2
O_CLOEXEC bits read back via F_GETFD, inherit/discard spawns drain first,
HsHandle pending bytes survive close for drain.
-: null trace, bogus pipe2 flags, redirect fd < -1 / closed fd refuse closed.
"""
from __future__ import annotations
import functools, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, resolve_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
SRCS = [RTS / n for n in ("HsHandle.java", "PosixFdOps.java", "DirectoryAndProcessOps.java")]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.io.*; import java.nio.charset.StandardCharsets; import java.util.*;
public final class W277Probe {
  static int fails = 0;
  static void ck(String n, boolean ok) { System.out.println((ok?"PASS ":"FAIL ")+n); if(!ok) fails++; }
  static void rf(String n, Runnable r) { try { r.run(); ck(n,false); }
    catch (IllegalStateException e) { ck(n, e.getMessage()!=null && e.getMessage().startsWith("REFUSED:")); }
    catch (Throwable t) { ck(n,false); } }
  static byte[] u(String s){ return s.getBytes(StandardCharsets.UTF_8); }
  static long buffered(String s) { DeviceWrite.resetStdoutForTests();
    DeviceWrite.setStdoutBufferForTests(true); DeviceWrite.writeStdout(u(s),0,u(s).length);
    return DeviceWrite.directWriteCountForTests(); }
  static final class PCode extends Code { final Info self=Info.block(this,0,Abi.FUNCTION,"w277",0,0,0,0);
    public int run(int l,Fiber f){return Abi.RETURN;} public Info info(int l){return self;} }
  public static void main(String[] a) throws Exception {
    PosixFdOps.selectNativeProfile();
    ByteArrayOutputStream cap = new ByteArrayOutputStream();
    PrintStream origErr = System.err; System.setErr(new PrintStream(cap,true,StandardCharsets.UTF_8));
    ck("trace-flush-stdout", buffered("OUT\n")==0 && HsHandle.traceToStderr("msg")==4
        && DeviceWrite.directWriteCountForTests()>0 && cap.toString(StandardCharsets.UTF_8).equals("msg\n"));
    ck("trace-newline-once", HsHandle.traceToStderr("x\n")==2
        && cap.toString(StandardCharsets.UTF_8).equals("msg\nx\n"));
    System.setErr(origErr);
    NativeSegment seg = new NativeSegment(16); seg.setByte(0,(byte)'E');
    long before = buffered("OUT2\n");
    ck("posix-write2-flush", before==0 && PosixFdOps.write(2L,Addr.nativeAddr(seg,0),1L)==1L
        && DeviceWrite.directWriteCountForTests()>0);
    NativeSegment pf = new NativeSegment(8); Addr fa = Addr.nativeAddr(pf,0);
    int cloexec = PosixFdOps.oCloexec();
    ck("pipe2-cloexec", PosixFdOps.pipe2(fa, cloexec)==0
        && (PosixFdOps.fcntlRead(pf.segment().get(java.lang.foreign.ValueLayout.JAVA_INT,0L),PosixFdOps.fcntlGetfd())&1)==1
        && (PosixFdOps.fcntlRead(pf.segment().get(java.lang.foreign.ValueLayout.JAVA_INT,4L),PosixFdOps.fcntlGetfd())&1)==1);
    int rfd = pf.segment().get(java.lang.foreign.ValueLayout.JAVA_INT,0L);
    int wfd = pf.segment().get(java.lang.foreign.ValueLayout.JAVA_INT,4L);
    PosixFdOps.close(rfd); PosixFdOps.close(wfd);
    DeviceErrno.set(DeviceErrno.EINVAL);
    ck("pipe2-badflags", PosixFdOps.pipe2(fa, 1L<<30)==-1 && DeviceErrno.get()==DeviceErrno.EINVAL);
    ck("spawn-inherit-flush", buffered("OUT3\n")==0
        && DirectoryAndProcessOps.spawnProcessInherit(new String[]{"/usr/bin/true"},null)>0
        && DeviceWrite.directWriteCountForTests()>0);
    ck("spawn-discard-flush", buffered("OUT4\n")==0
        && DirectoryAndProcessOps.spawnProcess(new String[]{"/usr/bin/true"},null)>0
        && DeviceWrite.directWriteCountForTests()>0);
    ck("spawnfd-closed-refused", DirectoryAndProcessOps.spawnProcessFd(
        new String[]{"/usr/bin/true"},null,-1,9999,-1)==DirectoryAndProcessOps.INVALID_HANDLE
        && DirectoryAndProcessOps.spawnProcessFd(new String[]{"/usr/bin/true"},null,-2,-1,-1)
        ==DirectoryAndProcessOps.INVALID_HANDLE);
    PCode pc = new PCode();
    HsHandle hh = HsHandle.export(Pap.ofN(Info.block(pc,0,Abi.PAP,"w277h",0,0,0,0),pc.self,new long[0],new Object[0],new byte[0],1));
    hh.bufferEncoded(u("keep")); hh.close();
    ck("handle-pending-survives-close", Arrays.equals(hh.flushEncodingBuffer(),u("keep")));
    rf("trace-null-refused", () -> HsHandle.traceToStderr(null));
    rf("buffer-after-close", () -> hh.bufferEncoded(u("z")));
    seg.close(); pf.close(); DeviceWrite.resetStdoutForTests();
    if (fails>0){ System.out.println("PROBE-FAILURES="+fails); System.exit(1);} System.out.println("PROBE-OK");
  }
}
"""
@functools.lru_cache(maxsize=1)
def _probe() -> dict:
    out = {}
    with tempfile.TemporaryDirectory(prefix="w277s3c-") as tmp:
        src = Path(tmp) / "W277Probe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([*SRCS, src], classpath=[RTS_CLASSES], javac_bin=resolve_javac())
        java = str(Path(resolve_javac()).parent / "java")
        run = subprocess.run([java, "--enable-native-access=ALL-UNNAMED",
                              "-cp", f"{classes}:{RTS_CLASSES}", "ghcjvm.rts.W277Probe"],
                             capture_output=True, timeout=120, check=False)
        assert run.returncode == 0, run.stdout[-1500:] + run.stderr[-1500:]
        for line in run.stdout.decode().splitlines():
            if line.startswith(("PASS ", "FAIL ")):
                out[line.split()[1]] = line.startswith("PASS")
    return out
class Triad(unittest.TestCase):
    def need(self, *names):
        for n in names: self.assertTrue(_probe().get(n), n)
    def test_regression(self): self.need("posix-write2-flush", "trace-flush-stdout", "pipe2-cloexec")
    def test_positive(self):
        self.need("trace-newline-once", "spawn-inherit-flush", "spawn-discard-flush", "handle-pending-survives-close")
    def test_negative(self): self.need("pipe2-badflags", "spawnfd-closed-refused", "trace-null-refused", "buffer-after-close")
    def test_source_pins(self):
        for f, sigs in (("HsHandle.java",("traceToStderr",)),("PosixFdOps.java",("applyPipeFallbackFlags",)),
                        ("DirectoryAndProcessOps.java",("spawnProcessFd",))):
            text = (RTS / f).read_text(encoding="utf-8")
            for sig in sigs: self.assertIn(sig, text, sig)
if __name__ == "__main__":
    unittest.main()
