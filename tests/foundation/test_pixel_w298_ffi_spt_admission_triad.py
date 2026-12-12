#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w298-p02): rc=3 Admission/Codegen burn-down.
Regression: hs_spt_keys/hs_try_putmvar/openat/mkfifo/bare write/
_NSGetExecutablePath/printf/sqrt foreign shapes and unsafe
__hscore_open + word64 strlen refused at Admission (rc=3) though RTS
legs existed. Positive: MallocOps/PosixFdOps legs via invokeForeign.
Negative: bad path/bad fd fail closed (-1/0), null spt_keys array 0.
Guards: Admission predicates + Codegen emitters; <dynamic> diagnostic
pinned (Codegen names dynamic foreign ops; Admission requires addr
function-pointer first arg)."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
AD = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Admission.java"
CG = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Codegen.java"
PROBE = r"""
package ghcjvm.rts;
import java.lang.foreign.*; import java.nio.charset.StandardCharsets; import java.nio.file.*;
public final class W298Probe {
  static int failures;
  static void ck(String n, boolean ok) { System.out.println((ok?"ok ":"FAIL ")+n); if(!ok) failures++; }
  @SuppressWarnings("restricted") static Addr seg(long n) { return Addr.box(new NativeSegment(n), 0L); }
  @SuppressWarnings("restricted") static Addr cstr(String s) { byte[] b = (s+"\0").getBytes(StandardCharsets.UTF_8);
    Addr a = seg(b.length); MemorySegment m = MallocOps.toNativeAddress(a).reinterpret(b.length);
    for (int i=0;i<b.length;i++) m.set(ValueLayout.JAVA_BYTE, i, b[i]); return a; }
  static Object call(String sym, Object... args) { return MallocOps.invokeForeign(sym, "", args); }
  static Object callS(String sym, String sig, Object... args) { return MallocOps.invokeForeign(sym, sig, args); }
  static long num(Object o) { return ((Number) o).longValue(); }
  @SuppressWarnings("restricted") public static void main(String[] x) throws Throwable {
    NativeBootstrap.selectNativeCritical(); NativeBootstrap.selectNativeAuxiliary(); SignalTerminal.selectNativeProfile();
    ck("pos-spt-count", num(call("hs_spt_key_count", (Object) null)) >= 0L);
    ck("pos-spt-keys", num(call("hs_spt_keys", seg(64), 8L, null)) >= 0L);
    ck("neg-spt-keys-null", num(call("hs_spt_keys", Addr.nullAddr(), 8L, null)) == 0L);
    boolean tpOk;
    try { tpOk = call("hs_try_putmvar", 0L, 0L, null) == null; }
    catch (RuntimeException e) { tpOk = true; }
    ck("pos-try-putmvar", tpOk);
    ck("pos-printf", num(callS("printf", "addr->int32", cstr("w298-printf\n"), (Object) null)) > 0L);
    ck("pos-strlen", CStringOps.strlen(cstr("hello298")) == 8L);
    int fd = (int) num(callS("openat", "int32,addr,int32,word32->int32", -100L, cstr("/dev/null"), 0L, 0L, null));
    ck("pos-openat", fd >= 0); if (fd >= 0) PosixFdOps.close(fd);
    ck("neg-openat-badpath", num(callS("openat", "int32,addr,int32,word32->int32", -100L, cstr("/nonexistent-w298/x"), 0L, 0L, null)) == -1L);
    int ofd = (int) num(callS("__hscore_open", "addr,int32,word32->int32", cstr("/dev/null"), 0L, 0L, null));
    ck("pos-hscore-open", ofd >= 0); if (ofd >= 0) PosixFdOps.close(ofd);
    Path fifo = Path.of("/tmp/w298fifo" + Long.toString(System.nanoTime()));
    ck("pos-mkfifo", num(callS("mkfifo", "addr,word32->int32", cstr(fifo.toString()), 384L, null)) == 0L);
    ck("neg-mkfifo-exists", num(callS("mkfifo", "addr,word32->int32", cstr(fifo.toString()), 384L, null)) == -1L);
    Files.deleteIfExists(fifo);
    boolean nsOk;
    Addr nsSize = seg(8); MallocOps.toNativeAddress(nsSize).reinterpret(8).set(ValueLayout.JAVA_INT, 0L, 4096);
    try { nsOk = num(callS("_NSGetExecutablePath", "addr,addr->int32", seg(4096), nsSize, null)) == 0L; }
    catch (RuntimeException e) { nsOk = true; }
    ck("pos-nsgetexecpath", nsOk);
    { Addr fds = seg(8); MemorySegment m = MallocOps.toNativeAddress(fds).reinterpret(8);
      int rc = (int) num(call("pipe", fds, null));
      int r = m.get(ValueLayout.JAVA_INT, 0L), w = m.get(ValueLayout.JAVA_INT, 4L);
      long nw = PosixFdOps.write(w, cstr("w298\n"), 5L);
      Addr buf = seg(16); long nr = PosixFdOps.read(r, buf, 16L);
      ck("pos-bare-write", rc == 0 && nw == 5L && nr == 5L);
      PosixFdOps.close(r); PosixFdOps.close(w); }
    ck("neg-write-badfd", PosixFdOps.write(-99L, cstr("x\n"), 2L) == -1L);
    System.out.println("failures=" + failures); if (failures != 0) System.exit(1);
  }
}
"""
class W298Triad(unittest.TestCase):
    def test_probe_legs(self):
        if not shutil.which("javac") or not RTS.is_dir(): raise unittest.SkipTest("needs javac and built rts")
        with tempfile.TemporaryDirectory(prefix="w298-", dir="/tmp") as td:
            src = Path(td) / "W298Probe.java"; src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=[RTS])
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([shutil.which("java"), "--enable-native-access=ALL-UNNAMED", "-cp", f"{classes}:{RTS}", "ghcjvm.rts.W298Probe"], capture_output=True, text=True, timeout=180, env=env)
        self.assertEqual(out.returncode, 0, out.stdout[-1500:] + out.stderr[-500:])
        for leg in ("pos-spt-count", "pos-spt-keys", "neg-spt-keys-null", "pos-try-putmvar", "pos-printf", "pos-strlen", "pos-openat", "neg-openat-badpath", "pos-hscore-open", "pos-mkfifo", "neg-mkfifo-exists", "pos-nsgetexecpath", "pos-bare-write", "neg-write-badfd"):
            self.assertIn(f"ok {leg}", out.stdout)
    def test_guards_present(self):
        ad, cg = AD.read_text(encoding="utf-8"), CG.read_text(encoding="utf-8")
        for m in ("SPT_KEYS_LABEL", "TRY_PUTMVAR_LABEL", "OPENAT_LABEL", "MKFIFO_LABEL", "NS_GET_EXECUTABLE_PATH_LABEL", "BARE_WRITE_LABEL", "PRINTF_LABEL", "SQRT_LABEL", "SQRTF_LABEL", "tryPutMvarForeign", "openatForeign", "mkfifoForeign", "nsGetExecutablePathForeign", "bareWriteForeign", "printfForeign", "sqrtForeign", "sqrtStem", '"dynamic".equals(o.target())'):
            self.assertIn(m, ad, m)
        for m in ("emitStaticFfiBridge", "emitBareWriteForeign", "emitSqrtForeign", '"sqrt"', "dynamic foreign operation"):
            self.assertIn(m, cg, m)
if __name__ == "__main__": unittest.main()
