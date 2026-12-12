#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w297-p04): rc=3 admission burn-down.
Regression: runInteractiveProcess/sleep/pipe/setNumCapabilities shapes
refused at Admission (rc=3) though RTS legs existed or were trivial;
dead-region Throwable frames failed gcdeInteger b172 at assertBuiltSizes.
Positive: MallocOps legs via invokeForeign (interactive cat round-trip
through created pipes, sleep, pipe, capabilities, GC-count, spt count);
source guards for Admission/Codegen rows and dead-region stripping.
Negative: child_group pointer and bad fd fail closed (-1 + failedDoing);
null pipe Addr refuses."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
AD = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Admission.java"
CG = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Codegen.java"
MO = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "MallocOps.java"
PROBE = r"""
package ghcjvm.rts;
import java.lang.foreign.*; import java.nio.charset.StandardCharsets; import java.util.*;
public final class W297Probe {
  static int failures;
  static void ck(String n, boolean ok) { System.out.println((ok?"ok ":"FAIL ")+n); if(!ok) failures++; }
  @SuppressWarnings("restricted") static Addr seg(long n) { return Addr.box(new NativeSegment(n), 0L); }
  @SuppressWarnings("restricted") static Addr cstr(String s) { byte[] b = (s+"\0").getBytes(StandardCharsets.UTF_8);
    Addr a = seg(b.length); MemorySegment m = MallocOps.toNativeAddress(a).reinterpret(b.length);
    for (int i=0;i<b.length;i++) m.set(ValueLayout.JAVA_BYTE, i, b[i]); return a; }
  @SuppressWarnings("restricted") static Addr ptrArray(Addr... elems) { Addr a = seg((elems.length+1)*8L);
    MemorySegment m = MallocOps.toNativeAddress(a).reinterpret((elems.length+1)*8L);
    for (int i=0;i<elems.length;i++) m.set(ValueLayout.JAVA_LONG, i*8L, MallocOps.toNativeAddress(elems[i]).address());
    m.set(ValueLayout.JAVA_LONG, elems.length*8L, 0L); return a; }
  static Object call(String sym, Object... args) { return MallocOps.invokeForeign(sym, "", args); }
  @SuppressWarnings("restricted") public static void main(String[] x) throws Throwable {
    NativeBootstrap.selectNativeCritical(); NativeBootstrap.selectNativeAuxiliary(); SignalTerminal.selectNativeProfile();
    ck("reg-setnumcaps", call("setNumCapabilities", 2L, null) == null);
    ck("reg-sleep0", ((Number) call("sleep", 0L, null)).longValue() == 0L);
    long t0 = System.nanoTime(); long rem = ((Number) call("sleep", 1L, null)).longValue();
    ck("pos-sleep1", rem == 0L && System.nanoTime()-t0 >= 900_000_000L);
    { Addr fds = seg(8); int rc = ((Number) call("pipe", fds, null)).intValue();
      MemorySegment m = MallocOps.toNativeAddress(fds).reinterpret(8);
      int r = m.get(ValueLayout.JAVA_INT, 0L), w = m.get(ValueLayout.JAVA_INT, 4L);
      ck("pos-pipe", rc == 0 && r >= 0 && w >= 0 && r != w); PosixFdOps.close(r); PosixFdOps.close(w); }
    { Addr argv = ptrArray(cstr("/bin/cat")); Addr in = seg(4), out = seg(4), err = seg(4), fail = seg(8);
      Object h = call("runInteractiveProcess", argv, Addr.nullAddr(), Addr.nullAddr(), -1L, -1L, -1L, in, out, err, Addr.nullAddr(), Addr.nullAddr(), 0L, fail, null);
      long handle = ((Number) h).longValue();
      int wfd = MallocOps.toNativeAddress(in).reinterpret(4).get(ValueLayout.JAVA_INT, 0L);
      int rfd = MallocOps.toNativeAddress(out).reinterpret(4).get(ValueLayout.JAVA_INT, 0L);
      Addr buf = seg(64); MemorySegment bm = MallocOps.toNativeAddress(buf).reinterpret(64);
      PosixFdOps.write(wfd, cstr("hello297\n"), 9L);
      PosixFdOps.close(wfd);
      StringBuilder sb = new StringBuilder();
      while (true) { long n = PosixFdOps.read(rfd, buf, 64L); if (n <= 0) break;
        for (long i = 0; i < n; i++) sb.append((char) bm.get(ValueLayout.JAVA_BYTE, i)); }
      PosixFdOps.close(rfd);
      int efd = MallocOps.toNativeAddress(err).reinterpret(4).get(ValueLayout.JAVA_INT, 0L);
      if (efd >= 0) PosixFdOps.close(efd);
      int wrc = DirectoryAndProcessOps.waitForProcess(handle);
      ck("pos-interactive-cat", handle > 0 && sb.toString().equals("hello297\n") && wrc == 0); }
    { Addr fail = seg(8); Object h = call("runInteractiveProcess", ptrArray(cstr("/bin/true")), Addr.nullAddr(), Addr.nullAddr(), -1L, -1L, -1L, seg(4), seg(4), seg(4), seg(8), Addr.nullAddr(), 0L, fail, null);
      long fp = MallocOps.toNativeAddress(fail).reinterpret(8).get(ValueLayout.JAVA_LONG, 0L);
      ck("neg-child-group", ((Number) h).longValue() == -1L && fp != 0L); }
    { Addr fail = seg(8); Object h = call("runInteractiveProcess", ptrArray(cstr("/bin/true")), Addr.nullAddr(), Addr.nullAddr(), -99L, -1L, -1L, seg(4), seg(4), seg(4), Addr.nullAddr(), Addr.nullAddr(), 0L, fail, null);
      ck("neg-bad-fd", ((Number) h).longValue() == -1L && MallocOps.toNativeAddress(fail).reinterpret(8).get(ValueLayout.JAVA_LONG, 0L) != 0L); }
    { boolean refused = false; try { call("pipe", Addr.nullAddr(), null); } catch (RuntimeException e) { refused = true; }
      ck("neg-pipe-null", refused); }
    ck("pos-spt-count", ((Number) call("hs_spt_key_count", (Object) null)).longValue() >= 0L);
    ck("pos-performgc-", call("performGC_", (Object) null) == null);
    System.out.println("failures=" + failures); if (failures != 0) System.exit(1);
  }
}
"""
class W297Triad(unittest.TestCase):
    def test_probe_legs(self):
        if not shutil.which("javac") or not RTS.is_dir(): raise unittest.SkipTest("needs javac and built rts")
        with tempfile.TemporaryDirectory(prefix="w297-", dir="/tmp") as td:
            src = Path(td) / "W297Probe.java"; src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=[RTS])
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([shutil.which("java"), "--enable-native-access=ALL-UNNAMED", "-cp", f"{classes}:{RTS}", "ghcjvm.rts.W297Probe"], capture_output=True, text=True, timeout=180, env=env)
        self.assertEqual(out.returncode, 0, out.stdout[-1500:] + out.stderr[-500:])
        for leg in ("reg-setnumcaps", "reg-sleep0", "pos-sleep1", "pos-pipe", "pos-interactive-cat", "neg-child-group", "neg-bad-fd", "neg-pipe-null", "pos-spt-count", "pos-performgc-"):
            self.assertIn(f"ok {leg}", out.stdout)
    def test_guards_present(self):
        ad, cg, mo = AD.read_text(encoding="utf-8"), CG.read_text(encoding="utf-8"), MO.read_text(encoding="utf-8")
        for m in ("SET_NUM_CAPABILITIES_LABEL", "PIPE_LABEL", "SLEEP_LABEL", "RUN_INTERACTIVE_PROCESS_LABEL", "PERFORM_GC_UNDERSCORE_LABEL", "setNumCapabilitiesForeign", "runInteractiveProcessForeign", "sleepForeign", "pipeForeign", '"interruptible".equals(o.safety())', '"source".equals(t.tick())'):
            self.assertIn(m, ad, m)
        for m in ("stripDeadThrowableRegions", "emitPipeForeign", "emitRunInteractiveProcess", "emitSetNumCapabilities", "PERFORM_GC_UNDERSCORE_LABEL"):
            self.assertIn(m, cg, m)
        for m in ('case "sleep"', 'case "pipe"', 'case "runInteractiveProcess"', 'case "performGC_"', "runInteractiveProcess("):
            self.assertIn(m, mo, m)
if __name__ == "__main__": unittest.main()
