#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w294-p08): Float# lanes in UnboxedRet carriers.
Regression: every scalar rep rode a carrier (word/double/ref cube plus
double+ref pairs) except Float#, so unboxed-sum alternatives carrying a
Float# (unboxedsums3 `(# Void | Float# #)`, unboxedsums6 nested sums)
had no carrier shape. Fix: seven Float# pair carriers with exact
fromCarrier arms (Float# bank lane = raw binary32 bits zero-extended).
Positive (+): boundary floats (neg zero, NaN payload, subnormal) keep
exact bits. Negative (-): unknown carrier refuses with LinkageError,
and fromBanks refuses a doubles-bearing ref triple instead of silently
dropping the double lane into RetRR.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"; BUILD = ROOT / ".build/jvm"
def _bin(n):
    h = os.environ.get("JAVA_HOME", ""); c = Path(h) / "bin" / n if h else None
    return str(c) if c and c.is_file() else shutil.which(n)
PROBE = r'''
import ghcjvm.rts.Fiber; import ghcjvm.rts.UnboxedRet;
import java.lang.reflect.Field; import sun.misc.Unsafe;
public final class W294Probe {
  static int fails = 0;
  static void eq(String n, Object g, Object w) {
    boolean ok = w == null ? g == null : w.equals(g);
    System.out.println((ok ? "ok " : "FAIL ") + n + "=" + g); if (!ok) fails++;
  }
  static Fiber fiber(long[] w, Object[] r) throws Exception {
    Field f = Unsafe.class.getDeclaredField("theUnsafe"); f.setAccessible(true);
    Fiber x = (Fiber) ((Unsafe) f.get(null)).allocateInstance(Fiber.class);
    x.w = w; x.r = r; return x;
  }
  static int fb(float v) { return Float.floatToRawIntBits(v); }
  public static void main(String[] a) throws Exception {
    Object ref = new Object();
    UnboxedRet c1 = UnboxedRet.fromCarrier(UnboxedRet.RetFW.class,
        fiber(new long[] {0x8000_0000L, -1L, 0, 0}, new Object[4]));
    eq("RetFW.f0", fb(((UnboxedRet.RetFW) c1).f0), 0x8000_0000);
    eq("RetFW.w0", ((UnboxedRet.RetFW) c1).w0, -1L);
    UnboxedRet c2 = UnboxedRet.fromCarrier(UnboxedRet.RetWF.class,
        fiber(new long[] {0L, 0x7fc0_0001L, 0, 0}, new Object[4]));
    eq("RetWF.w0", ((UnboxedRet.RetWF) c2).w0, 0L);
    eq("RetWF.f0", fb(((UnboxedRet.RetWF) c2).f0), 0x7fc0_0001);
    UnboxedRet c3 = UnboxedRet.fromCarrier(UnboxedRet.RetFF.class,
        fiber(new long[] {1L, 0x7f7f_ffffL, 0, 0}, new Object[4]));
    eq("RetFF.f0", fb(((UnboxedRet.RetFF) c3).f0), 1);
    eq("RetFF.f1", fb(((UnboxedRet.RetFF) c3).f1), 0x7f7f_ffff);
    Object[] bank = {ref, null, null, null};
    UnboxedRet c4 = UnboxedRet.fromCarrier(UnboxedRet.RetFR.class,
        fiber(new long[] {0x4110_0000L, 0, 0, 0}, bank));
    eq("RetFR.f0", fb(((UnboxedRet.RetFR) c4).f0), 0x4110_0000);
    eq("RetFR.r0", ((UnboxedRet.RetFR) c4).r0, ref);
    eq("RetFR.cleared", bank[0], null);
    UnboxedRet c5 = UnboxedRet.fromCarrier(UnboxedRet.RetRF.class,
        fiber(new long[] {0xc120_0000L, 0, 0, 0}, new Object[] {ref, null, null, null}));
    eq("RetRF.r0", ((UnboxedRet.RetRF) c5).r0, ref);
    eq("RetRF.f0", fb(((UnboxedRet.RetRF) c5).f0), 0xc120_0000);
    UnboxedRet c6 = UnboxedRet.fromCarrier(UnboxedRet.RetFD.class,
        fiber(new long[] {0x4110_0000L, Double.doubleToRawLongBits(8.1), 0, 0}, new Object[4]));
    eq("RetFD.f0", fb(((UnboxedRet.RetFD) c6).f0), 0x4110_0000);
    eq("RetFD.d0", ((UnboxedRet.RetFD) c6).d0, 8.1d);
    UnboxedRet c7 = UnboxedRet.fromCarrier(UnboxedRet.RetDF.class,
        fiber(new long[] {Double.doubleToRawLongBits(-1.2), 0x3f80_0000L, 0, 0}, new Object[4]));
    eq("RetDF.d0", ((UnboxedRet.RetDF) c7).d0, -1.2d);
    eq("RetDF.f0", fb(((UnboxedRet.RetDF) c7).f0), 0x3f80_0000);
    try {
      UnboxedRet.fromCarrier(String.class, fiber(new long[4], new Object[4]));
      eq("unknownCarrier", "built", "LinkageError");
    } catch (LinkageError e) { eq("unknownCarrier", "LinkageError", "LinkageError"); }
    try {
      UnboxedRet.fromBanks(fiber(new long[4], new Object[] {ref, ref, null, null}), 0, 2, 1);
      eq("doublesRefused", "built", "LinkageError");
    } catch (LinkageError e) { eq("doublesRefused", "LinkageError", "LinkageError"); }
    UnboxedRet c8 = UnboxedRet.fromBanks(fiber(new long[4], new Object[] {ref, ref, null, null}), 0, 2, 0);
    eq("plainRetRR", c8.getClass().getSimpleName(), "RetRR");
    System.out.println(fails == 0 ? "ALL-OK" : "FAILURES=" + fails);
  }
}
'''
class W294Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _bin("java") or not _bin("javac") or not (BUILD / "rts").is_dir():
            raise unittest.SkipTest("no JDK/built rts here")
        cls.td = tempfile.TemporaryDirectory()
        src = Path(cls.td.name) / "W294Probe.java"; src.write_text(PROBE, encoding="utf-8")
        fresh = cached_javac([RTS / "UnboxedRet.java", src], classpath=[BUILD / "rts"],
                             extra_flags=("-nowarn",), timeout_s=600)
        cp = os.pathsep.join([str(fresh), str(BUILD / "rts")])
        p = subprocess.run([_bin("java"), "-cp", cp, "W294Probe"], cwd=str(ROOT),
                           capture_output=True, text=True, timeout=300)
        cls.out = p.stdout + p.stderr
    @classmethod
    def tearDownClass(cls): cls.td.cleanup()
    def test_regression_float_carriers_and_guard(self):
        self.assertIn("ALL-OK", self.out, self.out); self.assertNotIn("FAIL ", self.out, self.out)
    def test_no_banned_git_log_s(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
