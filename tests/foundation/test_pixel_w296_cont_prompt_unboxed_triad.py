#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w296-p08): cont_missing_prompt_err rc=4 + unboxedsums + ghc-heap.

Regression: (1) a well-formed non-return frame above the matching prompt
FAULTed "non-return frame in continuation" (exit 4); native capture returns
NULL for every non-copyable frame and raises NoMatchingContinuationPrompt.
(2) Float#-bearing arity-3/4 scalar lane lists had no UnboxedRet carrier.
(3) HeapAddrOps/closureSize refused genuine heap carriers (HsArray,
ByteArray, MutVar, MVar, Weak, bare FUNCTION entries).
Positive (+): same-tag capture round-trips; cube carriers keep exact float
bits (neg zero, NaN payload, subnormal); identity (==) round-trip for every
admitted heap carrier; bare FUNCTION measures 1 like Pap.ofFunction.
Negative (-): dangling stack still FAULTs with no raise; null/string/numeric
carriers and Addr itself refuse; MutVar/bare CONSTRUCTOR refuse closureSize;
unknown carrier refuses with LinkageError. Refusals touch nothing.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"; BUILD = ROOT / ".build/jvm"
SRC = [RTS / n for n in ("ContinuationCapture.java", "ContinuationOps.java",
        "UnboxedRet.java", "HeapAddrOps.java", "HeapClosureOps.java")]
def _bin(n):
    h = os.environ.get("JAVA_HOME", ""); c = Path(h) / "bin" / n if h else None
    return str(c) if c and c.is_file() else shutil.which(n)
PROBE = r'''
package ghcjvm.rts;
import java.lang.reflect.Field; import sun.misc.Unsafe;
public final class W296Probe {
  static int fails = 0;
  static void eq(String n, Object g, Object w) {
    boolean ok = w == null ? g == null : w.equals(g);
    System.out.println((ok ? "ok " : "FAIL ") + n + "=" + g); if (!ok) fails++;
  }
  static final class Dummy extends Code {
    final Info fn = Info.blockWithFormal(this, 0, Abi.FUNCTION, "w296-fn", 0, 1, 2, 0, 0);
    final Info bad = Info.block(this, 0, Abi.FUNCTION, "w296-bad", 0, 0, 0, 0);
    final Object result = new Object(); Object seen;
    @Override public int run(int l, Fiber f) { seen = f.r[0]; f.clearResultBank(); f.r[0] = result; return Abi.RETURN; }
    @Override public Info info(int l) { return fn; }
  }
  static Fiber bank(long[] w, Object[] r) throws Exception {
    Field fl = Unsafe.class.getDeclaredField("theUnsafe"); fl.setAccessible(true);
    Fiber x = (Fiber) ((Unsafe) fl.get(null)).allocateInstance(Fiber.class);
    x.w = w; x.r = r; return x;
  }
  static Fiber stack(Dummy d, PromptTag tag, boolean badFrame) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    f.pushInfo(Stop.frame(0, 1));
    if (!f.reserve(0, 2)) throw new AssertionError("reserve");
    f.pushR(tag); f.pushInfo(PromptFrame.frame());
    if (badFrame) f.pushInfo(d.bad);
    return f;
  }
  static int fb(float v) { return Float.floatToRawIntBits(v); }
  public static void main(String[] a) throws Exception {
    Dummy d = new Dummy(); PromptTag tag = PromptTag.fresh();
    Fiber f = stack(d, tag, true); int refs = f.stackDepthRefs();
    int st = PromptTagOps.control0(f, tag, d.fn);
    eq("reg-cont-status", st, Abi.RAISE);
    eq("reg-cont-top", TopHandler.report("prog", f.raised.payload()),
        "prog: Uncaught exception ghc-internal:GHC.Internal.Control.Exception.Base.NoMatchingContinuationPrompt:\n\nGHC.Internal.Exts.control0#: no matching prompt in the current continuation\n");
    eq("reg-cont-preserved", f.stackDepthRefs(), refs);
    Fiber e = stack(d, tag, true);
    eq("reg-engine-fault", ContinuationOps.control0(e, tag, d.fn), Abi.FAULT); eq("reg-engine-text", e.faultMessage(), "control0 capture rejected: capture barrier before matching prompt");
    Fiber ok = stack(d, tag, false);
    eq("pos-roundtrip", PromptTagOps.control0(ok, tag, d.fn), Abi.CONTINUE);
    int drain = Dispatcher.run(ok);
    eq("pos-handler-pap", drain == Abi.DONE && d.seen instanceof Pap && ok.r[0] == d.result, true);
    UnboxedRet c1 = UnboxedRet.fromCarrier(UnboxedRet.RetFFF.class, bank(new long[] {0x8000_0000L, 1L, 0x7f7f_ffffL, 0}, new Object[4]));
    eq("RetFFF.f0-negzero", fb(((UnboxedRet.RetFFF) c1).f0), 0x8000_0000);
    eq("RetFFF.f1-subnormal", fb(((UnboxedRet.RetFFF) c1).f1), 1);
    eq("RetFFF.f2-max", fb(((UnboxedRet.RetFFF) c1).f2), 0x7f7f_ffff);
    UnboxedRet c2 = UnboxedRet.fromCarrier(UnboxedRet.RetWFW.class, bank(new long[] {-7L, 0x7fc0_0001L, 9L, 0}, new Object[4]));
    eq("RetWFW.w0", ((UnboxedRet.RetWFW) c2).w0, -7L);
    eq("RetWFW.nan", fb(((UnboxedRet.RetWFW) c2).f0), 0x7fc0_0001);
    eq("RetWFW.w1", ((UnboxedRet.RetWFW) c2).w1, 9L);
    UnboxedRet c3 = UnboxedRet.fromCarrier(UnboxedRet.RetFDFD.class,
        bank(new long[] {0x4110_0000L, Double.doubleToRawLongBits(8.1), 0xc120_0000L,
            Double.doubleToRawLongBits(-1.2)}, new Object[4]));
    eq("RetFDFD.f0", fb(((UnboxedRet.RetFDFD) c3).f0), 0x4110_0000);
    eq("RetFDFD.d0", ((UnboxedRet.RetFDFD) c3).d0, 8.1d);
    eq("RetFDFD.f1", fb(((UnboxedRet.RetFDFD) c3).f1), 0xc120_0000);
    eq("RetFDFD.d1", ((UnboxedRet.RetFDFD) c3).d1, -1.2d);
    Object[] carriers = {new HsArray(2), new ByteArray(4), new MutVar(new Object()),
        new MVar(), d.fn, bank(new long[4], new Object[4])};
    String[] names = {"HsArray", "ByteArray", "MutVar", "MVar", "BareFn", "Weak"};
    Field fl = Unsafe.class.getDeclaredField("theUnsafe"); fl.setAccessible(true);
    carriers[5] = ((Unsafe) fl.get(null)).allocateInstance(Weak.class);
    for (int i = 0; i < carriers.length; i++) eq("pos-addr-" + names[i], HeapAddrOps.toValue(HeapAddrOps.fromValue(carriers[i])) == carriers[i], true);
    Fiber sf = new Fiber(Abi.DEFAULT_FUEL, 128, true); sf.r[0] = "stale";
    eq("pos-size-barefn", HeapClosureOps.closureSize(sf, d.fn) == Abi.RETURN && sf.w[0] == 1 && sf.r[0] == null, true);
    Fiber dg = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    if (!dg.reserve(1, 0)) throw new AssertionError("reserve");
    dg.pushW(77L);
    eq("neg-dangling-fault", PromptTagOps.control0(dg, PromptTag.fresh(), d.fn), Abi.FAULT);
    eq("neg-dangling-raised", dg.raised, null);
    eq("neg-dangling-text", dg.faultMessage(), "control0 capture rejected: dangling stack word payload");
    for (Object badVal : new Object[] {null, "s", Integer.valueOf(3), new Addr[0][0]}) {
      boolean refused = false;
      try { HeapAddrOps.fromValue(badVal); } catch (IllegalStateException x) { refused = x.getMessage().contains("REFUSED"); }
      eq("neg-addr-refused", refused, true);
    }
    eq("neg-size-mutvar", HeapClosureOps.closureSize(sf, carriers[2]), Abi.FAULT);
    Info ctorInfo = Info.constructor("W296.C", 1, new byte[0]);
    eq("neg-size-ctorinfo", HeapClosureOps.closureSize(sf, ctorInfo), Abi.FAULT);
    eq("neg-size-null", HeapClosureOps.closureSize(sf, null), Abi.FAULT);
    try {
      UnboxedRet.fromCarrier(String.class, bank(new long[4], new Object[4]));
      eq("neg-unknown-carrier", "built", "LinkageError");
    } catch (LinkageError x) { eq("neg-unknown-carrier", "LinkageError", "LinkageError"); }
    System.out.println(fails == 0 ? "ALL-OK" : "FAILURES=" + fails);
  }
}
'''
class W296Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _bin("java") or not _bin("javac") or not (BUILD / "rts").is_dir():
            raise unittest.SkipTest("no JDK/built rts here")
        cls.td = tempfile.TemporaryDirectory()
        src = Path(cls.td.name) / "W296Probe.java"; src.write_text(PROBE, encoding="utf-8")
        fresh = cached_javac(SRC + [src], classpath=[BUILD / "rts"],
                             extra_flags=("-nowarn",), timeout_s=600)
        cp = os.pathsep.join([str(fresh), str(BUILD / "rts")])
        p = subprocess.run([_bin("java"), "--enable-native-access=ALL-UNNAMED", "-cp", cp, "ghcjvm.rts.W296Probe"],
                           cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        cls.out = p.stdout + p.stderr
    @classmethod
    def tearDownClass(cls): cls.td.cleanup()
    def test_triad(self):
        self.assertIn("ALL-OK", self.out, self.out); self.assertNotIn("FAIL ", self.out, self.out)
    def test_no_banned_git_log_s(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
