#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w281-s4c: SWAR break/span/findIndex + List length/elem/splitAt.
Pre-fix: no leadingEq/spanNotEq/leadingAny SWAR lanes (span/break scalar tails),
indexOfAny single-word, no tryBreak/Span/FindIndexByte, scalar wlenAcc chunk,
4x elem, no splitAtEvaluated. (+): == naive oracles byte+seg (lens 0..260 >32),
BS index lanes, len 0..130, elem hits at 0/7/8/63/69, splitAt prefix/suffix.
(-): null/neg refuse, absent findIndex/needle>255/non-BS/overrun decline,
bad-tail dict declines. Regression: pins fail pre-fix (missing lanes)."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MC = ROOT / "jvm/rts/src/ghcjvm/rts/MemchrIntrinsic.java"
BS = ROOT / "jvm/rts/src/ghcjvm/rts/ByteStringOps.java"
LO = ROOT / "jvm/rts/src/ghcjvm/rts/ListOps.java"
RTS = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
import java.lang.foreign.MemorySegment; import java.util.*;
public final class W281S4cCheck {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static final class FailCode extends Code { public int run(int l, Fiber f) { return f.fault("w281"); } public Info info(int l) { return null; } }
  static long naiveIdx(byte[] a, int o, int len, byte nd) { for (int i = 0; i < len; i++) if (a[o+i]==nd) return i; return -1; }
  static long naiveLeadEq(byte[] a, int o, int len, byte nd) { int i = 0; while (i < len && a[o+i]==nd) i++; return i; }
  static long naiveLeadAny(byte[] a, int o, int len, byte[] ns) { int i = 0; while (i < len) { boolean in = false; for (byte n: ns) in |= a[o+i]==n; if (!in) break; i++; } return i; }
  static Info con(String n, int t) { return Info.constructor(n, t, new byte[0]); }
  static Object bsOf(Info b, byte[] p) { return Con.make(b, new long[] {p.length}, new Object[] {Addr.staticBytes(p)}); }
  static Object spine(Info hs, Object nil, String s) { Object c = nil; for (int i = s.length()-1; i >= 0; i--) c = new Con.R2(hs, s.substring(i,i+1), c); return c; }
  static String flat(Object xs, Info hs, Object nil) { StringBuilder sb = new StringBuilder(); while (xs instanceof Con.R2 c && c.info == hs) { sb.append(c.r0); xs = c.r1; } return xs == nil ? sb.toString() : "BAD"; }
  public static void main(String[] z) {
    Random rnd = new Random(281);
    byte[][] sets = {{'a','b'}, {' ', '\t'}, {0, (byte) 0xFF}};
    for (int t = 0; t < 180; t++) {
      int len = t < 40 ? t : rnd.nextInt(260);
      byte[] a = new byte[len + 13]; rnd.nextBytes(a);
      for (int i = 0; i < len; i++) if (rnd.nextInt(3) == 0) a[i] = (byte) ('a' + rnd.nextInt(3));
      int off = rnd.nextInt(9); byte nd = (byte) ('a' + rnd.nextInt(3));
      MemorySegment seg = MemorySegment.ofArray(a);
      long idx = naiveIdx(a, off, len, nd), brk = idx < 0 ? len : idx;
      ck(MemchrIntrinsic.spanNotEq(a, off, len, nd) == brk, "brk");
      ck(MemchrIntrinsic.spanNotEq(seg, off, len, nd) == brk, "brk-seg");
      ck(MemchrIntrinsic.leadingEq(a, off, len, nd) == naiveLeadEq(a, off, len, nd), "lead");
      ck(MemchrIntrinsic.leadingEq(seg, off, len, nd) == naiveLeadEq(a, off, len, nd), "lead-seg");
      long any = naiveIdx(a, off, len, nd);
      long anyHit = -1; for (byte[] ns : sets) { long w = -1; for (int i = 0; i < len; i++) { boolean in = false; for (byte n : ns) in |= a[off+i]==n; if (in) { w = i; break; } } ck(MemchrIntrinsic.indexOfAny(a, off, len, ns) == w, "any"); ck(MemchrIntrinsic.indexOfAny(seg, off, len, ns) == w, "any-seg"); ck(MemchrIntrinsic.leadingAny(a, off, len, ns) == naiveLeadAny(a, off, len, ns), "leadAny"); ck(MemchrIntrinsic.leadingAny(seg, off, len, ns) == naiveLeadAny(a, off, len, ns), "leadAny-seg"); }
      ck(any == idx, "any-self");
    }
    ck(MemchrIntrinsic.leadingEq("aaaaaaaaab".getBytes(), 0, 10, (byte) 'a') == 9, "lead9");
    ck(MemchrIntrinsic.spanNotEq("xyz".getBytes(), 0, 3, (byte) 'q') == 3, "brk-absent-len");
    for (Runnable r : new Runnable[] {() -> MemchrIntrinsic.leadingEq((byte[]) null, 0, 1, (byte) 1), () -> MemchrIntrinsic.spanNotEq(new byte[2], 0, -1, (byte) 1), () -> MemchrIntrinsic.leadingAny(new byte[2], 0, 1, null), () -> MemchrIntrinsic.leadingEq((MemorySegment) null, 0, 1, (byte) 1), () -> MemchrIntrinsic.spanNotEq((MemorySegment) null, 0, 1, (byte) 1)}) {
      boolean ref = false; try { r.run(); } catch (IllegalArgumentException e) { ref = true; } ck(ref, "neg-span");
    }
    Info bsI = con("BS", 1), fpI = con("FP", 0), idxI = con("I#", 0);
    byte[] pl = "aaabaaaaabaaaa".getBytes(); byte[] frozen = pl.clone();
    Object bs = bsOf(bsI, pl);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    ck(ByteStringOps.tryBreakByte(f, bs, 'b', bsI, fpI, idxI, true) == 2 && ((Con.W1) f.r[0]).w0 == 3, "bs-break");
    f.fuel = Abi.DEFAULT_FUEL; ck(ByteStringOps.tryBreakByte(f, bs, 'z', bsI, fpI, idxI, true) == 2 && ((Con.W1) f.r[0]).w0 == pl.length, "bs-break-absent");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ByteStringOps.trySpanByte(f, bs, 'a', bsI, fpI, idxI, true) == 2 && ((Con.W1) f.r[0]).w0 == 3, "bs-span");
    f.fuel = Abi.DEFAULT_FUEL; ck(ByteStringOps.trySpanByte(f, bs, 'b', bsI, fpI, idxI, true) == 2 && ((Con.W1) f.r[0]).w0 == 0, "bs-span0");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ByteStringOps.tryFindIndexByte(f, bs, 'b', bsI, fpI, idxI, true) == 2 && ((Con.W1) f.r[0]).w0 == 3, "bs-find");
    f.fuel = Abi.DEFAULT_FUEL; ck(ByteStringOps.tryFindIndexByte(f, bs, 'z', bsI, fpI, idxI, true) == 0, "bs-find-absent");
    ck(ByteStringOps.tryBreakByte(f, bs, 256, bsI, fpI, idxI, true) == 0, "bs-256");
    ck(ByteStringOps.trySpanByte(f, "nope", 'a', bsI, fpI, idxI, true) == 0, "bs-nonbs");
    Object over = Con.make(bsI, new long[] {999}, new Object[] {Addr.staticBytes(pl)});
    ck(ByteStringOps.tryFindIndexByte(f, over, 'a', bsI, fpI, idxI, true) == 0, "bs-overrun");
    ck(Arrays.equals(pl, frozen), "bs-frozen");
    Info hsI = con(":", 0), nilI = con("[]", 1); Object nilV = Con.of0(nilI.tag);
    for (int len : new int[] {0, 1, 7, 8, 9, 63, 64, 65, 130}) {
      f.fuel = Abi.DEFAULT_FUEL;
      ck(ListOps.wlenAcc(f, spine(hsI, nilV, "x".repeat(len)), 5, hsI, nilI, nilV) == 2 && f.w[0] == 5L + len, "len-" + len);
    }
    Object badTail = new Con.R2(hsI, "a", "tail-not-cons");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ListOps.wlenAcc(f, badTail, 0, hsI, nilI, nilV) == 1 && f.w[0] == 1, "len-badtail-adv");
    Object full = spine(hsI, nilV, "abcdef");
    Object tail4 = ((Con.R2) ((Con.R2) ((Con.R2) full).r1).r1).r1;
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ListOps.splitAtEvaluated(f, 3, full, hsI, nilI, nilV) == 2 && flat(f.r[0], hsI, nilV).equals("abc") && f.r[1] == tail4, "split3");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ListOps.splitAtEvaluated(f, 0, full, hsI, nilI, nilV) == 2 && f.r[0] == nilV && f.r[1] == full, "split0");
    f.fuel = Abi.DEFAULT_FUEL; ck(ListOps.splitAtEvaluated(f, -2, full, hsI, nilI, nilV) == 2 && f.r[0] == nilV && f.r[1] == full, "split-neg");
    f.fuel = Abi.DEFAULT_FUEL; ck(ListOps.splitAtEvaluated(f, 99, spine(hsI, nilV, "abc"), hsI, nilI, nilV) == 2 && flat(f.r[0], hsI, nilV).equals("abc") && f.r[1] == nilV, "split-overlen");
    ck(ListOps.splitAtEvaluated(f, 3, badTail, hsI, nilI, nilV) == 0, "split-badtail");
    ck(ListOps.splitAtEvaluated(f, 65, spine(hsI, nilV, "x".repeat(70)), hsI, nilI, nilV) == 0, "split-overcap");
    Scheduler sch = new Scheduler(1);
    Info dummy = Info.blockWithFormal(new FailCode(), 0, Abi.FUNCTION, "w281-dummy", 0, 0, 0, 0, 0);
    Fiber fa = sch.newRoot(0, 1000, 64, false, dummy, false), fb = sch.newRoot(0, 1000, 64, false, dummy, false);
    ThreadId ta = ThreadId.forFiber(fa), tb = ThreadId.forFiber(fb);
    Info tidI = con("ThreadId", 1);
    Object boxA = new Con.R1(tidI, ta), boxB = new Con.R1(tidI, tb);
    Info funI = Info.blockWithFormal(new FailCode(), 0, Abi.FUNCTION, ListOps.EQ_THREAD_ID_METHOD, 0, 0, 2, 0, 0);
    Object dict = Con.make(con("EqDict", 0), new long[0], new Object[] {new Pap.C0(funI, 2)});
    for (int pos : new int[] {0, 7, 8, 63, 69}) {
      Object cur = nilV; for (int i = 69; i >= 0; i--) cur = new Con.R2(hsI, i == pos ? boxB : boxA, cur);
      f.fuel = Abi.DEFAULT_FUEL;
      ck(ListOps.elemThreadId(f, dict, boxB, cur, hsI, nilI, nilV, "FALSE", "TRUE") == 2 && f.r[0] == "TRUE", "elem-" + pos);
    }
    Object none = nilV; for (int i = 0; i < 70; i++) none = new Con.R2(hsI, boxA, none);
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ListOps.elemThreadId(f, dict, boxB, none, hsI, nilI, nilV, "FALSE", "TRUE") == 2 && f.r[0] == "FALSE", "elem-absent");
    ck(ListOps.elemThreadId(f, "bad-dict", boxB, none, hsI, nilI, nilV, "FALSE", "TRUE") == 0, "elem-baddict");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES");
    if (bad != 0) System.exit(1);
  }
}
"""

class W281Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS / "ghcjvm/rts/MemchrIntrinsic.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w281-s4c-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W281S4cCheck.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS])

    def test_regression_shape(self) -> None:
        mc, bs, lo = MC.read_text(), BS.read_text(), LO.read_text()
        for good in ("leadingEq", "spanNotEq", "leadingAny"):
            self.assertIn(good, mc)
        for good in ("tryBreakByte", "trySpanByte", "tryFindIndexByte"):
            self.assertIn(good, bs)
        for good in ("splitAtEvaluated", "wlenAcc 8x unroll", "elem 8x unroll"):
            self.assertIn(good, lo)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS}", "ghcjvm.rts.W281S4cCheck"],
                           capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("ALL OK", p.stdout)

if __name__ == "__main__":
    unittest.main()
