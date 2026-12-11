#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w280-s4d: SWAR BS equals/compare + packWords/elem unroll.
Pre-fix: no byte[]/seg mismatch+compare lanes, no tryEquals/CompareByte, scalar pack/elem.
(+): mismatch/compare/indexOf == naive oracles (byte+seg, lens 0..200 incl >32), BS verdicts,
pack 0..20+64 counted+uncounted. (-): null/neg refuse, overrun/non-BS/bad-tail/demand decline."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MC = ROOT / "jvm/rts/src/ghcjvm/rts/MemchrIntrinsic.java"
BS = ROOT / "jvm/rts/src/ghcjvm/rts/ByteStringOps.java"
PK = ROOT / "jvm/rts/src/ghcjvm/rts/ByteStringPackOps.java"
LO = ROOT / "jvm/rts/src/ghcjvm/rts/ListOps.java"
RTS = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
import java.lang.foreign.MemorySegment; import java.util.*;
public final class W280S4dCheck {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static int naiveMis(byte[] a, int ao, byte[] b, int bo, int len) { int i = 0; while (i < len && a[ao + i] == b[bo + i]) i++; return i; }
  static int naiveCmp(byte[] a, int ao, int al, byte[] b, int bo, int bl) { int n = Math.min(al, bl), m = naiveMis(a, ao, b, bo, n); return m < n ? Integer.compare(a[ao + m] & 0xFF, b[bo + m] & 0xFF) : Integer.compare(al, bl); }
  static long naiveIdx(byte[] a, int ao, int len, byte nd) { for (int i = 0; i < len; i++) if (a[ao + i] == nd) return i; return -1; }
  static Info con(String n, int t) { return Info.constructor(n, t, new byte[0]); }
  static Object bsOf(Info bsI, byte[] p) { return Con.make(bsI, new long[] {p.length}, new Object[] {Addr.staticBytes(p)}); }
  static Object spine(Info hs, Info w8, Object nil, byte[] p) { Object cur = nil; for (int i = p.length - 1; i >= 0; i--) cur = new Con.R2(hs, new Con.W1(w8, p[i] & 0xFFL), cur); return cur; }
  static boolean packedEq(Fiber f, byte[] p) {
    if (!(((Con) f.r[0]).ref(0) instanceof Addr a)) return false;
    for (int i = 0; i < p.length; i++) if (a.readInt8Off(i) != p[i]) return false;
    return ((Con) f.r[0]).word(0) == p.length;
  }
  public static void main(String[] z) {
    Random rnd = new Random(280);
    for (int t = 0; t < 220; t++) {
      int la = t < 45 ? t : rnd.nextInt(210), lb = t < 45 ? Math.max(0, t - 3) : rnd.nextInt(210);
      byte[] a = new byte[la + 13], b = new byte[lb + 13]; rnd.nextBytes(a); rnd.nextBytes(b);
      int ao = rnd.nextInt(7), bo = rnd.nextInt(7), n = Math.min(la, lb);
      if (t % 3 == 0 && n > 40) System.arraycopy(a, ao, b, bo, 40); // equal long prefix
      ck(MemchrIntrinsic.mismatch(a, ao, b, bo, n) == naiveMis(a, ao, b, bo, n), "mis");
      ck(MemchrIntrinsic.compare(a, ao, la, b, bo, lb) == naiveCmp(a, ao, la, b, bo, lb), "cmp");
      MemorySegment sa = MemorySegment.ofArray(a), sb = MemorySegment.ofArray(b);
      ck(MemchrIntrinsic.mismatch(sa, ao, sb, bo, n) == naiveMis(a, ao, b, bo, n), "mis-seg");
      ck(MemchrIntrinsic.compare(sa, ao, la, sb, bo, lb) == naiveCmp(a, ao, la, b, bo, lb), "cmp-seg");
      byte nd = (byte) rnd.nextInt(256);
      if (la > 50 && t % 2 == 0) a[ao + 33] = nd; // inside 4-word unroll span
      ck(MemchrIntrinsic.indexOf(a, ao, la, nd) == naiveIdx(a, ao, la, nd), "idx");
      ck(MemchrIntrinsic.indexOf(sa, ao, la, nd) == naiveIdx(a, ao, la, nd), "idx-seg");
    }
    ck(MemchrIntrinsic.compare(new byte[] {(byte) 0xFF}, 0, 1, new byte[] {0}, 0, 1) == 1, "cmp-unsigned");
    ck(MemchrIntrinsic.mismatch(new byte[0], 0, new byte[0], 0, 0) == 0, "mis-empty");
    for (Runnable r : new Runnable[] {() -> MemchrIntrinsic.mismatch((byte[]) null, 0, new byte[1], 0, 1),
        () -> MemchrIntrinsic.mismatch(new byte[1], 0, new byte[1], 0, -1),
        () -> MemchrIntrinsic.compare((byte[]) null, 0, 1, new byte[1], 0, 1),
        () -> MemchrIntrinsic.compare(new byte[1], 0, -2, new byte[1], 0, 1),
        () -> MemchrIntrinsic.mismatch((MemorySegment) null, 0, MemorySegment.ofArray(new byte[1]), 0, 1)}) {
      boolean ref = false; try { r.run(); } catch (IllegalArgumentException e) { ref = true; }
      ck(ref, "neg-span");
    }
    Info bsI = con("BS", 1), fpI = con("ForeignPtr", 0), idxI = con("I#x", 0);
    Object tru = "TRUE", fls = "FALSE", lt = "LT", eq = "EQ", gt = "GT";
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    byte[] p1 = "hello world, swar pack!".getBytes(), p2 = p1.clone(), p3 = p1.clone();
    p3[20] = 'X'; byte[] frozen = p1.clone();
    Object b1 = bsOf(bsI, p1), b2 = bsOf(bsI, p2), b3 = bsOf(bsI, p3);
    ck(ByteStringOps.tryEqualsByte(f, b1, b2, bsI, fpI, tru, fls, true) == 2 && f.r[0] == tru, "bs-eq");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ByteStringOps.tryEqualsByte(f, b1, b3, bsI, fpI, tru, fls, true) == 2 && f.r[0] == fls, "bs-ne");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ByteStringOps.tryEqualsByte(f, b1, b1, bsI, fpI, tru, fls, true) == 2 && f.r[0] == tru, "bs-self");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ByteStringOps.tryCompareByte(f, b3, b1, bsI, fpI, lt, eq, gt, true) == 2 && f.r[0] == lt, "bs-lt");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ByteStringOps.tryCompareByte(f, b1, b3, bsI, fpI, lt, eq, gt, true) == 2 && f.r[0] == gt, "bs-gt");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ByteStringOps.tryCompareByte(f, b1, b2, bsI, fpI, lt, eq, gt, true) == 2 && f.r[0] == eq, "bs-eq2");
    f.fuel = Abi.DEFAULT_FUEL;
    Object shortBs = bsOf(bsI, "hello".getBytes());
    ck(ByteStringOps.tryCompareByte(f, shortBs, b1, bsI, fpI, lt, eq, gt, true) == 2 && f.r[0] == lt, "bs-prefix-lt");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ByteStringOps.tryEqualsByte(f, "nope", b1, bsI, fpI, tru, fls, true) == 0, "bs-nonbs-a");
    ck(ByteStringOps.tryEqualsByte(f, b1, "nope", bsI, fpI, tru, fls, true) == 0, "bs-nonbs-b");
    Object over = Con.make(bsI, new long[] {999}, new Object[] {Addr.staticBytes(p1)});
    ck(ByteStringOps.tryCompareByte(f, over, b1, bsI, fpI, lt, eq, gt, true) == 0, "bs-overrun");
    ck(Arrays.equals(p1, frozen), "bs-frozen");
    Info hsI = con(":", 0), nilI = con("[]", 1), w8I = con("W8#", 0), plI = con("PlainPtr", 0);
    Object nilV = Con.of0(nilI.tag);
    Random r2 = new Random(7);
    for (int len = 0; len <= 20; len++) {
      byte[] pp = new byte[len]; r2.nextBytes(pp);
      f.fuel = Abi.DEFAULT_FUEL;
      ck(ByteStringPackOps.tryPackShort(f, spine(hsI, w8I, nilV, pp), null, hsI, nilI, nilV, w8I, bsI, fpI, plI, true) == 2
          && packedEq(f, pp), "pack-uncounted-" + len);
      f.fuel = Abi.DEFAULT_FUEL;
      ck(ByteStringPackOps.tryPackShort(f, spine(hsI, w8I, nilV, pp), new Con.W1(idxI, len), hsI, nilI, nilV, w8I, bsI, fpI, plI, true) == 2
          && packedEq(f, pp), "pack-counted-" + len);
    }
    byte[] big = new byte[64]; r2.nextBytes(big); f.fuel = Abi.DEFAULT_FUEL;
    ck(ByteStringPackOps.tryPackShort(f, spine(hsI, w8I, nilV, big), new Con.W1(idxI, 64), hsI, nilI, nilV, w8I, bsI, fpI, plI, true) == 2
        && packedEq(f, big), "pack-64");
    Object badTail = new Con.R2(hsI, new Con.W1(w8I, 65), "tail");
    ck(ByteStringPackOps.tryPackShort(f, badTail, null, hsI, nilI, nilV, w8I, bsI, fpI, plI, true) == 0, "pack-badtail");
    Object mismatchLen = spine(hsI, w8I, nilV, "abc".getBytes());
    ck(ByteStringPackOps.tryPackShort(f, mismatchLen, new Con.W1(idxI, 5), hsI, nilI, nilV, w8I, bsI, fpI, plI, true) == 0, "pack-demand-mismatch");
    ck(ByteStringPackOps.tryPackShort(f, mismatchLen, new Con.W1(idxI, -1), hsI, nilI, nilV, w8I, bsI, fpI, plI, true) == 0, "pack-neg");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES");
    if (bad != 0) System.exit(1);
  }
}
"""

class W280Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS / "ghcjvm/rts/MemchrIntrinsic.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w280-s4d-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W280S4dCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS])

    def test_regression_shape(self) -> None:
        mc, bs, pk, lo = MC.read_text(), BS.read_text(), PK.read_text(), LO.read_text()
        for good in ("Arrays.mismatch(a, aOff, aOff + len, b, bOff, bOff + len)", "static int compare(byte[]",
                     "at + 32 <= end", "at + 32L <= len"):
            self.assertIn(good, mc)
        self.assertIn("tryEqualsByte", bs); self.assertIn("tryCompareByte", bs)
        self.assertIn("packWords 4x unroll", pk); self.assertIn("fastThreadIdHead", lo)
        self.assertIn("elem 4x unroll", lo)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS}", "ghcjvm.rts.W280S4dCheck"],
                           capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("ALL OK", p.stdout)

if __name__ == "__main__":
    unittest.main()
