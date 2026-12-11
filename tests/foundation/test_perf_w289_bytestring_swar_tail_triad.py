#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w289-e14): short/medium SWAR-tail compare/scan/pack.
Regression: aligned copy/compare, overlap memmove, n=0 end-exact, short
breakByte first-hit. Positive: seeded oracles, residues, len to 512/70, pack
0..40. Negative: past-end/negative/frozen/overlap/overrun/bad pack refuse."""
from __future__ import annotations
import os, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
WORK = ROOT / ".build" / "w289-e14"
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
JAVA = r'''package ghcjvm.rts;
import java.util.*;
public class Harness {
  static Info con(String n, int t) { return Info.constructor(n, t, new byte[0]); }
  static void ck(boolean c, String n) { if (!c) throw new AssertionError(n); } static ByteArray filled(byte[] p) { ByteArray a = ByteArrayOps.newByteArray(p.length);
    for (int i = 0; i < p.length; i++) ByteArrayOps.writeWord8(a, i, p[i] & 0xFFL); return a; }
  static byte[] bytesOf(ByteArray a) { byte[] p = new byte[(int) ByteArrayOps.sizeof(a)];
    for (int i = 0; i < p.length; i++) p[i] = (byte) ByteArrayOps.indexWord8(a, i); return p; }
  static boolean refuses(Runnable r) { try { r.run(); return false; } catch (RuntimeException e) { return true; } } static int naiveCmp(byte[] a, int ao, byte[] b, int bo, int n) { for (int i = 0; i < n; i++) { int x = a[ao + i] & 0xFF, y = b[bo + i] & 0xFF; if (x != y) return x - y; } return 0; }
  static Object bsOf(Info bsI, byte[] p) { return Con.make(bsI, new long[] {p.length}, new Object[] {Addr.staticBytes(p)}); }
  static Object spine(Info hs, Info w8, Object nil, byte[] p) { Object cur = nil;
    for (int i = p.length - 1; i >= 0; i--) cur = new Con.R2(hs, new Con.W1(w8, p[i] & 0xFFL), cur); return cur; } static boolean packedEq(Fiber f, byte[] p) { if (!(((Con) f.r[0]).ref(0) instanceof Addr a) || ((Con) f.r[0]).word(0) != p.length) return false;
    for (int i = 0; i < p.length; i++) if (a.readInt8Off(i) != p[i]) return false; return true; }
  static long idxRes(Fiber f, int rc) { return rc == 2 && f.r[0] instanceof Con.W1 w ? w.w0 : Long.MIN_VALUE; }
  public static void main(String[] z) {
    switch (z[0]) {
      case "regression" -> {
        byte[] src = "0123456789abcdef".getBytes();
        ByteArray s = filled(src), d = filled(new byte[16]);
        ByteArrayOps.copy(s, 8, d, 0, 8);
        ck(Arrays.equals(bytesOf(d), "89abcdef\0\0\0\0\0\0\0\0".getBytes()), "aligned-copy");
        ck(ByteArrayOps.compare(s, 0, s, 0, 16) == 0, "self-cmp");
        ck(ByteArrayOps.compare(s, 0, d, 8, 0) == 0, "n0-endexact");
        ByteArray ov = filled(src); ByteArrayOps.copy(ov, 0, ov, 4, 8);
        ck(Arrays.equals(bytesOf(ov), "012301234567cdef".getBytes()), "memmove");
        Info bsI = con("BS", 1), fpI = con("ForeignPtr", 0), idxI = con("I#x", 0);
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false); f.fuel = Abi.DEFAULT_FUEL;
        // Short breakByte: split at first needle (byte 3), not first mismatch (byte 0).
        ck(idxRes(f, ByteStringOps.tryBreakByte(f, bsOf(bsI, "abcXdef".getBytes()), 'X', bsI, fpI, idxI, true)) == 3, "break-short"); }
      case "positive" -> positive();
      case "negative" -> negative();
      default -> throw new AssertionError("case");
    }
    System.out.println("CASE-OK " + z[0]); }
  static void positive() {
    Random rnd = new Random(28914);
    for (int trial = 0; trial < 80; trial++) {
      int cap = 600; byte[] pa = new byte[cap]; rnd.nextBytes(pa);
      byte[] pb = pa.clone(); if (trial % 2 == 0) pb[rnd.nextInt(cap)] ^= 1;
      ByteArray a = filled(pa), b = filled(pb);
      int ao = rnd.nextInt(9), bo = rnd.nextInt(9), n = rnd.nextInt(513);
      n = Math.min(n, Math.min(cap - ao, cap - bo));
      long got = ByteArrayOps.compare(a, ao, b, bo, n), want = naiveCmp(pa, ao, pb, bo, n); ck(Long.signum(got) == Long.signum(want) && (want == 0 || got == want), "cmp-" + trial);
      ByteArray dst = filled(new byte[cap]);
      ByteArrayOps.copy(a, ao, dst, bo, n); byte[] expect = new byte[cap]; System.arraycopy(pa, ao, expect, bo, n);
      ck(Arrays.equals(bytesOf(dst), expect), "copy-" + trial); ByteArray st = filled(new byte[cap]);
      int so = rnd.nextInt(9), sn = Math.min(rnd.nextInt(513), cap - so);
      ByteArrayOps.set(st, so, sn, 0xA5); byte[] es = new byte[cap]; Arrays.fill(es, so, so + sn, (byte) 0xA5);
      ck(Arrays.equals(bytesOf(st), es), "set-" + trial); }
    Info bsI = con("BS", 1), fpI = con("ForeignPtr", 0), idxI = con("I#x", 0);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    Object tru = "TRUE", fls = "FALSE", lt = "LT", eq = "EQ", gt = "GT";
    for (int len = 0; len <= 70; len++) {
      byte[] p1 = new byte[len]; rnd.nextBytes(p1); byte[] p2 = p1.clone();
      int diffAt = len == 0 ? -1 : len - 1 - (len % 9);
      if (diffAt >= 0) p2[diffAt] ^= 1;
      Object b1 = bsOf(bsI, p1), b2 = bsOf(bsI, p2);
      f.fuel = Abi.DEFAULT_FUEL;
      ck(ByteStringOps.tryEqualsByte(f, b1, b2, bsI, fpI, tru, fls, true) == 2 && f.r[0].equals(diffAt >= 0 ? fls : tru), "bs-eq-" + len);
      f.fuel = Abi.DEFAULT_FUEL;
      int wantCmp = diffAt >= 0 ? Integer.signum((p1[diffAt] & 0xFF) - (p2[diffAt] & 0xFF)) : 0;
      ck(ByteStringOps.tryCompareByte(f, b1, b2, bsI, fpI, lt, eq, gt, true) == 2 && f.r[0].toString().equals(wantCmp < 0 ? "LT" : wantCmp > 0 ? "GT" : "EQ"), "bs-cmp-" + len);
      byte needle = len > 2 ? (byte) 0x5A : (byte) 0x41;
      byte[] q = p1.clone(); if (len > 2) q[len / 2] = needle;
      int first = -1, lead = 0; for (int i = 0; i < len; i++) { if (q[i] == needle) { if (first < 0) first = i; } else if (i == lead) lead = -1; if (lead == i) lead++; }
      if (lead < 0) lead = 0; while (lead < len && q[lead] == needle) lead++;
      f.fuel = Abi.DEFAULT_FUEL;
      ck(idxRes(f, ByteStringOps.tryBreakByte(f, bsOf(bsI, q), needle & 0xFFL, bsI, fpI, idxI, true)) == (first < 0 ? len : first), "bs-break-" + len);
      f.fuel = Abi.DEFAULT_FUEL;
      ck(idxRes(f, ByteStringOps.trySpanByte(f, bsOf(bsI, q), needle & 0xFFL, bsI, fpI, idxI, true)) == lead, "bs-span-" + len);
      f.fuel = Abi.DEFAULT_FUEL;
      long fi = idxRes(f, ByteStringOps.tryFindIndexByte(f, bsOf(bsI, q), needle & 0xFFL, bsI, fpI, idxI, true));
      ck(first < 0 ? fi == Long.MIN_VALUE : fi == first, "bs-find-" + len); }
    Info hsI = con(":", 0), nilI = con("[]", 1), w8I = con("W8#", 0), plI = con("PlainPtr", 0);
    Object nilV = Con.of0(nilI.tag);
    for (int len = 0; len <= 40; len++) { byte[] pp = new byte[len]; rnd.nextBytes(pp);
      f.fuel = Abi.DEFAULT_FUEL;
      ck(ByteStringPackOps.tryPackShort(f, spine(hsI, w8I, nilV, pp), null, hsI, nilI, nilV, w8I, bsI, fpI, plI, true) == 2 && packedEq(f, pp), "pack-u-" + len); f.fuel = Abi.DEFAULT_FUEL;
      ck(ByteStringPackOps.tryPackShort(f, spine(hsI, w8I, nilV, pp), new Con.W1(idxI, len), hsI, nilI, nilV, w8I, bsI, fpI, plI, true) == 2 && packedEq(f, pp), "pack-c-" + len); } } static void negative() {
    byte[] p = "0123456789abcdef".getBytes();
    ByteArray a = filled(p), b = filled(new byte[16]);
    ck(refuses(() -> ByteArrayOps.copy(a, 8, b, 0, 9)), "copy-pastend"); ck(refuses(() -> ByteArrayOps.copy(a, -1, b, 0, 1)), "copy-neg"); ck(refuses(() -> ByteArrayOps.copy(a, 0, b, 0, -1)), "copy-neglen");
    ck(refuses(() -> ByteArrayOps.compare(a, 0, b, 0, 17)), "cmp-pastend"); ck(refuses(() -> ByteArrayOps.compare(a, 17, b, 0, 0)), "cmp-n0-pastend"); ck(refuses(() -> ByteArrayOps.set(b, 15, 2, 1)), "set-pastend");
    ck(refuses(() -> ByteArrayOps.set(b, -1, 2, 1)), "set-neg");
    ByteArray frzDst = ByteArrayOps.freeze(b);
    ck(refuses(() -> ByteArrayOps.copy(a, 0, frzDst, 0, 8)), "copy-frozendst"); ck(refuses(() -> ByteArrayOps.set(frzDst, 0, 8, 1)), "set-frozen");
    System.setProperty("ghcjvm.checkPrimBounds", "true");
    try { ck(refuses(() -> ByteArrayOps.copy(ByteArrayOps.freeze(a), 0, ByteArrayOps.thaw(a), 4, 8)), "overlap-checked"); } finally { System.clearProperty("ghcjvm.checkPrimBounds"); }
    Info bsI = con("BS", 1), fpI = con("ForeignPtr", 0), idxI = con("I#x", 0);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    Object over = Con.make(bsI, new long[] {999}, new Object[] {Addr.staticBytes(p)});
    ck(ByteStringOps.tryEqualsByte(f, over, bsOf(bsI, p), bsI, fpI, "T", "F", true) == 0, "bs-overrun");
    ck(ByteStringOps.tryCompareByte(f, bsOf(bsI, p), over, bsI, fpI, "L", "E", "G", true) == 0, "bs-overrun2");
    ck(ByteStringOps.tryElemIndexByte(f, bsOf(bsI, p), 0x5A, bsI, fpI, idxI, true) == 0, "elem-absent");
    ck(ByteStringOps.tryElemIndexByte(f, bsOf(bsI, p), 300, bsI, fpI, idxI, true) == 0, "elem-needle");
    ck(ByteStringOps.tryBreakByte(f, over, 65, bsI, fpI, idxI, true) == 0, "break-overrun");
    Info hsI = con(":", 0), nilI = con("[]", 1), w8I = con("W8#", 0), plI = con("PlainPtr", 0);
    Object nilV = Con.of0(nilI.tag);
    Object badTail = new Con.R2(hsI, new Con.W1(w8I, 65), "tail");
    ck(ByteStringPackOps.tryPackShort(f, badTail, null, hsI, nilI, nilV, w8I, idxI, fpI, plI, true) == 0, "pack-badtail");
    Object abc = spine(hsI, w8I, nilV, "abc".getBytes());
    ck(ByteStringPackOps.tryPackShort(f, abc, new Con.W1(idxI, 5), hsI, nilI, nilV, w8I, idxI, fpI, plI, true) == 0, "pack-mismatch");
    ck(ByteStringPackOps.tryPackShort(f, abc, new Con.W1(idxI, 513), hsI, nilI, nilV, w8I, idxI, fpI, plI, true) == 0, "pack-overcap");
    ck(ByteStringPackOps.tryPackShort(f, abc, new Con.W1(idxI, -1), hsI, nilI, nilV, w8I, idxI, fpI, plI, true) == 0, "pack-neglen"); }
}
'''
class W289SwarTailTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.javac = resolve_javac(); cls.java = str(Path(cls.javac).parent / "java")
        assert Path(cls.java).is_file(), "java sibling of javac not found"
        WORK.mkdir(parents=True, exist_ok=True); src = WORK / "Harness.java"; src.write_text(JAVA, encoding="utf-8")
        prebuilt = ROOT / ".build" / "jvm" / "rts"
        assert (prebuilt / "ghcjvm/rts/ByteArray.class").is_file(), "prebuilt .build/jvm/rts required"
        owned = [RTS / n for n in ("ByteArrayOps.java", "ByteStringOps.java", "ByteStringPackOps.java", "MemchrIntrinsic.java")]
        cls.classes = cached_javac([*owned, src], classpath=[prebuilt], javac_bin=cls.javac, timeout_s=300)
        cls.cp = os.pathsep.join([str(cls.classes), str(prebuilt)])
    def run_case(self, case: str) -> None:
        p = subprocess.run([self.java, "-cp", self.cp, "ghcjvm.rts.Harness", case], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout[-2000:] + p.stderr[-2000:]); self.assertIn(f"CASE-OK {case}", p.stdout)
    def test_regression_aligned_overlap_and_short_break(self) -> None: self.run_case("regression")
    def test_positive_oracle_medium_lanes_and_pack(self) -> None: self.run_case("positive")
    def test_negative_fail_closed(self) -> None:
        self.run_case("negative"); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
