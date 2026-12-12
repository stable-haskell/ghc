#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w296-p03): refusal ops strlen, bytestring_is_valid_utf8, fps_count/maximum/minimum/intersperse, sbs_elem_index as RTS lanes + BytePackIntrinsic kinds. Regression: all seven lanes exact (were missing). Positive: seeded oracle 0..70, boxed+unpacked. Negative: overrun/needle>255/empty/null/overlong UTF-8 fail closed."""
from __future__ import annotations
import os, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
COMP = ROOT / "jvm/compiler/src/ghcjvm/compiler/BytePackIntrinsic.java"
WORK = ROOT / ".build/w296-p03"
JAVA = r'''package ghcjvm.rts;
import java.util.*;
public class Harness {
  static Info con(String n, int t) { return Info.constructor(n, t, new byte[0]); }
  static void ck(boolean c, String n) { if (!c) throw new AssertionError(n); }
  static Info bsI = con("BS", 1), fpI = con("ForeignPtr", 0), idxI = con("I#", 0),
      w8I = con("W8#", 0), plI = con("PlainPtr", 0);
  static Object bsOf(byte[] p) { return Con.make(bsI, new long[] {p.length}, new Object[] {Addr.staticBytes(p)}); }
  static Object bsBoxed(byte[] p) { Object fp = Con.make(fpI, null, new Object[] {Addr.staticBytes(p), Con.make(plI, null, new Object[] {p})});
    return Con.make(bsI, new long[] {p.length}, new Object[] {fp}); }
  static long res(Fiber f, int rc) { return rc == 2 && f.r[0] instanceof Con.W1 w ? w.w0 : Long.MIN_VALUE; }
  static Fiber fiber() { return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false); }
  static byte[] bsBytes(Object bs) { Con c = (Con) bs; Addr a = (Addr) c.ref(0); byte[] out = new byte[(int) c.word(0)]; for (int i = 0; i < out.length; i++) out[i] = a.readInt8Off(i); return out; }
  public static void main(String[] z) {
    switch (z[0]) { case "regression" -> regression(); case "positive" -> positive(); case "negative" -> negative();
      default -> throw new AssertionError("case"); }
    System.out.println("CASE-OK " + z[0]); }
  static void regression() {
    byte[] p = new byte[] {0x61, 0x00, 0x62}; // strlen stops at NUL
    ck(AddrCopyOps.strlenAddr(Addr.staticBytes(new byte[] {'h','i',0,'x'})) == 2, "strlen-nul");
    ck(AddrCopyOps.strlenAddr(Addr.staticBytes(new byte[] {'h','i'})) == 2, "strlen-virtual");
    ck(AddrCopyOps.isValidUtf8Addr(Addr.staticBytes("héllo".getBytes(java.nio.charset.StandardCharsets.UTF_8)), 6) == 1, "utf8-ok");
    ck(AddrCopyOps.fpsCountAddr(Addr.staticBytes(p), 3, 0x62) == 1, "fps-count");
    ck(AddrCopyOps.fpsMaximumAddr(Addr.staticBytes(p), 3) == 0x62, "fps-max");
    ck(AddrCopyOps.fpsMinimumAddr(Addr.staticBytes(p), 3) == 0, "fps-min");
    ck(AddrCopyOps.sbsElemIndexAddr(Addr.staticBytes(p), 3, 0x62) == 2, "sbs-index");
    Fiber f = fiber(); byte[] q = "banana".getBytes();
    ck(res(f, ByteStringOps.tryCountByte(f, bsOf(q), new Con.W1(w8I, 'a'), bsI, fpI, idxI, true)) == 3, "bs-count");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(res(f, ByteStringOps.tryMaximumByte(f, bsOf(q), bsI, fpI, w8I, true)) == 'n', "bs-max");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(res(f, ByteStringOps.tryMinimumByte(f, bsOf(q), bsI, fpI, w8I, true)) == 'a', "bs-min");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ByteStringOps.tryIsValidUtf8Byte(f, bsOf(new byte[] {(byte) 0xC3, 0x28}), bsI, fpI, "T", "F", true) == 2 && "F".equals(f.r[0]), "bs-utf8-bad");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ByteStringOps.tryIntersperseByte(f, bsOf("abc".getBytes()), new Con.W1(w8I, '-'), bsI, fpI, plI, true) == 2
        && Arrays.equals(bsBytes(f.r[0]), "a-b-c".getBytes()), "bs-intersperse"); }
  static void positive() {
    Random rnd = new Random(29603); Fiber f = fiber();
    for (int len = 0; len <= 70; len++) {
      byte[] p = new byte[len]; rnd.nextBytes(p);
      for (boolean boxed : new boolean[] {false, true}) {
        Object bs = boxed ? bsBoxed(p) : bsOf(p); boolean unp = !boxed;
        long cnt = 0, mx = -1, mn = 256, firstA = -1;
        for (int i = 0; i < len; i++) { int b = p[i] & 0xFF; if (b == 0x41) { cnt++; if (firstA < 0) firstA = i; } mx = Math.max(mx, b); mn = Math.min(mn, b); }
        f.fuel = Abi.DEFAULT_FUEL;
        ck(res(f, ByteStringPackOps.countEvaluated(f, bs, new Con.W1(w8I, 0x41), bsI, fpI, idxI, unp)) == cnt, "count-" + len + boxed);
        f.fuel = Abi.DEFAULT_FUEL;
        long gotMax = res(f, ByteStringPackOps.maximumEvaluated(f, bs, bsI, fpI, w8I, unp));
        ck(len == 0 ? gotMax == Long.MIN_VALUE : gotMax == mx, "max-" + len + boxed);
        f.fuel = Abi.DEFAULT_FUEL;
        long gotMin = res(f, ByteStringPackOps.minimumEvaluated(f, bs, bsI, fpI, w8I, unp));
        ck(len == 0 ? gotMin == Long.MIN_VALUE : gotMin == mn, "min-" + len + boxed);
        f.fuel = Abi.DEFAULT_FUEL;
        long ei = res(f, ByteStringPackOps.elemIndexEvaluated(f, bs, new Con.W1(w8I, 0x41), bsI, fpI, idxI, unp));
        ck(firstA < 0 ? ei == Long.MIN_VALUE : ei == firstA, "elem-" + len + boxed); }
      Addr a = Addr.staticBytes(p);
      ck(AddrCopyOps.fpsCountAddr(a, len, 0x41) == countOf(p, 0x41), "addr-count-" + len);
      ck(AddrCopyOps.sbsElemIndexAddr(a, len, 0x41) == firstOf(p, 0x41), "addr-sbs-" + len);
      byte[] expect = new byte[len == 0 ? 0 : 2 * len - 1];
      for (int i = 0; i < len; i++) { expect[2 * i] = p[i]; if (i + 1 < len) expect[2 * i + 1] = '-'; }
      f.fuel = Abi.DEFAULT_FUEL;
      ck(ByteStringOps.tryIntersperseByte(f, bsOf(p), new Con.W1(w8I, '-'), bsI, fpI, plI, true) == 2
          && Arrays.equals(bsBytes(f.r[0]), expect), "intersperse-" + len); }
    String good = "héllo→𝄞"; byte[] gb = good.getBytes(java.nio.charset.StandardCharsets.UTF_8);
    Fiber f2 = fiber();
    ck(ByteStringPackOps.isValidUtf8Evaluated(f2, bsOf(gb), bsI, fpI, "T", "F", true) == 2 && "T".equals(f2.r[0]), "utf8-good");
    ck(AddrCopyOps.isValidUtf8Addr(Addr.staticBytes(gb), gb.length) == 1, "addr-utf8-good");
    f2.fuel = Abi.DEFAULT_FUEL;
    ck(ByteStringPackOps.strlenAddrEvaluated(f2, Addr.staticBytes(new byte[] {'a','b',0,'c'}), idxI) == 2
        && res(f2, 2) == 2, "strlen-pack"); }
  static long countOf(byte[] p, int needle) { long n = 0; for (byte b : p) if ((b & 0xFF) == needle) n++; return n; }
  static long firstOf(byte[] p, int needle) { for (int i = 0; i < p.length; i++) if ((p[i] & 0xFF) == needle) return i; return -1; }
  static void negative() {
    Fiber f = fiber(); byte[] p = "abc".getBytes();
    Object over = Con.make(bsI, new long[] {999}, new Object[] {Addr.staticBytes(p)});
    ck(ByteStringOps.tryCountByte(f, over, new Con.W1(w8I, 'a'), bsI, fpI, idxI, true) == 0, "count-overrun");
    ck(ByteStringOps.tryMaximumByte(f, over, bsI, fpI, w8I, true) == 0, "max-overrun");
    ck(ByteStringOps.tryIsValidUtf8Byte(f, over, bsI, fpI, "T", "F", true) == 0, "utf8-overrun-decline");
    ck(ByteStringOps.tryIntersperseByte(f, over, new Con.W1(w8I, '-'), bsI, fpI, plI, true) == 0, "inter-overrun");
    ck(ByteStringOps.tryCountByte(f, bsOf(p), new Con.W1(w8I, 300), bsI, fpI, idxI, true) == 0, "count-needle300");
    ck(ByteStringOps.tryCountByte(f, bsOf(p), "thunk", bsI, fpI, idxI, true) == 0, "count-thunk");
    ck(ByteStringOps.tryMaximumByte(f, bsOf(new byte[0]), bsI, fpI, w8I, true) == 0, "max-empty");
    ck(ByteStringOps.tryMinimumByte(f, bsOf(new byte[0]), bsI, fpI, w8I, true) == 0, "min-empty");
    ck(AddrCopyOps.strlenAddr(null) == -1 && AddrCopyOps.strlenAddr("x") == -1, "strlen-refuse");
    ck(AddrCopyOps.strlenAddr(Addr.pure(7)) == -1, "strlen-pure");
    Addr a = Addr.staticBytes(p);
    ck(AddrCopyOps.fpsCountAddr(a, 99, 'a') == -1 && AddrCopyOps.fpsCountAddr(a, 3, 300) == -1, "count-addr-refuse");
    ck(AddrCopyOps.fpsMaximumAddr(a, 0) == -1 && AddrCopyOps.fpsMinimumAddr(a, -1) == -1, "maxmin-refuse");
    ck(AddrCopyOps.sbsElemIndexAddr(a, 99, 'a') == Long.MIN_VALUE, "sbs-refuse");
    ck(AddrCopyOps.sbsElemIndexAddr(a, 3, 'z') == -1, "sbs-absent");
    ck(AddrCopyOps.isValidUtf8Addr(a, 99) == -1, "utf8-refuse");
    ck(AddrCopyOps.isValidUtf8Addr(Addr.staticBytes(new byte[] {(byte) 0xC0, (byte) 0x80}), 2) == 0, "utf8-overlong");
    ck(AddrCopyOps.isValidUtf8Addr(Addr.staticBytes(new byte[] {(byte) 0xED, (byte) 0xA0, (byte) 0x80}), 3) == 0, "utf8-surrogate");
    ck(AddrCopyOps.isValidUtf8Addr(Addr.staticBytes(new byte[] {(byte) 0xF4, (byte) 0x90, (byte) 0x80, (byte) 0x80}), 4) == 0, "utf8-too-large");
    ck(AddrCopyOps.isValidUtf8Addr(Addr.staticBytes(new byte[] {(byte) 0xE2, (byte) 0x82}), 2) == 0, "utf8-truncated"); }
}
'''
class W296Tests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.javac = resolve_javac(); cls.java = str(Path(cls.javac).parent / "java")
        WORK.mkdir(parents=True, exist_ok=True); src = WORK / "Harness.java"
        src.write_text(JAVA, encoding="utf-8")
        prebuilt = ROOT / ".build" / "jvm" / "rts"
        if not (prebuilt / "ghcjvm/rts/ByteArray.class").is_file():
            raise unittest.SkipTest("prebuilt .build/jvm/rts required (make rts-build-fast)")
        owned = [RTS / n for n in ("ByteStringOps.java", "ByteStringPackOps.java", "AddrCopyOps.java")]
        cls.classes = cached_javac([*owned, src], classpath=[prebuilt], javac_bin=cls.javac, timeout_s=300)
        cls.cp = os.pathsep.join([str(cls.classes), str(prebuilt)])
    def run_case(self, case):
        p = subprocess.run([self.java, "-cp", self.cp, "ghcjvm.rts.Harness", case], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout[-2000:] + p.stderr[-2000:]); self.assertIn(f"CASE-OK {case}", p.stdout)
    def test_regression_missing_ops_now_wired(self): self.run_case("regression")
    def test_positive_seeded_oracle(self): self.run_case("positive")
    def test_negative_fail_closed(self):
        self.run_case("negative"); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        src = COMP.read_text(encoding="utf-8")
        for pin in ("countEvaluated", "maximumEvaluated", "minimumEvaluated", "intersperseEvaluated",
                    "isValidUtf8Evaluated", "elemIndexEvaluated", "strlenAddrEvaluated", "cstringLength"):
            self.assertIn(pin, src)
if __name__ == "__main__":
    unittest.main()
