#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w279-s4c: SWAR ws/quote/delim scans + strict append/reverse.
Pre-fix: byte[] indexOf assembled 8 bytes scalar-wise; no indexOfAny/
skipWhitespace lanes; append/reverse re-dispatched isNil+asCons + headAt
chains per cell. (+): SWAR == naive oracles, BS skipWs/two-needle DONE,
spines len 0..9 + identity. (-): absent, control-char stop, null/negative
refuse, overrun/non-BS/bad-tail decline, frozen inputs. Regression: pins fail pre-fix."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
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
public final class W279S4cCheck {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static boolean ws(int b) { return b == 32 || b == 9 || b == 10 || b == 13; }
  static long naiveAny(byte[] a, int off, int len, byte[] ns) {
    for (int i = 0; i < len; i++) for (byte n : ns) if (a[off + i] == n) return i; return -1;
  }
  static long naiveSkip(byte[] a, int off, int len) {
    int i = 0; while (i < len && ws(a[off + i] & 0xFF)) i++; return i;
  }
  static Info con(String n, int t) { return Info.constructor(n, t, new byte[0]); }
  static Object spine(Info hs, Object nil, String s) {
    Object cur = nil; for (int i = s.length() - 1; i >= 0; i--) cur = new Con.R2(hs, s.substring(i, i + 1), cur); return cur;
  }
  static String flat(Object xs, Info hs, Object nil) {
    StringBuilder sb = new StringBuilder();
    while (xs instanceof Con.R2 c && c.info == hs) { sb.append(c.r0); xs = c.r1; }
    return xs == nil ? sb.toString() : "BAD:" + sb;
  }
  public static void main(String[] z) {
    Random rnd = new Random(279);
    byte[][] sets = {{'"', '\\'}, {',', ':', '}', ']', '{', '['}, {' ', '\t', '\n', '\r'}};
    for (int t = 0; t < 250; t++) {
      int len = t < 40 ? t : rnd.nextInt(400);
      byte[] a = new byte[len + 11]; rnd.nextBytes(a);
      for (int i = 0; i < len; i++) if (rnd.nextInt(4) == 0) a[i] = sets[0][rnd.nextInt(2)];
      int off = rnd.nextInt(9);
      MemorySegment seg = MemorySegment.ofArray(a);
      for (byte nd : new byte[] {0, 65, (byte) 0xFF}) {
        long w = naiveAny(a, off, len, new byte[] {nd});
        ck(MemchrIntrinsic.indexOf(a, off, len, nd) == w, "idx");
        ck(MemchrIntrinsic.indexOf(seg, off, len, nd) == w, "idx-seg");
      }
      for (byte[] ns : sets) {
        long w = naiveAny(a, off, len, ns);
        ck(MemchrIntrinsic.indexOfAny(a, off, len, ns) == w, "any");
        ck(MemchrIntrinsic.indexOfAny(seg, off, len, ns) == w, "any-seg");
      }
      ck(MemchrIntrinsic.skipWhitespace(a, off, len) == naiveSkip(a, off, len), "skipws");
      ck(MemchrIntrinsic.skipWhitespace(seg, off, len) == naiveSkip(a, off, len), "skipws-seg");
      ck(MemchrIntrinsic.indexOfAny(a, off, len, new byte[0]) == -1, "any-empty");
    }
    byte[] wsd = " \t\n\r  {\"k\": [1,2]}".getBytes();
    ck(MemchrIntrinsic.skipWhitespace(wsd, 0, wsd.length) == 6, "ws6"); ck(MemchrIntrinsic.skipWhitespace(" \t\n\r ".repeat(4).getBytes(), 0, 20) == 20, "ws20-all");
    ck(MemchrIntrinsic.skipWhitespace(new byte[] {' ', 1, ' '}, 0, 3) == 1, "ws-ctl-stops");
    ck(MemchrIntrinsic.indexOfAny(wsd, 0, wsd.length, new byte[] {'"', '\\'}) == 7, "quote7");
    for (Runnable r : new Runnable[] {() -> MemchrIntrinsic.indexOfAny((byte[]) null, 0, 1, new byte[] {1}),
        () -> MemchrIntrinsic.indexOfAny(new byte[2], 0, -1, new byte[] {1}),
        () -> MemchrIntrinsic.indexOfAny(new byte[2], 0, 1, null),
        () -> MemchrIntrinsic.skipWhitespace((byte[]) null, 0, 1), () -> MemchrIntrinsic.skipWhitespace(new byte[2], 0, -5)}) {
      boolean ref = false; try { r.run(); } catch (IllegalArgumentException e) { ref = true; }
      ck(ref, "neg-span");
    }
    Info bsI = con("BS", 1), fpI = con("ForeignPtr", 0), idxI = con("I#x", 0);
    byte[] pl = " \t\n {\"a\\b\"}".getBytes(); byte[] frozen = pl.clone();
    Con bs = Con.make(bsI, new long[] {pl.length}, new Object[] {Addr.staticBytes(pl)});
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    ck(ByteStringOps.trySkipWhitespaceByte(f, bs, bsI, fpI, idxI, true) == 2
        && ((Con.W1) f.r[0]).w0 == 4, "bs-skipws");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ByteStringOps.tryIndexOfAnyByte(f, bs, '"', '\\', bsI, fpI, idxI, true) == 2
        && ((Con.W1) f.r[0]).w0 == 5, "bs-quote");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ByteStringOps.tryIndexOfAnyByte(f, bs, 'z', 'y', bsI, fpI, idxI, true) == 0, "bs-any-absent");
    ck(ByteStringOps.tryIndexOfAnyByte(f, bs, 256, 'y', bsI, fpI, idxI, true) == 0, "bs-256");
    ck(ByteStringOps.trySkipWhitespaceByte(f, "nope", bsI, fpI, idxI, true) == 0, "bs-nonbs");
    Con over = Con.make(bsI, new long[] {999}, new Object[] {Addr.staticBytes(pl)});
    ck(ByteStringOps.trySkipWhitespaceByte(f, over, bsI, fpI, idxI, true) == 0, "bs-overrun");
    ck(Arrays.equals(pl, frozen), "bs-frozen");
    Info hsI = con(":", 0), nilI = con("[]", 1);
    Object nilV = Con.of0(nilI.tag);
    for (String s : new String[] {"", "a", "ab", "abcd", "abcde", "abcdefghij"}) {
      f.fuel = Abi.DEFAULT_FUEL;
      ck(ListOps.reverseEvaluated(f, spine(hsI, nilV, s), hsI, nilI, nilV) == 2
          && flat(f.r[0], hsI, nilV).equals(new StringBuilder(s).reverse().toString()), "rev-" + s);
      f.fuel = Abi.DEFAULT_FUEL;
      Object acc = spine(hsI, nilV, "XY");
      ck(ListOps.reverse1Evaluated(f, spine(hsI, nilV, s), acc, hsI, nilI, nilV) == 2
          && flat(f.r[0], hsI, nilV).equals(new StringBuilder(s).reverse() + "XY"), "rev1-" + s);
      f.fuel = Abi.DEFAULT_FUEL;
      ck(ListOps.appendEvaluated(f, spine(hsI, nilV, s), spine(hsI, nilV, "Z"), hsI, nilI, nilV) == 2
          && flat(f.r[0], hsI, nilV).equals(s + "Z"), "app-" + s);
    }
    Object clean = spine(hsI, nilV, "abcd"), badTail = new Con.R2(hsI, "a", "tail-not-cons");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ListOps.appendEvaluated(f, clean, nilV, hsI, nilI, nilV) == 2 && f.r[0] == clean, "app-identity");
    ck(ListOps.appendEvaluated(f, badTail, nilV, hsI, nilI, nilV) == 0, "app-badtail");
    ck(ListOps.reverseEvaluated(f, badTail, hsI, nilI, nilV) == 0, "rev-badtail");
    f.fuel = 1; ck(ListOps.reverseEvaluated(f, spine(hsI, nilV, "abcde"), hsI, nilI, nilV) == 0, "rev-fuel");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES");
    if (bad != 0) System.exit(1);
  }
}
"""

class W279Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS / "ghcjvm/rts/MemchrIntrinsic.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w279-s4c-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W279S4cCheck.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS])

    def test_regression_shape(self) -> None:
        mc, bs, lo = MC.read_text(), BS.read_text(), LO.read_text()
        for good in ("byteArrayViewVarHandle", "indexOfAny", "skipWhitespace"):
            self.assertIn(good, mc)
        self.assertIn("trySkipWhitespaceByte", bs); self.assertIn("tryIndexOfAnyByte", bs)
        self.assertIn("instanceof Con.R2 cons && cons.info == infoCons", lo)
        self.assertNotIn("assembled little-endian into one long per SWAR step", mc)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS}", "ghcjvm.rts.W279S4cCheck"],
                           capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("ALL OK", p.stdout)

if __name__ == "__main__":
    unittest.main()
