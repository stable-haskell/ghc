#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w288-e13): SWAR ASCII/UTF-8 + cstring scans.

Regression: char/indexchar/memchr/cstring scan contracts had no
compiler-side word-at-a-time pins beyond single-word firstByteInWord;
byte-window scans fell back to per-byte reasoning. Fix: broadcast reuse
+ masked word scan + byte-window index/count in MemchrIntrinsic,
LE-packed firstNonAscii/allAscii + branchless codepoint classes in
CharFamily, total charOff + SWAR indexOfChar in IndexCharFamily, and
SWAR indexOfNul/asciiSpan + structural utf8Span in CStringIntrinsic.
Positive (+): SWAR legs match naive oracles across word boundaries.
Negative (-): null/bad windows, overflow offsets, invalid UTF-8 refuse.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
REPO = Path(__file__).resolve().parents[2]
BUILD = REPO / ".build" / "jvm"
COMP = REPO / "jvm/compiler/src/ghcjvm/compiler"
JDK = Path(os.environ.get("JAVA_HOME", ""))
def _bin(n):
    p = JDK / "bin" / n
    return str(p) if p.is_file() else shutil.which(n)
PROBE = r"""
package ghcjvm.compiler;
public final class W288Probe {
  static int naiveIdx(byte[] d, int o, int n, int needle) {
    for (int i = 0; i < n; i++) if ((d[o + i] & 0xFF) == (needle & 0xFF)) return i;
    return -1;
  }
  static int naiveCount(byte[] d, int o, int n, int needle) {
    int c = 0; for (int i = 0; i < n; i++) if ((d[o + i] & 0xFF) == (needle & 0xFF)) c++; return c;
  }
  static int naiveAscii(byte[] d, int o, int n) {
    int i = 0; while (i < n && (d[o + i] & 0x80) == 0) i++; return i;
  }
  static int naiveNonAsciiWord(long w) {
    for (int i = 0; i < 8; i++) if (((w >>> (8 * i)) & 0xFFL) >= 0x80L) return i;
    return -1;
  }
  public static void main(String[] x) {
    byte[] buf = new byte[20];
    for (int i = 0; i < 20; i++) buf[i] = (byte) (i * 7 + 1);
    buf[9] = 0x7A; buf[19] = 0x7A;
    System.out.println("r-memchr-boundary " + MemchrIntrinsic.firstByteInBytes(buf, 0, 20, 0x7A)
        + "," + MemchrIntrinsic.firstByteInBytes(buf, 10, 10, 0x7A)
        + "," + MemchrIntrinsic.countByteInBytes(buf, 0, 20, 0x17A));
    System.out.println("r-cstring-nul " + CStringIntrinsic.indexOfNul(buf, 0, 20)
        + "," + CStringIntrinsic.asciiSpan(buf, 0, 20));
    buf[20 - 1] = 0x00;
    System.out.println("r-cstring-nul2 " + CStringIntrinsic.indexOfNul(buf, 0, 20));
    long w = 0x410042L | (0x80L << 40);
    System.out.println("r-char-packed " + CharFamily.firstNonAsciiInWord(w)
        + "," + CharFamily.allAsciiInWord(w) + "," + CharFamily.allAsciiInWord(0x4141L));
    System.out.println("p-classes " + CharFamily.isAscii(0x7F) + "," + CharFamily.isAscii(0x80)
        + "," + CharFamily.isLatin1(0xFF) + "," + CharFamily.isLatin1(0x100)
        + "," + CharFamily.isAscii(-1L) + "," + CharFamily.isAsciiDigit('9')
        + "," + CharFamily.isAsciiDigit('a'));
    System.out.println("p-indexchar " + IndexCharFamily.charOff(buf, 9L) + ","
        + IndexCharFamily.indexOfChar(buf, 0, 20, 0) + "," + IndexCharFamily.indexOfChar(buf, 0, 19, 0x7A));
    byte[] u = {0x61, (byte) 0xC3, (byte) 0xA9, (byte) 0xE2, (byte) 0x82, (byte) 0xAC,
        (byte) 0xF0, (byte) 0x9F, (byte) 0x98, (byte) 0x80, 0x62};
    System.out.println("p-utf8 " + CStringIntrinsic.utf8Span(u, 0, 11) + ","
        + CStringIntrinsic.utf8Span(u, 3, 8) + "," + CStringIntrinsic.asciiSpan(u, 0, 11));
    long seed = 0x2545F4914F6CDD1DL; boolean ok = true;
    for (int t = 0; t < 300; t++) {
      seed = seed * 6364136223846793005L + 1442695040888963407L;
      byte[] d = new byte[1 + (int) ((seed >>> 40) % 40)];
      for (int i = 0; i < d.length; i++) {
        seed = seed * 6364136223846793005L + 1442695040888963407L;
        d[i] = (byte) (seed >>> 56);
      }
      int needle = (t % 5 == 0) ? 0 : (d[d.length - 1] & 0xFF);
      ok &= MemchrIntrinsic.firstByteInBytes(d, 0, d.length, needle) == naiveIdx(d, 0, d.length, needle);
      ok &= MemchrIntrinsic.countByteInBytes(d, 0, d.length, needle) == naiveCount(d, 0, d.length, needle);
      ok &= CStringIntrinsic.indexOfNul(d, 0, d.length) == naiveIdx(d, 0, d.length, 0);
      ok &= CStringIntrinsic.asciiSpan(d, 0, d.length) == naiveAscii(d, 0, d.length);
      ok &= IndexCharFamily.indexOfChar(d, 0, d.length, needle) == naiveIdx(d, 0, d.length, needle);
      long ww = 0; for (int i = d.length - 1; i >= 0; i--) ww = (ww << 8) | (d[i] & 0xFFL);
      if (d.length <= 8) ok &= CharFamily.firstNonAsciiInWord(ww) == naiveNonAsciiWord(ww);
    }
    System.out.println("p-oracle " + ok);
    System.out.println("n-memchr " + MemchrIntrinsic.firstByteInBytes(null, 0, 1, 65) + ","
        + MemchrIntrinsic.firstByteInBytes(buf, -1, 1, 65) + "," + MemchrIntrinsic.firstByteInBytes(buf, 0, 21, 65)
        + "," + MemchrIntrinsic.countByteInBytes(buf, 19, 2, 65) + "," + MemchrIntrinsic.countByteInBytes(buf, 0, -1, 65));
    System.out.println("n-cstring " + CStringIntrinsic.indexOfNul(null, 0, 1) + ","
        + CStringIntrinsic.asciiSpan(buf, 20, 1) + "," + CStringIntrinsic.utf8Span(u, 0, 12));
    byte[] bad1 = {0x61, (byte) 0xC3, 0x28}, bad2 = {(byte) 0xED, (byte) 0xA0, (byte) 0x80};
    byte[] bad3 = {(byte) 0xC0, (byte) 0x80};
    byte[] bad4 = {(byte) 0xF4, (byte) 0x90, (byte) 0x80, (byte) 0x80};
    byte[] bad5 = {(byte) 0xE2, (byte) 0x82};
    System.out.println("n-utf8bad " + CStringIntrinsic.utf8Span(bad1, 0, 3) + ","
        + CStringIntrinsic.utf8Span(bad2, 0, 3) + "," + CStringIntrinsic.utf8Span(bad3, 0, 2)
        + "," + CStringIntrinsic.utf8Span(bad4, 0, 4) + "," + CStringIntrinsic.utf8Span(bad5, 0, 2));
    System.out.println("n-charoff " + IndexCharFamily.charOff(null, 0L) + ","
        + IndexCharFamily.charOff(buf, -1L) + "," + IndexCharFamily.charOff(buf, 20L) + ","
        + IndexCharFamily.charOff(buf, Long.MAX_VALUE) + "," + IndexCharFamily.indexOfChar(buf, 18, 3, 65));
    System.out.println("n-word " + MemchrIntrinsic.countByteInWord(0x414141L, 0x141) + ","
        + MemchrIntrinsic.firstZeroByteInWord(0x414141L) + "," + MemchrIntrinsic.firstByteInWord(0L, 0));
  }
}
"""
EXPECTED = {"r-memchr-boundary": "9,9,2", "r-cstring-nul": "-1,20", "r-cstring-nul2": "19",
"r-char-packed": "5,false,true", "p-classes": "true,false,true,false,false,true,false",
"p-indexchar": "122,19,9", "p-utf8": "11,8,1", "p-oracle": "true",
"n-memchr": "-2,-2,-2,-2,-2", "n-cstring": "-2,-2,-2", "n-utf8bad": "1,0,0,0,0",
"n-charoff": "-1,-1,-1,-1,-2", "n-word": "3,3,0"}
class CharMemchrCStringTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _bin("javac") or not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w288-", dir="/tmp") as td:
            src = Path(td) / "W288Probe.java"; src.write_text(PROBE, encoding="utf-8")
            cp = [str(BUILD / "compiler"), str(BUILD / "rts")]
            classes = cached_javac([src], classpath=cp)
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([_bin("java"), "-cp", os.pathsep.join([str(classes)] + cp),
                                  "ghcjvm.compiler.W288Probe"], capture_output=True, text=True, timeout=120, env=env, check=False)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:])
        return dict(l.split(" ", 1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got = self._run()
        for k, w in EXPECTED.items():
            self.assertEqual(got.get(k), w, f"{k}: want {w}, legs={got}")
    def test_guards_present(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for f, marks in (("MemchrIntrinsic.java", ("firstByteInBytes", "countByteInBytes", "firstByteInWordMasked")),
                         ("CStringIntrinsic.java", ("indexOfNul", "asciiSpan", "utf8Span")),
                         ("CharFamily.java", ("firstNonAsciiInWord", "allAsciiInWord", "isAsciiDigit")),
                         ("IndexCharFamily.java", ("charOff", "indexOfChar"))):
            t = (COMP / f).read_text(encoding="utf-8")
            for m in marks:
                self.assertIn(m, t)
if __name__ == "__main__":
    unittest.main()
