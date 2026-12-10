#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad for w278-s4b Phase-2 RTS perf (memchr SWAR / Arrays.mismatch / bulk pack).

Regression: no SWAR elemIndex lane in ByteStringOps, pack staging
re-unwrapped unwrapped cells, ListOps.replace rescanned boxed scalar-wise.
Positive (+): SWAR indexOf (byte[]/segment) == naive oracle (lane-edge
hits, needles 0x00/0xFF), mismatch parity, static elemIndex, pack bytes.
Negative (-): absent/needle>255/non-BS/overrun/wrong-len/null spans
decline or refuse; inputs unmutated.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402

MC = ROOT / "jvm/rts/src/ghcjvm/rts/MemchrIntrinsic.java"
BS = ROOT / "jvm/rts/src/ghcjvm/rts/ByteStringOps.java"
PK = ROOT / "jvm/rts/src/ghcjvm/rts/ByteStringPackOps.java"
LO = ROOT / "jvm/rts/src/ghcjvm/rts/ListOps.java"
_OUT: dict[str, str] = {}

JAVA = r"""
package ghcjvm.rts;
import java.lang.foreign.MemorySegment; import java.util.*;
public final class W278Probe {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static long naive(byte[] a, int off, int len, byte nd) {
    for (int i = 0; i < len; i++) if (a[off + i] == nd) return i; return -1;
  }
  static Info con(String n, int tag) { return Info.constructor(n, tag, new byte[0]); }
  static int elem(Fiber f, Object bs, long nd, Info a, Info b, Info c, boolean u) {
    f.fuel = Abi.DEFAULT_FUEL; return ByteStringOps.tryElemIndexByte(f, bs, nd, a, b, c, u);
  }
  public static void main(String[] z) throws Exception {
    Random rnd = new Random(278);
    byte[] nds = {0, 65, (byte) 0xFF, (byte) 0x80};
    for (int trial = 0; trial < 300; trial++) {
      int len = trial < 50 ? trial : rnd.nextInt(300);
      byte[] a = new byte[len + 9]; rnd.nextBytes(a);
      int off = rnd.nextInt(10);
      for (byte nd : nds) {
        long want = naive(a, off, len, nd);
        ck(MemchrIntrinsic.indexOf(a, off, len, nd) == want, "bytes-sw");
        MemorySegment seg = MemorySegment.ofArray(a);
        ck(MemchrIntrinsic.indexOf(seg, off, len, nd) == want, "seg-sw");
      }
      if (len >= 16) { // forced hits at lane edges
        for (int p : new int[] {0, 7, 8, 15, len - 1}) {
          for (int q = 0; q < p; q++) a[off + q] = 0; a[off + p] = 65; ck(MemchrIntrinsic.indexOf(a, off, len, (byte) 65) == p, "edge" + p);
        }
      }
    }
    for (int t = 0; t < 200; t++) { // mismatch parity vs scalar oracle
      int[] x = rnd.ints(rnd.nextInt(20), 0, 4).toArray(), y = x.clone(), w = new int[x.length];
      for (int i = 0; i < w.length; i++) w[i] = rnd.nextInt(4); if (t % 2 == 0) y = w;
      int len = x.length, want = 0; while (want < len && x[want] == y[want]) want++;
      ck(MemchrIntrinsic.mismatch(x, 0, y, 0, len) == want, "mismatch");
    }
    for (Runnable r : new Runnable[] {() -> MemchrIntrinsic.indexOf((byte[]) null, 0, 1, (byte) 1),
        () -> MemchrIntrinsic.indexOf(new byte[2], 0, -1, (byte) 1)}) {
      boolean ref = false;
      try { r.run(); } catch (IllegalArgumentException e) { ref = true; }
      ck(ref, "neg-span");
    }
    // ByteStringOps.tryElemIndexByte over a static Addr (unpacked shape).
    Info bsI = con("BS", 1), fpI = con("ForeignPtr", 0), idxI = con("I#x", 0), w8I = con("W8#x", 0);
    byte[] payload = {'h', 'e', 'l', 'l', 'o', 0, 'w', (byte) 0xFF};
    byte[] frozen = payload.clone();
    Addr addr = Addr.staticBytes(payload);
    Con bs = Con.make(bsI, new long[] {payload.length}, new Object[] {addr});
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    ck(elem(f, bs, 'o', bsI, fpI, idxI, true) == ByteStringOps.DONE
        && ((Con.W1) f.r[0]).w0 == 4, "elem-o");
    ck(elem(f, bs, 0, bsI, fpI, idxI, true) == ByteStringOps.DONE
        && ((Con.W1) f.r[0]).w0 == 5, "elem-nul");
    ck(elem(f, bs, 'z', bsI, fpI, idxI, true) == ByteStringOps.NO_PROGRESS, "elem-absent");
    ck(elem(f, bs, 256, bsI, fpI, idxI, true) == ByteStringOps.NO_PROGRESS, "elem-needle256");
    ck(elem(f, "nope", 'o', bsI, fpI, idxI, true) == ByteStringOps.NO_PROGRESS, "elem-nonbs");
    Con over = Con.make(bsI, new long[] {99}, new Object[] {addr});
    ck(elem(f, over, 'o', bsI, fpI, idxI, true) == ByteStringOps.NO_PROGRESS, "elem-overrun");
    ck(Arrays.equals(payload, frozen), "payload-frozen");
    // ByteStringPackOps counted pack: direct-W1 heads, bulk publish.
    Info hsI = con(":", 0), nilI = con("[]", 1), plainI = con("PlainPtr", 0);
    Object nilV = Con.of0(nilI.tag);
    Object spine = new Con.R2(hsI, new Con.W1(w8I, 'a'),
        new Con.R2(hsI, new Con.W1(w8I, 0x1FFL), new Con.R2(hsI, new Con.W1(w8I, 'c'), nilV)));
    f.fuel = Abi.DEFAULT_FUEL;
    int st = ByteStringPackOps.tryPackShort(f, spine, new Con.W1(idxI, 3), hsI, nilI, nilV,
        w8I, bsI, fpI, plainI, true);
    ck(st == ByteStringPackOps.DONE, "pack-done");
    Con packed = (Con) f.r[0];
    Addr paddr = (Addr) packed.ref(0);
    ck(packed.word(0) == 3 && paddr.readInt8Off(0) == 'a' && paddr.readInt8Off(1) == (byte) 0xFF
        && paddr.readInt8Off(2) == 'c', "pack-bytes");
    f.fuel = Abi.DEFAULT_FUEL;
    ck(ByteStringPackOps.tryPackShort(f, spine, new Con.W1(idxI, 2), hsI, nilI, nilV, w8I, bsI, fpI, plainI, true) == ByteStringPackOps.NO_PROGRESS, "pack-wronglen");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES");
    if (bad != 0) System.exit(1);
  }
}
"""

def _probe() -> str:
    if "out" in _OUT: return _OUT["out"]
    cp = ROOT / ".build/jvm/rts"
    if not (cp / "ghcjvm/rts/MemchrIntrinsic.class").is_file():
        raise AssertionError("missing built RTS; run make rts-build-fast first")
    java = shutil.which("java") or str(Path(os.environ.get("JAVA_HOME", "")) / "bin/java")
    tmp = Path(tempfile.mkdtemp(prefix="w278-"))
    try:
        d = tmp / "ghcjvm/rts"; d.mkdir(parents=True)
        src = d / "W278Probe.java"; src.write_text(JAVA, encoding="utf-8")
        classes = cached_javac([src], classpath=[cp])
        p = subprocess.run([java, "-cp", str(classes) + ":" + str(cp), "ghcjvm.rts.W278Probe"],
                           cwd=ROOT, capture_output=True, timeout=300, check=False)
        out = p.stdout.decode() + p.stderr.decode()
        if p.returncode != 0: raise AssertionError("probe rc=%d %s" % (p.returncode, out[-3000:]))
    finally: shutil.rmtree(tmp, ignore_errors=True)
    _OUT["out"] = out; return out

class MemchrFiles(unittest.TestCase):
    def test_regression_pins(self) -> None:
        self.assertIn("static long indexOf(MemorySegment", MC.read_text())
        self.assertIn("Arrays.mismatch", MC.read_text())
        self.assertIn("tryElemIndexByte", BS.read_text())
        self.assertIn("MemchrIntrinsic.indexOf", BS.read_text())
        self.assertIn("direct.info == w8Info", PK.read_text())
        self.assertIn("MemchrIntrinsic.mismatch(prefixCps", LO.read_text())
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

class MemchrProbe(unittest.TestCase):
    def test_positive(self) -> None: self.assertIn("ALL OK", _probe())
    def test_negative(self) -> None:
        # Negative legs inside probe (absent/over-255/overrun/wrong-len/
        # null-span declines, frozen payload) fail unless every ck passes.
        self.assertIn("ALL OK", _probe())
        self.assertLess(len(Path(__file__).read_text().splitlines()), 145)

if __name__ == "__main__": unittest.main()
