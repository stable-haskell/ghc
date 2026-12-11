#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w285-s1a): clz/ctz widths + signed overflow flags.
Defect: ``Word64Ops`` shard emitters registered raw (no arity/null/slot
guard, unlike sibling families), so malformed shapes surfaced raw JVM
refusals instead of op-attributed fail-closed errors. Regression pins the
Pixel ``CtzClz0`` shape (clz/ctz of 0 answer the width at 8/16/32/64, GHC
9.14 lower-bits semantics); positive pins ``addIntC#``/``subIntC#``/
``mulIntMayOflo#``/``timesInt2#`` and word carry against BigInteger oracles.
"""
from __future__ import annotations

import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
W64 = ROOT / "jvm/compiler/src/ghcjvm/compiler/Word64Ops.java"
CP = [ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"]
PROBE = r"""
import ghcjvm.compiler.*;
import java.lang.classfile.*;
import java.lang.constant.*;
import java.lang.invoke.*;
import java.math.BigInteger;
import java.util.*;
public class Probe285 {
  static int fails;
  static void chk(String n, boolean ok, String d) {
    if (!ok) { fails++; System.out.println("FAIL " + n + " " + d); } else System.out.println("PASS " + n);
  }
  static long mask(long v, int b) { return b == 64 ? v : v & ((1L << b) - 1); }
  static MethodHandle unary(Primops.Emitter e) throws Throwable {
    byte[] bs = ClassFile.of().build(ClassDesc.of("P285U"), c -> c.withMethodBody("op",
      MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long), ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
      cb -> { e.emit(cb, new int[]{0}, new int[]{2}); cb.lload(2); cb.lreturn(); }));
    var lk = MethodHandles.lookup().defineHiddenClass(bs, true);
    return lk.findStatic(lk.lookupClass(), "op", MethodType.methodType(long.class, long.class));
  }
  static MethodHandle multi(Primops.Emitter e, int nr) throws Throwable {
    int[] r = new int[nr]; for (int i = 0; i < nr; i++) r[i] = 4 + 2 * i;
    byte[] bs = ClassFile.of().build(ClassDesc.of("P285M"), c -> c.withMethodBody("op",
      MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"), ConstantDescs.CD_long, ConstantDescs.CD_long),
      ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
        e.emit(cb, new int[]{0, 2}, r); cb.bipush(nr); cb.newarray(TypeKind.LONG);
        for (int i = 0; i < nr; i++) { cb.dup(); cb.bipush(i); cb.lload(r[i]); cb.lastore(); }
        cb.areturn(); }));
    var lk = MethodHandles.lookup().defineHiddenClass(bs, true);
    return lk.findStatic(lk.lookupClass(), "op", MethodType.methodType(long[].class, long.class, long.class));
  }
  static void refuse(String fam, Primops.Emitter e, String op, int[] a, int[] r) {
    try { e.emit(null, a, r); chk("neg-" + fam + "-" + op, false, "no refusal"); }
    catch (IllegalArgumentException ex) { chk("neg-" + fam + "-" + op, ex.getMessage().contains(op), ex.getMessage()); }
    catch (Throwable t) { chk("neg-" + fam + "-" + op, false, t.toString()); }
  }
  public static void main(String[] x) throws Throwable {
    var word = new WordFamily().emitters(); var w64 = new Word64Ops().emitters();
    var ints = new IntFamily().emitters(); var wa = new WordArithmeticFamily().emitters();
    long[] vs = {0, 1, 2, 0x80, 0xFF, 0x100, 0x8000, 0xFFFF, 0x80000000L, 0xFFFFFFFFL, -1L, Long.MIN_VALUE};
    boolean reg = true, pos = true;
    for (int b : new int[]{8, 16, 32, 64}) {
      String s = b == 64 ? "" : "" + b;
      for (String k : new String[]{"clz", "ctz"}) {
        var h = unary(word.get(k + s + "#"));
        for (long v : vs) {
          long w = mask(v, b), want = w == 0 ? b : k.equals("clz") ? b - 1 - (63 - Long.numberOfLeadingZeros(w)) : Long.numberOfTrailingZeros(w);
          long got = (long) h.invokeExact(v); reg &= got == want; pos &= got == want;
        }
      }
      var hp = unary(word.get("popCnt" + s + "#"));
      for (long v : vs) pos &= (long) hp.invokeExact(v) == Long.bitCount(mask(v, b));
    }
    chk("regression-ctzclz0-widths", reg, "zero must count full width at 8/16/32/64");
    var h64 = unary(w64.get("clz64#")); pos &= (long) h64.invokeExact(0L) == 64;
    var ht = unary(w64.get("ctz64#")); pos &= (long) ht.invokeExact(0L) == 64;
    long[] iv = {0, 1, -1, Long.MAX_VALUE, Long.MIN_VALUE, 1L << 62, -(1L << 62), 3037000500L};
    var hAdd = multi(ints.get("addIntC#"), 2); var hSub = multi(ints.get("subIntC#"), 2);
    var hMul = multi(ints.get("mulIntMayOflo#"), 1); var hT2 = multi(ints.get("timesInt2#"), 3);
    var hCar = multi(wa.get("addWordC#"), 2); var hBor = multi(wa.get("subWordC#"), 2);
    for (long a : iv) for (long b : iv) {
      var A = BigInteger.valueOf(a); var B = BigInteger.valueOf(b);
      var sum = A.add(B); boolean ov = sum.compareTo(BigInteger.valueOf(Long.MAX_VALUE)) > 0 || sum.compareTo(BigInteger.valueOf(Long.MIN_VALUE)) < 0;
      long[] g = (long[]) hAdd.invokeExact(a, b); pos &= g[0] == a + b && g[1] == (ov ? 1 : 0);
      var dif = A.subtract(B); boolean ov2 = dif.compareTo(BigInteger.valueOf(Long.MAX_VALUE)) > 0 || dif.compareTo(BigInteger.valueOf(Long.MIN_VALUE)) < 0;
      g = (long[]) hSub.invokeExact(a, b); pos &= g[0] == a - b && g[1] == (ov2 ? 1 : 0);
      var prod = A.multiply(B); boolean pov = prod.compareTo(BigInteger.valueOf(Long.MAX_VALUE)) > 0 || prod.compareTo(BigInteger.valueOf(Long.MIN_VALUE)) < 0;
      g = (long[]) hMul.invokeExact(a, b); pos &= (g[0] != 0) == pov;
      g = (long[]) hT2.invokeExact(a, b); pos &= g[2] == a * b && g[1] == prod.shiftRight(64).longValue() && (g[0] == 0) == !pov;
      var UA = new BigInteger(Long.toUnsignedString(a)); var UB = new BigInteger(Long.toUnsignedString(b));
      g = (long[]) hCar.invokeExact(a, b); pos &= g[0] == UA.add(UB).longValue() && g[1] == UA.add(UB).shiftRight(64).longValue();
      g = (long[]) hBor.invokeExact(a, b); pos &= g[0] == a - b && g[1] == (UA.compareTo(UB) < 0 ? 1 : 0);
    }
    chk("positive-overflow-carry-masks", pos, "BigInteger oracle mismatch");
    refuse("word64", w64.get("clz64#"), "clz64#", null, new int[]{2});
    refuse("word64", w64.get("ctz64#"), "ctz64#", new int[]{}, new int[]{2});
    refuse("word64", w64.get("popCnt64#"), "popCnt64#", new int[]{0}, null);
    refuse("word64", w64.get("pdep64#"), "pdep64#", new int[]{0}, new int[]{4});
    refuse("int", ints.get("addIntC#"), "addIntC#", new int[]{0}, new int[]{4, 6});
    refuse("wordarith", wa.get("addWordC#"), "addWordC#", null, new int[]{4, 6});
    System.out.println(fails == 0 ? "ALL OK" : "FAILURES=" + fails);
    if (fails > 0) System.exit(1);
  }
}
"""


class TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not all(p.is_dir() for p in CP):
            raise unittest.SkipTest("built classes unavailable (.build/jvm/...)")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w285-"))
        src = cls.tmp / "Probe285.java"
        src.write_text(PROBE, encoding="utf-8")
        cls.outdir = cached_javac([src], classpath=CP)
        cls.proc = subprocess.run(
            ["java", "-cp", f"{cls.outdir}:{CP[0]}:{CP[1]}", "Probe285"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300, check=False)

    def test_regression_ctzclz0_and_positive_oracles(self) -> None:
        self.assertEqual(self.proc.returncode, 0, msg=self.proc.stdout[-4000:] + self.proc.stderr[-2000:])
        self.assertIn("PASS regression-ctzclz0-widths", self.proc.stdout)
        self.assertIn("PASS positive-overflow-carry-masks", self.proc.stdout)
        self.assertIn("ALL OK", self.proc.stdout)

    def test_negative_malformed_shapes_refuse_attributed(self) -> None:
        for leg in ("neg-word64-clz64#", "neg-word64-ctz64#", "neg-word64-popCnt64#",
                    "neg-word64-pdep64#", "neg-int-addIntC#", "neg-wordarith-addWordC#"):
            self.assertIn(f"PASS {leg}", self.proc.stdout)
        self.assertNotIn("FAIL ", self.proc.stdout)

    def test_source_wiring_is_guarded_and_clean(self) -> None:
        text = W64.read_text(encoding="utf-8")
        for needle in ("refuseArity", "refuseNull", "refuseSlot", "checked("):
            self.assertIn(needle, text)
        self.assertEqual(find_banned_git_log_s([Path(__file__), W64]), [])


if __name__ == "__main__":
    unittest.main()
