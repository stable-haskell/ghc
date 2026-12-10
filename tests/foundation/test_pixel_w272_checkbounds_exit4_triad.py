# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w272-s4c): CheckBoundsOK ``bad exit code (4)``.

Diagnosis: upstream ``codeGen/should_run:CheckBoundsOK`` (compiled
``-fcheck-prim-bounds``) exercises every ByteArray#/Array#/SmallArray#
range op at ``rangeLen == 0`` with offsets in ``[-4 .. size+4]`` --
"empty ranges are not out-of-bounds". Both RTS lanes validate empty
ranges (D-122/D-141 fail-closed doctrine: ``HsArray.copyTo`` and
``ByteArrayOps.copy/set/compare`` refuse negative/past-end offsets
even at length 0), so the program dies on the first empty-range op
with an uncaught ``IndexOutOfBoundsException`` (pixel exit 4, 27 ways).

Fix (emitters only, native trap parity): the bulk range emitters in
``ArrayFamily``/``ByteArrayFamily`` branch over the RTS call when the
length operand is zero -- an empty range touches no element, so it
cannot trap regardless of its offsets. Length > 0 (and negative
lengths) still reach the RTS entries and trap exactly as before, so
``CheckBoundsFail``-style parity is unchanged. No RTS change, no new
flags, zero per-test special-casing (keyed only on the length slot).

Regression: empty copies/set/compare at wild offsets (-4, size+4)
succeed through the real emitters. Positive (+): valid length-1
copy/set/compare still move and compare bytes/elements. Negative (-):
length-1 past-end and negative-length ranges still throw
``IndexOutOfBoundsException`` -- the skip is length-0 only.
"""
from __future__ import annotations
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
SRC = r'''
import ghcjvm.compiler.*; import ghcjvm.rts.*;
import java.lang.classfile.*; import java.lang.constant.*;
import java.lang.invoke.*; import java.lang.reflect.*;
import static java.lang.constant.ConstantDescs.*;
public class Probe272 {
  static Class<?> gen(String name, Primops.Emitter e, MethodTypeDesc mt,
                      int[] args, int[] res, boolean lng) throws Throwable {
    byte[] b = ClassFile.of().build(ClassDesc.of(name), cb -> cb.withMethodBody(
      "m", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
        e.emit(code, args, res);
        if (lng) { code.lload(res[0]); code.lreturn(); } else code.return_(); }));
    Class<?> c = MethodHandles.lookup().defineClass(b);
    return c;
  }
  static String call(Method m, Object... a) {
    try { Object r = m.invoke(null, a); return "OK:" + r; }
    catch (InvocationTargetException x) {
      return "THROW:" + x.getCause().getClass().getSimpleName(); }
    catch (Throwable x) { return "ERR:" + x; }
  }
  public static void main(String[] a) throws Throwable {
    var arrF = new ArrayFamily().emitters();
    var baF = new ByteArrayFamily().emitters();
    var copyMt = MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_Object, CD_long, CD_long);
    int[] carr = {0, 1, 3, 4, 6};
    var arrCopy = gen("GenArr", arrF.get("copyArray#"), copyMt, carr, new int[]{}, false)
      .getMethod("m", Object.class, long.class, Object.class, long.class, long.class);
    var src = HsArray.newFilled(2, "x"); var dst = HsArray.newFilled(2, "y");
    System.out.println("arrEmptyWild=" + call(arrCopy, src, -4L, dst, 6L, 0L));
    System.out.println("arrEmptyNegOff=" + call(arrCopy, src, -1L, dst, -2L, 0L));
    System.out.println("arrValid=" + call(arrCopy, src, 0L, dst, 1L, 1L) + ":" + dst.read(1));
    System.out.println("arrOob=" + call(arrCopy, src, 0L, dst, 2L, 1L));
    System.out.println("arrNegLen=" + call(arrCopy, src, 0L, dst, 0L, -1L));
    var baCopy = gen("GenBaCopy", baF.get("copyByteArray#"), copyMt, carr, new int[]{}, false)
      .getMethod("m", Object.class, long.class, Object.class, long.class, long.class);
    var b1 = ByteArrayOps.newByteArray(3); var b2 = ByteArrayOps.newByteArray(3);
    ByteArrayOps.writeWord8(b1, 0, 65);
    System.out.println("baEmptyWild=" + call(baCopy, b1, -4L, b2, 7L, 0L));
    System.out.println("baValid=" + call(baCopy, b1, 0L, b2, 1L, 1L) + ":" + ByteArrayOps.indexWord8(b2, 1));
    System.out.println("baOob=" + call(baCopy, b1, 0L, b2, 3L, 1L));
    System.out.println("baNegLen=" + call(baCopy, b1, 0L, b2, 0L, -1L));
    var setMt = MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long, CD_long);
    var baSet = gen("GenBaSet", baF.get("setByteArray#"), setMt, new int[]{0, 1, 3, 5}, new int[]{}, false)
      .getMethod("m", Object.class, long.class, long.class, long.class);
    System.out.println("setEmptyWild=" + call(baSet, b1, -1L, 0L, 9L));
    System.out.println("setValid=" + call(baSet, b1, 1L, 1L, 66L) + ":" + ByteArrayOps.indexWord8(b1, 1));
    System.out.println("setOob=" + call(baSet, b1, 3L, 1L, 1L));
    var cmpMt = MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_Object, CD_long, CD_long, CD_long);
    var baCmp = gen("GenBaCmp", baF.get("compareByteArrays#"), cmpMt, carr, new int[]{8}, true)
      .getMethod("m", Object.class, long.class, Object.class, long.class, long.class, long.class);
    System.out.println("cmpEmptyWild=" + call(baCmp, b1, -2L, b2, 9L, 0L, 0L));
    System.out.println("cmpValid=" + call(baCmp, b1, 0L, b2, 0L, 1L, 0L));
    System.out.println("cmpOob=" + call(baCmp, b1, 0L, b2, 3L, 1L, 0L));
  }
}
'''


class CheckBoundsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        from _jvm_test_cache import cached_javac
        cls.tmp = Path(tempfile.mkdtemp(prefix="w272-cb-"))
        probe = cls.tmp / "Probe272.java"
        probe.write_text(SRC)
        cls.cls = cached_javac(
            [probe], [ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"])
        cp = ":".join([str(cls.tmp), str(cls.cls),
                       str(ROOT / ".build/jvm/compiler"),
                       str(ROOT / ".build/jvm/rts")])
        proc = subprocess.run(["java", "-cp", cp, "Probe272"],
                              capture_output=True, text=True, timeout=120,
                              env=dict(os.environ))
        assert proc.returncode == 0, proc.stderr
        cls.out = dict(line.split("=", 1) for line in proc.stdout.splitlines())

    def test_regression_empty_ranges_do_not_trap(self) -> None:
        for key in ("arrEmptyWild", "arrEmptyNegOff", "baEmptyWild",
                    "setEmptyWild"):
            with self.subTest(key=key):
                self.assertEqual(self.out[key], "OK:null")
        self.assertEqual(self.out["cmpEmptyWild"], "OK:0")

    def test_positive_valid_ranges_still_work(self) -> None:
        self.assertEqual(self.out["arrValid"], "OK:null:x")
        self.assertEqual(self.out["baValid"], "OK:null:65")
        self.assertEqual(self.out["setValid"], "OK:null:66")
        self.assertNotEqual(self.out["cmpValid"], "OK:0")

    def test_negative_nonempty_oob_still_traps(self) -> None:
        for key in ("arrOob", "arrNegLen", "baOob", "baNegLen", "setOob",
                    "cmpOob"):
            with self.subTest(key=key):
                self.assertEqual(self.out[key],
                                 "THROW:IndexOutOfBoundsException")


if __name__ == "__main__":
    unittest.main()
