#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pixel w267-02 triad: AtomicModifyIORef/AtomicPrimops/CarryOverflow/FMA_Primops exit 3.
Regression: casMutVar# levpoly lanes admitted generically then failed late in
Codegen (word lane vs reference emitter); fetchNandWord RTS entry absent.
Positive (+): atomicModify/casMutVar (MutVar), ByteArray fetchAdd/cas + narrow
casInt8/16 + fetchNand, carry emitters (addIntC#/plusWord2#/timesInt2#) and
fmadd emitters (Math.fma, signed-zero exact) run under -Xverify:all.
Negative (-): null array / OOB index / INT casMutVar lane refuse fail-closed.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMP = ROOT / "jvm/compiler/src/ghcjvm/compiler"; RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
TEST = ROOT / "jvm/compiler/test/ghcjvm/compiler"; BUILD = ROOT / ".build/jvm"
JAVA_SRC = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*; import ghcjvm.rts.*;
import java.lang.classfile.*; import java.lang.constant.*; import java.lang.invoke.*;
import java.util.*;
public final class W267Check {
  static void req(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Admission.Verdict admit(String n, List<Rep> a, List<Rep> r) {
    List<Binder> ps = new ArrayList<>(); List<Arg> as = new ArrayList<>();
    for (int i = 0; i < a.size(); i++) { Ident v = new Ident("v" + i, "id", "u", null, "value", "v" + i, null, i);
      Rep q = a.get(i); ps.add(new Binder(v, q.isVoid() ? List.of() : List.of(q), false)); as.add(new VarArg(v)); }
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    OpE body = new OpE(new Op("primop", n, null, null, null, null, null), as, r, null);
    Bind b = new Bind(new Binder(f, List.of(Rep.INT), true),
        new ghcjvm.compiler.Jstg.Closure("reentrant", "none", List.of(), ps, body, r, false));
    Doc d = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(b))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", d)).admitBind(d, b);
  }
  static int stubIds;
  static long[] carry(String n, long x, long y) throws Throwable {
    Primops.Spec s = Primops.spec(n); int nr = s.resultSlots(); int[] res = new int[nr];
    for (int i = 0; i < nr; i++) res[i] = 5 + 2 * i;
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.W267Carry" + (++stubIds)),
        clb -> clb.withMethodBody("op", MethodTypeDesc.ofDescriptor("(JJ[J)V"),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              s.emitter().emit(cb, new int[] {0, 2}, res);
              for (int i = 0; i < nr; i++) { cb.aload(4); cb.bipush(i); cb.lload(res[i]); cb.lastore(); }
              cb.return_(); }));
    req(ClassFile.of().verify(bytes).isEmpty(), n + " verify");
    var lk = MethodHandles.lookup().defineHiddenClass(bytes, true);
    long[] out = new long[nr];
    lk.findStatic(lk.lookupClass(), "op", MethodType.methodType(void.class, long.class, long.class, long[].class))
        .invokeExact(x, y, out);
    System.out.println("ok carry " + n + " " + Arrays.toString(out)); return out;
  }
  static long fma(String n, long x, long y, long z) throws Throwable {
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.W267Fma" + (++stubIds)),
        clb -> clb.withMethodBody("op", MethodTypeDesc.ofDescriptor("(JJJ)J"),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              Primops.spec(n).emitter().emit(cb, new int[] {0, 2, 4}, new int[] {6});
              cb.lload(6); cb.lreturn(); }));
    req(ClassFile.of().verify(bytes).isEmpty(), n + " verify");
    var lk = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return (long) lk.findStatic(lk.lookupClass(), "op",
        MethodType.methodType(long.class, long.class, long.class, long.class)).invokeExact(x, y, z);
  }
  public static void main(String[] args) throws Throwable {
    var good = admit("casMutVar#", List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.INT, Rep.LIFTED));
    req(good.refusal() == null, "casMutVar positive refused: " + good.refusal());
    var badLane = admit("casMutVar#", List.of(Rep.UNLIFTED, Rep.INT, Rep.LIFTED, Rep.VOID), List.of(Rep.INT, Rep.LIFTED));
    req(badLane.refusal() != null && badLane.refusal().toString().contains("boxed"), "casMutVar INT lane not refused boxed: " + badLane.refusal());
    System.out.println("ok casMutVar boxed narrowing");
    long[] a1 = carry("addIntC#", Long.MAX_VALUE, 1);
    req(a1[0] == Long.MIN_VALUE && a1[1] == 1, "addIntC# overflow " + Arrays.toString(a1));
    long[] a2 = carry("plusWord2#", -1L, 1L);
    req(a2[0] == 1 && a2[1] == 0, "plusWord2# carry " + Arrays.toString(a2));
    long[] a3 = carry("timesInt2#", 3L, 4L);
    req(a3[0] == 0 && a3[1] == 0 && a3[2] == 12, "timesInt2# small " + Arrays.toString(a3));
    long[] a4 = carry("timesInt2#", Long.MAX_VALUE, 2L);
    req(a4[0] == 1 && a4[1] == 0 && a4[2] == -2L, "timesInt2# overflow " + Arrays.toString(a4));
    long d = fma("fmaddDouble#", Double.doubleToRawLongBits(2), Double.doubleToRawLongBits(3), Double.doubleToRawLongBits(1));
    req(Double.longBitsToDouble(d) == 7.0, "fmaddDouble# value");
    long z = fma("fmaddDouble#", Double.doubleToRawLongBits(1), Double.doubleToRawLongBits(-0.0), Double.doubleToRawLongBits(0.0));
    req(z == 0L, "fmaddDouble# signed zero " + Long.toHexString(z));
    long f = fma("fmaddFloat#", Float.floatToRawIntBits(2f), Float.floatToRawIntBits(3f), Float.floatToRawIntBits(1f));
    req(Float.intBitsToFloat((int) f) == 7.0f, "fmaddFloat# value");
    System.out.println("ok fma Math.fma exact");
    MutVar mv = new MutVar("old");
    req("old".equals(mv.compareAndExchange("old", "new")), "casMutVar witness");
    req("new".equals(mv.compareAndExchange("nope", "x")), "casMutVar fail witness");
    Object[] mod = MutVar.modify2(new MutVar("a"), "fn");
    req("a".equals(mod[0]) && mod[1] instanceof Thunk, "atomicModifyMutVar2# install");
    System.out.println("ok MutVar cas/modify");
    ByteArray ba = ByteArrayOps.newByteArray(16); ba.writeInt64(0, 41);
    req(ByteArrayOps.casWord(ba, 0, 41, 17) == 41 && ba.readInt64(0) == 17, "casWord");
    req(ByteArrayOps.fetchAddWord(ba, 0, 3) == 17 && ba.readInt64(0) == 20, "fetchAddWord");
    var nand = ByteArrayOps.class.getMethod("fetchNandWord", Object.class, long.class, long.class);
    req((Long) nand.invoke(null, ba, 0L, -1L) == 20L && ba.readInt64(0) == ~20L, "fetchNandWord");
    long e8 = (ba.readInt64(0) >>> 8) & 0xFF;
    req(NarrowByteArrayCasOps.casInt8(ba, 1, e8, 9) == (byte) e8, "casInt8");
    try { ByteArrayOps.fetchAddWord(null, 0, 1); throw new AssertionError("null accepted"); }
    catch (IllegalArgumentException e) { System.out.println("ok negative null array refused"); }
    try { ByteArrayOps.fetchAddWord(ba, 999, 1); throw new AssertionError("oob accepted"); }
    catch (RuntimeException e) { System.out.println("ok negative oob refused: " + e.getClass().getSimpleName()); }
    System.out.println("W267CHECK: PASS");
  }
}
'''
def _bin(name):
    home = os.environ.get("JAVA_HOME", "")
    cand = Path(home) / "bin" / name if home else None
    return str(cand) if cand and cand.is_file() and os.access(str(cand), os.X_OK) else shutil.which(name)
def _deps():
    parts = [BUILD / m for m in ("compiler", "rts", "validator", "compiler-test", "rts-test")]
    return [p for p in parts if p.is_dir()]
class W267Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _deps() or not _bin("java") or not _bin("javac"):
            raise unittest.SkipTest("no built modules/JDK here")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w267-check-"))
        src = cls.tmp / "ghcjvm/compiler/W267Check.java"; src.parent.mkdir(parents=True)
        src.write_text(JAVA_SRC)
        own = [COMP / "Admission.java", COMP / "Codegen.java", RTS / "MutVar.java", RTS / "AtomicStorage.java",
               RTS / "ByteArray.java", RTS / "ByteArrayOps.java", RTS / "NarrowByteArrayCasOps.java",
               RTS / "AtomicNandOps.java", TEST / "ByteArrayAtomicEmitCheck.java", TEST / "MutVarAtomicEmitCheck.java", src]
        cls.fresh = cached_javac(own, classpath=_deps(), extra_flags=("-nowarn",), timeout_s=900)
        cls.cp = os.pathsep.join(str(p) for p in [cls.fresh] + _deps())
    def _run(self, cls, *a):
        p = subprocess.run([_bin("java"), "--enable-native-access=ALL-UNNAMED", "-Xmx2g", "-Xverify:all",
                            "-cp", self.cp, cls, *a], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        return p.returncode, p.stdout + p.stderr
    def test_regression_fix_shape(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertIn("casMutVarShape", (COMP / "Admission.java").read_text())
        self.assertIn("casMutVarBackstop", (COMP / "Codegen.java").read_text())
        self.assertIn("fetchNandWord", (RTS / "ByteArrayOps.java").read_text())
    def test_positive_and_negative_harness(self):
        rc, out = self._run("ghcjvm.compiler.W267Check")
        self.assertEqual(rc, 0, out[-4000:])
        for line in ("ok casMutVar boxed narrowing", "ok fma Math.fma exact", "ok MutVar cas/modify",
                     "ok negative null array refused", "ok negative oob refused", "W267CHECK: PASS"):
            self.assertIn(line, out)
        rc, out = self._run("ghcjvm.compiler.ByteArrayAtomicEmitCheck", "runtime")
        self.assertEqual(rc, 0, out[-2000:])
        rc, out = self._run("ghcjvm.compiler.MutVarAtomicEmitCheck")
        self.assertEqual(rc, 0, out[-2000:])
        self.assertIn("MutVarAtomicEmitCheck: PASS", out)
if __name__ == "__main__":
    unittest.main()
