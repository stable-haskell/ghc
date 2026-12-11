#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w285-s6a): atomic primop guards, no box churn.

Regression: ArrayFamily slot guard refused only negative slots (65536
escaped into the classfile API), and readArray# paid a Math.toIntExact
call on every valid read. Fix: slotRefused caps slots at 65535 in both
families; readArray# branches on indexRefused against the logical
length and narrows with l2i on the valid lane, keeping the exact-int +
HsArray.read slow lane (and its exception types) for every OOB index.
Positive (+): valid read/cas/atomicModify lanes through the real
emitters, no boxed valueOf in generated cas/modify code.
Negative (-): negative/past-end/past-int indices, oversize/null slots
refuse deterministically; MutVarIntrinsic gate scans stay scalar.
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
import ghcjvm.rts.*;
import java.lang.classfile.*;
import java.lang.constant.*;
import java.lang.invoke.*;
import java.nio.file.*;
import static java.lang.constant.ConstantDescs.*;
public final class W285Probe {
  private W285Probe() {}
  static Class<?> gen(String name, Primops.Emitter e, MethodTypeDesc mt,
                      int[] a, int[] r, java.util.function.Consumer<CodeBuilder> tail) {
    byte[] b = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.W285" + name), cb -> cb.withMethodBody(
      "m", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { e.emit(code, a, r); tail.accept(code); }));
    try { Files.write(Path.of("/tmp/w285-" + name + ".class"), b); } catch (Exception ignored) {}
    try { return MethodHandles.lookup().defineClass(b); }
    catch (IllegalAccessException ex) { throw new RuntimeException(ex); }
  }
  static String thr(String tag, Runnable run) {
    try { run.run(); return tag + " none"; }
    catch (Throwable t) { return tag + " " + t.getClass().getSimpleName(); }
  }
  public static void main(String[] x) throws Exception {
    boolean ok = true;
    for (long len = -1; len <= 5; len++)
      for (long i = -2; i <= 7; i++)
        if (ArrayFamily.indexRefused(i, len) != (i < 0 || i >= len)) ok = false;
    System.out.println("p-index-oracle " + ok);
    System.out.println("p-slot-ok " + !ArrayFamily.slotRefused(0) + "," + !ArrayFamily.slotRefused(65535)
      + "," + !MutVarFamily.slotRefused(65535) + "," + !MutVarFamily.slotRefused(0));
    System.out.println("n-slot-bad " + ArrayFamily.slotRefused(-1) + "," + ArrayFamily.slotRefused(65536)
      + "," + MutVarFamily.slotRefused(Integer.MIN_VALUE) + "," + MutVarFamily.slotRefused(65536));
    var arrE = new ArrayFamily().emitters().get("readArray#");
    System.out.println(thr("r-slot-oversize", () -> gen("SlotOver", arrE,
      MethodTypeDesc.of(CD_Object, CD_Object, CD_long), new int[]{0, 65536}, new int[]{3}, c -> c.areturn())));
    System.out.println(thr("r-null-builder", () -> arrE.emit(null, new int[]{0, 1}, new int[]{2})));
    var rd = gen("Rd", arrE, MethodTypeDesc.of(CD_Object, CD_Object, CD_long),
      new int[]{0, 1}, new int[]{3}, c -> { c.aload(3); c.areturn(); })
      .getMethod("m", Object.class, long.class);
    var arr = HsArray.newFilled(3, "zero"); arr.write(1, "one"); arr.write(2, "two");
    System.out.println("p-read " + rd.invoke(null, arr, 0L) + "," + rd.invoke(null, arr, 2L));
    System.out.println(thr("n-read-neg", () -> { try { rd.invoke(null, arr, -1L); } catch (Exception e) { Throwable c = e.getCause(); if (c instanceof RuntimeException re) throw re; throw new RuntimeException(c); } }));
    System.out.println(thr("n-read-end", () -> { try { rd.invoke(null, arr, 3L); } catch (Exception e) { Throwable c = e.getCause(); if (c instanceof RuntimeException re) throw re; throw new RuntimeException(c); } }));
    System.out.println(thr("n-read-wide", () -> { try { rd.invoke(null, arr, 1L << 33); } catch (Exception e) { Throwable c = e.getCause(); if (c instanceof RuntimeException re) throw re; throw new RuntimeException(c); } }));
    var cas = gen("Cas", new MutVarFamily().emitters().get("casMutVar#"),
      MethodTypeDesc.ofDescriptor("(Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;[Ljava/lang/Object;JLjava/lang/Object;)J"),
      new int[]{0, 1, 2}, new int[]{4, 6}, c -> {
        c.aload(6); c.aload(3); c.swap(); c.iconst_0(); c.swap(); c.aastore(); c.lload(4); c.lreturn(); })
      .getMethod("m", Object.class, Object.class, Object.class, Object[].class, long.class, Object.class);
    Object exp = new Object(), upd = new Object(), other = new Object();
    MutVar mv = new MutVar(exp); Object[] box = new Object[1];
    long flag = (Long) cas.invoke(null, mv, exp, upd, box, 0L, null);
    System.out.println("p-cas-win " + flag + "," + (box[0] == upd) + "," + (mv.read() == upd));
    flag = (Long) cas.invoke(null, mv, other, exp, box, 0L, null);
    System.out.println("n-cas-lose " + flag + "," + (box[0] == upd) + "," + (mv.read() == upd));
    var mod = gen("Mod", new MutVarFamily().emitters().get("atomicModifyMutVar2#"),
      MethodTypeDesc.ofDescriptor("(Ljava/lang/Object;Ljava/lang/Object;[Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;)V"),
      new int[]{0, 1}, new int[]{3, 4}, c -> {
        c.aload(3); c.aload(2); c.swap(); c.iconst_0(); c.swap(); c.aastore();
        c.aload(4); c.aload(2); c.swap(); c.iconst_1(); c.swap(); c.aastore(); c.return_(); })
      .getMethod("m", Object.class, Object.class, Object[].class, Object.class, Object.class);
    Object[] pair = new Object[2]; MutVar mv2 = new MutVar("old");
    mod.invoke(null, mv2, "fn", pair, null, null);
    System.out.println("p-modify2 " + pair[0] + "," + (pair[1] instanceof Thunk) + "," + (mv2.read() instanceof Thunk));
    byte[] raw = Files.readAllBytes(Path.of("/tmp/w285-Cas.class"));
    byte[] raw2 = Files.readAllBytes(Path.of("/tmp/w285-Mod.class"));
    String all = new String(raw, java.nio.charset.StandardCharsets.ISO_8859_1)
      + new String(raw2, java.nio.charset.StandardCharsets.ISO_8859_1);
    System.out.println("p-no-box " + !all.contains("valueOf"));
    System.out.println("p-cas-target " + all.contains("compareAndExchange") + "," + all.contains("modify2"));
  }
}
"""
EXPECTED = {"p-index-oracle": "true", "p-slot-ok": "true,true,true,true",
"n-slot-bad": "true,true,true,true", "r-slot-oversize": "IllegalArgumentException",
"r-null-builder": "IllegalArgumentException", "p-read": "zero,two",
"n-read-neg": "IndexOutOfBoundsException", "n-read-end": "IndexOutOfBoundsException",
"n-read-wide": "ArithmeticException", "p-cas-win": "0,true,true",
"n-cas-lose": "1,true,true", "p-modify2": "old,true,true", "p-no-box": "true",
"p-cas-target": "true,true"}
class W285AtomicPrimopGuardsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _bin("javac") or not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w285-", dir="/tmp") as td:
            src = Path(td) / "W285Probe.java"; src.write_text(PROBE, encoding="utf-8")
            cp = [str(BUILD / "compiler"), str(BUILD / "rts")]
            classes = cached_javac([src], classpath=cp)
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([_bin("java"), "-cp", os.pathsep.join([str(classes)] + cp),
                                  "ghcjvm.compiler.W285Probe"], capture_output=True, text=True, timeout=120, env=env, check=False)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:])
        return dict(l.split(" ", 1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got = self._run()
        for k, w in EXPECTED.items():
            self.assertEqual(got.get(k), w, f"{k}: want {w}, legs={got}")
    def test_guards_present(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for f, marks in (("ArrayFamily.java", ("slotRefused", "indexRefused", "MAX_LOCAL")),
                         ("MutVarFamily.java", ("slotRefused",)),
                         ("MutVarIntrinsic.java", ("liveCount", "resCount"))):
            t = (COMP / f).read_text(encoding="utf-8")
            for m in marks:
                self.assertIn(m, t)
        self.assertNotIn("new ArrayList", (COMP / "MutVarIntrinsic.java").read_text(encoding="utf-8"))
if __name__ == "__main__":
    unittest.main()
