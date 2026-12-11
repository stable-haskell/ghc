#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w288-e04): inline Array/Addr primop lowering.
Regression: readArray#/indexArray# paid i2l+lcmp+length() before proof;
writeArray#/copyMutableArray# paid Math.toIntExact per valid lane;
minusAddr# always hopped via Addr.minusCarrier; remAddr# always called
Addr.rem/wordBits. Fix: standalone [0,INT_MAX] proves + if_icmpge/l2i
lanes, Addr instanceof -> virtual minus, PURE token/remainderUnsigned
lane; slow lanes keep exact trap contracts. AddrCopy zero-len still
routes through AddrCopyOps validation. (+): valid lanes via emitters.
(-): neg/end/wide, non-Addr minus, rem zero/static, pure-copy, bad slots.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
REPO = Path(__file__).resolve().parents[2]; BUILD = REPO / ".build" / "jvm"
COMP = REPO / "jvm/compiler/src/ghcjvm/compiler"; JDK = Path(os.environ.get("JAVA_HOME", ""))
def _bin(n):
    p = JDK / "bin" / n
    return str(p) if p.is_file() else shutil.which(n)
PROBE = r"""
package ghcjvm.compiler;
import ghcjvm.rts.*; import java.lang.classfile.*; import java.lang.constant.*;
import java.lang.invoke.*; import java.nio.file.*;
import static java.lang.constant.ConstantDescs.*;
public final class W288Probe {
  private W288Probe() {}
  static Class<?> gen(String name, Primops.Emitter e, MethodTypeDesc mt, int[] a, int[] r, java.util.function.Consumer<CodeBuilder> tail) {
    byte[] b = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.W288" + name), cb -> cb.withMethodBody(
      "m", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { e.emit(code, a, r); tail.accept(code); }));
    try { Files.write(Path.of("/tmp/w288-" + name + ".class"), b); } catch (Exception ignored) {}
    try { return MethodHandles.lookup().defineClass(b); } catch (IllegalAccessException ex) { throw new RuntimeException(ex); }
  }
  static String thr(String tag, Runnable run) {
    try { run.run(); return tag + " none"; } catch (Throwable t) { return tag + " " + t.getClass().getSimpleName(); }
  }
  static void unwrap(Exception e) { Throwable c = e.getCause(); if (c instanceof RuntimeException re) throw re; throw new RuntimeException(c); }
  public static void main(String[] x) throws Exception {
    var fam = new ArrayFamily().emitters();
    var rd = gen("Rd", fam.get("readArray#"), MethodTypeDesc.of(CD_Object, CD_Object, CD_long), new int[]{0, 1}, new int[]{3}, c -> { c.aload(3); c.areturn(); }).getMethod("m", Object.class, long.class);
    var ix = gen("Ix", fam.get("indexArray#"), MethodTypeDesc.of(CD_Object, CD_Object, CD_long), new int[]{0, 1}, new int[]{3}, c -> { c.aload(3); c.areturn(); }).getMethod("m", Object.class, long.class);
    var wr = gen("Wr", fam.get("writeArray#"), MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_Object), new int[]{0, 1, 3}, new int[]{}, c -> c.return_()).getMethod("m", Object.class, long.class, Object.class);
    var arr = HsArray.newFilled(3, "zero"); arr.write(1, "one"); arr.write(2, "two");
    System.out.println("p-read " + rd.invoke(null, arr, 0L) + "," + rd.invoke(null, arr, 2L) + "," + ix.invoke(null, arr, 1L));
    wr.invoke(null, arr, 1L, "ONE"); System.out.println("p-write " + arr.read(1));
    System.out.println(thr("n-read-neg", () -> { try { rd.invoke(null, arr, -1L); } catch (Exception e) { unwrap(e); } }));
    System.out.println(thr("n-read-end", () -> { try { rd.invoke(null, arr, 3L); } catch (Exception e) { unwrap(e); } }));
    System.out.println(thr("n-read-wide", () -> { try { rd.invoke(null, arr, 1L << 33); } catch (Exception e) { unwrap(e); } }));
    System.out.println(thr("n-write-neg", () -> { try { wr.invoke(null, arr, -1L, "x"); } catch (Exception e) { unwrap(e); } }));
    System.out.println(thr("n-write-wide", () -> { try { wr.invoke(null, arr, 1L << 33, "x"); } catch (Exception e) { unwrap(e); } }));
    var cp = gen("Cp", fam.get("copyMutableArray#"), MethodTypeDesc.ofDescriptor("(Ljava/lang/Object;JLjava/lang/Object;JJ)V"), new int[]{0, 1, 3, 4, 6}, new int[]{}, c -> c.return_()).getMethod("m", Object.class, long.class, Object.class, long.class, long.class);
    var src = HsArray.newFilled(3, "s0"); src.write(1, "s1"); src.write(2, "s2"); var dst = HsArray.newFilled(4, "d");
    cp.invoke(null, src, 0L, dst, 1L, 2L); System.out.println("p-copy " + dst.read(0) + "," + dst.read(1) + "," + dst.read(2) + "," + dst.read(3));
    cp.invoke(null, src, -4L, dst, 9L, 0L); System.out.println("p-copy0 " + dst.read(1));
    System.out.println(thr("n-copy-range", () -> { try { cp.invoke(null, src, 2L, dst, 0L, 5L); } catch (Exception e) { unwrap(e); } }));
    System.out.println(thr("n-copy-wide", () -> { try { cp.invoke(null, src, 0L, dst, 0L, 1L << 33); } catch (Exception e) { unwrap(e); } }));
    System.out.println(thr("r-slot-oversize", () -> gen("SlotOver", fam.get("readArray#"), MethodTypeDesc.of(CD_Object, CD_Object, CD_long), new int[]{0, 65536}, new int[]{3}, c -> c.areturn())));
    var afam = new AddrAddFamily().emitters();
    var minus = gen("Minus", afam.get("minusAddr#"), MethodTypeDesc.of(CD_long, CD_Object, CD_Object), new int[]{0, 1}, new int[]{2}, c -> { c.lload(2); c.lreturn(); }).getMethod("m", Object.class, Object.class);
    System.out.println("p-minus " + minus.invoke(null, Addr.pure(10), Addr.pure(3)));
    System.out.println(thr("n-minus-carrier", () -> { try { minus.invoke(null, "x", "y"); } catch (Exception e) { unwrap(e); } }));
    System.out.println(thr("n-minus-static", () -> { try { minus.invoke(null, Addr.pure(1), Addr.staticBytes(new byte[8])); } catch (Exception e) { unwrap(e); } }));
    var rem = gen("Rem", afam.get("remAddr#"), MethodTypeDesc.of(CD_long, CD_Object, CD_long), new int[]{0, 1}, new int[]{3}, c -> { c.lload(3); c.lreturn(); }).getMethod("m", Object.class, long.class);
    byte[] hsRem = ClassFile.of().build(ClassDesc.of("hs.u.W288Rem"), cb -> { cb.withSuperclass(ClassDesc.of("ghcjvm.rts.Code")); cb.withMethodBody(
      "m", MethodTypeDesc.of(CD_long, CD_Object, CD_long), ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
      code -> { afam.get("remAddr#").emit(code, new int[]{0, 1}, new int[]{3}); code.lload(3); code.lreturn(); }); });
    Loader.check("hs/u/W288Rem", "hs/u/W288Rem", hsRem);
    System.out.println("p-rem-loader ok");
    System.out.println("p-rem " + rem.invoke(null, Addr.pure(37), 5L));
    System.out.println(thr("n-rem-zero", () -> { try { rem.invoke(null, Addr.pure(37), 0L); } catch (Exception e) { unwrap(e); } }));
    System.out.println(thr("n-rem-static", () -> { try { rem.invoke(null, Addr.staticBytes(new byte[8]), 5L); } catch (Exception e) { unwrap(e); } }));
    var plus = gen("Plus", afam.get("plusAddr#"), MethodTypeDesc.of(CD_Object, CD_Object, CD_long), new int[]{0, 1}, new int[]{3}, c -> { c.aload(3); c.areturn(); }).getMethod("m", Object.class, long.class);
    System.out.println("p-plus " + ((Addr) plus.invoke(null, Addr.pure(10), 5L)).asPureToken());
    var cpy = gen("Cpy", new AddrCopyFamily().emitters().get("copyAddrToAddr#"), MethodTypeDesc.of(CD_void, CD_Object, CD_Object, CD_long), new int[]{0, 1, 2}, new int[]{}, c -> c.return_()).getMethod("m", Object.class, Object.class, long.class);
    System.out.println(thr("n-copy-pure0", () -> { try { cpy.invoke(null, Addr.pure(0), Addr.pure(0), 0L); } catch (Exception e) { unwrap(e); } }));
    System.out.println(thr("n-copy-neglen", () -> { try { cpy.invoke(null, Addr.pure(0), Addr.pure(0), -1L); } catch (Exception e) { unwrap(e); } }));
    System.out.println(thr("r-null-builder", () -> new AddrCopyFamily().emitters().get("copyAddrToAddr#").emit(null, new int[]{0, 1, 2}, new int[]{})));
  }
}
"""
EXPECTED = {"p-read": "zero,two,one", "p-write": "ONE", "n-read-neg": "IndexOutOfBoundsException", "n-read-end": "IndexOutOfBoundsException", "n-read-wide": "ArithmeticException", "n-write-neg": "IndexOutOfBoundsException", "n-write-wide": "ArithmeticException", "p-copy": "d,s0,s1,d", "p-copy0": "s0", "n-copy-range": "IndexOutOfBoundsException", "n-copy-wide": "ArithmeticException", "r-slot-oversize": "IllegalArgumentException", "p-minus": "7", "n-minus-carrier": "ClassCastException", "n-minus-static": "IllegalStateException", "p-rem": "2", "p-rem-loader": "ok", "n-rem-zero": "IllegalStateException", "n-rem-static": "IllegalStateException", "p-plus": "15", "n-copy-pure0": "IllegalStateException", "n-copy-neglen": "IndexOutOfBoundsException", "r-null-builder": "IllegalArgumentException"}
class W288ArrayAddrPrimopsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _bin("javac"): raise unittest.SkipTest("needs javac")
        if not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(REPO), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w288-", dir="/tmp") as td:
            src = Path(td) / "W288Probe.java"; src.write_text(PROBE, encoding="utf-8")
            cp = [str(BUILD / "compiler"), str(BUILD / "rts")]; classes = cached_javac([src], classpath=cp)
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([_bin("java"), "-cp", os.pathsep.join([str(classes)] + cp), "ghcjvm.compiler.W288Probe"], capture_output=True, text=True, timeout=120, env=env, check=False)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:])
        return dict(l.split(" ", 1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got = self._run()
        for k, w in EXPECTED.items(): self.assertEqual(got.get(k), w, f"{k}: want {w}, legs={got}")
    def test_guards_present(self):
        self._run()  # materializes /tmp/w288-*.class for the byte pins below
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        arr = (COMP / "ArrayFamily.java").read_text(encoding="utf-8")
        self.assertGreaterEqual(arr.count("cb.if_icmpge(slowFast)"), 2); self.assertIn("COPY_WORD_SLOTS", arr)
        add = (COMP / "AddrAddFamily.java").read_text(encoding="utf-8")
        for m in ("instanceOf(CD_ADDR)", "remainderUnsigned", '"owner"', "MT_ADDR_MINUS"): self.assertIn(m, add)
        self.assertNotIn("Addr$Profile", add)
        self.assertNotIn("addrVirtual", add)
        cpy = (COMP / "AddrCopyFamily.java").read_text(encoding="utf-8")
        self.assertNotIn("copyEmitter", cpy); self.assertIn('"copyNonOverlapping"', cpy)
        for name, token in (("Rd", "toIntExact"), ("Minus", "minusCarrier"), ("Rem", "remainderUnsigned")):
            self.assertIn(token.encode(), Path(f"/tmp/w288-{name}.class").read_bytes(), f"{name} missing {token}")
if __name__ == "__main__":
    unittest.main()
