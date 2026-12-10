# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w272-s2c): pow2 prelude stack order + Natural wiring.

Regression: ``tryEmitPow2`` pushed the ``long`` exponent, then ``aload(1)``
(fiber), then ``lstore`` -- the store finds a reference, not the long, so
every ``(2 :: Integer) ^ k`` function failed JVM verification at load (the
``num002..010``/``isValidNatural`` pixel cluster's Integer/Natural edge).
Positive (+): exponents 0/10/62/63/1000 verify and load. Negative (-):
negative exponent and non-``2`` base decline. Wiring: every INT/NAT spec
resolves to a real ``BigNatOps`` descriptor (``naturalCheck`` rides them).
"""
from __future__ import annotations
import os, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac

ROOT = Path(__file__).resolve().parents[2]
BUILD = Path(os.environ.get("BUILD_ROOT", str(ROOT / ".build"))) / "jvm"
CP = [BUILD / "compiler", BUILD / "rts"]
PROBE = r'''
package ghcjvm.compiler;
import java.lang.classfile.*;
import java.lang.constant.*;
import java.lang.reflect.*;
import java.util.*;
import ghcjvm.rts.Abi;
public class W272Pow2Probe {
  static int fails;
  static void ck(String leg, boolean ok, String d) {
    System.out.println((ok ? "ok " : "FAIL ") + leg + " " + d);
    if (!ok) fails++; }
  static Jstg.Ident id(String k, String m, String n) {
    return new Jstg.Ident(k, "e", "ghc-internal", m, "d", n, null, 0); }
  static Jstg.Lit num(String v) {
    return new Jstg.Lit("number", "Int#", v, null, null, List.of(), null, null); }
  static String extrKey(String e) throws Exception {
    Class<?> ex = Class.forName("ghcjvm.compiler.BigNatIntrinsic$Extr");
    Object val = null;
    for (Object c : ex.getEnumConstants()) if (c.toString().equals(e)) val = c;
    Method k = BigNatIntrinsic.class.getDeclaredMethod("keyOf", ex);
    k.setAccessible(true);
    return (String) k.invoke(null, val);
  }
  static Jstg.Doc doc() throws Exception {
    Map<String, Jstg.Constructor> cons = new HashMap<>();
    cons.put(extrKey("IS"), null); cons.put(extrKey("IP"), null);
    return new Jstg.Doc("ghc-internal", "Main", List.of(), List.of(), cons, Map.of(), Map.of(), null);
  }
  static Jstg.Closure pow2(String base, String exp) {
    Jstg.Ident b = id("k.b", "Main", "b");
    Jstg.Ident fi = id("k.fi", "GHC.Internal.Bignum.Integer", "integerFromInt#");
    Jstg.Rhs two = new Jstg.Closure("", "", List.of(), List.of(),
        new Jstg.App(fi, List.of(new Jstg.LitArg(num(base)))), List.of(), false);
    Jstg.Expr body = new Jstg.LetE(false, false,
        List.of(new Jstg.Bind(new Jstg.Binder(b, List.of(Jstg.Rep.LIFTED), false), two)),
        new Jstg.App(id("k.pow", "GHC.Internal.Real", "^"),
            List.of(new Jstg.VarArg(b), new Jstg.LitArg(num(exp)))));
    return new Jstg.Closure("", "", List.of(), List.of(), body,
        List.of(Jstg.Rep.LIFTED), false);
  }
  static byte[] build(String base, String exp, boolean[] fired) throws Exception {
    Jstg.Doc d = doc();
    Codegen cg = new Codegen(null, d, Map.of());
    Jstg.Closure cl = pow2(base, exp);
    Jstg.Ident fn = id("k.f", "Main", "f");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_int,
        ClassDesc.of("ghcjvm.rts.Fiber"));
    return ClassFile.of().build(ClassDesc.ofInternalName(Codegen.classNameOf("ghc-internal", "Main")), clb -> clb.withMethodBody(
        "b0", mt, ClassFile.ACC_PUBLIC, cb -> {
          try {
            Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), null);
            fired[0] = BigNatIntrinsic.tryEmitPow2(cg, d, fn, cl, m);
          } catch (Throwable t) { throw new RuntimeException(t); }
          cb.ldc(Abi.RETURN); cb.ireturn();
        }));
  }
  static void leg(String label, String base, String exp, boolean want) {
    boolean[] fired = {false};
    try {
      byte[] bytes = build(base, exp, fired);
      var errs = ClassFile.of().verify(bytes);
      boolean loads = true;
      try { Class.forName(Codegen.classNameOf("ghc-internal", "Main").replace('/', '.'), true, new ClassLoader() {
        protected Class<?> findClass(String n) { return defineClass(n, bytes, 0, bytes.length); } }); }
      catch (Throwable t) { loads = false; }
      ck(label, fired[0] == want && errs.isEmpty() && loads,
          "fired=" + fired[0] + " verify=" + errs + " loads=" + loads);
    } catch (Throwable t) { ck(label, false, String.valueOf(t)); }
  }
  static Object call(Object o, String m) throws Exception {
    Method mm = o.getClass().getMethod(m); mm.setAccessible(true); return mm.invoke(o);
  }
  static void specLeg(String field) throws Exception {
    Field f = BigNatIntrinsic.class.getDeclaredField(field); f.setAccessible(true);
    Class<?> ops = Class.forName("ghcjvm.rts.BigNatOps");
    Class<?> fiber = Class.forName("ghcjvm.rts.Fiber");
    Class<?> info = Class.forName("ghcjvm.rts.Info");
    int bad = 0;
    for (Object spec : ((Map<?, ?>) f.get(null)).values()) {
      String meth = (String) call(spec, "method");
      List<Class<?>> sig = new ArrayList<>(List.of(fiber));
      for (Object p : (Object[]) call(spec, "params"))
        sig.add(p.toString().equals("REF") ? Class.forName("ghcjvm.rts.ByteArray")
            : p.toString().equals("LREF") ? Object.class : long.class);
      for (Object x : (Object[]) call(spec, "extras"))
        sig.add(Set.of("IS","IP","IN","NS","NB","CONS","CHAR","RATIO").contains(x.toString())
            ? info : Object.class);
      boolean found = false;
      for (Method mm : ops.getMethods())
        if (mm.getName().equals(meth) && mm.getReturnType() == boolean.class
            && Arrays.equals(mm.getParameterTypes(), sig.toArray(new Class<?>[0]))) found = true;
      if (!found) bad++;
    }
    ck("specs-" + field, bad == 0, "unresolved=" + bad);
  }
  public static void main(String[] a2) throws Exception {
    String[][] legs = {{"regression-pow2-10", "2", "10", "1"},
      {"positive-pow2-0", "2", "0", "1"}, {"positive-pow2-62", "2", "62", "1"},
      {"positive-pow2-63", "2", "63", "1"}, {"positive-pow2-1000", "2", "1000", "1"},
      {"negative-pow2-neg-exp", "2", "-1", "0"}, {"negative-pow2-base3", "3", "10", "0"}};
    for (String[] l : legs) leg(l[0], l[1], l[2], l[3].equals("1"));
    specLeg("INT_OPS"); specLeg("NAT_OPS");
    System.out.println(fails == 0 ? "w272-pow2 PASS" : "w272-pow2 FAIL " + fails);
    if (fails != 0) System.exit(1);
  }
}
'''


class Pow2NaturalTriad(unittest.TestCase):
    def test_pow2_emission_and_natural_wiring(self):
        with tempfile.TemporaryDirectory(prefix="w272-pow2-") as td:
            src = Path(td) / "W272Pow2Probe.java"
            src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=CP)
            cp = os.pathsep.join([str(classes), *(str(p) for p in CP)])
            p = subprocess.run(
                ["java", "-cp", cp, "ghcjvm.compiler.W272Pow2Probe"],
                capture_output=True, text=True, timeout=180, check=False)
            self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
            self.assertIn("w272-pow2 PASS", p.stdout)


if __name__ == "__main__":
    unittest.main()
