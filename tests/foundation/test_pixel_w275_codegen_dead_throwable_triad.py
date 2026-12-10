#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w275-s1a): dead-goto switch arms trap emission.

Regression: a prim/alg switch reached through the otherwise-tail chain
(slot != null) emitted a per-arm ``goto tail`` after arm bodies that
terminate on every path (ireturn/transfer). The JDK class builder
rewrites those dead bytes into nop/athrow plus a java/lang/Throwable
handler/frame the Loader refuses, so Data.Text (b366) failed emission
and assertBuiltSizes fired. Positive (+): the same otherwise-chained
switch shape compiles via Main.compileModule and scans clean, as does
the plain (slot == null) switch. Negative (-): Codegen source carries
no per-arm tail goto, and a hand-built Throwable-handler class is
still named by the dead-frame scan (gate not weakened).
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402

CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
BUILD = ROOT / ".build" / "jvm"

PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.rts.*;
import java.lang.classfile.*;
import java.lang.constant.*;
import java.lang.reflect.*;
import java.util.*;
public final class DeadTailProbe {
  static Ident gid(String n){Map<String,Object>m=new LinkedHashMap<>(Map.of(
    "entity","binding","module","M","name",n,"ns","v","unit","u"));
    return new Ident(Json.render(m),"binding","u","M","v",n,null,-1);}
  static Ident lid(String n){Map<String,Object>m=new LinkedHashMap<>(Map.of(
    "entity","binding","name",n,"ns","v","unit","u"));
    return new Ident(Json.render(m),"binding","u",null,"v",n,null,0);}
  static Lit lit(String v){return new Lit("number","int",v,null,null,null,null,null);}
  static Op plus(){return new Op("primop","+#",null,null,null,null,null);}
  static Binder lb(Ident i,List<Rep>r){return new Binder(i,r,false);}
  static final List<Rep> INT=List.of(Rep.INT);
  static Bind fun(Ident id,List<Binder>fs,Expr b){return new Bind(new Binder(id,INT,true),
    new Jstg.Closure("reentrant","none",List.of(),fs,b,INT,false));}
  static Expr primCase(Expr scrut,String binder,List<Alt> alts){
    return new CaseE(scrut,lb(lid(binder),INT),new AltType("prim",0,null,Rep.INT),List.copyOf(alts));}
  static Expr op(String var,int k){
    return new OpE(plus(),List.of(new VarArg(lid(var)),new LitArg(lit(""+k))),INT,null);}
  static void must(boolean ok,String w){if(!ok)throw new AssertionError(w);}
  static Object call(String m,Class<?>[]t,Object...v)throws Exception{
    Method mm=Codegen.class.getDeclaredMethod(m,t);mm.setAccessible(true);return mm.invoke(null,v);}
  static Doc docOf(Expr dispatchBody){
    Ident x=lid("x");
    CaseE loop=new CaseE(new App(x,List.of()),lb(lid("xs"),INT),new AltType("prim",0,null,Rep.INT),
      List.of(new Alt("default",null,null,List.of(),new App(gid("spin"),List.of(new VarArg(x))))));
    return new Doc("u","M",List.of(),List.of(new BindGroup(false,List.of(
      fun(gid("spin"),List.of(lb(x,INT)),loop),fun(gid("dispatch"),List.of(lb(lid("s"),INT)),dispatchBody)))),
      Map.of(),Map.of(),Map.of(),new Interface("a".repeat(64),Map.of()));}
  static byte[] compile(Doc d)throws Exception{
    Map<String,byte[]> out=Main.compileModule(new Admission(Map.of("M",d)),d,null,null,null,null);
    byte[] cls=null; for(var e:out.entrySet()) if(e.getKey().endsWith(".class")) cls=e.getValue();
    must(cls!=null,"no class emitted");
    must(call("deadThrowableFrameMethod",new Class<?>[]{byte[].class},(Object)cls)==null,
      "dead Throwable frame in emitted class");
    return cls;}
  public static void main(String[] args) throws Exception {
    Ident s=lid("s"); Expr tail=new App(gid("spin"),List.of(new VarArg(s)));
    List<Alt> lits=new ArrayList<>();
    for(int k=0;k<3;k++) lits.add(new Alt("lit",null,lit(""+k),List.of(),tail));
    lits.add(new Alt("default",null,null,List.of(),tail));
    Expr inner=primCase(op("s",2),"s2",lits);
    // Regression: inner switch reached via the otherwise-tail chain (an
    // enclosing default-only prim case with an OpE scrutinee threads the
    // ChainSlot into the inner dispatch).
    Expr chained=primCase(op("s",1),"s1",
      List.of(new Alt("default",null,null,List.of(),inner)));
    compile(docOf(chained));
    // Positive: the plain switch (no enclosing chain) still compiles clean.
    compile(docOf(inner));
    // Negative: a hand-built Throwable-handler class is named by the scan.
    byte[] bad=ClassFile.of().build(ClassDesc.of("bad.Bad"),cb->cb.withMethod("m",
      MethodTypeDesc.of(ClassDesc.of("int")),ClassFile.ACC_PUBLIC|ClassFile.ACC_STATIC,mb->mb.withCode(c->{
        Label ts=c.newLabel(),te=c.newLabel(),h=c.newLabel(),end=c.newLabel();
        c.labelBinding(ts);c.iconst_1();c.istore(0);c.labelBinding(te);c.goto_(end);
        c.exceptionCatch(ts,te,h,ClassDesc.of("java.lang.Throwable"));
        c.labelBinding(h);c.pop();c.iconst_0();c.istore(0);c.labelBinding(end);c.iload(0);c.ireturn();})));
    Object dead=call("deadThrowableFrameMethod",new Class<?>[]{byte[].class},(Object)bad);
    must("m".equals(dead),"Throwable handler not named: "+dead);
    System.out.println("DEAD_TAIL_OK");
  }
}
'''


class CodegenDeadThrowableTriad(unittest.TestCase):
    def test_source_pins(self) -> None:
        codegen = CODEGEN.read_text()
        self.assertFalse("goto_(tail)" in codegen, "per-arm goto tail still emitted")
        self.assertIn("deadThrowableFrameMethod", codegen)
        self.assertIn("(builder-rewritten dead region; Loader-refused)", codegen)

    def test_probe_compile_and_run(self) -> None:
        cp = [BUILD / "rts", BUILD / "compiler"]
        for p in cp:
            self.assertTrue(p.is_dir(), f"missing built classes: {p} (run make compiler-build-fast)")
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "ghcjvm" / "compiler" / "DeadTailProbe.java"
            src.parent.mkdir(parents=True)
            src.write_text(PROBE)
            classes = cached_javac([src], classpath=cp)
            java = shutil.which("java")
            self.assertIsNotNone(java)
            run_cp = ":".join([str(classes), *(str(p) for p in cp)])
            proc = subprocess.run([java, "-Xverify:all", "-cp", run_cp,
                                   "ghcjvm.compiler.DeadTailProbe"],
                                  capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertIn("DEAD_TAIL_OK", proc.stdout)
            for marker in ("Traceback", "Exception in thread", "AssertionError"):
                self.assertNotIn(marker, proc.stderr)


if __name__ == "__main__":
    unittest.main()
