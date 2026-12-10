#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w276-s1b): switch reachability, dead arms, labels.
Regression: real JSTG puts ``default`` FIRST (text-*/containers-* at
-O0/-O2), but ColdArmOutlining.shadowedArms treated every later arm as
shadowed, so no heavy arm of a default-first mega case was lifted; and
duplicate lit-word/data-tag arms (dead by first-match) forced legacy
compare chains. Positive (+): mega/switch shapes compile via
Main.compileModule, scan clean, pass Loader.check, dispatch through a
JVM switch, and lift heavy arms. Negative (-): a duplicate-word heavy arm is not lifted; a hand-built
Throwable-handler class is still named.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402

CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
COLD = ROOT / "jvm/compiler/src/ghcjvm/compiler/ColdArmOutlining.java"
BUILD = ROOT / ".build" / "jvm"

PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.rts.*;
import java.lang.classfile.*;
import java.lang.constant.*;
import java.lang.reflect.Method;
import java.util.*;
public final class SwitchReachProbe {
  static Ident gid(String n){Map<String,Object>m=new LinkedHashMap<>(Map.of(
    "entity","binding","module","M","name",n,"ns","v","unit","u"));
    return new Ident(Json.render(m),"binding","u","M","v",n,null,-1);}
  static Ident lid(String n){return new Ident(n,"value",null,null,"var",n,null,0);}
  static Lit lit(String v){return new Lit("number","int",v,null,null,null,null,null);}
  static Lit wlit(String v){return new Lit("number","word",v,null,null,null,null,null);}
  static Binder lb(Ident i,List<Rep>r){return new Binder(i,r,false);}
  static final List<Rep> INT=List.of(Rep.INT), REF=List.of(Rep.LIFTED);
  static Expr tail(){return new App(gid("spin"),args30());}
  static List<Arg> args30(){List<Arg> a=new ArrayList<>();for(int i=0;i<30;i++)a.add(new VarArg(lid("s")));return a;}
  static Alt d(Expr r){return new Alt("default",null,null,List.of(),r);}
  static Alt l(Lit v,Expr r){return new Alt("lit",null,v,List.of(),r);}
  static Alt da(String c,Expr r){return new Alt("data",gid(c),null,List.of(),r);}
  static Expr primCase(List<Alt> alts){return new CaseE(op(),lb(lid("s2"),INT),
    new AltType("prim",0,null,Rep.INT),List.copyOf(alts));}
  static Expr op(){return new OpE(new Op("primop","+#",null,null,null,null,null),
    List.of(new VarArg(lid("s")),new LitArg(lit("2"))),INT,null);}
  static Doc docOf(Expr body,Map<String,Constructor> ct){
    List<Binder> fs=new ArrayList<>();for(int i=0;i<30;i++)fs.add(lb(lid("p"+i),INT));
    Bind spin=new Bind(new Binder(gid("spin"),INT,true),new Jstg.Closure("reentrant","none",List.of(),
      fs,new App(gid("spin"),List.of(new VarArg(lid("p0")))),INT,false));
    Bind disp=new Bind(new Binder(gid("dispatch"),INT,true),new Jstg.Closure("reentrant","none",List.of(),
      List.of(lb(lid("s"),INT),lb(lid("t"),REF)),body,INT,false));
    return new Doc("u","M",List.of(),List.of(new BindGroup(false,List.of(spin,disp))),ct,
      Map.of(),Map.of(),new Interface("a".repeat(64),Map.of()));}
  static Map<String,Constructor> ctors(int...tags){Map<String,Constructor> m=new LinkedHashMap<>();
    String[] ns={"A","B","C","D"};for(int i=0;i<tags.length;i++){Constructor c=
    new Constructor(gid(ns[i]),gid(ns[i]+"Ty"),tags[i],0,List.of(),null);m.put(c.id().key(),c);}return m;}
  static void must(boolean ok,String w){if(!ok)throw new AssertionError(w);}
  static Object dead(byte[] cls)throws Exception{Method mm=Codegen.class.getDeclaredMethod(
    "deadThrowableFrameMethod",byte[].class);mm.setAccessible(true);return mm.invoke(null,(Object)cls);}
  static List<String> methods(byte[] cls){List<String> r=new ArrayList<>();
    for(var mm:ClassFile.of().parse(cls).methods())r.add(mm.methodName().stringValue());return r;}
  static boolean hasSwitch(byte[] cls){for(var mm:ClassFile.of().parse(cls).methods()){
    String n=mm.methodName().stringValue();if(n.startsWith("run"))continue;
    if(mm.code().isEmpty())continue;
    for(var el:mm.code().get())if(el.getClass().getSimpleName().contains("witch"))return true;}return false;}
  static byte[] compile(Doc doc)throws Exception{
    Map<String,byte[]> out=Main.compileModule(new Admission(Map.of("M",doc)),doc,null,null,null,null);
    byte[] cls=null;for(var e:out.entrySet())if(e.getKey().endsWith(".class"))cls=e.getValue();
    must(cls!=null&&dead(cls)==null,"no/dead class emitted");
    String in2="M";for(var e:out.entrySet())if(e.getKey().endsWith(".class"))in2=e.getKey().replace(".class","");
    Loader.check(in2,in2,cls);return cls;}
  static int blocks(byte[] cls){int n=0;for(String m:methods(cls))if(m.matches("b\\d+"))n++;return n;}
  static List<Alt> mega(boolean defaultFirst){List<Alt> a=new ArrayList<>();
    if(defaultFirst)a.add(d(tail()));
    for(int k=0;k<10;k++)a.add(l(lit(""+k),tail()));
    if(!defaultFirst)a.add(d(tail()));return a;}
  public static void main(String[] args)throws Exception{
    // Regression: default-first mega prim case (real text-* JSTG order)
    // must lift heavy arms; shadowedArms treated them all as dead.
    byte[] df=compile(docOf(primCase(mega(true)),Map.of()));
    must(blocks(df)>=12,"default-first mega: arms not lifted, blocks="+blocks(df));
    // Positive: default-last mega lifts identically; plain switches compile.
    byte[] dl=compile(docOf(primCase(mega(false)),Map.of()));
    must(blocks(dl)>=12,"default-last mega: arms not lifted, blocks="+blocks(dl));
    // Regression: duplicate lit-word / data-tag arms are dead by
    // first-match; dropping them restores JVM switch dispatch.
    var dupPrim=new ArrayList<Alt>();dupPrim.add(l(lit("0"),tail()));dupPrim.add(l(wlit("0"),tail()));
    dupPrim.add(l(lit("1"),tail()));dupPrim.add(l(lit("2"),tail()));dupPrim.add(d(tail()));
    must(hasSwitch(compile(docOf(primCase(dupPrim),Map.of()))),"dup-word prim: no switch dispatch");
    var dupAlg=new ArrayList<Alt>();dupAlg.add(da("A",tail()));dupAlg.add(da("B",tail()));
    dupAlg.add(da("C",tail()));dupAlg.add(da("D",tail()));dupAlg.add(d(tail()));
    var algBody=new CaseE(new App(lid("t"),List.of()),lb(lid("t2"),REF),
      new AltType("alg",0,null,null),List.copyOf(dupAlg));
    must(hasSwitch(compile(docOf(algBody,ctors(0,0,1,2)))),"dup-tag alg: no switch dispatch");
    var plain=new ArrayList<Alt>();for(int k=0;k<3;k++)plain.add(l(lit(""+k),tail()));plain.add(d(tail()));
    compile(docOf(primCase(plain),Map.of()));
    // Negative: duplicate-word heavy arm (word spelling of lit 0) is
    // dead by first-match and must not be lifted.
    var megaDup=mega(false);megaDup.add(megaDup.size()-1,l(wlit("0"),tail()));
    byte[] md=compile(docOf(primCase(megaDup),Map.of()));
    must(blocks(md)==blocks(dl),"duplicate-word heavy arm was lifted: "+blocks(md)+" vs "+blocks(dl));
    // Negative: hand-built Throwable-handler class is named by the scan.
    byte[] bad=ClassFile.of().build(ClassDesc.of("bad.Bad"),cb->cb.withMethod("m",
      MethodTypeDesc.of(ClassDesc.of("int")),ClassFile.ACC_PUBLIC|ClassFile.ACC_STATIC,mb->mb.withCode(c->{
        Label ts=c.newLabel(),te=c.newLabel(),h=c.newLabel(),end=c.newLabel();
        c.labelBinding(ts);c.iconst_1();c.istore(0);c.labelBinding(te);c.goto_(end);
        c.exceptionCatch(ts,te,h,ClassDesc.of("java.lang.Throwable"));
        c.labelBinding(h);c.pop();c.iconst_0();c.istore(0);c.labelBinding(end);c.iload(0);c.ireturn();})));
    must("m".equals(dead(bad)),"Throwable handler not named");
    System.out.println("SWITCH_REACH_OK");}}
'''

class CodegenSwitchReachabilityTriad(unittest.TestCase):
    def test_source_pins(self) -> None:
        codegen, cold = CODEGEN.read_text(), COLD.read_text()
        self.assertNotIn("goto_(tail)", codegen)
        self.assertIn("deadThrowableFrameMethod", codegen)
        self.assertIn("shadowedArms(alts, ctx.doc.constructors())", cold)

    def test_probe_compile_and_run(self) -> None:
        cp = [BUILD / "rts", BUILD / "compiler"]
        for p in cp:
            self.assertTrue(p.is_dir(), f"missing built classes: {p} (run make compiler-build-fast)")
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "ghcjvm" / "compiler" / "SwitchReachProbe.java"
            src.parent.mkdir(parents=True)
            src.write_text(PROBE)
            classes = cached_javac([src], classpath=cp)
            java = shutil.which("java")
            self.assertIsNotNone(java)
            run_cp = ":".join([str(classes), *(str(p) for p in cp)])
            proc = subprocess.run([java, "-Xverify:all", "-cp", run_cp, "ghcjvm.compiler.SwitchReachProbe"],
                                  capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertIn("SWITCH_REACH_OK", proc.stdout)


if __name__ == "__main__":
    unittest.main()
