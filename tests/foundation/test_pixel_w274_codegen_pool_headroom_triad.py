#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w274-s1c): pool headroom gate + zero dead frames.

Regression: large modules crossed POOL_SAFE only after a full
ClassFile.build (bare JDK index throw, or late refusal), and dead
bound-label regions were rewritten by the builder into
athrow + java/lang/Throwable handler/frame shapes the Loader refuses,
with no emission-side scan. ColdArm tier-1/2 also lifted arms shadowed
by an earlier default/duplicate pattern, minting unreachable binds.
Positive (+): normal mega-case still lifts, compiles via
Main.compileModule with pool <= POOL_SAFE and zero Throwable
handlers/frames in the emitted bytes; pool-floor estimate stays under
POOL_SAFE for ordinary module sizes.
Negative (-): hand-built Throwable-handler class is named by the scan;
pool floor over POOL_SAFE refuses via requireStage1Footprint; shadowed arms lift nothing.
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
import java.lang.reflect.*;
import java.util.*;
public final class PoolHeadroomProbe {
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
  static Expr chain(Ident base,int k,int n){Expr e=new OpE(plus(),
      List.of(new VarArg(lid("t"+n+"_"+k)),new LitArg(lit(""+k))),INT,null);
    for(int i=n;i>=1;i--){Ident p=i==1?base:lid("t"+(i-1)+"_"+k),c=lid("t"+i+"_"+k);
      e=new CaseE(new OpE(plus(),List.of(new VarArg(p),new LitArg(lit(""+(100*i+k)))),INT,null),
        lb(c,INT),new AltType("prim",0,null,Rep.INT),List.of(new Alt("default",null,null,List.of(),e)));}
    return e;}
  static Doc docOf(List<Alt> alts){Ident s=lid("s");
    CaseE c=new CaseE(new App(s,List.of()),lb(lid("ds"),INT),new AltType("prim",0,null,Rep.INT),List.copyOf(alts));
    Ident x=lid("x"); CaseE loop=new CaseE(new App(x,List.of()),lb(lid("xs"),INT),
      new AltType("prim",0,null,Rep.INT),List.of(new Alt("default",null,null,List.of(),
        new App(gid("spin"),List.of(new VarArg(x))))));
    return new Doc("u","M",List.of(),List.of(new BindGroup(false,List.of(
      fun(gid("spin"),List.of(lb(x,INT)),loop),fun(gid("dispatch"),List.of(lb(s,INT)),c)))),
      Map.of(),Map.of(),Map.of(),new Interface("a".repeat(64),Map.of()));}
  static List<Alt> heavyLits(int n,int from){Ident s=lid("s");List<Alt>a=new ArrayList<>();
    for(int k=from;k<from+n;k++) a.add(new Alt("lit",null,lit(""+k),List.of(),chain(s,k,3))); return a;}
  static void must(boolean ok,String w){if(!ok)throw new AssertionError(w);}
  static Object call(String m,Class<?>[]t,Object...v)throws Exception{
    Method mm=Codegen.class.getDeclaredMethod(m,t);mm.setAccessible(true);
    Object[]args=v; return mm.invoke(null,args);}
  public static void main(String[] args) throws Exception {
    Ident s=lid("s");
    // Regression: arms after an earlier default are shadowed; lift none.
    List<Alt> sh=new ArrayList<>(); sh.add(new Alt("default",null,null,List.of(),
      new App(s,List.of()))); sh.addAll(heavyLits(12,0)); sh.add(new Alt("default",null,null,List.of(),chain(s,99,3)));
    Doc shadowed=docOf(sh);
    ColdArmOutlining.Result sr=ColdArmOutlining.rewrite(shadowed,new Admission(Map.of("M",shadowed)),id->false);
    must(sr.added().isEmpty(),"shadowed arms lifted: "+sr.added().size());
    // Positive: live mega-case lifts and compiles in-limits, zero dead frames.
    List<Alt> alts=heavyLits(40,0); alts.add(new Alt("default",null,null,List.of(),chain(s,77,3)));
    Doc mega=docOf(alts); Admission adm=new Admission(Map.of("M",mega));
    ColdArmOutlining.Result r=ColdArmOutlining.rewrite(mega,adm,id->false);
    must(r.added().size()>=10,"live arms not lifted: "+r.added().size());
    Map<String,byte[]> out=Main.compileModule(adm,mega,null,null,null,null);
    byte[] cls=null; for(var e:out.entrySet()) if(e.getKey().endsWith(".class")) cls=e.getValue();
    must(cls!=null,"no class emitted");
    int pool=((cls[8]&255)<<8)|(cls[9]&255);
    must(pool<=ClassLimits.POOL_SAFE,"pool "+pool);
    must(call("deadThrowableFrameMethod",new Class<?>[]{byte[].class},(Object)cls)==null,
      "dead Throwable frame in live class");
    // Pool floor: provable lower bound, under for ordinary sizes, over = refusal.
    int lo=(Integer)call("poolFloorEstimate",new Class<?>[]{int.class,int.class},100,100);
    must(lo<=ClassLimits.POOL_SAFE,"floor over for small module: "+lo);
    int hi=(Integer)call("poolFloorEstimate",new Class<?>[]{int.class,int.class},16000,20000);
    must(hi>ClassLimits.POOL_SAFE,"floor not over for huge module: "+hi);
    try{ClassLimits.requireStage1Footprint("t",hi,20000);throw new AssertionError("accepted");}
    catch(Codegen.Failure f){must(f.getMessage().contains("POOL_SAFE"),f.getMessage());}
    // Negative: hand-built Throwable-handler class is named by the scan.
    byte[] bad=ClassFile.of().build(ClassDesc.of("bad.Bad"),cb->cb.withMethod("m",
      MethodTypeDesc.of(ClassDesc.of("int")),ClassFile.ACC_PUBLIC|ClassFile.ACC_STATIC,mb->mb.withCode(c->{
        Label ts=c.newLabel(),te=c.newLabel(),h=c.newLabel(),end=c.newLabel();
        c.labelBinding(ts);c.iconst_1();c.istore(0);c.labelBinding(te);c.goto_(end);
        c.exceptionCatch(ts,te,h,ClassDesc.of("java.lang.Throwable"));
        c.labelBinding(h);c.pop();c.iconst_0();c.istore(0);c.labelBinding(end);c.iload(0);c.ireturn();})));
    Object dead=call("deadThrowableFrameMethod",new Class<?>[]{byte[].class},(Object)bad);
    must("m".equals(dead),"Throwable handler not named: "+dead);
    System.out.println("POOL_HEADROOM_OK lifted="+r.added().size()+" pool="+pool+" floorLo="+lo+" floorHi="+hi);
  }
}
'''


class CodegenPoolHeadroomTriad(unittest.TestCase):
    def test_source_pins(self) -> None:
        codegen, cold = CODEGEN.read_text(), COLD.read_text()
        for pin in ("poolFloorEstimate", "deadThrowableFrameMethod",
                    "java/lang/Throwable", "requireStage1Footprint(ownerPretty, poolFloorEstimate"):
            self.assertIn(pin, codegen, pin)
        self.assertIn("shadowedArms", cold)
        self.assertIn("shadowed[i]", cold)

    def test_probe_compile_and_run(self) -> None:
        cp = [BUILD / "rts", BUILD / "compiler"]
        for p in cp:
            self.assertTrue(p.is_dir(), f"missing built classes: {p} (run make compiler-build-fast)")
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "ghcjvm" / "compiler" / "PoolHeadroomProbe.java"
            src.parent.mkdir(parents=True)
            src.write_text(PROBE)
            classes = cached_javac([src], classpath=cp)
            java = shutil.which("java")
            self.assertIsNotNone(java)
            run_cp = ":".join([str(classes), *(str(p) for p in cp)])
            proc = subprocess.run([java, "-Xverify:all", "-cp", run_cp,
                                   "ghcjvm.compiler.PoolHeadroomProbe"],
                                  capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertIn("POOL_HEADROOM_OK", proc.stdout)
            for marker in ("Traceback", "Exception in thread", "AssertionError"):
                self.assertNotIn(marker, proc.stderr)


if __name__ == "__main__":
    unittest.main()
