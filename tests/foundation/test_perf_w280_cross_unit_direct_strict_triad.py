#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w280-s3a): cross-module ``$direct`` through Pap wrappers.

Regression: a boot/library export seen through an intermediate Pap
wrapper -- a 0-arg thunk ``w = \\[] -> App($wadd, prefix)`` in the
callee document -- was filed (if at all) at arity 0, so a caller
supplying the remaining arguments could never link the known-strict
unboxed/worker export directly and fell back to the legacy
``Apply``/``Pap`` hop even at exact saturation of the remainder.
Fix: ``ImportDirectLowering.fileKnownCallees`` derives the wrapper's
remaining shape (arity/reps/strictness suffix) from the known worker
it partially applies, gated by ``CombinatorSpecializer``'s all-strict
worker rule. Positive: Pap-wrapped strict workers (boxed + unboxed,
already-filed and same-document, incl. library aliases) link from
hand-built callers. Negative: lazy/oversaturated/unknown workers,
lane drift, conflicts and nulls refuse fail closed.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
REPO = Path(__file__).resolve().parents[2]
BUILD = REPO / ".build" / "jvm"
COMP = REPO / "jvm/compiler/src/ghcjvm/compiler"
PROBE = r"""
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.lang.constant.MethodTypeDesc;
import java.util.List; import java.util.Map;
public final class W280Probe {
  private W280Probe() {}
  static Ident gid(String u,String m,String n){return new Ident("k:"+m+"."+n,"binding",u,m,"v",n,null,-1);}
  static Ident lid(String k){return new Ident(k,"value",null,null,"var",k,null,0);}
  static MethodTypeDesc mt(String d){return MethodTypeDesc.ofDescriptor(d);}
  static String s(Ident c,int a,MethodTypeDesc t){
    try{var d=ImportDirectLowering.importSite(null,c,a,t);return d==null?"null":"site";}catch(Throwable e){return "THROW:"+e.getClass().getSimpleName();}}
  static String u(Ident c,int a,MethodTypeDesc t){
    try{var d=ImportDirectLowering.importSiteUnboxed(null,c,a,t);return d==null?"null":"site";}catch(Throwable e){return "THROW:"+e.getClass().getSimpleName();}}
  static String shape(Ident c,int a,MethodTypeDesc t){
    var d=ImportDirectLowering.importSite(null,c,a,t);
    return d==null?"null":d.invocationName()+":"+d.invocationType().descriptorString();}
  static Bind pap(String u,String m,String n,Ident worker,int prefix){
    var args=new java.util.ArrayList<Arg>();
    for(int i=0;i<prefix;i++) args.add(new VarArg(lid("p"+i)));
    var body=new App(worker,List.copyOf(args));
    return new Bind(new Binder(gid(u,m,n),List.of(Rep.LIFTED),false),
      new Closure("updatable","none",List.of(),List.of(),body,null,false));}
  static Doc doc(String u,String m,Bind... bs){
    return new Doc(u,m,List.of(),List.of(new BindGroup(false,List.of(bs))),Map.of(),Map.of(),Map.of(),null);}

  public static void main(String[] x){
    CombinatorSpecializer.laneOf(java.lang.constant.ConstantDescs.CD_Object);
    ImportDirectLowering.clearKnownForTests();
    var m1=mt("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Ljava/lang/Object;");
    var w1=mt("(Lghcjvm/rts/Fiber;J)Ljava/lang/Object;");
    var w2=mt("(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Ljava/lang/Object;");
    var uw1=mt("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/UnboxedRet$Pair;");
    // Positive: strict worker filed, Pap wrapper doc derives remaining shape.
    var add=gid("base","GHC.Num","add");
    ImportDirectLowering.registerKnownCallee(add,2,List.of(Rep.WORD64,Rep.LIFTED),List.of("S","S"));
    var add1=gid("base","GHC.Num","add1");
    ImportDirectLowering.registerDoc(doc("base","GHC.Num",pap("base","GHC.Num","add1",add,1)),"2.3-draft",Map.of());
    System.out.println("p-pap-wrapper "+s(add1,1,m1));
    System.out.println("p-pap-shape "+shape(add1,1,m1));
    System.out.println("p-pap-unboxed "+u(add1,1,uw1));
    System.out.println("r-pap-partial "+s(add1,0,m1));
    System.out.println("r-pap-over "+s(add1,2,w2));
    System.out.println("r-pap-lanedrift "+s(add1,1,w1));
    // Positive: same-document worker + Pap wrapper; library alias coordinates.
    var sum=gid("ghc-internal","GHC.Internal.List","sum");
    var sarg=new Binder(lid("a"),List.of(Rep.WORD64),false);
    var sarg2=new Binder(lid("b"),List.of(Rep.WORD64),false);
    var sumBind=new Bind(new Binder(sum,List.of(Rep.LIFTED),false),
      new Closure("updatable","none",List.of(),List.of(sarg,sarg2),new App(lid("tgt"),List.of()),null,false));
    var sumPap=pap("ghc-internal","GHC.Internal.List","sum1",sum,1);
    ImportDirectLowering.registerDoc(doc("ghc-internal","GHC.Internal.List",sumBind,sumPap),"2.3-draft",
      Map.of(),Map.of(sumBind,new OptFacts(null,null,List.of("S","S"),null)));
    System.out.println("p-pap-samedoc "+s(gid("base","GHC.List","sum1"),1,w1));
    System.out.println("p-pap-worker "+s(sum,2,mt("(Lghcjvm/rts/Fiber;JJ)Ljava/lang/Object;")));
    // Negative: lazy worker, oversaturated prefix, unknown worker never derive.
    var lz=gid("base","GHC.Num","lz");
    ImportDirectLowering.registerKnownCallee(lz,2,List.of(Rep.LIFTED,Rep.LIFTED),List.of("S","L"));
    ImportDirectLowering.registerDoc(doc("base","GHC.Num",pap("base","GHC.Num","lz1",lz,1)),"2.3-draft",Map.of());
    System.out.println("r-pap-lazy "+s(gid("base","GHC.Num","lz1"),1,m1));
    var sat=gid("base","GHC.Num","sat");
    ImportDirectLowering.registerKnownCallee(sat,1,List.of(Rep.LIFTED),List.of("S"));
    ImportDirectLowering.registerDoc(doc("base","GHC.Num",pap("base","GHC.Num","sat1",sat,2)),"2.3-draft",Map.of());
    System.out.println("r-pap-oversat "+s(gid("base","GHC.Num","sat1"),1,m1));
    System.out.println("r-pap-unknown "+s(gid("base","GHC.Num","ghost1"),1,m1));
    System.out.println("r-pap-helpers "+CombinatorSpecializer.papWrapperBroken(2,List.of("S","S"),1)
      +","+CombinatorSpecializer.papWrapperBroken(2,List.of("S","L"),1)
      +","+CombinatorSpecializer.papWrapperBroken(2,List.of("S","S"),2)
      +","+CombinatorSpecializer.papWrapperBroken(2,null,1)
      +","+CombinatorSpecializer.knownStrict(List.of("S","S"),2)
      +","+CombinatorSpecializer.knownStrict(List.of("S"),2)
      +","+CombinatorSpecializer.remainingReps(List.of(Rep.WORD64,Rep.LIFTED),1)
      +","+CombinatorSpecializer.remainingStrictness(List.of("S","S"),1)
      +","+CombinatorSpecializer.remainingReps(null,1));
    // Negative: a disagreeing re-filing poisons the derived wrapper fail closed.
    ImportDirectLowering.registerKnownCallee(add1,3,List.of(Rep.LIFTED),List.of("S"));
    System.out.println("r-pap-conflict "+s(add1,1,m1)+","+ImportDirectLowering.knownCallee(add1).arity());
    System.out.println("r-pap-nulls "+s(null,1,m1)+","+CombinatorSpecializer.papWrapperBroken(-1,null,-1));
  }
}
"""
EXPECTED={"p-pap-wrapper":"site","p-pap-shape":"runDirect:(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Ljava/lang/Object;",
"p-pap-unboxed":"site","r-pap-partial":"null","r-pap-over":"null","r-pap-lanedrift":"null",
"p-pap-samedoc":"site","p-pap-worker":"site","r-pap-lazy":"null","r-pap-oversat":"null",
"r-pap-unknown":"null","r-pap-helpers":"false,true,true,true,true,false,[lifted],[S],null",
"r-pap-conflict":"null,-1","r-pap-nulls":"null,true"}
class W280CrossUnitDirectStrictTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir() or not (BUILD/"rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w280-",dir="/tmp") as td:
            src=Path(td)/"W280Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts")]; classes=cached_javac([src],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W280Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:])
        return dict(l.split(" ",1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items(): self.assertEqual(got.get(k),w,f"{k}: want {w}, legs={got}")
    def test_guards_present(self):
        for f,marks in (("CombinatorSpecializer.java",("knownStrict","papWrapperBroken","remainingReps","remainingStrictness")),
                        ("ImportDirectLowering.java",("papWrapperBroken","remainingReps","fileKnownCallees"))):
            t=(COMP/f).read_text(encoding="utf-8")
            for m in marks: self.assertIn(m,t)
if __name__=="__main__": unittest.main()
