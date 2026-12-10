#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w278-s3a): cross-module ``$direct`` known-arity gate.

Regression: ``importSite`` minted direct sites for partial/oversaturated
applications to compiled (boot-archive / ``--ref-doc``) callees outside
the closure-import units, naming worker shapes never emitted, and a
hand-built caller document could never link a proven callee directly.
Fix: ``ImportDirectLowering`` files known arity/reps/strictness per
callee from every registered document; ``CombinatorSpecializer``
gates supplies against it. Positive: exact-saturation sites link even
from hand-built callers; unknown callees keep established leniency.
Negative: lane/strictness drift, conflicting filings, and nulls refuse.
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
public final class W278Probe {
  private W278Probe() {}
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

  public static void main(String[] x){
    CombinatorSpecializer.laneOf(java.lang.constant.ConstantDescs.CD_Object);
    ImportDirectLowering.clearKnownForTests();
    var w2=mt("(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Ljava/lang/Object;");
    var m2=mt("(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;");
    var ww=mt("(Lghcjvm/rts/Fiber;JJ)Ljava/lang/Object;");
    var w1=mt("(Lghcjvm/rts/Fiber;J)Ljava/lang/Object;");
    var m1=mt("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Ljava/lang/Object;");
    var uw=mt("(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Lghcjvm/rts/UnboxedRet$Pair;");
    var add=gid("base-4.21","GHC.Num","add");
    var other=gid("main","Lib","foo");
    System.out.println("r-unknown-noforce "+s(other,2,m2));
    ImportDirectLowering.registerKnownCallee(add,2,List.of(Rep.WORD64,Rep.LIFTED),List.of("S","L"));
    System.out.println("p-known-sat-handbuilt "+s(add,2,w2));
    System.out.println("p-known-sat-unboxed "+u(add,2,uw));
    System.out.println("p-known-shape "+shape(add,2,w2));
    System.out.println("r-known-partial "+s(add,1,w2));
    System.out.println("r-known-over "+s(add,3,w2));
    System.out.println("r-known-lane-drift "+s(add,2,m2));
    System.out.println("r-known-partial-unboxed "+u(add,1,uw));
    var mul=gid("base-4.21","GHC.Num","mul");
    ImportDirectLowering.registerKnownCallee(mul,2,List.of(Rep.WORD64,Rep.WORD64),List.of("S"));
    System.out.println("r-strictness-len "+s(mul,2,ww));
    var sub=gid("base-4.21","GHC.Num","sub");
    ImportDirectLowering.registerKnownCallee(sub,1,List.of(Rep.WORD64),List.of("X"));
    System.out.println("r-strictness-token "+s(sub,1,w1));
    System.out.println("r-knownsite "+CombinatorSpecializer.knownSiteBroken(2,2,null,null,w2)+","+CombinatorSpecializer.knownSiteBroken(1,2,null,null,w2)+","+CombinatorSpecializer.knownSiteBroken(2,-1,null,null,w2));
    System.out.println("r-strictnessbroken "+CombinatorSpecializer.strictnessBroken(List.of("S","L"),2)+","+CombinatorSpecializer.strictnessBroken(List.of("S"),2)+","+CombinatorSpecializer.strictnessBroken(null,2));
    // Auto-filing: a registered callee document files its top-level closures.
    var length=gid("base-4.21","GHC.List","length");
    var arg=new Binder(lid("a"),List.of(Rep.LIFTED),false);
    var bind=new Bind(new Binder(length,List.of(Rep.LIFTED),false),
      new Closure("updatable","none",List.of(),List.of(arg),new App(lid("tgt"),List.of()),null,false));
    var cdoc=new Doc("base-4.21","GHC.List",List.of(),List.of(new BindGroup(false,List.of(bind))),Map.of(),Map.of(),Map.of(),null);
    ImportDirectLowering.registerDoc(cdoc,"2.3-draft",Map.of());
    System.out.println("p-autofile-sat "+s(length,1,m1));
    System.out.println("r-autofile-partial "+s(length,0,m1));
    System.out.println("r-conflict-mark "+ImportDirectLowering.knownCallee(add).arity());
    ImportDirectLowering.registerKnownCallee(add,3,List.of(Rep.WORD64,Rep.LIFTED),List.of("S","L"));
    System.out.println("r-conflict "+s(add,2,w2)+","+ImportDirectLowering.knownCallee(add).arity());
    System.setProperty("ghcjvm.codegen.importBootstrapForce","true");
    System.out.println("p-unknown-leniency "+s(other,1,m2));
    System.out.println("r-nulls "+s(null,1,m1)+","+nullLegs(m1));
  }
  static String nullLegs(MethodTypeDesc m1){
    return CombinatorSpecializer.knownSiteBroken(-1,2,null,null,m1)+","+CombinatorSpecializer.strictnessBroken(java.util.Arrays.asList("S",null),2);
  }
}
"""
EXPECTED={"r-unknown-noforce":"null","p-known-sat-handbuilt":"site","p-known-sat-unboxed":"site",
"p-known-shape":"runDirect:(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Ljava/lang/Object;",
"r-known-partial":"null","r-known-over":"null","r-known-lane-drift":"null",
"r-known-partial-unboxed":"null","r-strictness-len":"null","r-strictness-token":"null",
"r-knownsite":"false,true,true","r-strictnessbroken":"false,true,false",
"p-autofile-sat":"site","r-autofile-partial":"null","r-conflict-mark":"2",
"r-conflict":"null,-1","p-unknown-leniency":"site","r-nulls":"null,true,true"}
class W278CrossModuleDirectTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir() or not (BUILD/"rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w278-",dir="/tmp") as td:
            src=Path(td)/"W278Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts")]; classes=cached_javac([src],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W278Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:])
        return dict(l.split(" ",1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items(): self.assertEqual(got.get(k),w,f"{k}: want {w}, legs={got}")
    def test_guards_present(self):
        for f,marks in (("CombinatorSpecializer.java",("knownSiteBroken","strictnessBroken")),
                        ("ImportDirectLowering.java",("registerKnownCallee","knownGate","fileKnownCallees"))):
            t=(COMP/f).read_text(encoding="utf-8")
            for m in marks: self.assertIn(m,t)
if __name__=="__main__": unittest.main()
