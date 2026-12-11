#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w281-s3a): cross-module ``$direct`` for known HOFs.

Regression: ``map``/``filter``/``foldl'``/``zipWith`` from
``base`` (``GHC.List``/``GHC.Internal.List``/``Data.List``) were
direct-linked only when a compiled callee document had filed
evidence; a caller naming the canonical combinator with no filing
stayed on the legacy ``Closure.enter``/``Pap`` path even at exact
saturation. Fix: ``CombinatorSpecializer.knownCombinator`` supplies
canonical arity/reps/strictness evidence (filed evidence still
wins), and ``ImportDirectLowering.knownGate`` admits exactly the
saturating, lane-exact sites to the static ``$direct`` worker.
Positive: saturated boxed sites (incl. ghc-internal alias, unboxed
carrier). Negative: partial/oversaturated, lane drift, non-base
lookalikes, unknown/null, and disagreeing filed evidence refuse.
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
public final class W281Probe {
  private W281Probe() {}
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
    String F="(Lghcjvm/rts/Fiber;"; String O="Ljava/lang/Object;";
    var b2=mt(F+O+O+")"+O); var b3=mt(F+O+O+O+")"+O);
    var w2=mt(F+"J"+O+")"+O);
    var u2=mt(F+O+O+")Lghcjvm/rts/UnboxedRet$Pair;");
    var map=gid("base","GHC.List","map");
    // Positive: canonical combinators, no filed evidence, hand-built caller.
    System.out.println("p-map "+s(map,2,b2));
    System.out.println("p-map-shape "+shape(map,2,b2));
    System.out.println("p-map-unboxed "+u(map,2,u2));
    System.out.println("p-filter "+s(gid("base","GHC.List","filter"),2,b2));
    System.out.println("p-foldl "+s(gid("base","GHC.List","foldl'"),3,b3));
    System.out.println("p-zipwith "+s(gid("base","GHC.List","zipWith"),3,b3));
    System.out.println("p-map-internal "+s(gid("ghc-internal","GHC.Internal.List","map"),2,b2));
    System.out.println("p-foldl-datalist "+s(gid("base","Data.List","foldl'"),3,b3));
    // Regression/negative: partial, oversaturated, lane drift refuse.
    System.out.println("r-map-partial "+s(map,1,mt(F+O+")"+O)));
    System.out.println("r-map-over "+s(map,3,b3));
    System.out.println("r-lanedrift "+s(map,2,w2));
    System.out.println("r-filter-partial "+s(gid("base","GHC.List","filter"),1,b2));
    System.out.println("r-foldl-partial "+s(gid("base","GHC.List","foldl'"),2,b2));
    System.out.println("r-zipwith-over "+s(gid("base","GHC.List","zipWith"),4,mt(F+O+O+O+O+")"+O)));
    System.out.println("r-nonbase "+s(gid("containers","Data.Map","map"),2,b2)+","+s(gid("mylib","GHC.List","map"),2,b2));
    System.out.println("r-lookalike "+s(gid("baseball-1","GHC.List","map"),2,b2)+","+s(gid("base","GHC.List","ghost"),2,b2));
    var comb=CombinatorSpecializer.knownCombinator(map);
    System.out.println("r-helpers "+comb.arity()+","+comb.strictness()+","+comb.reps().size()
      +","+CombinatorSpecializer.knownCombinator(gid("base","GHC.List","foldl'")).arity()
      +","+CombinatorSpecializer.knownCombinator(gid("base","GHC.List","ghost"))
      +","+CombinatorSpecializer.combinatorSiteBroken(comb,2,b2)
      +","+CombinatorSpecializer.combinatorSiteBroken(comb,1,b2)
      +","+CombinatorSpecializer.combinatorSiteBroken(null,2,b2));
    // Negative: filed evidence wins over canonical (disagreeing arity).
    ImportDirectLowering.registerKnownCallee(map,9,null,null);
    System.out.println("r-filed-wins "+s(map,2,b2));
    System.out.println("r-nulls "+s(null,2,b2)+","+CombinatorSpecializer.knownCombinator(null)
      +","+s(lid("x"),2,b2));
  }
}
"""
EXPECTED={"p-map":"site","p-map-shape":"runDirect:(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;",
"p-map-unboxed":"site","p-filter":"site","p-foldl":"site","p-zipwith":"site",
"p-map-internal":"site","p-foldl-datalist":"site","r-map-partial":"null","r-map-over":"null",
"r-lanedrift":"null","r-filter-partial":"null","r-foldl-partial":"null","r-zipwith-over":"null",
"r-nonbase":"null,null","r-lookalike":"null,null",
"r-helpers":"2,[L, L],2,3,null,false,true,true","r-filed-wins":"null","r-nulls":"null,null,null"}
class W281CrossModuleKnownArityTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir() or not (BUILD/"rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w281-",dir="/tmp") as td:
            src=Path(td)/"W281Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts")]; classes=cached_javac([src],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W281Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:])
        return dict(l.split(" ",1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items(): self.assertEqual(got.get(k),w,f"{k}: want {w}, legs={got}")
    def test_guards_present(self):
        for f,marks in (("CombinatorSpecializer.java",("knownCombinator","combinatorSiteBroken","zipWith")),
                        ("ImportDirectLowering.java",("knownCombinator","combinatorSiteBroken"))):
            t=(COMP/f).read_text(encoding="utf-8")
            for m in marks: self.assertIn(m,t)
if __name__=="__main__": unittest.main()
