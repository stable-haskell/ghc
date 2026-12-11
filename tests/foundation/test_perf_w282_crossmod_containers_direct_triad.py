#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w282-s3a): cross-module ``$direct``, Phase-2 perf.

Regression: strict ``containers`` (``Data.Map.Strict`` /
``Data.IntMap.Strict`` / ``Data.Set``) and the wider known-arity
``base`` list/maybe combinators (``foldr``/``zip``/``concatMap``,
``fromMaybe``/``maybe``/``catMaybes`` ...) were direct-linked only
with filed compiled-callee evidence; an unfiled canonical caller
stayed on the legacy ``Closure.enter``/``Pap`` path even at exact
saturation. Fix: ``CombinatorSpecializer.knownCombinator`` supplies
canonical evidence for the strict containers (lazy ``Data.Map`` /
``Data.IntMap`` deliberately excluded) and the extra list/maybe
names, IntMap keys on the word lane, ``Map``/``Set`` ``Ord``-dict
arguments counted in arity; filed evidence still wins. Positive:
saturated lane-exact sites link. Negative: lazy lookalikes,
partial/oversaturated, lane drift, wrong family, nulls refuse.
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
public final class W282Probe {
  private W282Probe() {}
  static Ident gid(String u,String m,String n){return new Ident("k:"+m+"."+n,"binding",u,m,"v",n,null,-1);}
  static Ident lid(String k){return new Ident(k,"value",null,null,"var",k,null,0);}
  static MethodTypeDesc mt(String d){return MethodTypeDesc.ofDescriptor(d);}
  static String s(Ident c,int a,MethodTypeDesc t){
    try{var d=ImportDirectLowering.importSite(null,c,a,t);return d==null?"null":"site";}catch(Throwable e){return "THROW:"+e.getClass().getSimpleName();}}
  static String u(Ident c,int a,MethodTypeDesc t){
    try{var d=ImportDirectLowering.importSiteUnboxed(null,c,a,t);return d==null?"null":"site";}catch(Throwable e){return "THROW:"+e.getClass().getSimpleName();}}
  public static void main(String[] x){
    CombinatorSpecializer.laneOf(java.lang.constant.ConstantDescs.CD_Object);
    ImportDirectLowering.clearKnownForTests();
    String F="(Lghcjvm/rts/Fiber;"; String O="Ljava/lang/Object;";
    var b1=mt(F+O+")"+O); var b2=mt(F+O+O+")"+O); var b3=mt(F+O+O+O+")"+O);
    var b4=mt(F+O+O+O+O+")"+O); var wb=mt(F+"J"+O+O+")"+O); var wo=mt(F+"J"+O+")"+O);
    var uw=mt(F+"J"+O+")Lghcjvm/rts/UnboxedRet$Pair;");
    var smap=gid("containers","Data.Map.Strict","map");
    var sins=gid("containers","Data.Map.Strict","insert");
    var simap=gid("containers","Data.IntMap.Strict","insert");
    var sset=gid("containers","Data.Set","insert");
    // Positive: strict containers, no filed evidence, hand-built caller.
    System.out.println("p-smap-map "+s(smap,2,b2));
    System.out.println("p-smap-insert "+s(sins,4,b4));
    System.out.println("p-smap-lookup-ver "+s(gid("containers-0.6.8","Data.Map.Strict","lookup"),3,b3));
    System.out.println("p-imap-insert "+s(simap,3,wb));
    System.out.println("p-imap-lookup "+s(gid("containers","Data.IntMap.Strict","lookup"),2,wo));
    System.out.println("p-imap-lookup-unboxed "+u(gid("containers","Data.IntMap.Strict","lookup"),2,uw));
    System.out.println("p-imap-foldl "+s(gid("containers","Data.IntMap.Strict","foldl'"),3,b3));
    System.out.println("p-set-insert "+s(sset,3,b3));
    System.out.println("p-set-map "+s(gid("containers","Data.Set","map"),3,b3));
    System.out.println("p-set-filter "+s(gid("containers","Data.Set","filter"),2,b2));
    // Positive: wider known-arity base list/maybe combinators.
    System.out.println("p-list-foldr "+s(gid("base","GHC.List","foldr"),3,b3));
    System.out.println("p-list-zip "+s(gid("base","Data.List","zip"),2,b2));
    System.out.println("p-list-concatmap "+s(gid("base","GHC.List","concatMap"),2,b2));
    System.out.println("p-list-length "+s(gid("base","GHC.List","length"),1,b1));
    System.out.println("p-maybe-frommaybe "+s(gid("base","Data.Maybe","fromMaybe"),2,b2));
    System.out.println("p-maybe-maybe "+s(gid("ghc-internal","GHC.Internal.Maybe","maybe"),3,b3));
    System.out.println("p-maybe-cat "+s(gid("base","Data.Maybe","catMaybes"),1,b1));
    // Regression/negative: lazy modules, partial/over, lane drift refuse.
    System.out.println("r-lazymap "+s(gid("containers","Data.Map","map"),2,b2)+","+s(gid("containers","Data.IntMap","insert"),3,wb));
    System.out.println("r-smap-partial "+s(sins,3,b3));
    System.out.println("r-smap-over "+s(smap,3,b3));
    System.out.println("r-imap-lanedrift "+s(simap,3,b3));
    System.out.println("r-imap-partial "+s(gid("containers","Data.IntMap.Strict","lookup"),1,wo));
    System.out.println("r-set-partial "+s(sset,2,b2));
    System.out.println("r-list-partial "+s(gid("base","GHC.List","zip"),1,b1)+","+s(gid("base","GHC.List","foldr"),2,b2));
    System.out.println("r-maybe-partial "+s(gid("base","Data.Maybe","fromMaybe"),1,b1)+","+s(gid("base","Data.Maybe","maybe"),2,b2));
    System.out.println("r-lookalike "+s(gid("mylib","Data.Map.Strict","map"),2,b2)+","+s(gid("containers","Data.Map.Strict","ghost"),2,b2)+","+s(gid("base","Data.Map.Strict","map"),2,b2));
    var ic=CombinatorSpecializer.knownCombinator(simap);
    System.out.println("r-helpers "+ic.arity()+","+ic.strictness()+","+ic.reps().size()
      +","+CombinatorSpecializer.knownCombinator(sset).arity()
      +","+CombinatorSpecializer.knownCombinator(gid("containers","Data.Map","map"))
      +","+CombinatorSpecializer.knownCombinator(gid("base","Data.Maybe","ghost")));
    // Negative: filed evidence wins over canonical (disagreeing arity).
    ImportDirectLowering.registerKnownCallee(sins,9,null,null);
    System.out.println("r-filed-wins "+s(sins,4,b4));
    System.out.println("r-nulls "+s(null,2,b2)+","+CombinatorSpecializer.knownCombinator(null)+","+s(lid("x"),2,b2));
  }
}
"""
EXPECTED={"p-smap-map":"site","p-smap-insert":"site","p-smap-lookup-ver":"site","p-imap-insert":"site",
"p-imap-lookup":"site","p-imap-lookup-unboxed":"site","p-imap-foldl":"site","p-set-insert":"site",
"p-set-map":"site","p-set-filter":"site","p-list-foldr":"site","p-list-zip":"site","p-list-concatmap":"site",
"p-list-length":"site","p-maybe-frommaybe":"site","p-maybe-maybe":"site","p-maybe-cat":"site",
"r-lazymap":"null,null","r-smap-partial":"null","r-smap-over":"null","r-imap-lanedrift":"null",
"r-imap-partial":"null","r-set-partial":"null","r-list-partial":"null,null","r-maybe-partial":"null,null",
"r-lookalike":"null,null,null","r-helpers":"3,[S, S, L],3,3,null,null","r-filed-wins":"null","r-nulls":"null,null,null"}
class W282CrossmodContainersDirectTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir() or not (BUILD/"rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w282-",dir="/tmp") as td:
            src=Path(td)/"W282Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts")]; classes=cached_javac([src],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W282Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:])
        return dict(l.split(" ",1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items(): self.assertEqual(got.get(k),w,f"{k}: want {w}, legs={got}")
    def test_guards_present(self):
        for f,marks in (("CombinatorSpecializer.java",("knownCombinator","Data.Map.Strict","Data.IntMap.Strict","Data.Set","fromMaybe")),
                        ("ImportDirectLowering.java",("knownCombinator","combinatorSiteBroken"))):
            t=(COMP/f).read_text(encoding="utf-8")
            for m in marks: self.assertIn(m,t)
if __name__=="__main__": unittest.main()
