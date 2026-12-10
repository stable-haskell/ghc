#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w277-s2c): boxed/unboxed lane mismatches on HOF clones.

Regression: ``binary``/``containers`` HOF worker clones exist only at
their saturated lane shape, yet ``importSite``/``importSiteUnboxed``
minted sites for partial applications, for word lanes where the
worker's lane is boxed (and vice versa), and for an ``UnboxedRet``
carrier return through the boxed bootstrap. Fix:
``CombinatorSpecializer`` classifies expected lanes from binder
reps and refuses kind/count mismatches; ``PapSpecializer`` scopes
the refusal to closure-import units (now incl. ``binary``);
``ImportDirectLowering`` refuses carrier returns on boxed sites.
Positive: saturated boxed/word sites and non-scoped leniency link.
Negative: float lanes, nulls, and unsupported lane kinds refuse.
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
import java.util.List;
public final class W277Probe {
  private W277Probe() {}
  static Ident gid(String u,String m,String n){return new Ident("k:"+m+"."+n,"binding",u,m,"v",n,null,-1);}
  static MethodTypeDesc mt(String d){return MethodTypeDesc.ofDescriptor(d);}
  static String s(Ident c,int a,MethodTypeDesc t){try{return ImportDirectLowering.importSite(null,c,a,t)==null?"null":"site";}catch(Throwable e){return "THROW:"+e.getClass().getSimpleName();}}
  static String u(Ident c,int a,MethodTypeDesc t){try{return ImportDirectLowering.importSiteUnboxed(null,c,a,t)==null?"null":"site";}catch(Throwable e){return "THROW:"+e.getClass().getSimpleName();}}
  static String lb(List<Rep> r,String d){try{return ""+CombinatorSpecializer.lanesBroken(r,mt(d));}catch(Throwable e){return "THROW:"+e.getClass().getSimpleName();}}
  public static void main(String[] x){
    System.setProperty("ghcjvm.codegen.importBootstrapForce","true");
    // Init ConstantDescs directly first: a primitive descriptor as the
    // first constant-API touch re-enters its clinit and NPEs (JDK
    // PrimitiveClassDescImpl hazard, cf. ImportDirectLowering BsmHolder).
    CombinatorSpecializer.laneOf(java.lang.constant.ConstantDescs.CD_Object);
    var m2=mt("(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;");
    var w2=mt("(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Ljava/lang/Object;");
    var uw=mt("(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Lghcjvm/rts/UnboxedRet$Pair;");
    var carr=mt("(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Lghcjvm/rts/UnboxedRet$Pair;");
    var bin=gid("binary-0.8.3.0","Data.Binary","get");
    var cont=gid("containers-0.8","Data.Map.Internal","fromList");
    var other=gid("main","Lib","foo");
    System.out.println("r-binary-partial "+s(bin,1,m2));
    System.out.println("r-binary-partial-unboxed "+u(bin,1,uw));
    System.out.println("r-cont-boxed-carrier "+s(cont,2,carr));
    System.out.println("r-lane-word-vs-boxed "+lb(List.of(Rep.WORD,Rep.LIFTED),"(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;"));
    System.out.println("r-lane-boxed-vs-word "+lb(List.of(Rep.LIFTED,Rep.LIFTED),"(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Ljava/lang/Object;"));
    System.out.println("r-lane-partial-clone "+lb(List.of(Rep.WORD64),"(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Ljava/lang/Object;"));
    System.out.println("r-lane-float "+lb(List.of(Rep.DOUBLE),"(Lghcjvm/rts/Fiber;J)Ljava/lang/Object;"));
    System.out.println("r-laneof "+CombinatorSpecializer.laneOf(java.lang.constant.ConstantDescs.CD_Object)+","+CombinatorSpecializer.laneOf(java.lang.constant.ConstantDescs.CD_long)+","+CombinatorSpecializer.laneOf(java.lang.constant.ConstantDescs.CD_int)+","+CombinatorSpecializer.laneOf(null));
    System.out.println("r-nulls "+lb(null,"(Lghcjvm/rts/Fiber;J)Ljava/lang/Object;")+","+CombinatorSpecializer.lanesBroken(List.of(Rep.WORD),null));
    System.out.println("r-pap-reps "+PapSpecializer.directDescriptorBroken(bin,2,w2,List.of(Rep.LIFTED,Rep.LIFTED)));
    System.out.println("p-binary-sat "+s(bin,2,m2));
    System.out.println("p-binary-sat-word-unboxed "+u(bin,2,uw));
    System.out.println("p-lanes-match "+lb(List.of(Rep.WORD64,Rep.LIFTED),"(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Ljava/lang/Object;"));
    System.out.println("p-lanes-void-skip "+lb(List.of(Rep.VOID,Rep.WORD8),"(Lghcjvm/rts/Fiber;J)Ljava/lang/Object;"));
    System.out.println("p-pap-reps "+PapSpecializer.directDescriptorBroken(bin,2,w2,List.of(Rep.WORD,Rep.LIFTED)));
    System.out.println("p-other-partial "+s(other,1,m2));
  }
}
"""
EXPECTED={"r-binary-partial":"null","r-binary-partial-unboxed":"null","r-cont-boxed-carrier":"null",
"r-lane-word-vs-boxed":"true","r-lane-boxed-vs-word":"true","r-lane-partial-clone":"true",
"r-lane-float":"true","r-laneof":"BOXED,WORD,UNSUPPORTED,UNSUPPORTED","r-nulls":"true,true",
"r-pap-reps":"true","p-binary-sat":"site","p-binary-sat-word-unboxed":"site",
"p-lanes-match":"false","p-lanes-void-skip":"false","p-pap-reps":"false","p-other-partial":"site"}
class W277HofWordLaneTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir() or not (BUILD/"rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w277-",dir="/tmp") as td:
            src=Path(td)/"W277Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts")]; classes=cached_javac([src],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W277Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:])
        return dict(l.split(" ",1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items(): self.assertEqual(got.get(k),w,f"{k}: want {w}, legs={got}")
    def test_guards_present(self):
        for f,marks in (("CombinatorSpecializer.java",("lanesBroken","laneOf")),
                        ("PapSpecializer.java",("directDescriptorBroken","returnLaneBroken","binary")),
                        ("ImportDirectLowering.java",("PapSpecializer.returnLaneBroken","CombinatorSpecializer"))):
            t=(COMP/f).read_text(encoding="utf-8")
            for m in marks: self.assertIn(m,t)
if __name__=="__main__": unittest.main()
