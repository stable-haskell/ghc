#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w276-s2c): PAP arity vs direct closure imports.

Regression: ``importSite``/``importSiteUnboxed`` minted ImportBootstrap
``$direct`` sites for ``containers-0.8``/``bytestring`` closure imports
whose supplied arity disagreed with the site lane count (partial or
oversaturated application) -- a broken direct descriptor naming a
worker shape the callee module never emitted. Fix: ``PapSpecializer``
refuses those sites to the legacy PAP path; saturated closure imports
and all non-closure imports still link. Negative: null callee/type,
negative arity, and selector descriptor-arity mismatches refuse clean.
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
public final class W276Probe {
  private W276Probe() {}
  static Ident gid(String u,String m,String n){return new Ident("k:"+m+"."+n,"binding",u,m,"v",n,null,-1);}
  static Ident lid(String k){return new Ident(k,"value",null,null,"var",k,null,0);}
  static String s(Ident c,int a,MethodTypeDesc t){try{return ImportDirectLowering.importSite(null,c,a,t)==null?"null":"site";}catch(Throwable e){return "THROW:"+e.getClass().getSimpleName();}}
  static String u(Ident c,int a,MethodTypeDesc t){try{return ImportDirectLowering.importSiteUnboxed(null,c,a,t)==null?"null":"site";}catch(Throwable e){return "THROW:"+e.getClass().getSimpleName();}}
  static String sel(List<Rep> bs,String proj,List<Rep> ds){
    try{
      var binders=bs.stream().map(r->new Binder(lid(""+r.hashCode()),List.of(r),false)).toList();
      // rebuild with stable keys a,b,...
      binders=new java.util.ArrayList<>(); String[] ks={"a","b","c"};
      for(int i=0;i<bs.size();i++) binders.add(new Binder(lid(ks[i]),List.of(bs.get(i)),false));
      Alt alt=new Alt("data",lid("Pair"),null,binders,new App(lid(proj),List.of()));
      Expr body=new CaseE(new App(lid("tgt"),List.of()),null,null,List.of(alt));
      Bind b=new Bind(new Binder(lid("s"),List.of(Rep.LIFTED),false),
        new Closure("updatable","none",List.of(lid("tgt")),List.of(),body,null,false));
      Map<String,Constructor> ct=ds==null?Map.of():Map.of(lid("Pair").key(),new Constructor(lid("Pair"),lid("T"),0,ds.size(),ds,null));
      var o=SelectorThunkLowering.match(b,ct); return o.isPresent()?"present:"+o.get().fieldRefIndex():"empty";
    }catch(Throwable e){return "THROW:"+e.getClass().getSimpleName();}
  }
  public static void main(String[] x){
    System.setProperty("ghcjvm.codegen.importBootstrapForce","true");
    var m1=MethodTypeDesc.ofDescriptor("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Ljava/lang/Object;");
    var m2=MethodTypeDesc.ofDescriptor("(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;");
    var u2=MethodTypeDesc.ofDescriptor("(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Lghcjvm/rts/UnboxedRet$Pair;");
    var u1=MethodTypeDesc.ofDescriptor("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/UnboxedRet$Pair;");
    var cont=gid("containers-0.8","Data.Map.Internal","fromList");
    var bs=gid("bytestring-0.12.5.0","Data.ByteString","pack");
    var other=gid("main","Lib","foo");
    System.out.println("r-cont-partial "+s(cont,1,m2));
    System.out.println("r-bs-over "+s(bs,3,m1));
    System.out.println("r-cont-unboxed "+u(cont,1,u2));
    System.out.println("r-bs-unboxed-over "+u(bs,2,u1));
    System.out.println("p-cont-sat "+s(cont,2,m2));
    System.out.println("p-bs-sat "+s(bs,1,m1));
    System.out.println("p-cont-unboxed "+u(cont,2,u2));
    System.out.println("p-other-mismatch "+s(other,1,m2));
    System.out.println("r-null "+s(null,1,m1));
    System.out.println("r-neg "+s(cont,-1,m1));
    System.out.println("r-nulltype "+s(cont,1,null));
    System.out.println("p-classify "+PapSpecializer.classify(1,2)+","+PapSpecializer.classify(2,2)+","+PapSpecializer.classify(3,2)+","+PapSpecializer.classify(1,-1));
    System.out.println("p-selector "+sel(List.of(Rep.LIFTED,Rep.LIFTED),"b",List.of(Rep.LIFTED,Rep.LIFTED)));
    System.out.println("r-selector-arity "+sel(List.of(Rep.LIFTED,Rep.LIFTED),"b",List.of(Rep.LIFTED)));
  }
}
"""
EXPECTED={"r-cont-partial":"null","r-bs-over":"null","r-cont-unboxed":"null","r-bs-unboxed-over":"null",
"p-cont-sat":"site","p-bs-sat":"site","p-cont-unboxed":"site","p-other-mismatch":"site",
"r-null":"null","r-neg":"null","r-nulltype":"null",
"p-classify":"PARTIAL,SATURATED,OVERSATURATED,UNKNOWN","p-selector":"present:1","r-selector-arity":"empty"}
class W276PapDirectTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir() or not (BUILD/"rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w276-",dir="/tmp") as td:
            src=Path(td)/"W276Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts")]; classes=cached_javac([src],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W276Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:])
        return dict(l.split(" ",1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items(): self.assertEqual(got.get(k),w,f"{k}: want {w}, legs={got}")
    def test_guards_present(self):
        for f,marks in (("PapSpecializer.java",("directDescriptorBroken","isClosureImportUnit")),
                        ("ImportDirectLowering.java",("PapSpecializer.directDescriptorBroken",)),
                        ("SelectorThunkLowering.java",("PapSpecializer.saturated",))):
            t=(COMP/f).read_text(encoding="utf-8")
            for m in marks: self.assertIn(m,t)
if __name__=="__main__": unittest.main()
