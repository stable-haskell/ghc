#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w279-s3a): cross-library-boundary ``$direct`` widening.

Regression: the w278 known-callee key was the exact
``(unit, module, name)`` triple, so a callee filed from a
boot-archive / ``--ref-doc`` document under ``ghc-internal`` /
``GHC.Internal.List`` (or a versioned ``bytestring-0.12`` /
``containers-0.6`` unit) never matched a caller naming the same
export as ``base`` / ``GHC.List`` (or the bare unit): the site fell
back to the legacy ``Apply``/``Closure.enter`` hop even at exact
saturation. Fix: canonical library-family keys in
``ImportDirectLowering`` plus a library lane-count gate in
``CombinatorSpecializer``. Positive: alias-exact saturated
strict/worker exports link from hand-built callers. Negative:
alias conflicts, strictness drift, over-normalization tempts, and
nulls refuse fail closed; unknown-callee leniency is unchanged.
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
public final class W279Probe {
  private W279Probe() {}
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
    var m1=mt("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Ljava/lang/Object;");
    var w1=mt("(Lghcjvm/rts/Fiber;J)Ljava/lang/Object;");
    var w2=mt("(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Ljava/lang/Object;");
    var m2=mt("(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;");
    var uw1=mt("(Lghcjvm/rts/Fiber;J)Lghcjvm/rts/UnboxedRet$Pair;");
    // Positive: ghc-internal/GHC.Internal.* filed, base/GHC.* caller (and versioned/bare spellings).
    var lenI=gid("ghc-internal","GHC.Internal.List","length");
    ImportDirectLowering.registerKnownCallee(lenI,1,List.of(Rep.LIFTED),List.of("S"));
    System.out.println("p-base-alias "+s(gid("base","GHC.List","length"),1,m1));
    System.out.println("p-basever-alias "+s(gid("base-4.21.0.0","GHC.List","length"),1,m1));
    System.out.println("p-internalver-alias "+s(gid("ghc-internal-9.14","GHC.Internal.List","length"),1,m1));
    System.out.println("p-alias-shape "+shape(gid("base","GHC.List","length"),1,m1));
    System.out.println("r-alias-partial "+s(gid("base","GHC.List","length"),0,m1));
    // Positive: versioned bytestring/containers units, bare-unit callers; $w worker export.
    ImportDirectLowering.registerKnownCallee(gid("bytestring-0.12.1.0","Data.ByteString.Internal","useAsCString"),2,List.of(Rep.LIFTED,Rep.LIFTED),List.of("S","L"));
    System.out.println("p-bytestring-bare "+s(gid("bytestring","Data.ByteString.Internal","useAsCString"),2,m2));
    ImportDirectLowering.registerKnownCallee(gid("containers-0.6.8","Data.Map.Internal","$winsert"),2,List.of(Rep.WORD64,Rep.LIFTED),List.of("S","S"));
    System.out.println("p-containers-worker "+s(gid("containers","Data.Map.Internal","$winsert"),2,w2));
    System.out.println("p-containers-unboxed "+u(gid("containers-0.6.8","Data.Map.Internal","$winsert"),2,mt("(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Lghcjvm/rts/UnboxedRet$Pair;")));
    // Positive: auto-filing a registered ghc-internal doc serves a base caller.
    var comb=gid("ghc-internal","GHC.Internal.Word","complement");
    var arg=new Binder(lid("a"),List.of(Rep.WORD64),false);
    var bind=new Bind(new Binder(comb,List.of(Rep.LIFTED),false),
      new Closure("updatable","none",List.of(),List.of(arg),new App(lid("tgt"),List.of()),null,false));
    var cdoc=new Doc("ghc-internal","GHC.Internal.Word",List.of(),List.of(new BindGroup(false,List.of(bind))),Map.of(),Map.of(),Map.of(),null);
    ImportDirectLowering.registerDoc(cdoc,"2.3-draft",Map.of());
    System.out.println("p-autofile-base "+s(gid("base","GHC.Word","complement"),1,w1));
    // Negative: alias filings that disagree poison the canonical key fail closed.
    var takeB=gid("base","GHC.List","take");
    ImportDirectLowering.registerKnownCallee(takeB,1,List.of(Rep.LIFTED),List.of("S"));
    System.out.println("r-conflict-mark "+ImportDirectLowering.knownCallee(gid("ghc-internal","GHC.Internal.List","take")).arity());
    ImportDirectLowering.registerKnownCallee(gid("ghc-internal","GHC.Internal.List","take"),2,List.of(Rep.LIFTED,Rep.LIFTED),List.of("S"));
    System.out.println("r-conflict "+s(takeB,1,m1)+","+ImportDirectLowering.knownCallee(takeB).arity());
    // Negative: strictness drift across the alias; no GHC.Internal strip outside base family.
    ImportDirectLowering.registerKnownCallee(gid("ghc-internal","GHC.Internal.List","drop"),1,List.of(Rep.LIFTED),List.of("X"));
    System.out.println("r-alias-strictness "+s(gid("base","GHC.List","drop"),1,m1));
    ImportDirectLowering.registerKnownCallee(gid("bytestring-0.12","Data.ByteString.Internal","packB"),1,List.of(Rep.LIFTED),null);
    System.out.println("r-bytestring-module "+s(gid("bytestring","Data.ByteString","packB"),1,m1));
    // Negative/positive pair: library callee with arity-only evidence must match lane count;
    // a non-library callee keeps established leniency at the same shape.
    ImportDirectLowering.registerKnownCallee(gid("base","GHC.List","replicate"),1,null,null);
    System.out.println("r-library-lanecount "+s(gid("ghc-internal","GHC.Internal.List","replicate"),1,w2));
    ImportDirectLowering.registerKnownCallee(gid("main-1.0","Lib","foo"),1,null,null);
    System.out.println("p-nonlibrary-leniency "+s(gid("main-1.0","Lib","foo"),1,w2));
    System.out.println("r-nonlibrary-version "+s(gid("main","Lib","foo"),1,m1));
    System.out.println("r-canon "+CombinatorSpecializer.canonicalLibraryUnit("ghc-internal-9.14")+","+CombinatorSpecializer.canonicalLibraryUnit("baseball-1")+","+CombinatorSpecializer.canonicalModule("base","GHC.Internal.Num")+","+CombinatorSpecializer.canonicalModule("bytestring","Data.ByteString.Internal"));
    System.out.println("r-nulls "+s(null,1,m1)+","+u(null,1,uw1)+","+CombinatorSpecializer.canonicalLibraryUnit(null));
  }
}
"""
EXPECTED={"p-base-alias":"site","p-basever-alias":"site","p-internalver-alias":"site",
"p-alias-shape":"runDirect:(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Ljava/lang/Object;",
"r-alias-partial":"null","p-bytestring-bare":"site","p-containers-worker":"site",
"p-containers-unboxed":"site","p-autofile-base":"site","r-conflict-mark":"1",
"r-conflict":"null,-1","r-alias-strictness":"null","r-bytestring-module":"null",
"r-library-lanecount":"null","p-nonlibrary-leniency":"site","r-nonlibrary-version":"null",
"r-canon":"base,baseball-1,GHC.Num,Data.ByteString.Internal","r-nulls":"null,null,null"}
class W279CrossModuleBootDirectTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir() or not (BUILD/"rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w279-",dir="/tmp") as td:
            src=Path(td)/"W279Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts")]; classes=cached_javac([src],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W279Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:])
        return dict(l.split(" ",1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items(): self.assertEqual(got.get(k),w,f"{k}: want {w}, legs={got}")
    def test_guards_present(self):
        for f,marks in (("CombinatorSpecializer.java",("canonicalLibraryUnit","canonicalModule","knownSiteBroken")),
                        ("ImportDirectLowering.java",("canonicalLibraryUnit","knownGate","fileKnownCallees"))):
            t=(COMP/f).read_text(encoding="utf-8")
            for m in marks: self.assertIn(m,t)
if __name__=="__main__": unittest.main()
