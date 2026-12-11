#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w281-s3b: nested TMC constructors + multi-stage Pap unrolling.

Regression: classifyLink/decide handled only a single wrap, so a nested
accumulation (the (:) pair unroll, a Map Bin over a cons cell, Bin-in-Bin)
was indistinguishable from a non-TMC closure, and chained stages still
materialized one intermediate heap Pap per stage. (+) let-nested (:)(:)
classifies emitter-supported-shaped, Bin/cons and Bin/Bin nested wraps
analyze as uniform nested accumulations with bound siblings; multi-stage
unrolling saturates inline with zero intermediaries (partial unrolls
collapse to one final Pap). (-) decide() still refuses nested wraps (no
nested seal in Codegen), word-sibling/two-hole/dup/unbound/disagreeing
nested shapes refuse, and early-saturating/partial/negative/unknown/
overflowing unroll counts allocate with no stages collapsed.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build" / "jvm"
COMP = ROOT / "jvm/compiler/src/ghcjvm/compiler"
PROBE = r"""
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
public final class W281NestedUnrollCheck {
  static Ident lid(String k){return new Ident(k,"value",null,null,"var",k,null,0);}
  static Binder bind(String k,Rep r){return new Binder(lid(k),List.of(r),false);}
  static VarArg va(String k){return new VarArg(lid(k));}
  static App var(String k){return new App(lid(k),List.of());}
  static App call(String f,String... ks){var a=new ArrayList<Arg>();for(String k:ks)a.add(va(k));return new App(lid(f),a);}
  static ConE conE(String c,String... ks){var a=new ArrayList<Arg>();for(String k:ks)a.add(va(k));return new ConE(lid(c),a,null);}
  static Expr nested(String ic,String[] iks,String oc,String[] oks){
    var ia=new ArrayList<Arg>();for(String k:iks)ia.add(va(k));
    var oa=new ArrayList<Arg>();for(String k:oks)oa.add(va(k));
    var cell=new Bind(bind("cell",Rep.LIFTED),new ConRhs(null,lid(ic),ia,null));
    return new LetE(false,false,List.of(cell),new ConE(lid(oc),oa,null));}
  static Alt alt(String c,String con,List<Binder> bs,Expr rhs){return new Alt(c,con==null?null:lid(con),null,bs,rhs);}
  static Closure clo(List<Binder> fs,Expr b){return new Closure(null,null,List.of(),fs,b,null,false);}
  static Constructor kc(String c,Rep... rs){return new Constructor(lid(c),lid("T"),0,rs.length,List.of(rs),null);}
  static void ok(String n,boolean b){System.out.println((b?"ok ":"FAIL ")+n); if(!b) throw new AssertionError(n);}
  static CaseE outer(String scrut,List<Alt> alts){return new CaseE(var(scrut),bind("ob",Rep.LIFTED),new AltType("alg",0,null,null),alts);}
  static CaseE link(String f,String arg,Expr wrapped){return new CaseE(call(f,arg),bind("res",Rep.LIFTED),new AltType("alg",0,null,null),List.of(alt("default",null,List.of(),wrapped)));}
  static List<Binder> bs(String... ks){var o=new ArrayList<Binder>();for(String k:ks)o.add(bind(k,Rep.LIFTED));return o;}
  static final Rep R=Rep.LIFTED;
  public static void main(String[] a){
    var cmap=Map.of(":",kc(":",R,R),"Nil",kc("Nil"),"Leaf",kc("Leaf"),"Bin",kc("Bin",R,R,R,R),"BinW",kc("BinW",Rep.WORD,R,R));
    var pairExpr=nested(":",new String[]{"h","res"},":",new String[]{"h2","cell"});
    var wPair=TmcLowering.classifyNestedWrap(pairExpr,"res",cmap);
    ok("p-cons-pair-classify", wPair.isPresent()&&wPair.get().holePath().equals(List.of(1,1))&&TmcLowering.isNestedBinaryWrap(wPair.get())&&TmcLowering.isNestedEmitterSupportedWrap(wPair.get())&&wPair.get().siblingKeys().equals(List.of("h2","h")));
    var pairClo=clo(List.of(bind("xs",R)),outer("xs",List.of(
      alt("data","Nil",List.of(),var("nilv")),
      alt("data",":",bs("h","h2","tl"),link("f","tl",pairExpr)))));
    var accPair=TmcLowering.analyzeNestedAccumulation(lid("f"),pairClo,cmap);
    ok("p-cons-pair-acc", accPair.isPresent()&&accPair.get().links()==1&&!accPair.get().emitterSealable()&&accPair.get().headVarKey().equals("h2")&&accPair.get().wrap().siblingKeys().equals(List.of("h2","h")));
    ok("r-cons-pair-decide-refused", !TmcLowering.decide(lid("f"),pairClo,cmap).claimed());
    var mapExpr=nested(":",new String[]{"kv","res"},"Bin",new String[]{"sz","k","cell","r"});
    var wMap=TmcLowering.classifyNestedWrap(mapExpr,"res",cmap);
    ok("p-map-bin-cons-classify", wMap.isPresent()&&wMap.get().holePath().equals(List.of(2,1))&&TmcLowering.isNestedBinaryWrap(wMap.get())&&!TmcLowering.isNestedEmitterSupportedWrap(wMap.get())&&wMap.get().siblingKeys().equals(List.of("sz","k","kv","r")));
    var mapClo=clo(List.of(bind("t",R)),outer("t",List.of(
      alt("data","Leaf",List.of(),var("leafv")),
      alt("data","Bin",bs("sz","k","kv","l","r"),link("m","l",mapExpr)))));
    var accMap=TmcLowering.analyzeNestedAccumulation(lid("m"),mapClo,cmap);
    ok("p-map-bin-acc", accMap.isPresent()&&accMap.get().wrap().outerKey().equals("Bin")&&accMap.get().wrap().innerKey().equals(":"));
    var binExpr=nested("Bin",new String[]{"sz2","k2","res","r2"},"Bin",new String[]{"sz","k","cell","r"});
    var accBin=TmcLowering.analyzeNestedAccumulation(lid("m"),clo(List.of(bind("t",R)),outer("t",List.of(
      alt("data","Leaf",List.of(),var("leafv")),
      alt("data","Bin",bs("sz","k","sz2","k2","l","r","r2"),link("m","l",binExpr))))),cmap);
    ok("p-bin-in-bin-acc", accBin.isPresent()&&accBin.get().wrap().holePath().equals(List.of(2,2))&&accBin.get().wrap().siblingKeys().equals(List.of("sz","k","sz2","k2","r2","r")));
    var wWord=TmcLowering.classifyNestedWrap(nested("BinW",new String[]{"wsz","res","r2"},"Bin",new String[]{"sz","k","cell","r"}),"res",cmap);
    ok("p-nested-word-classifies", wWord.isPresent()&&wWord.get().wordSiblings()==1&&!TmcLowering.isNestedBinaryWrap(wWord.get())&&!TmcLowering.isNestedEmitterSupportedWrap(wWord.get()));
    ok("r-nested-twohole", TmcLowering.classifyNestedWrap(nested(":",new String[]{"res","res"},":",new String[]{"h2","cell"}),"res",cmap).isEmpty());
    ok("r-nested-outer-hole", TmcLowering.classifyNestedWrap(nested(":",new String[]{"h","res"},":",new String[]{"res","cell"}),"res",cmap).isEmpty());
    ok("r-nested-dupsib", TmcLowering.classifyNestedWrap(nested(":",new String[]{"h","res"},":",new String[]{"h","cell"}),"res",cmap).isEmpty());
    ok("r-nested-nohole", TmcLowering.classifyNestedWrap(nested(":",new String[]{"h","tl"},":",new String[]{"h2","cell"}),"res",cmap).isEmpty());
    ok("r-nested-plain", TmcLowering.classifyNestedWrap(conE(":","h","res"),"res",cmap).isEmpty());
    ok("r-nested-nulls", TmcLowering.classifyNestedWrap(null,"res",cmap).isEmpty()&&TmcLowering.classifyNestedWrap(pairExpr,null,cmap).isEmpty()&&TmcLowering.classifyNestedWrap(pairExpr,"res",null).isEmpty()&&TmcLowering.analyzeNestedAccumulation(null,pairClo,cmap).isEmpty()&&TmcLowering.analyzeNestedAccumulation(lid("f"),null,cmap).isEmpty());
    var ghostClo=clo(List.of(bind("xs",R)),outer("xs",List.of(
      alt("data","Nil",List.of(),var("nilv")),
      alt("data",":",bs("h2","tl"),link("f","tl",pairExpr)))));
    ok("r-nested-unbound-sib", TmcLowering.analyzeNestedAccumulation(lid("f"),ghostClo,cmap).isEmpty());
    var guard=new CaseE(var("h2"),bind("gb",R),new AltType("alg",0,null,null),List.of(
      alt("data",":",List.of(bind("g1",R)),link("f","tl",nested(":",new String[]{"g1","res"},":",new String[]{"h2","cell"}))),
      alt("default",null,List.of(),link("f","tl",pairExpr))));
    ok("r-nested-disagree", TmcLowering.analyzeNestedAccumulation(lid("f"),clo(List.of(bind("xs",R)),outer("xs",List.of(
      alt("data","Nil",List.of(),var("nilv")),alt("data",":",bs("h","h2","tl"),guard)))),cmap).isEmpty());
    var sat=PapSpecializer.decideUnrolledPap(0,3,1,2);
    ok("p-unrolled-sat", sat.inlineSaturated()&&!sat.allocatesHeapPap()&&sat.flattenedArity()==3&&sat.stagesCollapsed()==1&&sat.reason().equals("unrolled-pap-saturated")&&PapSpecializer.canInlineSaturatedUnrolledPap(0,3,1,2));
    ok("p-unrolled-prefix", PapSpecializer.decideUnrolledPap(1,3,1,1).stagesCollapsed()==2&&PapSpecializer.decideUnrolledPap(1,3,1,1).inlineSaturated());
    ok("p-unrolled-zero-stages", PapSpecializer.canInlineSaturatedUnrolledPap(0,2,2,0)&&PapSpecializer.decideUnrolledPap(0,3,1,0,2).stagesCollapsed()==1&&PapSpecializer.decideUnrolledPap(0,3,1,0,2).inlineSaturated());
    ok("p-compose-nested-unrolled", accPair.isPresent()&&accMap.isPresent()&&PapSpecializer.canInlineSaturatedUnrolledPap(0,3,1,2));
    var part=PapSpecializer.decideUnrolledPap(0,3,1,1);
    ok("r-unrolled-partial", part.allocatesHeapPap()&&part.remainingArity()==1&&part.flattenedArity()==2&&part.stagesCollapsed()==1&&part.reason().equals("unrolled-pap-partial"));
    ok("r-unrolled-early-sat", PapSpecializer.decideUnrolledPap(0,2,2,1).reason().equals("unrolled-pap-oversaturated")&&PapSpecializer.decideUnrolledPap(0,2,2,1).stagesCollapsed()==0);
    ok("r-unrolled-over", PapSpecializer.decideUnrolledPap(0,2,3).allocatesHeapPap()&&PapSpecializer.decideUnrolledPap(1,2,2).remainingArity()==-1);
    ok("r-unrolled-unknown", PapSpecializer.decideUnrolledPap(0,-1,1).allocatesHeapPap()&&PapSpecializer.decideUnrolledPap(-1,2,1).flattenedArity()==-1&&PapSpecializer.decideUnrolledPap(0,2,-1).stagesCollapsed()==0&&PapSpecializer.decideUnrolledPap(0,2,(int[])null).allocatesHeapPap());
    ok("r-unrolled-overflow", PapSpecializer.decideUnrolledPap(Integer.MAX_VALUE,2,1).reason().equals("unrolled-pap-overflow")&&PapSpecializer.decideUnrolledPap(0,2,Integer.MAX_VALUE,1).allocatesHeapPap());
    ok("p-legacy-kept", PapSpecializer.canInlineSaturatedChainedOpaquePap(0,3,1,2)&&PapSpecializer.canInlineSaturated(2,2,true));
    System.out.println("w281-s3b all cases passed");
  }
}
"""
class W281S3bTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (BUILD / "compiler/ghcjvm/compiler/TmcLowering.class").is_file():
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w281s3b-", dir="/tmp"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W281NestedUnrollCheck.java"; src.write_text(PROBE, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[BUILD / "compiler", BUILD / "rts"])
    def test_regression_shape(self):
        t = (COMP / "TmcLowering.java").read_text(encoding="utf-8")
        p = (COMP / "PapSpecializer.java").read_text(encoding="utf-8")
        for m in ("classifyNestedWrap", "NestedWrap", "analyzeNestedAccumulation", "isNestedEmitterSupportedWrap"):
            self.assertIn(m, t)
        for m in ("decideUnrolledPap", "canInlineSaturatedUnrolledPap", "unrolled-pap-saturated", "stagesCollapsed"):
            self.assertIn(m, p)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self):
        env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
        cp = os.pathsep.join([str(self.cp), str(BUILD / "compiler"), str(BUILD / "rts")])
        p = subprocess.run([shutil.which("java"), "-cp", cp, "ghcjvm.compiler.W281NestedUnrollCheck"], capture_output=True, text=True, timeout=120, env=env)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok p-cons-pair-classify", "ok p-map-bin-acc", "ok p-unrolled-sat", "ok r-unrolled-overflow", "ok r-cons-pair-decide-refused", "w281-s3b all cases passed"):
            self.assertIn(m, p.stdout)
if __name__ == "__main__":
    unittest.main()
