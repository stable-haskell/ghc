#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w280-s3b: balanced-tree/list accumulation + chained opaque-PAP.

Regression: w279 classifyWrap recognized Node/Bin wraps but decide()
refused every tree shape at the claim boundary, so a balanced-tree
accumulation (binary-trees Node, rb-tree-map Bin) was indistinguishable
in the analysis result from a non-TMC closure, and one-stage
decideOpaquePap could not saturate a fusion argument applied through
intermediate partial applications without a heap Pap. (+) Node hole@1/@2
and ref-only Bin hole@2 analyze as balanced-tree accumulations with
uniform wrap/bound siblings; chained opaque Pap saturates Pap-free,
composing with the tree accumulation verdict. (-) decide() still refuses
tree wraps (no multi-ref seal in Codegen), word-sibling Bin and
disagreeing multi-leaf wraps refuse accumulation, and intermediate-
saturating/partial/negative/unknown/overflowing chained counts allocate.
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
import java.util.List;
import java.util.Map;
public final class W280TmcTreeMapFusionCheck {
  static Ident lid(String k){return new Ident(k,"value",null,null,"var",k,null,0);}
  static Binder bind(String k,Rep r){return new Binder(lid(k),List.of(r),false);}
  static VarArg va(String k){return new VarArg(lid(k));}
  static App var(String k){return new App(lid(k),List.of());}
  static App call(String f,String... ks){var a=new java.util.ArrayList<Arg>();for(String k:ks)a.add(va(k));return new App(lid(f),a);}
  static ConE conE(String c,String... ks){var a=new java.util.ArrayList<Arg>();for(String k:ks)a.add(va(k));return new ConE(lid(c),a,null);}
  static Alt alt(String c,String con,List<Binder> bs,Expr rhs){return new Alt(c,con==null?null:lid(con),null,bs,rhs);}
  static Closure clo(List<Binder> fs,Expr b){return new Closure(null,null,List.of(),fs,b,null,false);}
  static Constructor kc(String c,Rep... rs){return new Constructor(lid(c),lid("T"),0,rs.length,List.of(rs),null);}
  static void ok(String n,boolean b){System.out.println((b?"ok ":"FAIL ")+n); if(!b) throw new AssertionError(n);}
  static CaseE outer(String scrut,List<Alt> alts){return new CaseE(var(scrut),bind("ob",Rep.LIFTED),new AltType("alg",0,null,null),alts);}
  static CaseE link(String f,String arg,String res,Expr wrapped){return new CaseE(call(f,arg),bind(res,Rep.LIFTED),new AltType("alg",0,null,null),List.of(alt("default",null,List.of(),wrapped)));}
  static final Rep R=Rep.LIFTED;
  public static void main(String[] a){
    var consKc=kc(":",R,R); var nodeKc=kc("Node",R,R,R); var bin4Kc=kc("Bin",R,R,R,R);
    var binWKc=kc("BinW",Rep.WORD,R,R,R);
    var cmap=Map.of(":",consKc,"Nil",kc("Nil"),"Node",nodeKc,"Leaf",kc("Leaf"),"Bin",bin4Kc,"BinW",binWKc);
    var listClo=clo(List.of(bind("xs",R)),outer("xs",List.of(
      alt("data","Nil",List.of(),var("nilv")),
      alt("data",":",List.of(bind("h",R),bind("tl",R)),link("f","tl","res",conE(":","h","res"))))));
    var dList=TmcLowering.decide(lid("f"),listClo,cmap);
    ok("p-cons-decide-kept", dList.claimed()&&dList.plan().headVarKey().equals("h"));
    var accList=TmcLowering.analyzeAccumulation(lid("f"),listClo,cmap);
    ok("p-cons-acc-sealable", accList.isPresent()&&accList.get().emitterSealable()&&accList.get().wrap().shape()==TmcLowering.ConsShape.LIST_2REF&&!TmcLowering.isBalancedTreeWrap(accList.get().wrap()));
    var node1=clo(List.of(bind("t",R)),outer("t",List.of(
      alt("data","Leaf",List.of(),var("leafv")),
      alt("data","Node",List.of(bind("v",R),bind("l",R),bind("r",R)),link("g","l","res",conE("Node","v","res","r"))))));
    var accNode=TmcLowering.analyzeAccumulation(lid("g"),node1,cmap);
    ok("p-node-acc-hole1", accNode.isPresent()&&accNode.get().wrap().holeIndex()==1&&TmcLowering.isBalancedTreeWrap(accNode.get().wrap())&&!accNode.get().emitterSealable()&&accNode.get().wrap().siblingKeys().equals(List.of("v","r"))&&accNode.get().plan().consKey().equals("Node"));
    ok("r-node-decide-refused", !TmcLowering.decide(lid("g"),node1,cmap).claimed());
    var node2=clo(List.of(bind("t",R)),outer("t",List.of(
      alt("data","Leaf",List.of(),var("leafv")),
      alt("data","Node",List.of(bind("v",R),bind("l",R),bind("r",R)),link("g","r","res",conE("Node","v","l","res"))))));
    var accNode2=TmcLowering.analyzeAccumulation(lid("g"),node2,cmap);
    ok("p-node-acc-hole2", accNode2.isPresent()&&accNode2.get().wrap().holeIndex()==2&&TmcLowering.isBalancedTreeWrap(accNode2.get().wrap()));
    var bin=clo(List.of(bind("t",R)),outer("t",List.of(
      alt("data","Leaf",List.of(),var("leafv")),
      alt("data","Bin",List.of(bind("sz",R),bind("k",R),bind("l",R),bind("r",R)),link("m","l","res",conE("Bin","sz","k","res","r"))))));
    var accBin=TmcLowering.analyzeAccumulation(lid("m"),bin,cmap);
    ok("p-bin-acc", accBin.isPresent()&&accBin.get().wrap().holeIndex()==2&&accBin.get().wrap().fieldCount()==4&&TmcLowering.isBalancedTreeWrap(accBin.get().wrap())&&accBin.get().wrap().siblingKeys().equals(List.of("sz","k","r")));
    var binW=clo(List.of(bind("t",R)),outer("t",List.of(
      alt("data","Leaf",List.of(),var("leafv")),
      alt("data","BinW",List.of(bind("sz",R),bind("k",R),bind("l",R),bind("r",R)),link("m","l","res",conE("BinW","sz","k","res","r"))))));
    ok("r-bin-word-acc", TmcLowering.analyzeAccumulation(lid("m"),binW,cmap).isEmpty());
    var guard=new CaseE(var("v"),bind("gb",R),new AltType("alg",0,null,null),List.of(
      alt("data","Leaf",List.of(bind("r2",R)),link("g","l","res",conE("Node","v","res","r2"))),
      alt("default",null,List.of(),link("g","l","res",conE("Node","v","res","r")))));
    var nodeDis=clo(List.of(bind("t",R)),outer("t",List.of(
      alt("data","Leaf",List.of(),var("leafv")),
      alt("data","Node",List.of(bind("v",R),bind("l",R),bind("r",R)),guard))));
    ok("r-node-disagree-siblings", TmcLowering.analyzeAccumulation(lid("g"),nodeDis,cmap).isEmpty());
    ok("r-acc-nulls", TmcLowering.analyzeAccumulation(null,node1,cmap).isEmpty()&&TmcLowering.analyzeAccumulation(lid("g"),null,cmap).isEmpty()&&TmcLowering.analyzeAccumulation(lid("g"),node1,null).isEmpty());
    var sat=PapSpecializer.decideChainedOpaquePap(0,3,1,2);
    ok("p-chained-sat", sat.inlineSaturated()&&!sat.allocatesHeapPap()&&sat.remainingArity()==0&&sat.reason().equals("chained-opaque-pap-saturated")&&PapSpecializer.canInlineSaturatedChainedOpaquePap(0,3,1,2));
    ok("p-chained-prefix", PapSpecializer.canInlineSaturatedChainedOpaquePap(1,3,1,1)&&PapSpecializer.canInlineSaturatedChainedOpaquePap(0,2,2)&&PapSpecializer.canInlineSaturatedChainedOpaquePap(2,2));
    ok("p-compose-tree-papfree", accNode.isPresent()&&PapSpecializer.canInlineSaturatedChainedOpaquePap(0,2,1,1)&&accBin.isPresent());
    var part=PapSpecializer.decideChainedOpaquePap(0,3,1,1);
    ok("r-chained-partial", part.allocatesHeapPap()&&part.remainingArity()==1&&part.reason().equals("chained-opaque-pap-partial"));
    ok("r-chained-early-sat", PapSpecializer.decideChainedOpaquePap(0,2,2,1).allocatesHeapPap()&&PapSpecializer.decideChainedOpaquePap(0,2,2,1).reason().equals("chained-opaque-pap-oversaturated"));
    ok("r-chained-over", PapSpecializer.decideChainedOpaquePap(0,2,3).allocatesHeapPap()&&PapSpecializer.decideChainedOpaquePap(1,2,2).remainingArity()==-1);
    ok("r-chained-unknown", PapSpecializer.decideChainedOpaquePap(0,-1,1).allocatesHeapPap()&&PapSpecializer.decideChainedOpaquePap(-1,2,1).allocatesHeapPap()&&PapSpecializer.decideChainedOpaquePap(0,2,-1).allocatesHeapPap()&&PapSpecializer.decideChainedOpaquePap(0,2,(int[])null).allocatesHeapPap());
    ok("r-chained-overflow", PapSpecializer.decideChainedOpaquePap(Integer.MAX_VALUE,2,1).allocatesHeapPap()&&PapSpecializer.decideChainedOpaquePap(0,2,Integer.MAX_VALUE,1).allocatesHeapPap());
    ok("p-legacy-kept", PapSpecializer.canInlineSaturatedOpaquePap(1,2,1)&&PapSpecializer.canInlineSaturated(2,2,true));
    System.out.println("w280-s3b all cases passed");
  }
}
"""
class W280S3bTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (BUILD / "compiler/ghcjvm/compiler/TmcLowering.class").is_file():
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w280s3b-", dir="/tmp"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W280TmcTreeMapFusionCheck.java"; src.write_text(PROBE, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[BUILD / "compiler", BUILD / "rts"])
    def test_regression_shape(self):
        t = (COMP / "TmcLowering.java").read_text(encoding="utf-8")
        p = (COMP / "PapSpecializer.java").read_text(encoding="utf-8")
        for m in ("analyzeAccumulation", "Accumulation", "isBalancedTreeWrap"):
            self.assertIn(m, t)
        for m in ("decideChainedOpaquePap", "canInlineSaturatedChainedOpaquePap", "chained-opaque-pap-saturated"):
            self.assertIn(m, p)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self):
        env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
        cp = os.pathsep.join([str(self.cp), str(BUILD / "compiler"), str(BUILD / "rts")])
        p = subprocess.run([shutil.which("java"), "-cp", cp, "ghcjvm.compiler.W280TmcTreeMapFusionCheck"], capture_output=True, text=True, timeout=120, env=env)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok p-cons-decide-kept", "ok p-node-acc-hole1", "ok p-bin-acc", "ok p-chained-sat", "ok r-chained-overflow", "w280-s3b all cases passed"):
            self.assertIn(m, p.stdout)
if __name__ == "__main__":
    unittest.main()
