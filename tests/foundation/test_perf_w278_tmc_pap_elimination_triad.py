#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w278-s3b: TMC safe points + PAP-free saturation.

Regression: TMC exposed no cons-shape/audit API (2-ref check buried,
LINK/SKIP backedges not counted as explicit-stack safe points) and
PapSpecializer had no known-fun inline verdict, so saturated sites
could not be proven heap-Pap-free. (+) list 2-ref cons supported,
tree multi-ref classified but fail-closed, LINK+SKIP safe points
counted, known-fun saturation inlines with remaining arity 0.
(-) null/wordy cons, exit-only/null spines, partial/oversaturated/
unknown arity, unknown fun, broken closure descriptors, lane
mismatch: all refuse to legacy/PAP path, allocating as required.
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
import java.lang.constant.MethodTypeDesc;
import java.util.List;
public final class W278TmcPapCheck {
  static Ident lid(String k){return new Ident(k,"value",null,null,"var",k,null,0);}
  static Constructor con(Rep... rs){return new Constructor(lid("C"),lid("T"),0,rs.length,List.of(rs),null);}
  static void ok(String n,boolean b){System.out.println((b?"ok ":"FAIL ")+n); if(!b) throw new AssertionError(n);}
  static TmcLowering.Plan plan(TmcLowering.Spine s,List<Alt> base){
    return new TmcLowering.Plan("f",List.of(),-1,TmcLowering.Kind.LIST,lid(":"),":",List.of(),null,null,List.of(),0,base,List.of(),null,null,List.of(),List.of(),s,List.of(),null);}
  public static void main(String[] a){
    ok("p-list2", PapSpecializer.decideInline(2,2,true).inlineSaturated() && !PapSpecializer.decideInline(2,2,true).allocatesHeapPap() && PapSpecializer.decideInline(2,2,true).remainingArity()==0);
    ok("p-zero", PapSpecializer.canInlineSaturated(0,0,true));
    ok("r-partial", PapSpecializer.decideInline(1,3,true).allocatesHeapPap() && PapSpecializer.decideInline(1,3,true).remainingArity()==2);
    ok("r-over", !PapSpecializer.canInlineSaturated(3,2,true) && PapSpecializer.remainingArity(3,2)==-1);
    ok("r-unknownfun", PapSpecializer.decideInline(2,2,false).allocatesHeapPap() && PapSpecializer.decideInline(2,2,false).reason().equals("known-fun-missing"));
    ok("r-neg", PapSpecializer.decideInline(2,-1,true).allocatesHeapPap() && PapSpecializer.decideInline(-1,2,true).allocatesHeapPap());
    var mt=MethodTypeDesc.ofDescriptor("(Lghcjvm/rts/Fiber;Ljava/lang/Object;JJ)Ljava/lang/Object;");
    var cont=new Ident("k:Data.Map.fromList","binding","containers-0.8","Data.Map","v","fromList",null,-1);
    ok("p-site", PapSpecializer.canInlineSaturatedSite(cont,true,3,mt));
    ok("r-site-partial", !PapSpecializer.canInlineSaturatedSite(cont,true,2,mt));
    ok("r-site-unknownfun", !PapSpecializer.canInlineSaturatedSite(cont,false,3,mt));
    ok("r-site-nulltype", !PapSpecializer.canInlineSaturatedSite(cont,true,3,null));
    ok("r-site-lane", !PapSpecializer.canInlineSaturatedSite(cont,true,3,mt,List.of(Rep.LIFTED,Rep.LIFTED,Rep.LIFTED)));
    ok("p-site-lane-ok", PapSpecializer.canInlineSaturatedSite(cont,true,3,mt,List.of(Rep.LIFTED,Rep.WORD,Rep.WORD)));
    ok("t-listcons", TmcLowering.consShape(con(Rep.LIFTED,Rep.LIFTED))==TmcLowering.ConsShape.LIST_2REF && TmcLowering.isSupportedCons(con(Rep.LIFTED,Rep.LIFTED)));
    ok("t-void-ignored", TmcLowering.consShape(con(Rep.LIFTED,Rep.VOID,Rep.LIFTED))==TmcLowering.ConsShape.LIST_2REF);
    ok("t-tree-failclosed", TmcLowering.consShape(con(Rep.LIFTED,Rep.LIFTED,Rep.LIFTED))==TmcLowering.ConsShape.TREE_MULTIREF && !TmcLowering.isSupportedCons(con(Rep.LIFTED,Rep.LIFTED,Rep.LIFTED)));
    ok("r-wordy", TmcLowering.consShape(con(Rep.LIFTED,Rep.WORD))==TmcLowering.ConsShape.OTHER);
    ok("r-nullcons", TmcLowering.consShape(null)==TmcLowering.ConsShape.OTHER && !TmcLowering.isSupportedCons(null));
    var spine=new TmcLowering.Spine.SCase(null,null,null,List.of(
      new TmcLowering.SAlt("data",null,null,List.of(),new TmcLowering.Spine.SLink()),
      new TmcLowering.SAlt("data",null,null,List.of(),new TmcLowering.Spine.SSkip(List.of())),
      new TmcLowering.SAlt("data",null,null,List.of(),new TmcLowering.Spine.SExit(null))));
    var au=TmcLowering.auditSafePoints(spine);
    ok("p-audit", au.links()==1&&au.skips()==1&&au.exits()==1&&au.safePoints()==2&&au.sealFenceRequired()&&au.sealable());
    ok("p-let-audit", TmcLowering.auditSafePoints(new TmcLowering.Spine.SLet(List.of(),new TmcLowering.Spine.SLink())).safePoints()==1);
    ok("r-exitonly", !TmcLowering.auditSafePoints(new TmcLowering.Spine.SExit(null)).sealable() && !TmcLowering.auditSafePoints(new TmcLowering.Spine.SExit(null)).sealFenceRequired());
    ok("r-nullspine", TmcLowering.auditSafePoints((TmcLowering.Spine)null).safePoints()==0 && !TmcLowering.needsExplicitStackSafePoint(null));
    var linkOnly=new TmcLowering.Spine.SLink();
    var noExit=plan(linkOnly,List.of()); var withAlt=plan(linkOnly,List.of(new Alt("data",lid("Nil"),null,List.of(),new App(lid("x"),List.of()))));
    ok("p-plan-safe", TmcLowering.needsExplicitStackSafePoint(noExit) && TmcLowering.auditSafePoints(withAlt).sealable() && !TmcLowering.auditSafePoints(noExit).sealable() && TmcLowering.auditSafePoints(plan(spine,List.of())).sealable());
    ok("p-classify-kept", PapSpecializer.classify(1,2)==PapSpecializer.Relation.PARTIAL && PapSpecializer.saturated(2,2));
    System.out.println("w278-s3b all cases passed");
  }
}
"""
class W278S3bTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (BUILD / "compiler/ghcjvm/compiler/TmcLowering.class").is_file():
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w278s3b-", dir="/tmp"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W278TmcPapCheck.java"; src.write_text(PROBE, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[BUILD / "compiler", BUILD / "rts"])
    def test_regression_shape(self):
        t = (COMP / "TmcLowering.java").read_text(encoding="utf-8")
        p = (COMP / "PapSpecializer.java").read_text(encoding="utf-8")
        for m in ("consShape", "auditSafePoints", "needsExplicitStackSafePoint", "Note [W278 TMC cons shapes & explicit-stack safe points]"):
            self.assertIn(m, t)
        for m in ("decideInline", "canInlineSaturatedSite", "allocatesHeapPap", "known-fun-missing"):
            self.assertIn(m, p)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self):
        env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
        cp = os.pathsep.join([str(self.cp), str(BUILD / "compiler"), str(BUILD / "rts")])
        p = subprocess.run([shutil.which("java"), "-cp", cp, "ghcjvm.compiler.W278TmcPapCheck"], capture_output=True, text=True, timeout=120, env=env)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok p-list2", "ok p-site", "ok p-audit", "ok p-plan-safe", "ok r-partial", "ok r-site-lane", "ok t-tree-failclosed", "ok r-nullspine", "w278-s3b all cases passed"):
            self.assertIn(m, p.stdout)
if __name__ == "__main__":
    unittest.main()
