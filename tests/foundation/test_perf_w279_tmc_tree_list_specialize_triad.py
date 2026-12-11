#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w279-s3b: binary-constructor TMC wraps + opaque-PAP fast saturation.

Regression: classifyLink hardcoded a 2-arg (head,tail) cons, so Node/Bin
tree wraps (hole in any field) were indistinguishable from non-wraps,
and decideInline(opaque fun) always allocated a heap Pap even when a
map/fold argument PAP plus the args the HOF supplies exactly saturate
the underlying arity. (+) cons (:) end-to-end claimed; Node hole@1/@2
and 3-ref shapes classified as binary wraps (emitter fail-closed);
opaque PAP saturating inline, Pap-free. (-) tree decide() refused at
the claim boundary, word-sibling Bin/missing-manifest/two-hole/
dup-sibling/literal wraps refused, partial/over/unknown/negative/
overflowing opaque-PAP supplied counts allocate.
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
public final class W279TmcTreePapCheck {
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
  public static void main(String[] a){
    var consKc=kc(":",Rep.LIFTED,Rep.LIFTED); var nodeKc=kc("Node",Rep.LIFTED,Rep.LIFTED,Rep.LIFTED);
    var binKc=kc("Bin",Rep.WORD,Rep.LIFTED,Rep.LIFTED,Rep.LIFTED,Rep.LIFTED);
    var wCons=TmcLowering.classifyWrap(conE(":","h","res"),"res",consKc);
    ok("p-cons-wrap", wCons.isPresent()&&wCons.get().holeIndex()==1&&wCons.get().shape()==TmcLowering.ConsShape.LIST_2REF&&TmcLowering.isBinaryWrap(wCons.get())&&TmcLowering.isEmitterSupportedWrap(wCons.get())&&wCons.get().siblingKeys().equals(List.of("h")));
    var wNode1=TmcLowering.classifyWrap(conE("Node","v","res","r"),"res",nodeKc);
    ok("p-node-hole1", wNode1.isPresent()&&wNode1.get().holeIndex()==1&&wNode1.get().shape()==TmcLowering.ConsShape.TREE_MULTIREF&&TmcLowering.isBinaryWrap(wNode1.get())&&!TmcLowering.isEmitterSupportedWrap(wNode1.get())&&wNode1.get().siblingKeys().equals(List.of("v","r")));
    var wNode2=TmcLowering.classifyWrap(conE("Node","v","l","res"),"res",nodeKc);
    ok("p-node-hole2", wNode2.isPresent()&&wNode2.get().holeIndex()==2&&TmcLowering.isBinaryWrap(wNode2.get()));
    var wBin=TmcLowering.classifyWrap(conE("Bin","sz","k","res","r"),"res",kc("Bin4",Rep.WORD,Rep.LIFTED,Rep.LIFTED,Rep.LIFTED));
    ok("p-bin-word-sib", wBin.isPresent()&&wBin.get().wordSiblings()==1&&wBin.get().shape()==TmcLowering.ConsShape.OTHER&&!TmcLowering.isBinaryWrap(wBin.get())&&!TmcLowering.isEmitterSupportedWrap(wBin.get()));
    ok("r-wrap-nulls", TmcLowering.classifyWrap(null,"res",consKc).isEmpty()&&TmcLowering.classifyWrap(conE(":","h","res"),null,consKc).isEmpty()&&TmcLowering.classifyWrap(conE(":","h","res"),"res",null).isEmpty());
    ok("r-wrap-twohole", TmcLowering.classifyWrap(conE(":","res","res"),"res",consKc).isEmpty());
    ok("r-wrap-nohole", TmcLowering.classifyWrap(conE(":","h","t"),"res",consKc).isEmpty());
    ok("r-wrap-dupsib", TmcLowering.classifyWrap(conE("Node","v","v","res"),"res",nodeKc).isEmpty());
    ok("r-wrap-count", TmcLowering.classifyWrap(conE(":","h","res","x"),"res",consKc).isEmpty()&&TmcLowering.classifyWrap(conE("Node","v","res"),"res",nodeKc).isEmpty());
    ok("r-supported-kept", !TmcLowering.isSupportedCons(nodeKc)&&!TmcLowering.isSupportedCons(binKc)&&TmcLowering.isSupportedCons(consKc));
    var consMap=Map.of(":",consKc,"Nil",kc("Nil"),"Node",nodeKc,"Leaf",kc("Leaf"));
    var listClo=clo(List.of(bind("xs",Rep.LIFTED)),outer("xs",List.of(
      alt("data","Nil",List.of(),var("nilv")),
      alt("data",":",List.of(bind("h",Rep.LIFTED),bind("tl",Rep.LIFTED)),link("f","tl","res",conE(":","h","res"))))));
    var dList=TmcLowering.decide(lid("f"),listClo,consMap);
    ok("p-cons-decide", dList.claimed()&&dList.plan().consKey().equals(":")&&dList.plan().headVarKey().equals("h"));
    var treeClo=clo(List.of(bind("t",Rep.LIFTED)),outer("t",List.of(
      alt("data","Leaf",List.of(),var("leafv")),
      alt("data","Node",List.of(bind("v",Rep.LIFTED),bind("l",Rep.LIFTED),bind("r",Rep.LIFTED)),link("g","l","res",conE("Node","v","res","r"))))));
    var dTree=TmcLowering.decide(lid("g"),treeClo,consMap);
    ok("r-tree-decide", !dTree.claimed()&&dTree.reason().contains("tree wrap"));
    var sat=PapSpecializer.decideOpaquePap(1,2,1);
    ok("p-opaque-sat", sat.inlineSaturated()&&!sat.allocatesHeapPap()&&sat.remainingArity()==0&&sat.reason().equals("opaque-pap-saturated")&&PapSpecializer.canInlineSaturatedOpaquePap(1,2,1));
    ok("p-opaque-zero-prefix", PapSpecializer.canInlineSaturatedOpaquePap(0,3,3)&&PapSpecializer.canInlineSaturatedOpaquePap(2,2,0));
    var part=PapSpecializer.decideOpaquePap(1,3,1);
    ok("r-opaque-partial", part.allocatesHeapPap()&&!part.inlineSaturated()&&part.remainingArity()==1&&part.reason().equals("opaque-pap-partial"));
    ok("r-opaque-over", PapSpecializer.decideOpaquePap(2,2,1).allocatesHeapPap()&&PapSpecializer.decideOpaquePap(2,2,1).remainingArity()==-1&&PapSpecializer.decideOpaquePap(2,2,1).reason().equals("opaque-pap-oversaturated"));
    ok("r-opaque-unknown", PapSpecializer.decideOpaquePap(1,-1,1).allocatesHeapPap()&&PapSpecializer.decideOpaquePap(1,-1,1).remainingArity()==-1&&PapSpecializer.decideOpaquePap(-1,2,1).allocatesHeapPap()&&PapSpecializer.decideOpaquePap(1,2,-1).allocatesHeapPap());
    ok("r-opaque-overflow", PapSpecializer.decideOpaquePap(Integer.MAX_VALUE,2,1).allocatesHeapPap()&&!PapSpecializer.canInlineSaturatedOpaquePap(Integer.MAX_VALUE,2,1));
    ok("p-legacy-kept", PapSpecializer.decideInline(2,2,false).allocatesHeapPap()&&PapSpecializer.canInlineSaturated(2,2,true));
    System.out.println("w279-s3b all cases passed");
  }
}
"""
class W279S3bTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (BUILD / "compiler/ghcjvm/compiler/TmcLowering.class").is_file():
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w279s3b-", dir="/tmp"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W279TmcTreePapCheck.java"; src.write_text(PROBE, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[BUILD / "compiler", BUILD / "rts"])
    def test_regression_shape(self):
        t = (COMP / "TmcLowering.java").read_text(encoding="utf-8")
        p = (COMP / "PapSpecializer.java").read_text(encoding="utf-8")
        for m in ("classifyWrap", "WrapShape", "isBinaryWrap", "isEmitterSupportedWrap", "tree wrap"):
            self.assertIn(m, t)
        for m in ("decideOpaquePap", "canInlineSaturatedOpaquePap", "opaque-pap-saturated"):
            self.assertIn(m, p)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self):
        env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
        cp = os.pathsep.join([str(self.cp), str(BUILD / "compiler"), str(BUILD / "rts")])
        p = subprocess.run([shutil.which("java"), "-cp", cp, "ghcjvm.compiler.W279TmcTreePapCheck"], capture_output=True, text=True, timeout=120, env=env)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok p-cons-wrap", "ok p-node-hole1", "ok p-cons-decide", "ok p-opaque-sat", "ok r-tree-decide", "ok r-opaque-overflow", "w279-s3b all cases passed"):
            self.assertIn(m, p.stdout)
if __name__ == "__main__":
    unittest.main()
