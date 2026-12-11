#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w282-s3b: lane-typed Pap-chain elision + chained TMC wraps.

Regression: w281 decideUnrolledPap flattened multi-stage calls by arity
counts alone and TmcLowering recognized only depth-2 let-nested wraps, so
a curried chain whose flattened lanes disagree with the direct entry
(word where a ref belongs) still claimed Pap-free saturation it cannot
enter, depth-3 accumulations ((:) triple unroll, Bin/(:)/Bin) were
indistinguishable from non-TMC closures, and the RTS direct path had no
lane-total verdict for multi-stage shapes. (+) lane-exact chains inline
with every intermediate wrapper elided (partial lane-prefix chains
collapse to one final Pap), depth-3 wraps classify with hole path/path
siblings, RTS lane-chain totals direct-saturate. (-) lane-mismatch,
early-saturating/oversaturated/null/overflowing chains allocate with
zero wrappers elided; two-hole/dup/missing-manifest/unused-cell
depth-3 wraps refuse; legacy unrolled/nested-w281 paths stay intact.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build" / "jvm"
COMP = ROOT / "jvm/compiler/src/ghcjvm/compiler"
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
PROBE = r"""
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.rts.ApplyBootstrap;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
public final class W282PapChainCheck {
  static Ident lid(String k){return new Ident(k,"value",null,null,"var",k,null,0);}
  static Binder bind(String k,Rep r){return new Binder(lid(k),List.of(r),false);}
  static VarArg va(String k){return new VarArg(lid(k));}
  static App var(String k){return new App(lid(k),List.of());}
  static List<Arg> vargs(String[] ks){var a=new ArrayList<Arg>();for(int i=1;i<ks.length;i++)a.add(va(ks[i]));return a;}
  static Expr chain(String[][] lvls){Expr body=new ConE(lid(lvls[lvls.length-1][0]),vargs(lvls[lvls.length-1]),null);
    for(int i=lvls.length-2;i>=0;i--){body=new LetE(false,false,List.of(new Bind(bind("c"+(i+1),Rep.LIFTED),new ConRhs(null,lid(lvls[i][0]),vargs(lvls[i]),null))),body);}return body;}
  static Constructor kc(String c,Rep... rs){return new Constructor(lid(c),lid("T"),0,rs.length,List.of(rs),null);}
  static void ok(String n,boolean b){System.out.println((b?"ok ":"FAIL ")+n); if(!b) throw new AssertionError(n);}
  static final Rep R=Rep.LIFTED, W=Rep.WORD, V=Rep.VOID;
  public static void main(String[] a){
    var exp=List.of(R,W,R);
    var sat=PapSpecializer.decideLanePapChain(exp,List.of(List.of(R),List.of(W),List.of(R)));
    ok("p-lanechain-sat", sat.inlineSaturated()&&!sat.allocatesHeapPap()&&sat.wrappersElided()==3&&sat.flattenedArity()==3&&sat.reason().equals("lane-pap-chain-saturated")&&PapSpecializer.canInlineSaturatedLanePapChain(exp,List.of(List.of(R),List.of(W),List.of(R))));
    ok("p-lanechain-void", PapSpecializer.decideLanePapChain(List.of(R,V),List.of(List.of(R),List.of(V))).inlineSaturated()&&PapSpecializer.decideLanePapChain(List.of(R,V),List.of(List.of(R),List.of(V))).wrappersElided()==2);
    ok("p-lanechain-zerowidth", PapSpecializer.decideLanePapChain(exp,List.of(List.of(),List.of(R,W),List.of(R))).wrappersElided()==2&&PapSpecializer.decideLanePapChain(exp,List.of(List.of(),List.of(R,W),List.of(R))).inlineSaturated());
    var part=PapSpecializer.decideLanePapChain(exp,List.of(List.of(R),List.of(W)));
    ok("p-lanechain-partial", part.allocatesHeapPap()&&part.remainingArity()==1&&part.wrappersElided()==1&&part.reason().equals("lane-pap-chain-partial"));
    var mis=PapSpecializer.decideLanePapChain(exp,List.of(List.of(W),List.of(W,R)));
    ok("r-lane-mismatch", mis.reason().equals("lane-pap-chain-lane-mismatch")&&mis.wrappersElided()==0&&mis.allocatesHeapPap()&&mis.remainingArity()==-1);
    ok("r-lane-over", PapSpecializer.decideLanePapChain(exp,List.of(List.of(R,W,R,R))).reason().equals("lane-pap-chain-oversaturated"));
    ok("r-lane-early-sat", PapSpecializer.decideLanePapChain(exp,List.of(List.of(R,W,R),List.of(R))).reason().equals("lane-pap-chain-oversaturated")&&PapSpecializer.decideLanePapChain(exp,List.of(List.of(R,W,R),List.of(R))).wrappersElided()==0);
    ok("r-lane-nulls", PapSpecializer.decideLanePapChain(null,List.of()).allocatesHeapPap()&&PapSpecializer.decideLanePapChain(exp,null).flattenedArity()==-1&&PapSpecializer.decideLanePapChain(exp,Arrays.asList(List.of(R),null)).wrappersElided()==0&&PapSpecializer.decideLanePapChain(Arrays.asList(R,null),List.of(List.of(R))).reason().equals("lane-pap-chain-unknown-arity"));
    var cmap=Map.of(":",kc(":",R,R),"Nil",kc("Nil"),"Bin",kc("Bin",R,R,R,R),"BinW",kc("BinW",W,R,R,R));
    var triple=chain(new String[][]{{":","h","res"},{":","h2","c1"},{":","h3","c2"}});
    var w3=TmcLowering.classifyChainedWrap(triple,"res",cmap);
    ok("p-tmc-depth3", w3.isPresent()&&w3.get().holePath().equals(List.of(1,1,1))&&w3.get().conKeys().equals(List.of(":",":",":"))&&TmcLowering.isChainedBinaryWrap(w3.get())&&TmcLowering.isChainedEmitterSupportedWrap(w3.get())&&w3.get().siblingKeys().equals(List.of("h3","h2","h")));
    var bin3=TmcLowering.classifyChainedWrap(chain(new String[][]{{":","h","res"},{"Bin","sz","k","c1","r"},{"Bin","sz2","k2","c2","r2"}}),"res",cmap);
    ok("p-tmc-bin-depth3", bin3.isPresent()&&bin3.get().holePath().equals(List.of(2,2,1))&&TmcLowering.isChainedBinaryWrap(bin3.get())&&!TmcLowering.isChainedEmitterSupportedWrap(bin3.get())&&bin3.get().siblingKeys().equals(List.of("sz2","k2","r2","sz","k","r","h")));
    var wword=TmcLowering.classifyChainedWrap(chain(new String[][]{{"BinW","wsz","res","r9","r8"},{":","h2","c1"},{":","h3","c2"}}),"res",cmap);
    ok("p-tmc-word-classifies", wword.isPresent()&&wword.get().wordSiblings()==1&&!TmcLowering.isChainedBinaryWrap(wword.get()));
    ok("r-tmc-twohole", TmcLowering.classifyChainedWrap(chain(new String[][]{{":","res","res"},{":","h2","c1"},{":","h3","c2"}}),"res",cmap).isEmpty());
    ok("r-tmc-hole-mid", TmcLowering.classifyChainedWrap(chain(new String[][]{{":","h","tl"},{":","h2","res"},{":","h3","c2"}}),"res",cmap).isEmpty());
    ok("r-tmc-dup", TmcLowering.classifyChainedWrap(chain(new String[][]{{":","h","res"},{":","h2","c1"},{":","h","c2"}}),"res",cmap).isEmpty());
    ok("r-tmc-unused-cell", TmcLowering.classifyChainedWrap(chain(new String[][]{{":","h","res"},{":","h2","h9"},{":","h3","c2"}}),"res",cmap).isEmpty());
    ok("r-tmc-missing-manifest", TmcLowering.classifyChainedWrap(chain(new String[][]{{"Nope","h","res"},{":","h2","c1"},{":","h3","c2"}}),"res",cmap).isEmpty());
    ok("r-tmc-plain-and-noncon", TmcLowering.classifyChainedWrap(chain(new String[][]{{":","h","res"}}),"res",cmap).isEmpty()&&TmcLowering.classifyChainedWrap(new LetE(false,false,List.of(new Bind(bind("c1",R),new Closure(null,null,List.of(),List.of(),var("f"),null,false))),new ConE(lid(":"),List.of(va("h"),va("c1")),null)),"res",cmap).isEmpty());
    ok("r-tmc-nulls", TmcLowering.classifyChainedWrap(null,"res",cmap).isEmpty()&&TmcLowering.classifyChainedWrap(triple,null,cmap).isEmpty()&&TmcLowering.classifyChainedWrap(triple,"res",null).isEmpty()&&TmcLowering.classifyChainedWrap(triple,"",cmap).isEmpty());
    var rd=ApplyBootstrap.decideLaneChain(4,new int[]{1,1,0},new int[]{0,1,1});
    ok("p-rts-lanechain", rd.directSaturate()&&!rd.allocatesPap()&&rd.totalWords()==2&&rd.totalRefs()==2&&rd.remainingArity()==0&&rd.reason().equals("lane-chain-saturated"));
    var rp=ApplyBootstrap.decideLaneChain(3,new int[]{1},new int[]{0});
    ok("r-rts-partial", rp.allocatesPap()&&rp.remainingArity()==2&&rp.reason().equals("lane-chain-partial"));
    ok("r-rts-early-over", ApplyBootstrap.decideLaneChain(2,new int[]{2,1},new int[]{0,0}).reason().equals("lane-chain-oversaturated")&&ApplyBootstrap.decideLaneChain(2,new int[]{2,1},new int[]{0,0}).allocatesPap());
    ok("r-rts-bad", ApplyBootstrap.decideLaneChain(2,new int[]{1},new int[]{0,0}).allocatesPap()&&ApplyBootstrap.decideLaneChain(2,null,new int[]{0}).reason().equals("lane-chain-unknown-arity")&&ApplyBootstrap.decideLaneChain(-1,new int[]{1},new int[]{0}).allocatesPap()&&ApplyBootstrap.decideLaneChain(2,new int[]{-1},new int[]{0}).allocatesPap());
    ok("r-rts-overflow", ApplyBootstrap.decideLaneChain(2,new int[]{Integer.MAX_VALUE,1},new int[]{0,0}).reason().equals("lane-chain-overflow"));
    ok("p-compose", w3.isPresent()&&TmcLowering.isChainedEmitterSupportedWrap(w3.get())&&sat.inlineSaturated()&&rd.directSaturate()&&bin3.isPresent());
    ok("p-legacy-kept", PapSpecializer.canInlineSaturatedUnrolledPap(0,3,1,2)&&TmcLowering.classifyNestedWrap(chain(new String[][]{{":","h","res"},{":","h2","c1"}}),"res",cmap).isPresent());
    System.out.println("w282-s3b all cases passed");
  }
}
"""
class W282S3bTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (BUILD / "compiler/ghcjvm/compiler/TmcLowering.class").is_file():
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w282s3b-", dir="/tmp"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W282PapChainCheck.java"; src.write_text(PROBE, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[BUILD / "compiler", BUILD / "rts"])
    def test_regression_shape(self):
        t = (COMP / "TmcLowering.java").read_text(encoding="utf-8")
        p = (COMP / "PapSpecializer.java").read_text(encoding="utf-8")
        r = (RTS / "ApplyBootstrap.java").read_text(encoding="utf-8")
        for m in ("classifyChainedWrap", "ChainedWrap", "isChainedEmitterSupportedWrap"):
            self.assertIn(m, t)
        for m in ("decideLanePapChain", "canInlineSaturatedLanePapChain", "lane-pap-chain-saturated"):
            self.assertIn(m, p)
        for m in ("decideLaneChain", "lane-chain-saturated"):
            self.assertIn(m, r)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self):
        env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
        cp = os.pathsep.join([str(self.cp), str(BUILD / "compiler"), str(BUILD / "rts")])
        p = subprocess.run([shutil.which("java"), "-cp", cp, "ghcjvm.compiler.W282PapChainCheck"], capture_output=True, text=True, timeout=120, env=env)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok p-lanechain-sat", "ok p-tmc-depth3", "ok p-rts-lanechain", "ok r-lane-mismatch", "ok r-tmc-unused-cell", "w282-s3b all cases passed"):
            self.assertIn(m, p.stdout)
if __name__ == "__main__":
    unittest.main()
