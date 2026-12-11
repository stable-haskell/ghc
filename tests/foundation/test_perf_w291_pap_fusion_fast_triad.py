#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w291-e09): PAP fusion speed restoration.

Regression: lane-typed Pap-chain verdicts allocated a record (plus
null pre-scans) per site, multi-level PapCoalesce spines re-unwrapped
inner tick wrappers during rebuild, and build/unfold fusion
combinators (unfoldr, zipWith3, scanl'/foldl1/scanl1) had no canonical
direct-site evidence. Positive: allocation-free exact lane-chain
predicates match the general decider on a swept domain (void lanes,
early saturation, lane mismatch), the new combinators site-gate
lane-exact at saturated arity, and 1-/3-level spines fuse to one App.
Negative: lane mismatches, null wrappers/reps, oversaturation,
partial combinator sites and lazy-module lookalikes fail closed.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
REPO = Path(__file__).resolve().parents[2]
BUILD = REPO / ".build" / "jvm"
PROBE = r"""
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.lang.constant.*;
import java.util.*;
public final class W291Probe {
  static Ident id(String u,String m,String n){return new Ident(u+"/"+m+"/"+n,"binding",u,m,"v",n,null,0);}
  static String comb(String u,String m,String n){var c=CombinatorSpecializer.knownCombinator(id(u,m,n));if(c==null)return "null";var sb=new StringBuilder().append(c.arity()).append("/");for(var r:c.reps())sb.append(r.name()).append(",");return sb.append(String.join("",c.strictness())).toString();}
  static MethodTypeDesc site(ClassDesc... lanes){List<ClassDesc> p=new ArrayList<>();p.add(ConstantDescs.CD_Object);p.addAll(List.of(lanes));return MethodTypeDesc.of(ConstantDescs.CD_Object,p.toArray(ClassDesc[]::new));}
  static Ident vid(String n){return new Ident(n,"binding",null,null,"v",n,null,0);}
  static Bind pap(String p,String f,boolean tick,boolean exported,String... as){List<Arg> r=new ArrayList<>();for(String a:as)r.add(new VarArg(vid(a)));Expr b=new App(vid(f),r);if(tick)b=new TickE("t-"+p,b);return new Bind(new Binder(vid(p),List.of(Rep.LIFTED),exported),new Closure("non-updatable",null,List.of(),List.of(),b,List.of(),false));}
  static LetE let(Bind b,Expr body){return new LetE(false,false,List.of(b),body);}
  static String fuse(String name,Expr out,Expr orig){if(out==orig)return name+" same";Expr e=out;int ticks=0;while(e instanceof TickE t){ticks++;e=t.body();}return e instanceof App a?name+" "+a.fun().key()+"/"+a.args().size()+"/t"+ticks:"bad";}
  public static void main(String[] z){
    System.out.println("comb scanlP="+comb("base","GHC.List","scanl'")+" zip3w="+comb("base","Data.List","zipWith3")+" unfoldr="+comb("base","GHC.List","unfoldr")+" foldl1="+comb("base","GHC.List","foldl1")+" scanl1="+comb("base","GHC.List","scanl1")+" foldr1="+comb("base","GHC.List","foldr1"));
    System.out.println("combneg lazy="+comb("containers","Data.Map","insert")+" wrongmod="+comb("base","Data.Maybe","unfoldr")+" ghost="+comb("base","GHC.List","ghost"));
    var zw=CombinatorSpecializer.knownCombinator(id("base","GHC.List","zipWith3"));
    var un=CombinatorSpecializer.knownCombinator(id("base","GHC.List","unfoldr"));
    var b4=site(ConstantDescs.CD_Object,ConstantDescs.CD_Object,ConstantDescs.CD_Object,ConstantDescs.CD_Object);
    var b2=site(ConstantDescs.CD_Object,ConstantDescs.CD_Object);
    var wl=site(ConstantDescs.CD_Object,ConstantDescs.CD_long);
    System.out.println("site ok="+!CombinatorSpecializer.combinatorSiteBroken(zw,4,b4)+" part="+CombinatorSpecializer.combinatorSiteBroken(zw,3,b4)+" unok="+!CombinatorSpecializer.combinatorSiteBroken(un,2,b2)+" lane="+CombinatorSpecializer.combinatorSiteBroken(un,2,wl));
    List<List<Rep>> exps=List.of(List.of(),List.of(Rep.LIFTED),List.of(Rep.INT),List.of(Rep.VOID,Rep.LIFTED),List.of(Rep.LIFTED,Rep.INT),List.of(Rep.LIFTED,Rep.LIFTED,Rep.LIFTED));
    List<List<Rep>> ws=List.of(List.of(),List.of(Rep.LIFTED),List.of(Rep.INT),List.of(Rep.VOID),List.of(Rep.LIFTED,Rep.INT),List.of(Rep.LIFTED,Rep.LIFTED));
    int mis=0,misR=0,n=0;
    for(var e:exps)for(var w1:ws)for(var w2:ws)for(var w3:ws){List<List<Rep>> chain=List.of(w1,w2,w3);var d=PapSpecializer.decideLanePapChain(e,chain);n++;if(PapSpecializer.canInlineSaturatedLanePapChainExact(e,chain)!=d.inlineSaturated())mis++;if(PapSpecializer.remainingLanePapChainExact(e,chain)!=d.remainingArity())misR++;}
    System.out.println("sweep n="+n+" mis="+mis+" misR="+misR);
    var sat=PapSpecializer.canInlineSaturatedLanePapChainExact(List.of(Rep.LIFTED,Rep.INT),List.of(List.of(Rep.LIFTED),List.of(Rep.INT)));
    var part=PapSpecializer.remainingLanePapChainExact(List.of(Rep.LIFTED,Rep.INT,Rep.LIFTED),List.of(List.of(Rep.LIFTED)));
    System.out.println("lane sat="+sat+" partRem="+part+" voidSkip="+PapSpecializer.canInlineSaturatedLanePapChainExact(List.of(Rep.VOID,Rep.LIFTED),List.of(List.of(Rep.VOID),List.of(Rep.LIFTED))));
    System.out.println("laneneg mism="+PapSpecializer.canInlineSaturatedLanePapChainExact(List.of(Rep.INT),List.of(List.of(Rep.LIFTED)))+"/"+PapSpecializer.remainingLanePapChainExact(List.of(Rep.INT),List.of(List.of(Rep.LIFTED)))+" nulllist="+PapSpecializer.canInlineSaturatedLanePapChainExact(List.of(Rep.LIFTED),null)+"/"+PapSpecializer.remainingLanePapChainExact(null,List.of(List.of(Rep.LIFTED)))+" early="+PapSpecializer.canInlineSaturatedLanePapChainExact(List.of(Rep.LIFTED),List.of(List.of(Rep.LIFTED),List.of(Rep.LIFTED))));
    List<Rep> nullRep=new ArrayList<>();nullRep.add(null);
    System.out.println("nullrep "+PapSpecializer.canInlineSaturatedLanePapChainExact(List.of(Rep.LIFTED),List.<List<Rep>>of(nullRep))+"/"+PapSpecializer.remainingLanePapChainExact(List.of(Rep.LIFTED),List.<List<Rep>>of(nullRep)));
    Expr one=PapCoalesce.coalesceLets(let(pap("p","f",true,false,"x"),new App(vid("p"),List.of(new VarArg(vid("y"))))),k->false);
    System.out.println(fuse("fuse1",one,null));
    Expr lvl3=let(pap("r","q",true,false,"w"),new App(vid("r"),List.of(new VarArg(vid("z")))));
    Expr lvl2=let(pap("q","p",true,false,"y"),lvl3);
    Expr three=PapCoalesce.coalesceLets(let(pap("p","f",true,false,"x"),lvl2),k->false);
    System.out.println(fuse("fuse3",three,null));
    LetE expo=let(pap("p","f",true,true,"x"),new App(vid("p"),List.of(new VarArg(vid("y")))));
    System.out.println(fuse("exportneg",PapCoalesce.coalesceLets(expo,k->false),expo));
    LetE known=let(pap("p","f",false,false,"x"),new App(vid("p"),List.of(new VarArg(vid("y")))));
    System.out.println(fuse("knownneg",PapCoalesce.coalesceLets(known,k->k.equals("f")),known));
  }
}
"""
EXPECTED = {
    "comb": "scanlP=3/LIFTED,LIFTED,LIFTED,LLL zip3w=4/LIFTED,LIFTED,LIFTED,LIFTED,LLLL unfoldr=2/LIFTED,LIFTED,LL foldl1=2/LIFTED,LIFTED,LL scanl1=2/LIFTED,LIFTED,LL foldr1=2/LIFTED,LIFTED,LL",
    "combneg": "lazy=null wrongmod=null ghost=null",
    "site": "ok=true part=true unok=true lane=true",
    "sweep": "n=1296 mis=0 misR=0",
    "lane": "sat=true partRem=2 voidSkip=true",
    "laneneg": "mism=false/-1 nulllist=false/-1 early=false",
    "nullrep": "false/-1",
    "fuse1": "f/2/t1", "fuse3": "f/4/t3", "exportneg": "same", "knownneg": "same",
}
class PapFusionFastTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w291-", dir="/tmp") as td:
            src = Path(td) / "W291Probe.java"; src.write_text(PROBE, encoding="utf-8")
            cp = [str(BUILD / "compiler"), str(BUILD / "rts")]; classes = cached_javac([src], classpath=cp)
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([shutil.which("java"), "-cp", os.pathsep.join([str(classes)] + cp), "ghcjvm.compiler.W291Probe"], capture_output=True, text=True, timeout=300, env=env, check=False)
        self.assertEqual(out.returncode, 0, out.stderr[-1500:] + "\n" + out.stdout[-1500:])
        return dict(l.split(" ", 1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got = self._run(); print("\n" + "\n".join(f"{k} {v}" for k, v in sorted(got.items())))
        for k, w in EXPECTED.items(): self.assertEqual(got.get(k), w, f"{k}: want {w}, legs={got}")
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_guards_present(self):
        for f, marks in (("CombinatorSpecializer.java", ("zipWith3", "unfoldr", "scanl'")), ("PapSpecializer.java", ("canInlineSaturatedLanePapChainExact", "remainingLanePapChainExact")), ("PapCoalesce.java", ("fusedInners", "tryFuseSingle"))):
            t = (REPO / "jvm/compiler/src/ghcjvm/compiler" / f).read_text(encoding="utf-8")
            for m in marks: self.assertIn(m, t)
if __name__ == "__main__": unittest.main()
