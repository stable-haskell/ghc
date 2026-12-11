#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w290-e03): wide exact-arity dispatch + devirtualization.

Regression: arities 6..8 fell out of the w289 exact tier (5) to the
general fallback, chained/unrolled saturation allocated a record per
site, new combinators (List take/sort/elem family, strict-container
adjust/findWithDefault/splitLookup family, Set lookups, Data.Sequence)
had no canonical evidence, and a TickE between spine lets blocked
multi-level PapCoalesce fusion entirely.
Positive: wide tier (0..8) verdicts are shared cached instances,
allocation-free chained/unrolled predicates match the general deciders
on a swept domain, the new combinators site-gate lane-exact at their
saturated arity, and tick-between-levels spines fuse to one App.
Negative: lane-mismatched/partial sites, lazy-Map and wrong-unit
lookalikes, over-wide verdicts, null/early-saturating chained stages,
and exported/known-fun ticked spines all fail closed (no guess/throw).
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
public final class W290Probe {
  static Ident id(String u,String m,String n){return new Ident(u+"/"+m+"/"+n,"binding",u,m,"v",n,null,0);}
  static String comb(String u,String m,String n){var c=CombinatorSpecializer.knownCombinator(id(u,m,n));if(c==null)return "null";var sb=new StringBuilder().append(c.arity()).append("/");for(var r:c.reps())sb.append(r.name()).append(",");return sb.append(String.join("",c.strictness())).toString();}
  static MethodTypeDesc site(ClassDesc... lanes){List<ClassDesc> p=new ArrayList<>();p.add(ConstantDescs.CD_Object);p.addAll(List.of(lanes));return MethodTypeDesc.of(ConstantDescs.CD_Object,p.toArray(ClassDesc[]::new));}
  static Ident vid(String n){return new Ident(n,"binding",null,null,"v",n,null,0);}
  static Bind pap(String p,String f,boolean tick,boolean exported,String... as){List<Arg> r=new ArrayList<>();for(String a:as)r.add(new VarArg(vid(a)));Expr b=new App(vid(f),r);if(tick)b=new TickE("in-"+p,b);return new Bind(new Binder(vid(p),List.of(Rep.LIFTED),exported),new Closure("non-updatable",null,List.of(),List.of(),b,List.of(),false));}
  static LetE let(Bind b,Expr body){return new LetE(false,false,List.of(b),body);}
  static String fuse(String name,Expr out,Expr orig){if(out==orig)return name+" same";Expr e=out;int ticks=0;while(e instanceof TickE t){ticks++;e=t.body();}return e instanceof App a?name+" "+a.fun().key()+"/"+a.args().size()+"/t"+ticks:"bad";}
  public static void main(String[] z){
    var w=PapSpecializer.decideWideArityPap(7,7,true);
    System.out.println("wide sat="+w.inlineSaturated()+" same="+(PapSpecializer.decideWideArityPap(6,6,true)==PapSpecializer.decideWideArityPap(6,6,true))+" rem="+PapSpecializer.decideWideArityPap(6,8,true).remainingArity()+" over="+PapSpecializer.decideWideArityPap(9,9,true).reason()+" isW="+PapSpecializer.isWideAritySaturated(8,8,true)+"/"+PapSpecializer.isWideAritySaturated(8,8,false)+"/"+PapSpecializer.isWideAritySaturated(9,9,true));
    var ow=PapSpecializer.decideOpaquePapWide(6,8,2);
    System.out.println("opaqueW sat="+ow.inlineSaturated()+" same="+(PapSpecializer.decideOpaquePapWide(5,7,2)==PapSpecializer.decideOpaquePapWide(5,7,2))+" rem="+PapSpecializer.decideOpaquePapWide(1,8,2).remainingArity()+" over="+PapSpecializer.decideOpaquePapWide(7,8,2).inlineSaturated());
    int cm=0,um=0,rm=0;for(int a=-1;a<=9;a++)for(int e=-1;e<=9;e++)for(int s=-1;s<=3;s++)for(int t=-1;t<=3;t++){
      if(PapSpecializer.canInlineSaturatedChainedPapExact(a,e,s,t)!=PapSpecializer.decideChainedOpaquePap(a,e,s,t).inlineSaturated())cm++;
      if(PapSpecializer.canInlineSaturatedUnrolledPapExact(a,e,s,t)!=PapSpecializer.decideUnrolledPap(a,e,s,t).inlineSaturated())um++;
      if(PapSpecializer.remainingChainedPapExact(a,e,s,t)!=PapSpecializer.decideChainedOpaquePap(a,e,s,t).remainingArity())rm++;}
    System.out.println("sweep chainMis="+cm+" unrollMis="+um+" remMis="+rm);
    System.out.println("nullst "+PapSpecializer.canInlineSaturatedChainedPapExact(1,3,(int[])null)+"/"+PapSpecializer.canInlineSaturatedUnrolledPapExact(1,3,(int[])null)+"/"+PapSpecializer.remainingChainedPapExact(1,3,(int[])null)+" early="+PapSpecializer.canInlineSaturatedChainedPapExact(0,3,3,1)+"/"+PapSpecializer.canInlineSaturatedChainedPapExact(0,3,0,3));
    System.out.println("comb1 take="+comb("base","GHC.List","take")+" drop="+comb("base","Data.List","drop")+" splitAt="+comb("base","GHC.List","splitAt")+" elem="+comb("base","GHC.List","elem")+" sort="+comb("base","Data.List","sort")+" nub="+comb("base","GHC.List","nub")+" intercalate="+comb("base","GHC.List","intercalate"));
    System.out.println("comb2 ifwd="+comb("containers","Data.IntMap.Strict","findWithDefault")+" ialter="+comb("containers-0.6","Data.IntMap.Strict","alter")+" malter="+comb("containers","Data.Map.Strict","alter")+" iinsertW="+comb("containers","Data.IntMap.Strict","insertWith")+" keys="+comb("containers","Data.Map.Strict","keys")+" flw="+comb("containers","Data.Map.Strict","fromListWith"));
    System.out.println("comb3 lookupLT="+comb("containers","Data.Set","lookupLT")+" splitMem="+comb("containers","Data.Set","splitMember")+" pset="+comb("containers","Data.Set","powerSet")+" fasc="+comb("containers","Data.Set","fromAscList")+" seqidx="+comb("containers","Data.Sequence","index")+" seqadj="+comb("containers","Data.Sequence","adjust")+" sequpd="+comb("containers","Data.Sequence","update"));
    System.out.println("combneg lazy="+comb("containers","Data.Map","findWithDefault")+" lookup="+comb("base","GHC.List","lookup")+" either="+comb("base","GHC.List","either")+" seqwrongfam="+comb("base","Data.Sequence","index")+" seqghost="+comb("containers","Data.Sequence","ghost")+" mylibtake="+comb("mylib","GHC.List","take"));
    var take=CombinatorSpecializer.knownCombinator(id("base","GHC.List","take"));
    var ifwd=CombinatorSpecializer.knownCombinator(id("containers","Data.IntMap.Strict","findWithDefault"));
    var lk=CombinatorSpecializer.knownCombinator(id("containers","Data.Set","lookupLT"));
    var adj=CombinatorSpecializer.knownCombinator(id("containers","Data.Sequence","adjust"));
    var wl=site(ConstantDescs.CD_long,ConstantDescs.CD_Object);var bl=site(ConstantDescs.CD_Object,ConstantDescs.CD_Object);
    var bw=site(ConstantDescs.CD_Object,ConstantDescs.CD_long,ConstantDescs.CD_Object);var b3=site(ConstantDescs.CD_Object,ConstantDescs.CD_Object,ConstantDescs.CD_Object);
    System.out.println("site takeok="+!CombinatorSpecializer.combinatorSiteBroken(take,2,wl)+" takebox="+CombinatorSpecializer.combinatorSiteBroken(take,2,bl)+" takepart="+CombinatorSpecializer.combinatorSiteBroken(take,1,wl)+" ifwd="+!CombinatorSpecializer.combinatorSiteBroken(ifwd,3,bw)+" lookupLT="+!CombinatorSpecializer.combinatorSiteBroken(lk,3,b3)+" seqadj="+!CombinatorSpecializer.combinatorSiteBroken(adj,3,bw)+" seqadjlane="+CombinatorSpecializer.combinatorSiteBroken(adj,3,wl));
    LetE mid=let(pap("p","f",false,false,"x"),new TickE("mid",let(pap("q","p",false,false,"y"),new App(vid("q"),List.of(new VarArg(vid("z")))))));
    System.out.println(fuse("fuseMid",PapCoalesce.coalesceLets(mid,k->false),null));
    LetE mid2=let(pap("p","f",true,false,"x"),new TickE("mid",let(pap("q","p",true,false,"y"),new App(vid("q"),List.of(new VarArg(vid("z")))))));
    Expr out2=PapCoalesce.coalesceLets(mid2,k->false);
    System.out.println(fuse("fuseMid2",out2,null)+" outer="+(out2 instanceof TickE t?t.tick():"none"));
    LetE expo=let(pap("p","f",false,false,"x"),new TickE("mid",let(pap("q","p",false,true,"y"),new App(vid("q"),List.of(new VarArg(vid("z")))))));
    System.out.println(fuse("expoNeg",PapCoalesce.coalesceLets(expo,k->false),expo));
    LetE known=let(pap("p","f",false,false,"x"),new TickE("mid",let(pap("q","p",false,false,"y"),new App(vid("q"),List.of(new VarArg(vid("z")))))));
    Expr kout=PapCoalesce.coalesceLets(known,k->k.equals("f"));System.out.println("knownNeg "+(kout instanceof LetE kl&&kl.body() instanceof TickE kt&&kt.body() instanceof App ka?kl.binds().get(0).binder().id().key()+"/"+ka.fun().key()+"/"+ka.args().size():"bad"));
  }
}
"""
EXPECTED = {
    "wide": "sat=true same=true rem=2 over=wide-arity-fallback-general-path isW=true/false/false",
    "opaqueW": "sat=true same=true rem=5 over=false",
    "sweep": "chainMis=0 unrollMis=0 remMis=0",
    "nullst": "false/false/-1 early=false/true",
    "comb1": "take=2/INT,LIFTED,SL drop=2/INT,LIFTED,SL splitAt=2/INT,LIFTED,SL elem=3/LIFTED,LIFTED,LIFTED,LLL sort=2/LIFTED,LIFTED,LL nub=2/LIFTED,LIFTED,LL intercalate=2/LIFTED,LIFTED,LL",
    "comb2": "ifwd=3/LIFTED,INT,LIFTED,LSL ialter=3/LIFTED,INT,LIFTED,LSL malter=4/LIFTED,LIFTED,LIFTED,LIFTED,LLSL iinsertW=4/LIFTED,INT,LIFTED,LIFTED,LSSL keys=1/LIFTED,L flw=3/LIFTED,LIFTED,LIFTED,LLS",
    "comb3": "lookupLT=3/LIFTED,LIFTED,LIFTED,LSL splitMem=3/LIFTED,LIFTED,LIFTED,LSL pset=1/LIFTED,L fasc=2/LIFTED,LIFTED,LS seqidx=2/INT,LIFTED,SL seqadj=3/LIFTED,INT,LIFTED,LSL sequpd=3/INT,LIFTED,LIFTED,SLL",
    "combneg": "lazy=null lookup=null either=null seqwrongfam=null seqghost=null mylibtake=null",
    "site": "takeok=true takebox=true takepart=true ifwd=true lookupLT=true seqadj=true seqadjlane=true",
    "fuseMid": "f/3/t1", "fuseMid2": "f/3/t3 outer=mid", "expoNeg": "same", "knownNeg": "p/p/2",
}
class PapDevirtSpecializeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w290-", dir="/tmp") as td:
            src = Path(td) / "W290Probe.java"; src.write_text(PROBE, encoding="utf-8")
            cp = [str(BUILD / "compiler"), str(BUILD / "rts")]; classes = cached_javac([src], classpath=cp)
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([shutil.which("java"), "-cp", os.pathsep.join([str(classes)] + cp), "ghcjvm.compiler.W290Probe"], capture_output=True, text=True, timeout=300, env=env, check=False)
        self.assertEqual(out.returncode, 0, out.stderr[-1500:] + "\n" + out.stdout[-1500:])
        return dict(l.split(" ", 1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got = self._run(); print("\n" + "\n".join(f"{k} {v}" for k, v in sorted(got.items())))
        for k, w in EXPECTED.items(): self.assertEqual(got.get(k), w, f"{k}: want {w}, legs={got}")
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_guards_present(self):
        for f, marks in (("CombinatorSpecializer.java", ("SEQUENCE_COMBINATORS", "findWithDefault", "intSecond")), ("PapSpecializer.java", ("MAX_WIDE_ARITY_SPECIALIZATION", "decideWideArityPap", "canInlineSaturatedChainedPapExact")), ("PapCoalesce.java", ("spineTicks", "tryFuseSingle"))):
            t = (REPO / "jvm/compiler/src/ghcjvm/compiler" / f).read_text(encoding="utf-8")
            for m in marks: self.assertIn(m, t)
if __name__ == "__main__": unittest.main()
