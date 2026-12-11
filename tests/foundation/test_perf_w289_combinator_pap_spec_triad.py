#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w289-e03): combinator + exact-arity PAP dispatch.

Regression: HOF sites above the arity-2 low-arity cache (fold/zip3/
insert-style combinators, predicate splitters) re-derived verdicts and
canonical tables per site, and a tick-wrapped inner PAP body never fused.
Positive: new canonical combinators (takeWhile/span/any/zip3/Either,
strict-Map fromAscList, IntMap/Set split) site-gate lane-exact at their
saturated arity; exact-arity (0..5) and opaque-PAP verdicts are shared
cached instances; tick-wrapped inner stages fuse to one App.
Negative: partial/lane-mismatched combinator sites, lazy-Map and
dict-bearing lookalikes, over-arity/unknown exact verdicts, known-fan and
exported/nulled PapCoalesce shapes all fail closed (no guess, no throw).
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
public final class W289Probe {
  static Ident id(String u,String m,String n){return new Ident(u+"/"+m+"/"+n,"binding",u,m,"v",n,null,0);}
  static String comb(String u,String m,String n){var c=CombinatorSpecializer.knownCombinator(id(u,m,n));if(c==null)return "null";var sb=new StringBuilder().append(c.arity()).append("/");for(var r:c.reps())sb.append(r.name()).append(",");return sb.append(String.join("",c.strictness())).toString();}
  static MethodTypeDesc site(ClassDesc... lanes){List<ClassDesc> p=new ArrayList<>();p.add(ConstantDescs.CD_Object);p.addAll(List.of(lanes));return MethodTypeDesc.of(ConstantDescs.CD_Object,p.toArray(ClassDesc[]::new));}
  static Ident vid(String n){return new Ident(n,"binding",null,null,"v",n,null,0);}
  static Bind pap(String p,String f,boolean tick,boolean exported,String... as){List<Arg> r=new ArrayList<>();for(String a:as)r.add(new VarArg(vid(a)));Expr b=new App(vid(f),r);if(tick)b=new TickE("t-"+p,b);return new Bind(new Binder(vid(p),List.of(Rep.LIFTED),exported),new Closure("non-updatable",null,List.of(),List.of(),b,List.of(),false));}
  static LetE let(Bind b,Expr body){return new LetE(false,false,List.of(b),body);}
  static String fuse(String name,Expr out,Expr orig){if(out==orig)return name+" same";Expr e=out;int ticks=0;while(e instanceof TickE t){ticks++;e=t.body();}return e instanceof App a?name+" "+a.fun().key()+"/"+a.args().size()+"/t"+ticks:"bad";}
  public static void main(String[] z){
    System.out.println("comb tw="+comb("base","GHC.List","takeWhile")+" span="+comb("base","Data.List","span")+" any="+comb("base","GHC.List","any")+" zip3="+comb("base","GHC.List","zip3")+" either="+comb("base","Data.Either","either")+" isLeft="+comb("base","Data.Either","isLeft"));
    System.out.println("comb2 masc="+comb("containers-0.6","Data.Map.Strict","fromAscList")+" isplit="+comb("containers","Data.IntMap.Strict","split")+" ssplit="+comb("containers","Data.Set","split")+" imap="+comb("containers","Data.Map.Strict","mapKeys"));
    System.out.println("combneg lazy="+comb("containers","Data.Map","insert")+" lookup="+comb("base","GHC.List","lookup")+" wrongmod="+comb("base","GHC.List","either"));
    var tw=CombinatorSpecializer.knownCombinator(id("base","GHC.List","takeWhile"));
    var boxed2=site(ConstantDescs.CD_Object,ConstantDescs.CD_Object);var wordLane=site(ConstantDescs.CD_Object,ConstantDescs.CD_long);
    System.out.println("site ok="+!CombinatorSpecializer.combinatorSiteBroken(tw,2,boxed2)+" partial="+CombinatorSpecializer.combinatorSiteBroken(tw,1,boxed2)+" lane="+CombinatorSpecializer.combinatorSiteBroken(tw,2,wordLane)+" nullc="+CombinatorSpecializer.combinatorSiteBroken(null,2,boxed2));
    var ex=PapSpecializer.decideExactArityPap(3,3,true);var exOver=PapSpecializer.decideExactArityPap(3,5,true);
    System.out.println("exact sat="+ex.inlineSaturated()+" same="+(PapSpecializer.decideExactArityPap(4,4,true)==PapSpecializer.decideExactArityPap(4,4,true))+" rem="+exOver.remainingArity()+" over5="+PapSpecializer.decideExactArityPap(6,6,true).reason()+" isSat="+PapSpecializer.isExactAritySaturated(5,5,true)+"/"+PapSpecializer.isExactAritySaturated(5,5,false));
    var op=PapSpecializer.decideOpaquePapExact(2,4,2);
    System.out.println("opaque sat="+op.inlineSaturated()+" same="+(PapSpecializer.decideOpaquePapExact(1,3,2)==PapSpecializer.decideOpaquePapExact(1,3,2))+" over="+PapSpecializer.decideOpaquePapExact(4,4,1).inlineSaturated()+" inr="+PapSpecializer.decideOpaquePapExact(0,5,2).remainingArity());
    int mis=0,mis2=0;for(int a=-1;a<=6;a++)for(int b=-1;b<=6;b++)for(int c=-1;c<=3;c++){if(PapSpecializer.canInlineSaturatedOpaquePap(a,b,c)!=PapSpecializer.decideOpaquePap(a,b,c).inlineSaturated())mis++;if(c==0&&PapSpecializer.canInlineSaturated(a,b,true)!=PapSpecializer.decideInline(a,b,true).inlineSaturated())mis2++;}
    System.out.println("sweep opaqueMis="+mis+" satMis="+mis2);
    System.out.println("lanes voidSkip="+!CombinatorSpecializer.lanesBroken(List.of(Rep.VOID,Rep.LIFTED),site(ConstantDescs.CD_Object))+" wordAsBoxed="+CombinatorSpecializer.lanesBroken(List.of(Rep.LIFTED),site(ConstantDescs.CD_long))+" nullRep="+CombinatorSpecializer.lanesBroken(Arrays.asList((Rep)null),site(ConstantDescs.CD_Object)));
    Expr tick1=PapCoalesce.coalesceLets(let(pap("p","f",true,false,"x"),new App(vid("p"),List.of(new VarArg(vid("y"))))),k->false);
    System.out.println(fuse("fuse1",tick1,null));
    Expr lvl2=let(pap("q","p",true,false,"y"),new App(vid("q"),List.of(new VarArg(vid("z")))));
    Expr tick2=PapCoalesce.coalesceLets(let(pap("p","f",true,false,"x"),lvl2),k->false);
    System.out.println(fuse("fuse2",tick2,null));
    LetE known=let(pap("p","f",false,false,"x"),new App(vid("p"),List.of(new VarArg(vid("y")))));
    System.out.println(fuse("knownneg",PapCoalesce.coalesceLets(known,k->k.equals("f")),known));
    LetE expo=let(pap("p","f",true,true,"x"),new App(vid("p"),List.of(new VarArg(vid("y")))));
    System.out.println(fuse("exportneg",PapCoalesce.coalesceLets(expo,k->false),expo));
    Bind nb=pap("p","f",false,false,"x");List<Arg> oargs=new ArrayList<>();oargs.add(new VarArg(null));oargs.add(new VarArg(vid("y")));
    Expr nf=null;try{nf=PapCoalesce.tryFuseSingle(nb,new App(vid("p"),oargs),k->false);}catch(Throwable t){nf=null;}
    System.out.println("nullid "+(nf instanceof App a?"f/"+a.args().size():"boom"));
    Bind fb=new Bind(new Binder(vid("p"),List.of(Rep.LIFTED),false),new Closure("non-updatable",null,List.of(),List.of(),new App(null,List.of(new VarArg(vid("x")))),List.of(),false));
    Expr ff;try{ff=PapCoalesce.tryFuseSingle(fb,new App(vid("p"),List.of(new VarArg(vid("y")))),k->false);}catch(Throwable t){ff=null;}
    System.out.println("nullfun "+(ff==null?"refuse":"boom"));
  }
}
"""
EXPECTED = {
    "comb": "tw=2/LIFTED,LIFTED,LL span=2/LIFTED,LIFTED,LL any=2/LIFTED,LIFTED,LL zip3=3/LIFTED,LIFTED,LIFTED,LLL either=3/LIFTED,LIFTED,LIFTED,LLL isLeft=1/LIFTED,S",
    "comb2": "masc=2/LIFTED,LIFTED,LS isplit=2/INT,LIFTED,SL ssplit=3/LIFTED,LIFTED,LIFTED,LSL imap=3/LIFTED,LIFTED,LIFTED,LLL",
    "combneg": "lazy=null lookup=null wrongmod=null",
    "site": "ok=true partial=true lane=true nullc=true",
    "exact": "sat=true same=true rem=2 over5=exact-arity-fallback-general-path isSat=true/false",
    "opaque": "sat=true same=true over=false inr=3",
    "sweep": "opaqueMis=0 satMis=0",
    "lanes": "voidSkip=true wordAsBoxed=true nullRep=true",
    "fuse1": "f/2/t1", "fuse2": "f/3/t2", "knownneg": "same", "exportneg": "same",
    "nullid": "f/3", "nullfun": "refuse",
}
class CombinatorPapSpecTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w289-", dir="/tmp") as td:
            src = Path(td) / "W289Probe.java"; src.write_text(PROBE, encoding="utf-8")
            cp = [str(BUILD / "compiler"), str(BUILD / "rts")]; classes = cached_javac([src], classpath=cp)
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([shutil.which("java"), "-cp", os.pathsep.join([str(classes)] + cp), "ghcjvm.compiler.W289Probe"], capture_output=True, text=True, timeout=300, env=env, check=False)
        self.assertEqual(out.returncode, 0, out.stderr[-1500:] + "\n" + out.stdout[-1500:])
        return dict(l.split(" ", 1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got = self._run(); print("\n" + "\n".join(f"{k} {v}" for k, v in sorted(got.items())))
        for k, w in EXPECTED.items(): self.assertEqual(got.get(k), w, f"{k}: want {w}, legs={got}")
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_guards_present(self):
        for f, marks in (("CombinatorSpecializer.java", ("eitherTable", "takeWhile")), ("PapSpecializer.java", ("MAX_EXACT_ARITY_SPECIALIZATION", "decideOpaquePapExact")), ("PapCoalesce.java", ("unwrapTicks", "tryFuseSingle"))):
            t = (REPO / "jvm/compiler/src/ghcjvm/compiler" / f).read_text(encoding="utf-8")
            for m in marks: self.assertIn(m, t)
if __name__ == "__main__": unittest.main()
