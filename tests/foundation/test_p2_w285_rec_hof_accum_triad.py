#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w285-s2c): recursive tree/list HOF accumulators.

Regression: a recursive HOF sharing a multi-bind rec group with a sibling
was never indexed by KnownHofSpecializePass (single-bind gate), and
ConstructorSpecializePass refused every recursive scrutinee callee, so
recursive accumulator loops got neither clone threading nor scrutinee
unroll. Fix: index every function bind in any group (wrapper gate still
singleNonRec); mint clones only under strict JstgVerify Rule-3 top-level
FV closedness (dangling keys refuse, stale free entries scrubbed); unroll
a recursive scrutinee callee once iff FV-closed, case-bearing, in budget.
Positive: multi-bind list-fold and tree-map clones thread self-calls;
FV-closed recursive accumulator unrolls in scrutinee position.
Negative: a clone body referencing an unknown top key mints no clone; a
recursive callee with a dangling free key never unrolls. All positive
legs run lint-on (JstgVerify input+output green).
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
REPO = Path(__file__).resolve().parents[2]
BUILD = REPO / ".build" / "jvm"
OPT = REPO / "jvm/compiler/src/ghcjvm/compiler/opt"
PROBE = r"""
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.*;
import java.util.*;
public final class W285Probe {
  static Ident top(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"binding","main","Demo","v",n,null,-1);}
  static Ident loc(String n,int o){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("name",n);m.put("ns","v");m.put("ord",o);return new Ident(ghcjvm.rts.Json.render(m),"binding",null,null,"v",n,null,o);}
  static Ident con(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","data_con");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"data_con","main","Demo","v",n,null,-1);}
  static Binder bd(Ident i){return new Binder(i,List.of(Rep.LIFTED),false);}
  static Closure fun(List<Binder> a,Expr b){return new Closure("reentrant","none",List.of(),List.copyOf(a),b,List.of(Rep.LIFTED),false);}
  static Closure thunk(Expr b,List<Ident> f){return new Closure("updatable","none",List.copyOf(f),List.of(),b,List.of(Rep.LIFTED),false);}
  static VarArg v(Ident i){return new VarArg(i);}
  static Expr force(Ident i){return new App(i,List.of());}
  static AltType alg(){return new AltType("alg",0,null,Rep.LIFTED);}
  static Doc docOf(List<Item> items){Map<String,Constructor> c=new LinkedHashMap<>();Ident ty=top("Ty");
    c.put(con("Nil").key(),new Constructor(con("Nil"),ty,0,0,List.of(),"boxed"));
    c.put(con("Cons").key(),new Constructor(con("Cons"),ty,1,2,List.of(Rep.LIFTED,Rep.LIFTED),"boxed"));
    c.put(con("Leaf").key(),new Constructor(con("Leaf"),ty,0,0,List.of(),"boxed"));
    c.put(con("Node").key(),new Constructor(con("Node"),ty,1,4,List.of(Rep.LIFTED,Rep.LIFTED,Rep.LIFTED,Rep.LIFTED),"boxed"));
    return new Doc("main","Demo",List.of(),List.copyOf(items),c,Map.of(),Map.of(),new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
  static BindGroup grp(Ident id,Closure c){return new BindGroup(false,List.of(new Bind(bd(id),c)));}
  static Closure step(Ident a,Ident b){return fun(List.of(bd(a),bd(b)),new App(a,List.of(v(b))));}
  static String cloneInfo(Doc d,String prefix){String ck=null;int ar=-1;
    for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().startsWith(prefix)&&b.rhs() instanceof Closure c){ck=b.binder().id().key();ar=c.args().size();}
    if(ck==null)return "none";boolean[] hit={false};final String fck=ck;final int far=ar;
    for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().startsWith(prefix)&&b.rhs() instanceof Closure c)walk(c.body(),e->{if(e instanceof App a&&a.fun().key().equals(fck)&&a.args().size()==far)hit[0]=true;});
    return ar+":"+hit[0];}
  static void walk(Expr e,java.util.function.Consumer<Expr> w){w.accept(e);
    if(e instanceof CaseE c){walk(c.scrut(),w);for(Alt a:c.alts())walk(a.rhs(),w);}
    else if(e instanceof LetE l){for(Bind b:l.binds())if(b.rhs() instanceof Closure cl)walk(cl.body(),w);walk(l.body(),w);}
    else if(e instanceof TickE t)walk(t.body(),w);}
  static Doc run(Doc d,boolean lint,OptCtx[] box){OptCtx ctx=new OptCtx(lint,4);box[0]=ctx;
    return JstgOpt.runPasses(d,List.of(new KnownHofSpecializePass(),new ConstructorSpecializePass()),ctx);}
  static void foldrMG(){int B=100;Ident F=top("sf"),hof=top("fr"),caller=top("sc"),aux=top("saux");
    Ident fa=loc("fa",B),fb=loc("fb",B+1),f=loc("f",B+2),z=loc("z",B+3),xs=loc("xs",B+4),scr=loc("scr",B+5),x=loc("x",B+6),xs2=loc("xs2",B+7),t=loc("t",B+8),q=loc("q",B+9);
    Expr arm=new LetE(false,false,List.of(new Bind(bd(t),thunk(new App(hof,List.of(v(f),v(z),v(xs2))),List.of(f,z,xs2)))),new App(f,List.of(v(x),v(t))));
    Expr body=new CaseE(force(xs),bd(scr),alg(),List.of(new Alt("data",con("Nil"),null,List.of(),force(z)),new Alt("data",con("Cons"),null,List.of(bd(x),bd(xs2)),arm)));
    Ident cz=loc("cz",B+10),cxs=loc("cxs",B+11);
    Doc d=docOf(List.of(grp(F,step(fa,fb)),new BindGroup(true,List.of(new Bind(bd(hof),fun(List.of(bd(f),bd(z),bd(xs)),body)),new Bind(bd(aux),fun(List.of(bd(q)),force(q))))),grp(caller,fun(List.of(bd(cz),bd(cxs)),new App(hof,List.of(v(F),v(cz),v(cxs)))))));
    OptCtx[] box=new OptCtx[1];Doc out=run(d,true,box);JstgVerify.verify(out);
    System.out.println("p-foldr "+cloneInfo(out,"fr$hofspec"));System.out.println("p-foldr-rewrites "+(box[0].statsFor(KnownHofSpecializePass.NAME).rewrittenSites()>0));}
  static void treeMap(){int B=200;Ident F=top("tf"),hof=top("tm"),caller=top("tc");
    Ident fa=loc("fa",B),fb=loc("fb",B+1),f=loc("f",B+2),tr=loc("tr",B+3),scr=loc("scr",B+4),c=loc("c",B+5),l=loc("l",B+6),val=loc("val",B+7),r=loc("r",B+8),ml=loc("ml",B+9),mv=loc("mv",B+10),mr=loc("mr",B+11),ct=loc("ct",B+12);
    Expr node=new LetE(false,false,List.of(new Bind(bd(ml),thunk(new App(hof,List.of(v(f),v(l))),List.of(f,l)))),new LetE(false,false,List.of(new Bind(bd(mv),thunk(new App(f,List.of(v(val))),List.of(f,val)))),new LetE(false,false,List.of(new Bind(bd(mr),thunk(new App(hof,List.of(v(f),v(r))),List.of(f,r)))),new ConE(con("Node"),List.of(v(c),v(ml),v(mv),v(mr)),List.of(List.of(Rep.LIFTED),List.of(Rep.LIFTED),List.of(Rep.LIFTED),List.of(Rep.LIFTED))))));
    Expr body=new CaseE(force(tr),bd(scr),alg(),List.of(new Alt("data",con("Leaf"),null,List.of(),new ConE(con("Leaf"),List.of(),List.of())),new Alt("data",con("Node"),null,List.of(bd(c),bd(l),bd(val),bd(r)),node)));
    Doc d=docOf(List.of(grp(F,step(fa,fb)),new BindGroup(true,List.of(new Bind(bd(hof),fun(List.of(bd(f),bd(tr)),body)))),grp(caller,fun(List.of(bd(ct)),new App(hof,List.of(v(F),v(ct)))))));
    Doc out=run(d,true,new OptCtx[1]);JstgVerify.verify(out);System.out.println("p-tree "+cloneInfo(out,"tm$hofspec"));}
  static Doc scrutDoc(int B,boolean dangling){Ident go=top("sgo"),caller=top("sc2");
    Ident acc=loc("acc",B),xs=loc("xs",B+1),scr=loc("scr",B+2),x=loc("x",B+3),xs2=loc("xs2",B+4),a1=loc("a1",B+5),cb=loc("cb",B+6),h=loc("h",B+7),tl=loc("tl",B+8),cacc=loc("cacc",B+9),cxs=loc("cxs",B+10),dgl=loc("dgl",B+11);
    Expr stepE=dangling?force(dgl):new App(go,List.of(v(a1),v(xs2)));
    Expr body=new CaseE(force(xs),bd(scr),alg(),List.of(new Alt("data",con("Nil"),null,List.of(),force(acc)),new Alt("data",con("Cons"),null,List.of(bd(x),bd(xs2)),new LetE(false,false,List.of(new Bind(bd(a1),new ConRhs("none",con("Cons"),List.of(v(x),v(acc)),List.of()))),stepE))));
    Expr cbody=new CaseE(new App(go,List.of(v(cacc),v(cxs))),bd(cb),alg(),List.of(new Alt("data",con("Nil"),null,List.of(),force(cacc)),new Alt("data",con("Cons"),null,List.of(bd(h),bd(tl)),force(h))));
    return docOf(List.of(new BindGroup(true,List.of(new Bind(bd(go),fun(List.of(bd(acc),bd(xs)),body)))) ,grp(caller,fun(List.of(bd(cacc),bd(cxs)),cbody))));}
  static void scrut(){OptCtx[] box=new OptCtx[1];Doc out=run(scrutDoc(300,false),true,box);JstgVerify.verify(out);
    long n=box[0].statsFor(ConstructorSpecializePass.NAME).counters().getOrDefault("rewrote/scrutinee-inline",0L);
    System.out.println("p-scrut-unroll "+(n>0));}
  static void negUnknown(){int B=400;Ident F=top("nf"),hof=top("nh"),caller=top("nc"),ghost=top("ghost");
    Ident fa=loc("fa",B),fb=loc("fb",B+1),f=loc("f",B+2),x=loc("x",B+3),cx=loc("cx",B+4);
    Doc d=docOf(List.of(grp(F,step(fa,fb)),grp(hof,fun(List.of(bd(f),bd(x)),new App(ghost,List.of(v(x))))),grp(caller,fun(List.of(bd(cx)),new App(hof,List.of(v(F),v(cx)))))));
    OptCtx[] box=new OptCtx[1];Doc out=run(d,false,box);
    System.out.println("n-unknown-fv "+cloneInfo(out,"nh$hofspec"));System.out.println("n-unknown-rewrites "+box[0].statsFor(KnownHofSpecializePass.NAME).rewrittenSites());}
  static void negDangling(){OptCtx ctx=new OptCtx(false,4);
    JstgOpt.runPasses(scrutDoc(500,true),List.of(new ConstructorSpecializePass()),ctx);
    System.out.println("n-dangling-unroll "+ctx.statsFor(ConstructorSpecializePass.NAME).counters().getOrDefault("rewrote/scrutinee-inline",0L));}
  public static void main(String[] a){foldrMG();treeMap();scrut();negUnknown();negDangling();System.out.println("w285-probe ok");}
}
"""
EXPECTED={"p-foldr":"2:true","p-foldr-rewrites":"true","p-tree":"1:true",
"p-scrut-unroll":"true","n-unknown-fv":"none","n-unknown-rewrites":"0","n-dangling-unroll":"0"}
class W285RecHofAccumTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir() or not (BUILD/"rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w285-",dir="/tmp") as td:
            src=Path(td)/"W285Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts"),str(BUILD/"validator")]
            classes=cached_javac([src,OPT/"KnownHofSpecializePass.java",OPT/"ConstructorSpecializePass.java"],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W285Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:])
        self.assertIn("w285-probe ok",out.stdout)
        return dict(l.split(" ",1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items(): self.assertEqual(got.get(k),w,f"{k}: want {w}, legs={got}")
    def test_guards_present(self):
        kh=(OPT/"KnownHofSpecializePass.java").read_text(encoding="utf-8")
        cs=(OPT/"ConstructorSpecializePass.java").read_text(encoding="utf-8")
        for m in ("collectDanglingRefs","Recursive group HOF indexing","Strict clone FV closedness"): self.assertIn(m,kh)
        for m in ("fvClosed","containsCase","MAX_REC_UNROLLS","Recursive accumulator scrutinee unroll"): self.assertIn(m,cs)
        self.assertNotIn("rb-tree-map",(kh+cs).lower())
if __name__=="__main__": unittest.main()
