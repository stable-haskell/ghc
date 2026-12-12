#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w296-e02): size-tiered specialization/inline budgets.

Regression: flat budgets refused safe shapes -- a small HOF stopped at
4 clones, a 72-node ticked non-recursive worker refused scrutinee-inline
at the old 64-node cap, and a 56-node straight-line wrapper refused at
the old 48-node cap. Fix: small-body clone tier + raised total/HOF/lam/
wrapper budgets (KnownHof), split recursive/non-recursive callee caps
(Constructor), straight-line vs scrutinizing body caps (SmallWrapper).
All existing capture gates (Substitution, freshening, FV-closedness,
Graal-35B, site budgets) unchanged; every output passes JstgVerify.
Positive: 5th small-HOF clone minted; ticked worker inlines+reduces;
straight-line wrapper inlines. Negative: 651-node HOF body, 81-node
straight-line wrapper, and 72-node recursive unroll all still refuse.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
REPO = Path(__file__).resolve().parents[2]
BUILD = REPO / ".build" / "jvm"
OPT = REPO / "jvm/compiler/src/ghcjvm/compiler/opt"
PROBE = r"""
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.*;
import java.util.*;
public final class W296E02Probe {
  static Ident top(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"binding","main","Demo","v",n,null,-1);}
  static Ident loc(String n,int o){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("name",n);m.put("ns","v");m.put("ord",o);return new Ident(ghcjvm.rts.Json.render(m),"binding",null,null,"v",n,null,o);}
  static Ident con(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","data_con");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"data_con","main","Demo","v",n,null,-1);}
  static Binder bd(Ident i){return new Binder(i,List.of(Rep.LIFTED),false);}
  static Closure fun(List<Binder> a,Expr b){return new Closure("reentrant","none",List.of(),List.copyOf(a),b,List.of(Rep.LIFTED),false);}
  static VarArg v(Ident i){return new VarArg(i);}
  static Expr force(Ident i){return new App(i,List.of());}
  static AltType alg(){return new AltType("alg",0,null,Rep.LIFTED);}
  static Doc docOf(List<Item> items){Map<String,Constructor> c=new LinkedHashMap<>();Ident ty=top("Ty");
    for(String n:List.of("Nothing"))c.put(con(n).key(),new Constructor(con(n),ty,0,0,List.of(),null));
    for(String n:List.of("Just"))c.put(con(n).key(),new Constructor(con(n),ty,1,1,List.of(Rep.LIFTED),null));
    return new Doc("main","Demo",List.of(),List.copyOf(items),c,Map.of(),Map.of(),new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
  static BindGroup grp(Ident id,Closure c){return new BindGroup(false,List.of(new Bind(bd(id),c)));}
  static BindGroup grpR(Ident id,Closure c){return new BindGroup(true,List.of(new Bind(bd(id),c)));}
  static Expr ticks(Expr e,int n){for(int i=0;i<n;i++)e=new TickE("tk",e);return e;}
  static void walk(Expr e,java.util.function.Consumer<Expr> w){w.accept(e);
    if(e instanceof CaseE c){walk(c.scrut(),w);for(Alt a:c.alts())walk(a.rhs(),w);}
    else if(e instanceof LetE l){for(Bind b:l.binds())if(b.rhs() instanceof Closure cl)walk(cl.body(),w);walk(l.body(),w);}
    else if(e instanceof TickE t)walk(t.body(),w);}
  static int cases(Expr e){int[] r={0};walk(e,x->{if(x instanceof CaseE)r[0]++;});return r[0];}
  static int appTo(Expr e,String n){int[] r={0};walk(e,x->{if(x instanceof App a&&a.fun().name().equals(n))r[0]++;});return r[0];}
  static Expr bodyOf(Doc d,String name){for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().equals(name)&&b.rhs() instanceof Closure c)return c.body();return null;}
  static int clones(Doc d,String base){int r=0;for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().startsWith(base+"$hofspec"))r++;return r;}
  static Doc run(Doc d,JstgPass p){Doc o=JstgOpt.runPasses(d,List.of(p),new OptCtx(true,4));JstgVerify.verify(o);return o;}
  static Doc hofDoc(int B,int tickN){Ident hof=top("hof"),g=loc("g",B),x=loc("x",B+1);
    List<Item> items=new ArrayList<>();
    for(int i=1;i<=5;i++){Ident f=top("f"+i),fa=loc("fa"+i,B+10+i);items.add(grp(f,fun(List.of(bd(fa)),force(fa))));}
    items.add(grp(hof,fun(List.of(bd(g),bd(x)),ticks(new App(g,List.of(v(x))),tickN))));
    for(int i=1;i<=5;i++){Ident c=top("c"+i),cx=loc("cx"+i,B+20+i);items.add(grp(c,fun(List.of(bd(cx)),new App(hof,List.of(v(top("f"+i)),v(cx))))));}
    return docOf(items);}
  static Doc cspDoc(int B,boolean recBig){Ident go=top("go"),mk=top(recBig?"rec":"mk"),q=loc("q",B),rest=loc("rest",B+1),acc=loc("acc",B+2);
    Ident scr=loc("scr",B+3),p=loc("p",B+4);
    Expr mkBody=recBig?ticks(new CaseE(force(mk),bd(scr),alg(),List.of(new Alt("data",con("Just"),null,List.of(bd(p)),force(p)),new Alt("data",con("Nothing"),null,List.of(),force(q)))),68)
      :ticks(new ConE(con("Just"),List.of(v(q)),List.of()),70);
    Expr goBody=new CaseE(new App(mk,List.of(v(rest))),bd(scr),alg(),List.of(new Alt("data",con("Just"),null,List.of(bd(p)),new App(go,List.of(v(p),v(acc)))),new Alt("data",con("Nothing"),null,List.of(),force(acc))));
    return docOf(List.of(grpR(mk,fun(List.of(bd(q)),mkBody)),grpR(go,fun(List.of(bd(rest),bd(acc)),goBody))));}
  static Doc swiDoc(int B,int tickN){Ident w=top("w"),gg=top("gg"),main=top("main"),q=loc("q",B),y=loc("y",B+1),x=loc("x",B+2);
    BindGroup g1=grp(gg,fun(List.of(bd(y)),force(y)));
    BindGroup g2=grp(w,fun(List.of(bd(q)),ticks(new App(gg,List.of(v(q))),tickN)));
    BindGroup g3=grp(main,fun(List.of(bd(x)),new App(w,List.of(v(x)))));
    return docOf(List.of(g1,g2,g3));}
  public static void main(String[] a){
    Doc o1=run(hofDoc(100,0),new KnownHofSpecializePass());System.out.println("r-hof-clones "+clones(o1,"hof"));
    Doc o2=run(hofDoc(200,650),new KnownHofSpecializePass());System.out.println("n-hof-clones "+clones(o2,"hof"));
    Doc o3=run(cspDoc(300,false),new ConstructorSpecializePass());System.out.println("p-csp-cases "+cases(bodyOf(o3,"go")));
    Doc o4=run(cspDoc(400,true),new ConstructorSpecializePass());System.out.println("n-csp-recapp "+appTo(bodyOf(o4,"go"),"rec"));
    Doc o5=run(swiDoc(500,55),new SmallWrapperInlinePass());System.out.println("p-swi-wcalls "+appTo(bodyOf(o5,"main"),"w"));
    Doc o6=run(swiDoc(600,80),new SmallWrapperInlinePass());System.out.println("n-swi-wcalls "+appTo(bodyOf(o6,"main"),"w"));
    System.out.println("w296e02-probe ok");}
}
"""
EXPECTED={"r-hof-clones":"5","n-hof-clones":"0","p-csp-cases":"1","n-csp-recapp":"1","p-swi-wcalls":"0","n-swi-wcalls":"1"}
class W296OptSpecInlineTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac"):
            raise unittest.SkipTest("needs javac")
        if not (BUILD/"compiler"/"ghcjvm"/"compiler"/"Jstg.class").is_file():
            p=subprocess.run(["make","compiler-build-fast"],cwd=str(REPO),capture_output=True,text=True,timeout=900)
            assert p.returncode==0,(p.stdout+p.stderr)[-2000:]
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w296e02-",dir="/tmp") as td:
            src=Path(td)/"W296E02Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts"),str(BUILD/"validator")]
            classes=cached_javac([src,OPT/"KnownHofSpecializePass.java",OPT/"ConstructorSpecializePass.java",OPT/"SmallWrapperInlinePass.java"],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W296E02Probe"],capture_output=True,text=True,timeout=180,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1500:]+"\n"+out.stdout[-1500:])
        self.assertIn("w296e02-probe ok",out.stdout)
        return dict(l.split(" ",1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items(): self.assertEqual(got.get(k),w,f"{k}: want {w}, legs={got}")
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()),140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]),[])
    def test_guards_present(self):
        kh=(OPT/"KnownHofSpecializePass.java").read_text(encoding="utf-8")
        cs=(OPT/"ConstructorSpecializePass.java").read_text(encoding="utf-8")
        sw=(OPT/"SmallWrapperInlinePass.java").read_text(encoding="utf-8")
        for m in ("cloneCapFor","MAX_CLONES_PER_SMALL_HOF","Substitution"): self.assertIn(m,kh)
        for m in ("MAX_REC_CALLEE_NODES","effectiveCalleeCap","Recursive accumulator scrutinee unroll"): self.assertIn(m,cs)
        for m in ("MAX_BODY_NODES_STRAIGHTLINE","hasCase","Graal-35B"): self.assertIn(m,sw)
        self.assertNotIn("w296e02probe",(kh+cs+sw).lower())
if __name__=="__main__": unittest.main()
