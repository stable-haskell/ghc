#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w286-p03): KnownHof exact free-variable closures.

Regression (live '$w$sreadNumber2$hofspec61: free variable n#0 of function
value $w$sreadNumber2_sat#2 is not in scope'): a lambda argument whose
nested satellite captures an outer local only through its free list was
invisible to collectUsedKeys, so the local was never carried into the
clone and specialization declined (or minted with an uncaptured free
entry). Fix: nested free entries count as captures, and makeClone
recomputes every nested closure's free list exactly at mint time,
declining when a needed local is not in scope at its let point.
Positive: Read-shaped sat self-call clone carries the lambda local and
keeps the kept formal in the satellite's exact free list.
Negative: a satellite body referencing a ghost local bound nowhere in
the clone declines cleanly (no clone minted).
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
public final class W286Probe {
  static Ident top(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"binding","main","Demo","v",n,null,-1);}
  static Ident loc(String n,int o){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("name",n);m.put("ns","v");m.put("ord",o);return new Ident(ghcjvm.rts.Json.render(m),"binding",null,null,"v",n,null,o);}
  static Ident con(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","data_con");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"data_con","main","Demo","v",n,null,-1);}
  static Binder bd(Ident i){return new Binder(i,List.of(Rep.LIFTED),false);}
  static Closure fun(List<Binder> a,Expr b){return new Closure("reentrant","none",List.of(),List.copyOf(a),b,List.of(Rep.LIFTED),false);}
  static Closure funF(List<Binder> a,Expr b,List<Ident> f){return new Closure("reentrant","none",List.copyOf(f),List.copyOf(a),b,List.of(Rep.LIFTED),false);}
  static VarArg v(Ident i){return new VarArg(i);}
  static Expr force(Ident i){return new App(i,List.of());}
  static AltType alg(){return new AltType("alg",0,null,Rep.LIFTED);}
  static Doc docOf(List<Item> items){Map<String,Constructor> c=new LinkedHashMap<>();Ident ty=top("Ty");
    c.put(con("Nil").key(),new Constructor(con("Nil"),ty,0,0,List.of(),"boxed"));
    c.put(con("Cons").key(),new Constructor(con("Cons"),ty,1,2,List.of(Rep.LIFTED,Rep.LIFTED),"boxed"));
    return new Doc("main","Demo",List.of(),List.copyOf(items),c,Map.of(),Map.of(),new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
  static BindGroup grp(Ident id,Closure c){return new BindGroup(false,List.of(new Bind(bd(id),c)));}
  static Closure step(Ident a,Ident b){return fun(List.of(bd(a),bd(b)),new App(a,List.of(v(b))));}
  static boolean hasClone(Doc d,String base){for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().startsWith(base+"$hofspec"))return true;return false;}
  static String satFree(Doc d,String satName){String[] out={""};
    for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().contains("$hofspec"))walkSat(b.rhs(),satName,out);
    return out[0];}
  static void walkSat(Rhs r,String n,String[] out){if(r instanceof Closure c)walkSatE(c.body(),n,out);}
  static void walkSatE(Expr e,String n,String[] out){
    if(e instanceof LetE l){for(Bind b:l.binds()){if(b.binder().id().name().equals(n)&&b.rhs() instanceof Closure c){List<String> ns=new ArrayList<>();for(Ident f:c.free())ns.add(f.name());Collections.sort(ns);out[0]=String.join(",",ns);}if(b.rhs() instanceof Closure c)walkSatE(c.body(),n,out);}walkSatE(l.body(),n,out);}
    else if(e instanceof CaseE c){walkSatE(c.scrut(),n,out);for(Alt a:c.alts())walkSatE(a.rhs(),n,out);}
    else if(e instanceof TickE t)walkSatE(t.body(),n,out);}
  static Set<String> tops(Doc d){Set<String> s=new HashSet<>();for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())s.add(b.binder().id().key());return s;}
  static String audit(Doc d){Set<String> t=tops(d);for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.rhs() instanceof Closure c){
    Set<String> sc=new HashSet<>();for(Binder a:c.args())sc.add(a.id().key());for(Ident f:c.free())sc.add(f.key());
    String r=auditE(c.body(),sc,t,b.binder().id().name());if(r!=null)return r;}return "ok";}
  static String auditE(Expr e,Set<String> sc,Set<String> t,String w){
    if(e instanceof App a){if(a.fun().isLocal()&&!sc.contains(a.fun().key())&&!t.contains(a.fun().key()))return w+" fun "+a.fun().name();
      for(Arg ar:a.args())if(ar instanceof VarArg vr&&vr.id().isLocal()&&!sc.contains(vr.id().key())&&!t.contains(vr.id().key()))return w+" arg "+vr.id().name();return null;}
    if(e instanceof ConE ce){for(Arg ar:ce.args())if(ar instanceof VarArg vr&&vr.id().isLocal()&&!sc.contains(vr.id().key()))return w+" con "+vr.id().name();return null;}
    if(e instanceof OpE o){for(Arg ar:o.args())if(ar instanceof VarArg vr&&vr.id().isLocal()&&!sc.contains(vr.id().key()))return w+" op "+vr.id().name();return null;}
    if(e instanceof LitE)return null;
    if(e instanceof CaseE c){String r=auditE(c.scrut(),sc,t,w);if(r!=null)return r;Set<String> s2=new HashSet<>(sc);s2.add(c.binder().id().key());
      for(Alt a:c.alts()){Set<String> s3=new HashSet<>(s2);for(Binder b:a.binders())s3.add(b.id().key());r=auditE(a.rhs(),s3,t,w);if(r!=null)return r;}return null;}
    if(e instanceof LetE l){Set<String> grp=new HashSet<>();for(Bind b:l.binds())grp.add(b.binder().id().key());
      Set<String> rhs=new HashSet<>(sc);if(l.rec())rhs.addAll(grp);
      for(Bind b:l.binds()){if(b.rhs() instanceof Closure cl){
        for(Ident f:cl.free())if(f.isLocal()&&!rhs.contains(f.key()))return w+" free "+f.name()+" of "+b.binder().id().name();
        Set<String> inner=new HashSet<>();for(Binder a:cl.args())inner.add(a.id().key());for(Ident f:cl.free())inner.add(f.key());if(l.rec())inner.addAll(grp);
        String r=auditE(cl.body(),inner,t,b.binder().id().name());if(r!=null)return r;}
        else if(b.rhs() instanceof ConRhs cr){for(Arg ar:cr.args())if(ar instanceof VarArg vr&&vr.id().isLocal()&&!rhs.contains(vr.id().key()))return w+" conrhs "+vr.id().name();}
        if(!l.rec())rhs.add(b.binder().id().key());}
      return auditE(l.body(),rhs,t,w);}
    if(e instanceof TickE tk)return auditE(tk.body(),sc,t,w);
    return null;}
  static Doc run(Doc d,boolean lint){return new KnownHofSpecializePass().apply(new OptCtx(lint,4),d);}
  static void leg(String name,Doc d,String base){Doc out=run(d,true);JstgVerify.verify(out);
    System.out.println(name+" clone="+hasClone(out,base)+" audit="+audit(out)+" satfree="+satFree(out,"$w$sreadNumber2_sat#2"));}
  static Doc shapeR(){int B=300;Ident F=top("sf"),hof=top("hof"),caller=top("cc");
    Ident g=loc("g",B),hx=loc("hx",B+1),sat=loc("sat",B+2),y=loc("y",B+3),lf=loc("lf",B+4),a=loc("a",B+5),E=loc("E",B+6),b=loc("b",B+7),sat2=loc("$w$sreadNumber2_sat#2",B+8),c=loc("c",B+9),m=loc("n#0",B+10),cx=loc("cx",B+11),fa=loc("fa",B+20),fb=loc("fb",B+21);
    Closure sat2C=funF(List.of(bd(c)),new App(F,List.of(v(c))),List.of(m));
    Expr ebody=new LetE(false,false,List.of(new Bind(bd(sat2),sat2C)),new App(sat2,List.of(v(b))));
    Closure EC=funF(List.of(bd(b)),ebody,List.of(m));
    Closure lfC=funF(List.of(bd(a)),new LetE(false,false,List.of(new Bind(bd(E),EC)),new App(E,List.of(v(a)))),List.of(m));
    Closure satC=funF(List.of(bd(y)),new App(g,List.of(v(y))),List.of(g));
    Expr hofbody=new LetE(false,false,List.of(new Bind(bd(sat),satC)),new App(sat,List.of(v(hx))));
    Expr callerBody=new LetE(false,false,List.of(new Bind(bd(lf),lfC)),new App(hof,List.of(v(lf),v(cx))));
    return docOf(List.of(grp(F,step(fa,fb)),grp(hof,fun(List.of(bd(g),bd(hx)),hofbody)),grp(caller,fun(List.of(bd(m),bd(cx)),callerBody))));}
  static Doc shapeP(){int B=100;Ident F=top("sf"),hof=top("sreadNumber2"),caller=top("ac");
    Ident g=loc("g",B),n=loc("n#0",B+1),ss=loc("ss",B+2),scr=loc("scr",B+3),x=loc("x",B+4),xs=loc("xs",B+5),sat=loc("$w$sreadNumber2_sat#2",B+6),acc=loc("acc",B+7),fa=loc("fa",B+8),fb=loc("fb",B+9),lf=loc("lf",B+10),a=loc("a",B+11),m=loc("m#0",B+12),cu=loc("cu",B+13),cv=loc("cv",B+14);
    Closure satC=funF(List.of(bd(acc)),new App(hof,List.of(v(g),v(n),v(xs))),List.of(g,n,xs));
    Expr arm=new LetE(false,false,List.of(new Bind(bd(sat),satC)),new App(sat,List.of(v(n))));
    Expr body=new CaseE(force(ss),bd(scr),alg(),List.of(new Alt("data",con("Nil"),null,List.of(),force(n)),new Alt("data",con("Cons"),null,List.of(bd(x),bd(xs)),arm)));
    Closure lfC=funF(List.of(bd(a)),new App(F,List.of(v(a),v(m))),List.of(m));
    Expr callerBody=new LetE(false,false,List.of(new Bind(bd(lf),lfC)),new App(hof,List.of(v(lf),v(cu),v(cv))));
    return docOf(List.of(grp(F,step(fa,fb)),grp(hof,fun(List.of(bd(g),bd(n),bd(ss)),body)),grp(caller,fun(List.of(bd(m),bd(cu),bd(cv)),callerBody))));}
  static Doc shapeN(){int B=600;Ident F=top("sf"),hof=top("nhof"),caller=top("nc");
    Ident g=loc("g",B),hx=loc("hx",B+1),sat=loc("$w$sreadNumber2_sat#2",B+2),y=loc("y",B+3),ghost=loc("n#0",B+4),cx=loc("cx",B+5),fa=loc("fa",B+6),fb=loc("fb",B+7);
    Closure satC=funF(List.of(bd(y)),new App(F,List.of(v(ghost),v(y))),List.of(ghost));
    Expr hofbody=new LetE(false,false,List.of(new Bind(bd(sat),satC)),new App(sat,List.of(v(hx))));
    Expr callerBody=new App(hof,List.of(v(F),v(cx)));
    return docOf(List.of(grp(F,step(fa,fb)),grp(hof,fun(List.of(bd(g),bd(hx)),hofbody)),grp(caller,fun(List.of(bd(cx)),callerBody))));}
  public static void main(String[] a){leg("r-freeonly",shapeR(),"hof");leg("p-sat-selfcall",shapeP(),"sreadNumber2");
    Doc nout=run(shapeN(),false);System.out.println("n-ghost clone="+hasClone(nout,"nhof"));
    System.out.println("w286-probe ok");}
}
"""
EXPECTED={"r-freeonly":"clone=true audit=ok","p-sat-selfcall":"clone=true audit=ok satfree=m#0,n#0,xs","n-ghost":"clone=false"}
class W286HofExactFvTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir() or not (BUILD/"rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w286-",dir="/tmp") as td:
            src=Path(td)/"W286Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts"),str(BUILD/"validator")]
            classes=cached_javac([src,OPT/"KnownHofSpecializePass.java"],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W286Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:])
        self.assertIn("w286-probe ok",out.stdout)
        return out.stdout
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items():
            line=next((l for l in got.splitlines() if l.startswith(k+" ")),"")
            self.assertIn(w,line,f"{k}: want {w!r}, line={line!r}, all={got}")
    def test_guards_present(self):
        kh=(OPT/"KnownHofSpecializePass.java").read_text(encoding="utf-8")
        for m in ("Exact clone free-variable closures","exactCloneFrees","nested closure's free entries are captures","sreadNumber2_sat#2"):
            self.assertIn(m,kh)
if __name__=="__main__": unittest.main()
