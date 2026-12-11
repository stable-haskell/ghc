#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w288-p02): KnownHof satellite FV allocation scope.

Regression (live '$w$sreadNumber2$hofspec87: free variable n#0 of function
value $w$sreadNumber2_sat#2 is not in scope'): sequential non-rec let scope
let a shadowed sibling hide the outer local a satellite captures, so the
enclosing closure never captured it; lexical-only admission also took
callee-only known-function siblings as locals Codegen never binds.
Fix: verifier let discipline plus allocation-available= admission at the
let point, declining deterministically when unavailable.
Positive: deep Read nesting and kept-formal capture clone. Negative: ghost capture declines.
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
public final class W288Probe {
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
    c.put(con("Nil").key(),new Constructor(con("Nil"),ty,0,0,List.of(),"boxed"));     c.put(con("Cons").key(),new Constructor(con("Cons"),ty,1,2,List.of(Rep.LIFTED,Rep.LIFTED),"boxed")); return new Doc("main","Demo",List.of(),List.copyOf(items),c,Map.of(),Map.of(),new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
  static BindGroup grp(Ident id,Closure c){return new BindGroup(false,List.of(new Bind(bd(id),c)));}
  static Closure step3(Ident a,Ident b,Ident c){return fun(List.of(bd(a),bd(b),bd(c)),new App(a,List.of(v(b),v(c))));}
  static boolean hasClone(Doc d,String base){for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().startsWith(base+"$hofspec"))return true;return false;}
  static Set<String> tops(Doc d){Set<String> s=new HashSet<>();for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())s.add(b.binder().id().key());return s;} static boolean isSat(Bind b){return b.binder().id().name().contains("_sat");}
  static boolean allocBind(Bind b,boolean rec){ if(b.rhs() instanceof ConRhs)return rec;
    if(b.rhs() instanceof Closure c)return c.args().isEmpty()||isSat(b); return false;} static Set<String> methAvail(Closure c){Set<String> s=new HashSet<>();for(Binder a:c.args())s.add(a.id().key());for(Ident f:c.free())s.add(f.key());return s;}
  static String audit(Doc d){Set<String> t=tops(d);for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.rhs() instanceof Closure c){
    if(!b.binder().id().name().contains("$hofspec"))continue; String r=auditE(c.body(),methAvail(c),t);if(r!=null)return r;}return "ok";}
  static String chk(Ident id,Set<String> av,Set<String> t,String w){return id.isLocal()&&!av.contains(id.key())&&!t.contains(id.key())?w+id.name():null;}
  static String auditE(Expr e,Set<String> av,Set<String> t){
    if(e instanceof App a){String r=chk(a.fun(),av,t,"fun:");if(r!=null)return r;for(Arg x:a.args())if(x instanceof VarArg z&&(r=chk(z.id(),av,t,"arg:"))!=null)return r;return null;}
    if(e instanceof ConE ce){for(Arg x:ce.args())if(x instanceof VarArg z){String r=chk(z.id(),av,t,"con:");if(r!=null)return r;}return null;}
    if(e instanceof OpE o){for(Arg x:o.args())if(x instanceof VarArg z){String r=chk(z.id(),av,t,"op:");if(r!=null)return r;}return null;}
    if(e instanceof LitE)return null;
    if(e instanceof CaseE c){String r=auditE(c.scrut(),av,t);if(r!=null)return r;Set<String> s2=new HashSet<>(av);s2.add(c.binder().id().key());
      for(Alt a:c.alts()){Set<String> s3=new HashSet<>(s2);for(Binder b:a.binders())s3.add(b.id().key());r=auditE(a.rhs(),s3,t);if(r!=null)return r;}return null;}
    if(e instanceof LetE l){Set<String> ga=new HashSet<>(av);for(Bind b:l.binds())if(allocBind(b,l.rec()))ga.add(b.binder().id().key());
      Set<String> bodyAv=new HashSet<>(av);for(Bind b:l.binds())bodyAv.add(b.binder().id().key());
      for(Bind b:l.binds()){
        if(b.rhs() instanceof Closure cl){ if(isSat(b))for(Ident f:cl.free()){String r=chk(f,ga,t,"satfree:");if(r!=null)return r;}
          String r=auditE(cl.body(),methAvail(cl),t);if(r!=null)return r;}
        else if(b.rhs() instanceof ConRhs cr){for(Arg x:cr.args())if(x instanceof VarArg z){String r=chk(z.id(),l.rec()?ga:bodyAv,t,"conrhs:");if(r!=null)return r;}}}
      return auditE(l.body(),bodyAv,t);}
    if(e instanceof TickE tk)return auditE(tk.body(),av,t); return null;}
  static String satFree(Doc d,String satName){String[] out={""};for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().contains("$hofspec"))walk(b.rhs(),satName,out);return out[0];}
  static void walk(Rhs r,String n,String[] out){if(r instanceof Closure c)walkE(c.body(),n,out);}
  static void walkE(Expr e,String n,String[] out){
    if(e instanceof LetE l){for(Bind b:l.binds()){if(b.binder().id().name().equals(n)&&b.rhs() instanceof Closure c){List<String> ns=new ArrayList<>();for(Ident f:c.free())ns.add(f.name());Collections.sort(ns);out[0]=String.join(",",ns);}if(b.rhs() instanceof Closure c)walkE(c.body(),n,out);}walkE(l.body(),n,out);}
    else if(e instanceof CaseE c){walkE(c.scrut(),n,out);for(Alt a:c.alts())walkE(a.rhs(),n,out);} else if(e instanceof TickE t)walkE(t.body(),n,out);}
  static void leg(String name,Doc d,String base,String sat){
    Doc out=null;String ver="ok";try{out=new KnownHofSpecializePass().apply(new OptCtx(true,4),d);JstgVerify.verify(out);}
    catch(Throwable t){ver="FAIL:"+String.valueOf(t.getMessage()).split("\n")[0];}
    System.out.println(name+" clone="+(out==null?"err":hasClone(out,base))+" verify="+ver+" audit="+(out==null?"err":audit(out))+" satfree="+(out==null?"err":satFree(out,sat)));}
  static final String SN="$w$sreadNumber2_sat";
  static Doc deep(){int B=100;Ident F=top("sf3"),wp=top("wp"),hof=top("sreadNumber2"),caller=top("ac");
    Ident g=loc("convert",B),eta=loc("eta",B+1),eta1=loc("eta1",B+2),n=loc("n",B+3),k1=loc("k1",B+4);
    Ident s0=loc(SN,B+5),s1=loc(SN,B+6),s2=loc(SN,B+7),s3=loc(SN,B+8),a1=loc("a1",B+9),a2=loc("a2",B+10),a3=loc("a3",B+11);
    Ident ss=loc("ss",B+12),scr=loc("scr",B+13),ds=loc("ds",B+14),ds2=loc("ds2",B+15),m=loc("m",B+16),cx=loc("cx",B+17);
    Ident p=loc("p",B+18),q=loc("q",B+19),r=loc("r",B+20),fa=loc("fa",B+21),fb=loc("fb",B+22),fc=loc("fc",B+23);
    Closure s3C=funF(List.of(bd(a3)),new App(k1,List.of(v(a3))),List.of(k1));
    Closure s2C=funF(List.of(bd(a2)),new LetE(false,false,List.of(new Bind(bd(s3),s3C)),new App(g,List.of(v(a2),v(n),v(s3)))),List.of(n,g,k1));
    Expr arm=new LetE(false,false,List.of(new Bind(bd(s2),s2C)),force(s2));
    Expr cbody=new CaseE(force(a1),bd(scr),alg(),List.of(new Alt("data",con("Nil"),null,List.of(),new App(g,List.of(v(scr),v(n),v(k1)))),new Alt("data",con("Cons"),null,List.of(bd(ds),bd(ds2)),arm)));
    Closure s1C=funF(List.of(bd(a1)),cbody,List.of(n,g,k1));
    Closure s0C=funF(List.of(bd(n),bd(k1)),new LetE(false,false,List.of(new Bind(bd(s1),s1C)),force(s1)),List.of(g));
    Expr hofBody=new LetE(false,false,List.of(new Bind(bd(s0),s0C)),new App(wp,List.of(v(s0),v(eta),v(eta1))));
    BindGroup callerG=grp(caller,fun(List.of(bd(cx)),new App(hof,List.of(v(F),v(cx),v(cx)))));
    return docOf(List.of(grp(F,step3(fa,fb,fc)),grp(wp,step3(fa,fb,fc)),grp(hof,fun(List.of(bd(g),bd(eta),bd(eta1)),hofBody)),callerG));}
  static Doc shapeShadow(){int B=100;Ident F=top("sf"),hof=top("shof"),caller=top("ac");
    Ident g=loc("g",B),hx=loc("n#0",B+1),E=loc("enc",B+2),a=loc("a",B+3),sat=loc(SN,B+4),acc=loc("acc",B+5),cx=loc("cx",B+6),fa=loc("fa",B+7),fb=loc("fb",B+8);
    Closure satC=funF(List.of(bd(acc)),new App(F,List.of(v(hx),v(acc))),List.of(hx));
    Bind kb=new Bind(bd(hx),new ConRhs("none",con("Nil"),List.of(),List.of()));
    Expr ebody=new LetE(false,false,List.of(kb,new Bind(bd(sat),satC)),new App(F,List.of(v(sat))));
    Expr hofBody=new LetE(false,false,List.of(new Bind(bd(E),fun(List.of(bd(a)),ebody))),new App(g,List.of(v(E))));
    return docOf(List.of(grp(F,fun(List.of(bd(fa),bd(fb)),new App(fa,List.of(v(fb))))),grp(hof,fun(List.of(bd(g),bd(hx)),hofBody)),grp(caller,fun(List.of(bd(cx)),new App(hof,List.of(v(F),v(cx)))))));}
  static Doc shapeKnownRec(){int B=200;Ident F=top("sf"),hof=top("nhof"),caller=top("ac");
    Ident g=loc("g",B),hx=loc("hx",B+1),K=loc("kfn",B+2),sat=loc(SN,B+3),acc=loc("acc",B+4),z=loc("z",B+5),cx=loc("cx",B+6),fa=loc("fa",B+7),fb=loc("fb",B+8);
    Closure satC=funF(List.of(bd(acc)),new App(K,List.of(v(acc))),List.of(K));
    Expr body=new LetE(false,true,List.of(new Bind(bd(K),fun(List.of(bd(z)),new App(F,List.of(v(z))))),new Bind(bd(sat),satC)),new App(g,List.of(v(sat))));
    return docOf(List.of(grp(F,fun(List.of(bd(fa),bd(fb)),new App(fa,List.of(v(fb))))),grp(hof,fun(List.of(bd(g),bd(hx)),body)),grp(caller,fun(List.of(bd(cx)),new App(hof,List.of(v(F),v(cx)))))));}
  static Doc shapeP(){int B=300;Ident F=top("sf"),hof=top("sreadNumber2"),caller=top("ac");
    Ident g=loc("g",B),n=loc("n#0",B+1),hx=loc("hx",B+2),sat=loc(SN,B+3),acc=loc("acc",B+4),cx=loc("cx",B+5),fa=loc("fa",B+6),fb=loc("fb",B+7);
    Closure satC=funF(List.of(bd(acc)),new App(F,List.of(v(n),v(acc))),List.of(n));
    Expr body=new LetE(false,false,List.of(new Bind(bd(sat),satC)),new App(g,List.of(v(sat))));
    return docOf(List.of(grp(F,fun(List.of(bd(fa),bd(fb)),new App(fa,List.of(v(fb))))),grp(hof,fun(List.of(bd(g),bd(n),bd(hx)),body)),grp(caller,fun(List.of(bd(cx)),new App(hof,List.of(v(F),v(cx),v(cx)))))));}
  static Doc shapeN(){int B=500;Ident F=top("sf"),hof=top("nhof"),caller=top("nc");
    Ident g=loc("g",B),hx=loc("hx",B+1),sat=loc(SN,B+2),y=loc("y",B+3),ghost=loc("n#0",B+4),cx=loc("cx",B+5),fa=loc("fa",B+6),fb=loc("fb",B+7);
    Closure satC=funF(List.of(bd(y)),new App(F,List.of(v(ghost),v(y))),List.of(ghost));
    Expr hofbody=new LetE(false,false,List.of(new Bind(bd(sat),satC)),new App(sat,List.of(v(hx))));
    return docOf(List.of(grp(F,fun(List.of(bd(fa),bd(fb)),new App(fa,List.of(v(fb))))),grp(hof,fun(List.of(bd(g),bd(hx)),hofbody)),grp(caller,fun(List.of(bd(cx)),new App(hof,List.of(v(F),v(cx)))))));}
  public static void main(String[] a){
    leg("r-shadow-sibling",shapeShadow(),"shof",SN); leg("r-known-rec-sibling",shapeKnownRec(),"nhof",SN); leg("p-deep-known",deep(),"sreadNumber2",SN);
    leg("p-formal-sat",shapeP(),"sreadNumber2",SN);
    Doc nout=new KnownHofSpecializePass().apply(new OptCtx(false,4),shapeN());System.out.println("n-ghost clone="+hasClone(nout,"nhof"));
    System.out.println("w288-probe ok");}
}
"""
EXPECTED={"r-shadow-sibling":"clone=true verify=ok audit=ok","r-known-rec-sibling":"clone=false","p-deep-known":"clone=true verify=ok audit=ok","p-formal-sat":"clone=true verify=ok audit=ok satfree=n#0","n-ghost":"clone=false"}
class W288HofSpecSatFvTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir() or not (BUILD/"rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w288-",dir="/tmp") as td:
            src=Path(td)/"W288Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts"),str(BUILD/"validator")]
            classes=cached_javac([src,OPT/"KnownHofSpecializePass.java"],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W288Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:]);self.assertIn("w288-probe ok",out.stdout);return out.stdout
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items():
            line=next((l for l in got.splitlines() if l.startswith(k+" ")),"")
            self.assertIn(w,line,f"{k}: want {w!r}, line={line!r}, all={got}")
    def test_guards_present(self):
        kh=(OPT/"KnownHofSpecializePass.java").read_text(encoding="utf-8")
        for m in ("Clone satellite allocation scope","allocation-available","exactCloneFrees"):
            self.assertIn(m,kh)
if __name__=="__main__": unittest.main()
