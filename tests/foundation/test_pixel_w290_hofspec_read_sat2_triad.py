#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w290-p02): KnownHof satellite FV allocation scope II.

Regression (live '$w$sreadNumber2$hofspec113: free variable n#0 of function
value $w$sreadNumber2_sat#2 is not in scope' @ fc606bdfe): 397c2e43d admitted
every empty-argument sibling as allocation-available, but Codegen binds a
local slot only for thunk shapes (updatable/single-entry); a nullary
reentrant/jumped-to sibling captured by a satellite in body position minted
a clone Codegen refuses. Known-function/join bodies also snapshot locals
before sibling allocation, not after.
Fix: thunk-shape-only availability plus preAvail snapshot admission.
Positive: thunk-shape siblings and formal capture clone. Negative: ghost declines.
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
package ghcjvm.compiler; import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.*; import java.util.*;
public final class W290Probe { static Ident top(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"binding","main","Demo","v",n,null,-1);}
static Ident loc(String n,int o){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("name",n);m.put("ns","v");m.put("ord",o);return new Ident(ghcjvm.rts.Json.render(m),"binding",null,null,"v",n,null,o);} static Ident con(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","data_con");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"data_con","main","Demo","v",n,null,-1);}
static Binder bd(Ident i){return new Binder(i,List.of(Rep.LIFTED),false);} static Closure fun(List<Binder> a,Expr b){return new Closure("reentrant","none",List.of(),List.copyOf(a),b,List.of(Rep.LIFTED),false);}
static Closure funF(List<Binder> a,Expr b,List<Ident> f){return new Closure("reentrant","none",List.copyOf(f),List.copyOf(a),b,List.of(Rep.LIFTED),false);} static Closure clo(String u,List<Binder> a,Expr b,List<Ident> f){return new Closure(u,"none",List.copyOf(f),List.copyOf(a),b,List.of(Rep.LIFTED),false);}
static VarArg v(Ident i){return new VarArg(i);} static BindGroup grp(Ident id,Closure c){return new BindGroup(false,List.of(new Bind(bd(id),c)));}
static Doc docOf(List<Item> items){Map<String,Constructor> c=new LinkedHashMap<>();Ident ty=top("Ty"); c.put(con("Nil").key(),new Constructor(con("Nil"),ty,0,0,List.of(),"boxed"));c.put(con("Cons").key(),new Constructor(con("Cons"),ty,1,2,List.of(Rep.LIFTED,Rep.LIFTED),"boxed"));return new Doc("main","Demo",List.of(),List.copyOf(items),c,Map.of(),Map.of(),new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
static boolean hasClone(Doc d,String base){for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().startsWith(base+"$hofspec"))return true;return false;} static boolean isThunkShape(Closure c){return c.args().isEmpty()&&(c.update().equals("updatable")||c.update().equals("single-entry"));}
static boolean isFunShape(Closure c){return c.update().equals("reentrant")&&!c.args().isEmpty();} static final class Scan{Map<String,Integer> cand=new HashMap<>();Set<String> joins=new HashSet<>();Map<String,List<Object[]>> uses=new HashMap<>();
void note(Ident id,String u,int argc,String owner){if(id!=null&&id.isLocal())uses.computeIfAbsent(id.key(),k->new ArrayList<>()).add(new Object[]{u,argc,owner});} void vals(List<Arg> a){for(Arg x:a)if(x instanceof VarArg z)note(z.id(),"O",0,null);}
void expr(Expr e){ if(e instanceof App a){note(a.fun(),"C",a.args().size(),null);vals(a.args());}
else if(e instanceof ConE c)vals(c.args()); else if(e instanceof OpE o)vals(o.args()); else if(e instanceof CaseE c){expr(c.scrut());for(Alt a:c.alts())expr(a.rhs());}
else if(e instanceof LetE l){for(Bind b:l.binds()){String k=b.binder().id().key(); if(b.rhs() instanceof Closure cl){if(l.noEscape())joins.add(k);else if(isFunShape(cl))cand.put(k,cl.args().size());
for(Ident f:cl.free())note(f,"F",0,k);expr(cl.body());} else if(b.rhs() instanceof ConRhs cr)vals(cr.args());}expr(l.body());}
else if(e instanceof TickE t)expr(t.body());}} static Set<String> knownOf(Expr body){Scan s=new Scan();s.expr(body);Map<String,Integer> ch=new HashMap<>(s.cand);
boolean changed=true;while(changed){changed=false;for(String k:new ArrayList<>(ch.keySet())){ boolean bad=false;for(Object[] o:s.uses.getOrDefault(k,List.of())){String u=(String)o[0];int ac=(Integer)o[1];String ow=(String)o[2];
if(u.equals("C")&&ac!=ch.get(k))bad=true; else if(u.equals("F")&&!(s.joins.contains(ow)||ch.containsKey(ow)||k.equals(ow)))bad=true; else if(u.equals("O"))bad=true;} if(bad){ch.remove(k);changed=true;}}}return ch.keySet();}
static List<String> liftedOf(String k,Map<String,Closure> byKey,Set<String> kn){List<String> out=new ArrayList<>();Set<String> seen=new HashSet<>();ArrayDeque<String> q=new ArrayDeque<>();q.add(k); while(!q.isEmpty()){String cur=q.poll();if(!seen.add(cur))continue;Closure c=byKey.get(cur);if(c==null)continue;
for(Ident f:c.free()){if(kn.contains(f.key()))q.add(f.key());else if(seen.add(f.key()))out.add(f.key());}}return out;} static void flowFree(Expr e,Set<String> bound,Set<String> out){
if(e instanceof App a){if(a.fun().isLocal()&&!bound.contains(a.fun().key()))out.add(a.fun().key());for(Arg x:a.args())if(x instanceof VarArg z&&z.id().isLocal()&&!bound.contains(z.id().key()))out.add(z.id().key());} else if(e instanceof ConE c){for(Arg x:c.args())if(x instanceof VarArg z&&z.id().isLocal()&&!bound.contains(z.id().key()))out.add(z.id().key());}
else if(e instanceof OpE o){for(Arg x:o.args())if(x instanceof VarArg z&&z.id().isLocal()&&!bound.contains(z.id().key()))out.add(z.id().key());} else if(e instanceof CaseE c){flowFree(c.scrut(),bound,out);Set<String> b2=new HashSet<>(bound);b2.add(c.binder().id().key());
for(Alt a:c.alts()){Set<String> b3=new HashSet<>(b2);for(Binder bd:a.binders())b3.add(bd.id().key());flowFree(a.rhs(),b3,out);}} else if(e instanceof LetE l){Set<String> rb=new HashSet<>(bound);if(l.rec()||l.noEscape())for(Bind b:l.binds())rb.add(b.binder().id().key());
for(Bind b:l.binds()){if(b.rhs() instanceof Closure cl){Set<String> in=new HashSet<>(rb);for(Binder f:cl.args())in.add(f.id().key());flowFree(cl.body(),in,out);} else if(b.rhs() instanceof ConRhs cr)for(Arg x:cr.args())if(x instanceof VarArg z&&z.id().isLocal()&&!rb.contains(z.id().key()))out.add(z.id().key());}
Set<String> bb=new HashSet<>(bound);for(Bind b:l.binds())bb.add(b.binder().id().key());flowFree(l.body(),bb,out);} else if(e instanceof TickE t)flowFree(t.body(),bound,out);}
static String auditE(Expr e,Set<String> L,Set<String> kn,Map<String,Closure> byKey){ if(e instanceof App a){if(a.fun().isLocal()&&!L.contains(a.fun().key()))return "ref:"+a.fun().name();for(Arg x:a.args())if(x instanceof VarArg z&&z.id().isLocal()&&!L.contains(z.id().key()))return "ref:"+z.id().name();return null;}
if(e instanceof ConE c){for(Arg x:c.args())if(x instanceof VarArg z&&z.id().isLocal()&&!L.contains(z.id().key()))return "ref:"+z.id().name();return null;} if(e instanceof OpE o){for(Arg x:o.args())if(x instanceof VarArg z&&z.id().isLocal()&&!L.contains(z.id().key()))return "ref:"+z.id().name();return null;}
if(e instanceof LitE)return null; if(e instanceof CaseE c){String r=auditE(c.scrut(),L,kn,byKey);if(r!=null)return r;Set<String> b2=new HashSet<>(L);b2.add(c.binder().id().key());
for(Alt a:c.alts()){Set<String> b3=new HashSet<>(b2);for(Binder bd:a.binders())b3.add(bd.id().key());r=auditE(a.rhs(),b3,kn,byKey);if(r!=null)return r;}return null;} if(e instanceof TickE t)return auditE(t.body(),L,kn,byKey);
if(e instanceof LetE l){ if(l.noEscape()){for(Bind b:l.binds()){Closure cl=(Closure)b.rhs();Set<String> fl=new HashSet<>();flowFree(cl.body(),Set.of(),fl);fl.removeAll(L);
for(Binder f:cl.args())fl.remove(f.id().key());for(Bind bb:l.binds())fl.remove(bb.binder().id().key()); for(String k:fl)if(!L.contains(k))return "joinfree:"+k;
Set<String> bl=new HashSet<>(L);for(Binder f:cl.args())bl.add(f.id().key());bl.addAll(fl);String r=auditE(cl.body(),bl,kn,byKey);if(r!=null)return r;} return auditE(l.body(),L,kn,byKey);}
Set<String> pre=new HashSet<>(L);Set<String> thunks=new HashSet<>(),funs=new HashSet<>(),cons=new HashSet<>(); for(Bind b:l.binds()){String k=b.binder().id().key();
if(b.rhs() instanceof ConRhs){cons.add(k);if(l.rec())pre.add(k);} else if(b.rhs() instanceof Closure cl){if(kn.contains(k))continue;if(isThunkShape(cl)){thunks.add(k);if(l.rec())pre.add(k);}else if(isFunShape(cl)){funs.add(k);if(l.rec())pre.add(k);}}}
for(Bind b:l.binds()){String k=b.binder().id().key(); if(b.rhs() instanceof Closure cl){
if(isThunkShape(cl)&&!kn.contains(k)){Set<String> fl=new HashSet<>();flowFree(cl.body(),Set.of(),fl); Set<String> av=new HashSet<>(pre);av.addAll(thunks);for(String x:fl)if(!av.contains(x))return "thunkfree:"+x;
Set<String> bl=new HashSet<>(fl);String r=auditE(cl.body(),bl,kn,byKey);if(r!=null)return r;} else if(isFunShape(cl)&&!kn.contains(k)){Set<String> av=new HashSet<>(pre);av.addAll(thunks);av.addAll(funs);
for(Ident f:cl.free())if(f.isLocal()&&!av.contains(f.key()))return "funfree:"+b.binder().id().name()+":"+f.name(); Set<String> bl=new HashSet<>();for(Binder f:cl.args())bl.add(f.id().key());for(Ident f:cl.free())if(f.isLocal())bl.add(f.key());
String r=auditE(cl.body(),bl,kn,byKey);if(r!=null)return r;} else if(kn.contains(k)){for(String x:liftedOf(k,byKey,kn))if(!pre.contains(x))return "lifted:"+b.binder().id().name()+":"+x;
Set<String> bl=new HashSet<>();for(Binder f:cl.args())bl.add(f.id().key());bl.addAll(liftedOf(k,byKey,kn)); String r=auditE(cl.body(),bl,kn,byKey);if(r!=null)return r;}}}
Set<String> bodyL=new HashSet<>(L);bodyL.addAll(thunks);bodyL.addAll(funs);bodyL.addAll(cons); return auditE(l.body(),bodyL,kn,byKey);}
return null;} static String audit(Doc d,String base){for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())
if(b.binder().id().name().startsWith(base+"$hofspec")&&b.rhs() instanceof Closure c){ Map<String,Closure> byKey=new HashMap<>();collectClos(c.body(),byKey);
Set<String> kn=knownOf(c.body());Set<String> L=new HashSet<>();for(Binder f:c.args())L.add(f.id().key()); String r=auditE(c.body(),L,kn,byKey);return r==null?"ok":r;}return "noclone";}
static void collectClos(Expr e,Map<String,Closure> m){ if(e instanceof CaseE c){collectClos(c.scrut(),m);for(Alt a:c.alts())collectClos(a.rhs(),m);}
else if(e instanceof LetE l){for(Bind b:l.binds())if(b.rhs() instanceof Closure cl){m.put(b.binder().id().key(),cl);collectClos(cl.body(),m);}collectClos(l.body(),m);} else if(e instanceof TickE t)collectClos(t.body(),m);}
static void leg(String name,Doc d,String base){Doc out=null;String ver="ok"; try{out=new KnownHofSpecializePass().apply(new OptCtx(true,4),d);JstgVerify.verify(out);}catch(Throwable t){ver="FAIL:"+String.valueOf(t.getMessage()).split("\n")[0];}
System.out.println(name+" clone="+(out==null?"err":hasClone(out,base))+" verify="+ver+" audit="+(out==null?"err":audit(out,base)));} static final String SN="$w$sreadNumber2_sat#2"; static final String SN2="$w$sread sat#1";
static Doc rNullaryRhs(String upd){int B=100;Ident hof=top("r1hof"),caller=top("ac"),g=loc("g",B),hx=loc("hx",B+1),z=loc("z",B+2),sat=loc(SN,B+3),acc=loc("acc",B+4),fa=loc("fa",B+5),fb=loc("fb",B+6);Ident f=top("sf"); Closure zc=clo(upd,List.of(),new App(f,List.of(v(hx))),List.of(hx));
Closure satC=funF(List.of(bd(acc)),new App(f,List.of(v(z),v(acc))),List.of(z)); Expr body=new LetE(false,false,List.of(new Bind(bd(z),zc),new Bind(bd(sat),satC)),new App(g,List.of(v(sat))));
return docOf(List.of(grp(f,fun(List.of(bd(fa),bd(fb)),new App(fa,List.of(v(fb))))),grp(hof,fun(List.of(bd(g),bd(hx)),body)),grp(caller,fun(List.of(bd(loc("cx",B+7))),new App(hof,List.of(v(f),v(loc("cx",B+7))))))));} static Doc rNullaryBody(String upd){int B=200;Ident hof=top("r2hof"),caller=top("ac"),g=loc("g",B),hx=loc("hx",B+1),z=loc("z",B+2),sat=loc(SN,B+3),acc=loc("acc",B+4),fa=loc("fa",B+5),fb=loc("fb",B+6),cx=loc("cx",B+7);Ident f=top("sf");
Closure zc=clo(upd,List.of(),new App(f,List.of(v(hx))),List.of(hx)); Closure satC=funF(List.of(bd(acc)),new App(f,List.of(v(z),v(acc))),List.of(z));
Expr inner=new LetE(false,false,List.of(new Bind(bd(sat),satC)),new App(g,List.of(v(sat)))); Expr body=new LetE(false,false,List.of(new Bind(bd(z),zc)),inner);
return docOf(List.of(grp(f,fun(List.of(bd(fa),bd(fb)),new App(fa,List.of(v(fb))))),grp(hof,fun(List.of(bd(g),bd(hx)),body)),grp(caller,fun(List.of(bd(cx)),new App(hof,List.of(v(f),v(cx)))))));} static Doc rKnownEnc(){int B=300;Ident hof=top("r5hof"),caller=top("ac"),g=loc("g",B),hx=loc("hx",B+1),t=loc("t",B+2),E=loc("E",B+3),ex=loc("ex",B+4),sat=loc(SN,B+5),acc=loc("acc",B+6),fa=loc("fa",B+7),fb=loc("fb",B+8),cx=loc("cx",B+9);Ident f=top("sf");
Closure tc=clo("updatable",List.of(),new App(f,List.of(v(hx))),List.of(hx)); Closure satC=funF(List.of(bd(acc)),new App(f,List.of(v(t),v(acc))),List.of(t));
Expr ebody=new LetE(false,false,List.of(new Bind(bd(sat),satC)),new App(sat,List.of(v(ex)))); Closure ec=funF(List.of(bd(ex)),ebody,List.of(t));
Expr body=new LetE(false,false,List.of(new Bind(bd(t),tc),new Bind(bd(E),ec)),new App(E,List.of(v(hx)))); return docOf(List.of(grp(f,fun(List.of(bd(fa),bd(fb)),new App(fa,List.of(v(fb))))),grp(hof,fun(List.of(bd(g),bd(hx)),body)),grp(caller,fun(List.of(bd(cx)),new App(hof,List.of(v(f),v(cx)))))));}
static Doc pFormal(){int B=400;Ident hof=top("phof"),caller=top("ac"),g=loc("g",B),n=loc("n#0",B+1),hx=loc("hx",B+2),sat=loc(SN,B+3),acc=loc("acc",B+4),fa=loc("fa",B+5),fb=loc("fb",B+6),cx=loc("cx",B+7);Ident f=top("sf"); Closure satC=funF(List.of(bd(acc)),new App(f,List.of(v(n),v(acc))),List.of(n));
Expr body=new LetE(false,false,List.of(new Bind(bd(sat),satC)),new App(g,List.of(v(sat)))); return docOf(List.of(grp(f,fun(List.of(bd(fa),bd(fb)),new App(fa,List.of(v(fb))))),grp(hof,fun(List.of(bd(g),bd(n),bd(hx)),body)),grp(caller,fun(List.of(bd(cx)),new App(hof,List.of(v(f),v(cx),v(cx)))))));}
static Doc nGhost(){int B=500;Ident hof=top("nhof"),caller=top("ac"),g=loc("g",B),hx=loc("hx",B+1),sat=loc(SN,B+2),y=loc("y",B+3),ghost=loc("n#0",B+4),fa=loc("fa",B+5),fb=loc("fb",B+6),cx=loc("cx",B+7);Ident f=top("sf"); Closure satC=funF(List.of(bd(y)),new App(f,List.of(v(ghost),v(y))),List.of(ghost));
Expr body=new LetE(false,false,List.of(new Bind(bd(sat),satC)),new App(sat,List.of(v(hx)))); return docOf(List.of(grp(f,fun(List.of(bd(fa),bd(fb)),new App(fa,List.of(v(fb))))),grp(hof,fun(List.of(bd(g),bd(hx)),body)),grp(caller,fun(List.of(bd(cx)),new App(hof,List.of(v(f),v(cx)))))));}
static void legNV(String name,Doc d,String base){Doc out=new KnownHofSpecializePass().apply(new OptCtx(false,4),d);System.out.println(name+" clone="+hasClone(out,base));} public static void main(String[] a){
leg("r1-nullary-rhs",rNullaryRhs("reentrant"),"r1hof"); leg("r2-nullary-body",rNullaryBody("reentrant"),"r2hof");
leg("r6-jumped-body",rNullaryBody("jumped-to"),"r2hof"); leg("r5-known-enc",rKnownEnc(),"r5hof");
leg("p-thunk-upd",rNullaryBody("updatable"),"r2hof"); leg("p-thunk-single",rNullaryBody("single-entry"),"r2hof");
leg("p-formal-sat",pFormal(),"phof"); legNV("n-ghost",nGhost(),"nhof");
System.out.println("w290-probe ok");} }
"""
EXPECTED={"r1-nullary-rhs":"clone=false","r2-nullary-body":"clone=false","r6-jumped-body":"clone=false","r5-known-enc":"clone=false","p-thunk-upd":"clone=true verify=ok audit=ok","p-thunk-single":"clone=true verify=ok audit=ok","p-formal-sat":"clone=true verify=ok audit=ok","n-ghost":"clone=false"}
class W290HofSpecSat2Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir() or not (BUILD/"rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w290-",dir="/tmp") as td:
            src=Path(td)/"W290Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts"),str(BUILD/"validator")]
            classes=cached_javac([src,OPT/"KnownHofSpecializePass.java"],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W290Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:]);self.assertIn("w290-probe ok",out.stdout);return out.stdout
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items():
            line=next((l for l in got.splitlines() if l.startswith(k+" ")),"")
            self.assertIn(w,line,f"{k}: want {w!r}, line={line!r}, all={got}")
    def test_guards_present(self):
        kh=(OPT/"KnownHofSpecializePass.java").read_text(encoding="utf-8")
        for m in ("Clone satellite allocation scope","isThunkShape","knownFunctions","preAvail"):
            self.assertIn(m,kh)
if __name__=="__main__": unittest.main()
