#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w292-e01): KnownHof _sat FV allocation audit.

Regression (live '$w$sreadNumber2$hofspec113: free variable n#0 of function
value $w$sreadNumber2_sat#2 is not in scope'): a known enclosing closure
captures a later-bound sibling known function whose lifted set contains a
thunk bound inside the enclosing body; pre-repair admission bypassed the
slotless known capture, but Codegen's lifted snapshot at the enclosing
let point never contains that thunk. Fix: post-repair known-set fixpoint,
scope-aware known bypass, and a Codegen-allocation audit gate at mint
time plus final clone revalidation (fail closed on unsafe clones).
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
public final class W292TriadProbe { static Ident top(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"binding","main","Demo","v",n,null,-1);}
static Ident loc(String n,int o){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("name",n);m.put("ns","v");m.put("ord",o);return new Ident(ghcjvm.rts.Json.render(m),"binding",null,null,"v",n,null,o);} static Ident con(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","data_con");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"data_con","main","Demo","v",n,null,-1);}
static Binder bd(Ident i){return new Binder(i,List.of(Rep.LIFTED),false);} static Closure fun(List<Binder> a,Expr b){return new Closure("reentrant","none",List.of(),List.copyOf(a),b,List.of(Rep.LIFTED),false);}
static Closure funF(List<Binder> a,Expr b,List<Ident> f){return new Closure("reentrant","none",List.copyOf(f),List.copyOf(a),b,List.of(Rep.LIFTED),false);} static Closure clo(String u,List<Binder> a,Expr b,List<Ident> f){return new Closure(u,"none",List.copyOf(f),List.copyOf(a),b,List.of(Rep.LIFTED),false);}
static VarArg v(Ident i){return new VarArg(i);} static BindGroup grp(Ident id,Closure c){return new BindGroup(false,List.of(new Bind(bd(id),c)));}
static Doc docOf(List<Item> items){Map<String,Constructor> c=new LinkedHashMap<>();Ident ty=top("Ty"); c.put(con("Nil").key(),new Constructor(con("Nil"),ty,0,0,List.of(),"boxed"));c.put(con("Cons").key(),new Constructor(con("Cons"),ty,1,2,List.of(Rep.LIFTED,Rep.LIFTED),"boxed"));return new Doc("main","Demo",List.of(),List.copyOf(items),c,Map.of(),Map.of(),new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
static boolean hasClone(Doc d,String base){for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().startsWith(base+"$hofspec"))return true;return false;}
static Expr bigBody(Ident fa,Ident fb){int B=5000;Expr e=new App(fa,List.of(v(fb)));
for(int i=0;i<6;i++){Ident s2=loc("bs"+i,B+3+i*2),x2=loc("bx"+i,B+4+i*2);e=new CaseE(e,bd(s2),new AltType("alg",0,null,Rep.LIFTED),List.of(new Alt("data",con("Cons"),null,List.of(bd(x2)),new App(fa,List.of(v(x2),v(fb))))));}
Ident scr=loc("scr",B),a=loc("ba",B+1),b=loc("bb",B+2);return new CaseE(new App(fa,List.of(v(fb))),bd(scr),new AltType("alg",0,null,Rep.LIFTED),List.of(new Alt("data",con("Cons"),null,List.of(bd(a),bd(b)),e)));}
static Doc docBig(String hn,List<Ident> hargs,Expr body){int B=900;Ident sf=top("sfbig"),caller=top("ac"),cx=loc("cx",B+90),fa=loc("fa",B+91),fb=loc("fb",B+92);Ident hof=top(hn);List<Binder> bs=new ArrayList<>();for(Ident i:hargs)bs.add(bd(i));List<Arg> call=new ArrayList<>();call.add(v(sf));for(int i=1;i<hargs.size();i++)call.add(v(cx));
return docOf(List.of(grp(sf,fun(List.of(bd(fa),bd(fb)),bigBody(fa,fb))),grp(hof,fun(bs,body)),grp(caller,fun(List.of(bd(cx)),new App(hof,List.copyOf(call))))));}
static final String SN="$w$sreadNumber2_sat#2";
static Doc shapeT8(){int B=200;Ident g=loc("g",B),n=loc("n#0",B+1),F=loc("F",B+2),e1=loc("e1",B+3),E=loc("E",B+4),sat=loc(SN,B+5),acc=loc("acc",B+6),K=loc("K",B+7),k1=loc("k1",B+8),sf=top("sfbig");
Closure fc=clo("updatable",List.of(),new App(sf,List.of(v(n),v(n))),List.of(n));
Closure satC=funF(List.of(bd(acc)),new App(K,List.of(v(acc))),List.of(K));
Closure kc=funF(List.of(bd(k1)),new App(sf,List.of(v(F),v(k1))),List.of(F));
Expr eb=new LetE(false,false,List.of(new Bind(bd(F),fc)),new LetE(false,false,List.of(new Bind(bd(sat),satC)),new LetE(false,false,List.of(new Bind(bd(K),kc)),new App(sat,List.of(v(e1))))));
Closure ec=funF(List.of(bd(e1)),eb,List.of(K,n));
return docBig("hT8",List.of(g,n),new LetE(false,false,List.of(new Bind(bd(E),ec)),new App(E,List.of(v(n)))));}
static Doc shapeP8(){int B=300;Ident g=loc("g",B),n=loc("n#0",B+1),e1=loc("e1",B+3),E=loc("E",B+4),sat=loc(SN,B+5),acc=loc("acc",B+6),K=loc("K",B+7),k1=loc("k1",B+8),sf=top("sfbig");
Closure satC=funF(List.of(bd(acc)),new App(K,List.of(v(acc))),List.of(K));
Closure kc=funF(List.of(bd(k1)),new App(sf,List.of(v(n),v(k1))),List.of(n));
Expr eb=new LetE(false,false,List.of(new Bind(bd(sat),satC)),new App(sat,List.of(v(e1))));
Closure ec=funF(List.of(bd(e1)),eb,List.of(K));
Expr hb=new LetE(false,false,List.of(new Bind(bd(K),kc)),new LetE(false,false,List.of(new Bind(bd(E),ec)),new App(E,List.of(v(n)))));
return docBig("hP8",List.of(g,n),hb);}
static Doc shapeN8(){int B=400;Ident g=loc("g",B),n=loc("n1",B+1),e1=loc("e1",B+3),E=loc("E",B+4),sat=loc(SN,B+5),acc=loc("acc",B+6),ghost=loc("n#0",B+7),cx=loc("cx",B+8),sf=top("sfbig");
Closure satC=funF(List.of(bd(acc)),new App(sf,List.of(v(ghost),v(acc))),List.of(ghost));
Expr eb=new LetE(false,false,List.of(new Bind(bd(sat),satC)),new App(sat,List.of(v(e1))));
Closure ec=funF(List.of(bd(e1)),eb,List.of(ghost,n));
return docBig("hN8",List.of(g,n),new LetE(false,false,List.of(new Bind(bd(E),ec)),new App(E,List.of(v(n)))));}
static void leg(String name,Doc d,String base){Doc out=null;String ver="ok";try{out=new KnownHofSpecializePass().apply(new OptCtx(true,4),d);JstgVerify.verify(out);}catch(Throwable t){ver="FAIL:"+String.valueOf(t.getMessage()).split("\n")[0];}
System.out.println(name+" clone="+(out==null?"err":hasClone(out,base))+" verify="+ver);}
public static void main(String[] a){leg("r-lifted-thunk",shapeT8(),"hT8");leg("p-known-chain",shapeP8(),"hP8");leg("n-ghost",shapeN8(),"hN8");System.out.println("w292-triad ok");} }
"""
EXPECTED={"r-lifted-thunk":"clone=false","p-known-chain":"clone=true verify=ok","n-ghost":"clone=false"}
class W292KnownHofSatFvTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir() or not (BUILD/"rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w292-",dir="/tmp") as td:
            src=Path(td)/"W292TriadProbe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts"),str(BUILD/"validator")]
            classes=cached_javac([src,OPT/"KnownHofSpecializePass.java"],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W292TriadProbe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:]);self.assertIn("w292-triad ok",out.stdout);return out.stdout
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items():
            line=next((l for l in got.splitlines() if l.startswith(k+" ")),"")
            self.assertIn(w,line,f"{k}: want {w!r}, line={line!r}, all={got}")
    def test_guards_present(self):
        kh=(OPT/"KnownHofSpecializePass.java").read_text(encoding="utf-8")
        for m in ("Post-repair known-set fixpoint","AllocAudit","allClonesAuditOk","auditCloneBody"):
            self.assertIn(m,kh)
if __name__=="__main__": unittest.main()
