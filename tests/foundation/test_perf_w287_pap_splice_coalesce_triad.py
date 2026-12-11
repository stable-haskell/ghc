#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w287-e10): staged-PAP fans + deep spines coalesce.

Regression: a multi-use fan over an unknown/external callee kept its
staging binding (PapForwardSplicePass spliced single uses only),
leaving an intermediate Pap allocation per site. StagedPapCompletePass
spliced each fan site along its own copied child-index path, and
PapCoalesce re-copied the accumulated argument list at every level.
Positive: external fan splices every site (p gone, both sites fused);
known-callee fan completes via StagedPapCompletePass (2 sites, exact
arity); a 16-level and tick-wrapped PapCoalesce spine fuse to one App.
Negative: a bare value use in a fan, a known-fan in PapForwardSplice
(owned by StagedPapComplete), an arity-mismatched fan, and a known
callee in PapCoalesce all fail closed unchanged, JstgVerify green.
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
import ghcjvm.compiler.opt.*;
import ghcjvm.rts.Json;
import java.util.*;
public final class W287Probe {
  static final List<Rep> INT = List.of(Rep.INT);
  static Ident top(String m,String n){Map<String,Object> x=new LinkedHashMap<>();x.put("entity","binding");x.put("module",m);x.put("name",n);x.put("ns","v");x.put("unit","main");return new Ident(Json.render(x),"binding","main",m,"v",n,null,-1);}
  static Ident lid(String n,int o){Map<String,Object> x=new LinkedHashMap<>();x.put("entity","binding");x.put("name",n);x.put("ns","v");x.put("ord",o);return new Ident(Json.render(x),"binding",null,null,"v",n,null,o);}
  static Binder lb(Ident id){return new Binder(id,INT,false);}
  static AltType prim(){return new AltType("prim",0,null,Rep.INT);}
  static Op pop(){return new Op("primop","+#",null,null,null,null,null);}
  static Closure cl(String u,List<Ident> f,List<Binder> a,Expr b){return new Closure(u,"none",f,a,b,INT,false);}
  static VarArg va(Ident id){return new VarArg(id);}
  static List<Arg> argsOf(List<Ident> xs){List<Arg> r=new ArrayList<>();for(var x:xs)r.add(va(x));return r;}
  // Entry: let p = F a1 in case (p s1args) of _ -> (p s2args); F arity 3 when known.
  static Doc fan(String mod,String kind){
    boolean known=kind.startsWith("known")||kind.equals("arity");
    var callee=top(mod,"callee"); var entry=top(mod,"entry");
    Ident fun=known?callee:top("Ext"+mod,"extF");
    var a1=lid("a1",1); var a2=lid("a2",2); var a3=lid("a3",3); var p=lid("p",10);
    List<Ident> s1=kind.equals("known")?List.of(a2,a3):List.of(a2);
    List<Ident> s2=switch(kind){case "known"->List.of(a2,a3);case "value"->List.of();case "arity"->List.of(a2);default->List.of(a2,a3);};
    Expr body=new CaseE(new App(p,argsOf(s1)),lb(lid("s1",300)),prim(),List.of(new Alt("default",null,null,List.of(),new App(p,argsOf(s2)))));
    var staging=new Bind(lb(p),cl("updatable",List.of(a1),List.of(),new App(fun,List.of(va(a1)))));
    Expr entryBody=new LetE(false,false,List.of(staging),body);
    List<Bind> tops=new ArrayList<>();
    if(known){var x1=lid("x1",21);var x2=lid("x2",22);var x3=lid("x3",23);
      tops.add(new Bind(new Binder(callee,INT,true),cl("reentrant",List.of(),List.of(lb(x1),lb(x2),lb(x3)),new OpE(pop(),List.of(va(x1),va(x2)),INT,null))));}
    tops.add(new Bind(new Binder(entry,INT,true),cl("reentrant",List.of(),List.of(lb(a1),lb(a2),lb(a3)),entryBody)));
    var ext=known?Map.<String,External>of():Map.of(fun.key(),new External(fun,3,null,null,List.of(Rep.LIFTED,Rep.LIFTED,Rep.LIFTED,Rep.LIFTED),false));
    return new Doc("main",mod,List.of(),List.of(new BindGroup(false,tops)),Map.of(),Map.of(),ext,new Interface("a".repeat(32),Map.of()));
  }
  static Map<String,int[]> CNT=new HashMap<>();
  static void walk(Expr e){ if(e==null)return;
    if(e instanceof App a){CNT.computeIfAbsent(a.fun().key(),k->new int[2])[0]++; CNT.get(a.fun().key())[1]=Math.max(CNT.get(a.fun().key())[1],a.args().size());}
    else if(e instanceof CaseE c){walk(c.scrut()); for(Alt a:c.alts())walk(a.rhs());}
    else if(e instanceof LetE l){for(Bind b:l.binds())walk(b.rhs() instanceof Closure cl?cl.body():null); walk(l.body());}
    else if(e instanceof TickE t)walk(t.body()); }
  static String run(String name,Doc pre,String pass,String rule,String funKey,String stagKey){
    JstgVerify.verify(pre); var ctx=new OptCtx(true,4); Doc post=JstgOpt.run(pre,pass,ctx);
    String v="ok"; try{JstgVerify.verify(post);}catch(Throwable t){v="FAIL";}
    CNT.clear(); for(Item it:post.bindings()) if(it instanceof BindGroup g) for(Bind b:g.binds()) if(b.rhs() instanceof Closure c) walk(c.body());
    var fc=CNT.getOrDefault(funKey,new int[2]); var sc=CNT.getOrDefault(stagKey,new int[2]);
    long rw=ctx.statsFor(pass).counters().getOrDefault("rewrote/"+rule,0L);
    return name+" rw="+rw+",fun="+fc[0]+"/"+fc[1]+",stag="+sc[0]+",verify="+v; }
  static Ident id(String k){return new Ident(k,"binding",null,null,"v",k,null,0);}
  static Bind pap(String name,String fun,String... as){List<Arg> r=new ArrayList<>();for(String a:as)r.add(new VarArg(id(a)));return new Bind(new Binder(id(name),List.of(Rep.LIFTED),false),new Closure("non-updatable",null,List.of(),List.of(),new App(id(fun),r),List.of(),false));}
  static LetE let(Bind b,Expr body){return new LetE(false,false,List.of(b),body);}
  static String deep(int n){
    Expr e=new App(id("p"+n),List.of(new VarArg(id("a"+(n+1)))));
    for(int i=n;i>=1;i--) e=let(pap("p"+i,i==1?"f":"p"+(i-1),"a"+i),e);
    Expr out=PapCoalesce.coalesceLets((LetE)e,k->false);
    return out instanceof App a? a.fun().key()+"/"+a.args().size() : "notapp"; }
  public static void main(String[] z){
    var pKey=lid("p",10).key();
    System.out.println(run("fanext",fan("FanExt","ext"),PapForwardSplicePass.NAME,PapForwardSplicePass.PAP_FORWARD_SPLICE,top("ExtFanExt","extF").key(),pKey));
    System.out.println(run("knownfan-spc",fan("FanKnown","known"),StagedPapCompletePass.NAME,StagedPapCompletePass.PAP_COMPLETE,top("FanKnown","callee").key(),pKey));
    System.out.println(run("knownfan-pfs",fan("FanKnown","known"),PapForwardSplicePass.NAME,PapForwardSplicePass.PAP_FORWARD_SPLICE,top("FanKnown","callee").key(),pKey));
    System.out.println(run("fanvalue",fan("FanVal","value"),PapForwardSplicePass.NAME,PapForwardSplicePass.PAP_FORWARD_SPLICE,top("ExtFanVal","extF").key(),pKey));
    System.out.println(run("fanarity-spc",fan("FanAr","arity"),StagedPapCompletePass.NAME,StagedPapCompletePass.PAP_COMPLETE,top("FanAr","callee").key(),pKey));
    System.out.println(run("fanarity-pfs",fan("FanAr","arity"),PapForwardSplicePass.NAME,PapForwardSplicePass.PAP_FORWARD_SPLICE,top("FanAr","callee").key(),pKey));
    System.out.println("deep16 "+deep(16));
    Expr e20=new App(id("p20"),List.of(new VarArg(id("a21"))));
    for(int i=20;i>=1;i--) e20=let(pap("p"+i,i==1?"f":"p"+(i-1),"a"+i),e20);
    System.out.println("deep20 same="+(PapCoalesce.coalesceLets((LetE)e20,k->false)==e20));
    Expr tick=PapCoalesce.coalesceLets(let(pap("p","f","x"),new TickE("tk",new App(id("p"),List.of(new VarArg(id("y")))))),k->false);
    System.out.println("tick "+(tick instanceof TickE t&&t.body() instanceof App a?a.fun().key()+"/"+a.args().size():"bad"));
    Expr dang=PapCoalesce.coalesceLets(let(pap("p","f","x"),let(pap("q","g","x"),new App(id("p"),List.of(new VarArg(id("q")))))),k->false);
    System.out.println("dangling "+(dang instanceof LetE l&&l.body() instanceof App a?a.fun().key()+"/"+a.args().size():"bad"));
    LetE one=let(pap("p","f","x"),new App(id("p"),List.of(new VarArg(id("y")))));
    System.out.println("knownneg same="+(PapCoalesce.coalesceLets(one,k->k.equals("f"))==one));
  }
}
"""
EXPECTED = {
    "fanext": "rw=2,fun=2/3,stag=0,verify=ok",
    "knownfan-spc": "rw=2,fun=2/3,stag=0,verify=ok",
    "knownfan-pfs": "rw=0,fun=1/1,stag=2,verify=ok",
    "fanvalue": "rw=0,fun=1/1,stag=2,verify=ok",
    "fanarity-spc": "rw=0,fun=1/1,stag=2,verify=ok",
    "fanarity-pfs": "rw=0,fun=1/1,stag=2,verify=ok",
    "deep16": "f/17",
    "deep20": "same=true",
    "tick": "f/2",
    "dangling": "f/2",
    "knownneg": "same=true",
}
class PapSpliceCoalesceTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w287-", dir="/tmp") as td:
            src = Path(td) / "W287Probe.java"; src.write_text(PROBE, encoding="utf-8")
            cp = [str(BUILD / "compiler"), str(BUILD / "rts")]; classes = cached_javac([src], classpath=cp)
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([shutil.which("java"), "-cp", os.pathsep.join([str(classes)] + cp), "ghcjvm.compiler.W287Probe"], capture_output=True, text=True, timeout=300, env=env, check=False)
        self.assertEqual(out.returncode, 0, out.stderr[-1500:] + "\n" + out.stdout[-1500:])
        return dict(l.split(" ", 1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got = self._run(); print("\n" + "\n".join(f"{k} {v}" for k, v in sorted(got.items())))
        for k, w in EXPECTED.items(): self.assertEqual(got.get(k), w, f"{k}: want {w}, legs={got}")
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
