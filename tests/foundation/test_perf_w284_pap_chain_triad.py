#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w284-s2c): multi-step PAP chains flatten flat.

Regression: ``let p1 = F a in let p2 = p1 b in p2 c`` (arity 3) reached
neither pass's flat exact-arity call (staged-pap-complete resolves only
top-level callees; pap-forward-splice capped fixpoint sweeps at 8).
Positive: 2-step + fan-out + 10-step chains flatten to ``F a b c ..``
with staging keys gone and JstgVerify green; pap-forward repairs the
nested-closure free list (FV) exactly.
Negative: under-saturated bare use, over-saturated site, and a parg-key
shadow on the definition-to-use path never flatten to the callee.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
REPO = Path(__file__).resolve().parents[2]
BUILD = REPO / ".build" / "jvm"
PROBE = r"""
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.*;
import ghcjvm.rts.Json;
import java.util.*;
public final class W284Probe {
  static final List<Rep> INT = List.of(Rep.INT);
  static Ident top(String m,String n){Map<String,Object> x=new LinkedHashMap<>();x.put("entity","binding");x.put("module",m);x.put("name",n);x.put("ns","v");x.put("unit","main");return new Ident(Json.render(x),"binding","main",m,"v",n,null,-1);}
  static Ident lid(String n,int o){Map<String,Object> x=new LinkedHashMap<>();x.put("entity","binding");x.put("name",n);x.put("ns","v");x.put("ord",o);return new Ident(Json.render(x),"binding",null,null,"v",n,null,o);}
  static Binder lb(Ident id){return new Binder(id,INT,false);}
  static AltType prim(){return new AltType("prim",0,null,Rep.INT);}
  static Op pop(){return new Op("primop","+#",null,null,null,null,null);}
  static Closure cl(String u,List<Ident> f,List<Binder> a,Expr b){return new Closure(u,"none",f,a,b,INT,false);}
  // arity-(n+1) callee summing all formals; entry = chain of n stagings.
  static Doc chain(int n,String mod,int variant){
    var callee=top(mod,"callee"); var entry=top(mod,"entry");
    List<Binder> fa=new ArrayList<>(), ca=new ArrayList<>();
    for(int i=1;i<=n+1;i++){fa.add(lb(lid("a"+i,i))); ca.add(lb(lid("x"+i,100+i)));}
    Expr ce=new OpE(pop(),List.of(new VarArg(lid("s"+(n-1),200+n-1)),new VarArg(ca.get(n).id())),INT,null);
    for(int i=n-1;i>=1;i--){var s=lid("s"+i,200+i); var prev=i==1?ca.get(0).id():lid("s"+(i-1),200+i-1); var inner=ce; ce=new CaseE(new OpE(pop(),List.of(new VarArg(prev),new VarArg(ca.get(i).id())),INT,null),lb(s),prim(),List.of(new Alt("default",null,null,List.of(),inner)));}
    List<Bind> tops=new ArrayList<>(List.of(new Bind(new Binder(callee,INT,true),cl("reentrant",List.of(),ca,ce))));
    Expr body;
    var plast=lid("p"+n,10+n); var alast=new VarArg(lid("a"+(n+1),n+1));
    if(variant==0) body=new App(plast,List.of(alast));
    else if(variant==1) body=new App(plast,List.of());
    else if(variant==2) body=new App(plast,List.of(alast,new VarArg(lid("a"+(n+1),n+1))));
    else if(variant==3){var s=lid("s",300); body=new CaseE(new OpE(pop(),List.of(new VarArg(lid("a1",1)),new VarArg(lid("a2",2))),INT,null),lb(lid("a2",2)),prim(),List.of(new Alt("default",null,null,List.of(),new App(plast,List.of(alast)))));}
    else if(variant==4){var s=lid("s",300); var s2=lid("s2",301); Expr tail=new OpE(pop(),List.of(new VarArg(s),new VarArg(s2)),INT,null); Expr inner2=new CaseE(new App(plast,List.of(alast)),lb(s2),prim(),List.of(new Alt("default",null,null,List.of(),tail))); body=new CaseE(new App(plast,List.of(alast)),lb(s),prim(),List.of(new Alt("default",null,null,List.of(),inner2)));}
    else {var x=lid("x",400); var w=lid("w",401); var wb=new Bind(lb(w),cl("reentrant",List.of(plast),List.of(lb(x)),new App(plast,List.of(new VarArg(x))))); body=new LetE(false,false,List.of(wb),new App(w,List.of(alast)));}
    for(int i=n;i>=1;i--){var p=lid("p"+i,10+i); Ident fun=i==1?callee:lid("p"+(i-1),10+i-1); List<Ident> free=i==1?List.of(lid("a1",1)):List.of(lid("p"+(i-1),10+i-1),lid("a"+i,i)); body=new LetE(false,false,List.of(new Bind(lb(p),cl("updatable",free,List.of(),new App(fun,List.of(new VarArg(lid("a"+i,i))))))),body);}
    tops.add(new Bind(new Binder(entry,INT,true),cl("reentrant",List.of(),fa,body)));
    return new Doc("main",mod,List.of(),List.of(new BindGroup(false,tops)),Map.of(),Map.of(),Map.of(),new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",Map.of()));
  }
  static Map<String,int[]> CNT=new HashMap<>();
  static void walk(Expr e){ if(e==null)return;
    if(e instanceof App a){CNT.computeIfAbsent(a.fun().key(),k->new int[2])[0]++; CNT.get(a.fun().key())[1]=Math.max(CNT.get(a.fun().key())[1],a.args().size());}
    else if(e instanceof CaseE c){walk(c.scrut()); for(Alt a:c.alts())walk(a.rhs());}
    else if(e instanceof LetE l){for(Bind b:l.binds())walk(b.rhs() instanceof Closure cl?cl.body():null); walk(l.body());}
    else if(e instanceof TickE t)walk(t.body()); }
  static String run(String name,Doc pre,String calleeKey,List<String> ps){
    JstgVerify.verify(pre); CNT.clear();
    for(Item it:pre.bindings()) if(it instanceof BindGroup g) for(Bind b:g.binds()) if(b.rhs() instanceof Closure c) walk(c.body());
    StringBuilder sb=new StringBuilder(name);
    for(String pass:new String[]{StagedPapCompletePass.NAME,PapForwardSplicePass.NAME}){
      var ctx=new OptCtx(true,4); Doc post=JstgOpt.run(pre,pass,ctx);
      String v="ok"; try{JstgVerify.verify(post);}catch(Throwable t){v="FAIL";}
      Map<String,int[]> save=new HashMap<>(CNT); CNT.clear();
      for(Item it:post.bindings()) if(it instanceof BindGroup g) for(Bind b:g.binds()) if(b.rhs() instanceof Closure c) walk(c.body());
      var cc=CNT.getOrDefault(calleeKey,new int[2]); long rw=ctx.statsFor(pass).counters().getOrDefault("rewrote/"+(pass.equals(PapForwardSplicePass.NAME)?PapForwardSplicePass.PAP_FORWARD_SPLICE:StagedPapCompletePass.PAP_COMPLETE),0L);
      sb.append(pass.equals(PapForwardSplicePass.NAME)?" pfs=":" spc=").append(rw).append(",callee=").append(cc[0]).append("/").append(cc[1]).append(",stag=");
      for(String p:ps) sb.append(CNT.getOrDefault(p,new int[2])[0]).append("/");
      sb.append(",verify=").append(v); CNT.clear(); CNT.putAll(save);
    } return sb.toString(); }
  public static void main(String[] z){
    for(int[] cfg:new int[][]{{2,0},{2,4},{10,0},{20,0},{2,1},{2,2},{2,3},{2,5}}){
      int n=cfg[0],v=cfg[1]; String mod="Chain"+n+"v"+v;
      Doc d=chain(n,mod,v); List<String> ps=new ArrayList<>();
      for(int i=1;i<=n;i++)ps.add(lid("p"+i,10+i).key());
      System.out.println(run("n"+n+"v"+v,d,top(mod,"callee").key(),ps));
    }
  }
}
"""
# variant: 0 flat site, 1 bare (under), 2 over, 3 shadowed parg, 4 fan-out, 5 nested closure (FV repair)
EXPECTED = {
    "n2v0": "spc=1,callee=1/3,stag=0/0/,verify=ok pfs=2,callee=1/3,stag=0/0/,verify=ok",
    "n2v4": "spc=2,callee=2/3,stag=0/0/,verify=ok pfs=0,callee=1/1,stag=1/2/,verify=ok",
    "n10v0": "spc=1,callee=1/11,stag=0/0/0/0/0/0/0/0/0/0/,verify=ok pfs=10,callee=1/11,stag=0/0/0/0/0/0/0/0/0/0/,verify=ok",
    "n20v0": "spc=1,callee=1/21,stag=" + "0/"*20 + ",verify=ok pfs=20,callee=1/21,stag=" + "0/"*20 + ",verify=ok",
    "n2v1": "spc=0,callee=1/1,stag=1/1/,verify=ok pfs=0,callee=1/1,stag=1/1/,verify=ok",
    "n2v2": "spc=0,callee=1/1,stag=1/1/,verify=ok pfs=1,callee=1/1,stag=1/0/,verify=ok",
    "n2v3": "spc=0,callee=1/1,stag=1/1/,verify=ok pfs=0,callee=1/1,stag=1/1/,verify=ok",
    "n2v5": "spc=0,callee=1/1,stag=1/1/,verify=ok pfs=2,callee=1/3,stag=0/0/,verify=ok",
}
class PapChainTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir() or not (BUILD/"rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w284-",dir="/tmp") as td:
            src=Path(td)/"W284Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts")]; classes=cached_javac([src],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W284Probe"],capture_output=True,text=True,timeout=300,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1500:]+"\n"+out.stdout[-1500:])
        return dict(l.split(" ",1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got=self._run(); print("\n"+"\n".join(f"{k} {v}" for k,v in sorted(got.items())))
        for k,w in EXPECTED.items(): self.assertEqual(got.get(k),w,f"{k}: want {w}, legs={got}")
    def test_guards_present(self):
        for f,marks in (("StagedPapCompletePass.java",("resolveChain","chainPrefix")),("PapForwardSplicePass.java",("chainBound","maxSweeps"))):
            t=(REPO/"jvm/compiler/src/ghcjvm/compiler/opt"/f).read_text(encoding="utf-8")
            for m in marks: self.assertIn(m,t)
if __name__=="__main__": unittest.main()
