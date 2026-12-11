#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w294-e01): saturated-tail-call must not leak tops into local frees.

Regression: at 9593a1c71 the let-stepped retargeting in
SaturatedTailCallPass rebuilt a peeled let thunk at a saturated site
by substituting the wrapper formals with the site actuals and copying
each substituted ident into the rebuilt closure's free list. When an
actual was a top-level binding (bspt/life/simple passing e.g.
Params.treeRegion into a strict worker), the rebuilt local closure
captured a non-local ident, and JSTG verify failed after the pass
with "non-local free variable ... in local closure". Positive: a
site passing only local actuals still retargets and keeps exactly
those locals in the rebuilt thunk's free list. Negative: a peeled
let thunk that already names a non-local free variable is never
admitted (the layer does not peel, the wrapper never registers),
exercised through direct apply since that shape is only reachable
pre-verification.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
import sys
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
public final class W294E01Probe {
  static Ident top(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"binding","main","Demo","v",n,null,-1);}
  static Ident loc(String n,int o){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("name",n);m.put("ns","v");m.put("ord",o);return new Ident(ghcjvm.rts.Json.render(m),"binding",null,null,"v",n,null,o);}
  static Binder bd(Ident i){return new Binder(i,List.of(Rep.LIFTED),false);}
  static Binder bdR(Ident i,Rep... rs){return new Binder(i,List.of(rs),false);}
  static Closure fun(List<Binder> a,Expr b){return new Closure("reentrant","none",List.of(),List.copyOf(a),b,List.of(Rep.LIFTED),false);}
  static VarArg v(Ident i){return new VarArg(i);}
  static Lit lit0(){return new Lit("number","Int#","0",null,null,null,null,null);}
  static Doc docOf(List<Item> items){Ident term=top("term");
    Map<String,External> ex=Map.of(term.key(),new External(term,2,"x","",List.of(Rep.LIFTED,Rep.LIFTED),false));
    return new Doc("main","Demo",List.of(),List.copyOf(items),Map.of(),Map.of(),ex,new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
  static BindGroup grp(Ident id,Closure c){return new BindGroup(false,List.of(new Bind(bd(id),c)));}
  static void walk(Expr e,java.util.function.Consumer<Expr> w){w.accept(e);
    if(e instanceof CaseE c){walk(c.scrut(),w);for(Alt a:c.alts())walk(a.rhs(),w);}
    else if(e instanceof LetE l){for(Bind b:l.binds())if(b.rhs() instanceof Closure cl)walk(cl.body(),w);walk(l.body(),w);}
    else if(e instanceof TickE t)walk(t.body(),w);}
  static boolean calls(Expr e,String n){boolean[] f={false};walk(e,x->{if(x instanceof App a&&a.fun().name().equals(n))f[0]=true;});return f[0];}
  static Expr bodyOf(Doc d,String name){for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().equals(name)&&b.rhs() instanceof Closure c)return c.body();return null;}
  static List<String> freeNames(Expr e){List<String> r=new ArrayList<>();walk(e,x->{if(x instanceof LetE l)for(Bind b:l.binds())if(b.rhs() instanceof Closure c)for(Ident i:c.free())r.add(i.name());});return r;}
  static Doc run(Doc d,JstgPass p){return JstgOpt.runPasses(d,List.of(p),new OptCtx(true,4));}
  static Doc mkDoc(int B,int mode){Ident w=top("w"),fc=top("fc"),term=top("term"),region=top("treeRegion");
    Ident p=loc("p",B),q=loc("q",B+1),t1=loc("t1",B+2),u=loc("u",B+10),u2=loc("u2",B+11);
    Op plus=new Op("primop","+#",null,null,null,null,null);
    List<Ident> tFree=mode==2?List.of(p,region):List.of(p,q);
    Expr tBody=new OpE(plus,List.of(v(p),mode==2?v(region):v(q)),List.of(Rep.INT),null);
    Closure thunk=new Closure("single-entry","none",tFree,List.of(),tBody,List.of(Rep.INT),false);
    Expr wBody=new LetE(false,false,List.of(new Bind(bdR(t1,Rep.INT),thunk)),new App(term,List.of(v(t1),v(p))));
    Expr fcBody;List<Binder> fcArgs;
    if(mode==1){fcArgs=List.of(bd(u),bd(u2));fcBody=new App(w,List.of(v(u),v(u2)));}
    else{fcArgs=List.of(bd(u));fcBody=new App(w,List.of(v(region),v(u)));}
    Expr regBody=new App(term,List.of(new LitArg(lit0()),new LitArg(lit0())));
    return docOf(List.of(grp(w,fun(List.of(bd(p),bd(q)),wBody)),grp(region,fun(List.of(),regBody)),grp(fc,fun(fcArgs,fcBody))));}
  static void regLeg(){boolean ver=false,term=false,w=false;List<String> fr=List.of();
    try{Doc out=run(mkDoc(100,0),new SaturatedTailCallPass());JstgVerify.verify(out);ver=true;
      Expr b=bodyOf(out,"fc");term=calls(b,"term");w=calls(b,"w");fr=freeNames(b);}
    catch(RuntimeException ex){System.out.println("r-ex "+ex.getClass().getSimpleName());}
    System.out.println("r-verify "+ver);System.out.println("r-term "+term);System.out.println("r-w "+w);
    System.out.println("r-free-region "+fr.contains("treeRegion"));System.out.println("r-free-u "+fr.contains("u"));}
  static void posLeg(){boolean ver=false,term=false;List<String> fr=List.of();
    try{Doc out=run(mkDoc(200,1),new SaturatedTailCallPass());JstgVerify.verify(out);ver=true;
      Expr b=bodyOf(out,"fc");term=calls(b,"term");fr=freeNames(b);}
    catch(RuntimeException ex){System.out.println("p-ex "+ex.getClass().getSimpleName());}
    System.out.println("p-verify "+ver);System.out.println("p-term "+term);
    System.out.println("p-free-u "+fr.contains("u"));System.out.println("p-free-u2 "+fr.contains("u2"));}
  static void negLeg(){Doc out=new SaturatedTailCallPass().apply(new OptCtx(true,4),mkDoc(300,2));Expr b=bodyOf(out,"fc");
    System.out.println("n-term "+calls(b,"term"));System.out.println("n-w "+calls(b,"w"));}
  public static void main(String[] a){regLeg();posLeg();negLeg();System.out.println("w294e01-probe ok");}
}
"""
EXPECTED={"r-verify":"true","r-term":"true","r-w":"false","r-free-region":"false",
"r-free-u":"true","p-verify":"true","p-term":"true","p-free-u":"true","p-free-u2":"true",
"n-term":"false","n-w":"true"}
class SaturatedTailFvTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir():
            raise unittest.SkipTest("needs javac and built compiler classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w294e01-",dir="/tmp") as td:
            src=Path(td)/"W294E01Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts"),str(BUILD/"validator")]
            classes=cached_javac([src,OPT/"SaturatedTailCallPass.java",OPT/"TailLoopPass.java"],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W294E01Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:]+"\n"+out.stdout[-1000:])
        self.assertIn("w294e01-probe ok",out.stdout)
        return dict(l.split(" ",1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items(): self.assertEqual(got.get(k),w,f"{k}: want {w}, legs={got}")
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()),140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]),[])
    def test_guards_present(self):
        st=(OPT/"SaturatedTailCallPass.java").read_text(encoding="utf-8")
        for m in ("Local-only capture lists","isLocal()","rebuildFreeList"): self.assertIn(m,st)
        self.assertNotIn("w294e01probe",(st).lower())
if __name__=="__main__": unittest.main()
