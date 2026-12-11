#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w290-e09): known-tag collapse + saturated forwarding.

Regression: FoldCase/ConstructorSpecialize known-tag collapse required every
inner arm to build the SAME tag, so a mixed-tag inner switch (Left+Right
arms, outer hits for both) stayed unfolded or case-float duplicated the
outer case; ConstructorSpecialize con-reduce missed a ticked constructor
scrutinee; SaturatedTailCall refused plain/framed forwarding INTO a framed
wrapper, so a strict worker chaining two forcing frames never retargeted.
Positive: mixed-tag switches collapse per-tag to one case with no default;
ticked known constructors reduce with the tick re-wrapped once; a
framed->framed worker chain composes both frames onto the external terminus.
Negative: an outer switch missing a hit for one inner tag (and no default)
never collapses; a ticked con-reduce whose hit mentions the case binder
fails closed; a frame-binder collision across composed frames refuses.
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
public final class W290E09Probe {
  static Ident top(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"binding","main","Demo","v",n,null,-1);}
  static Ident loc(String n,int o){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("name",n);m.put("ns","v");m.put("ord",o);return new Ident(ghcjvm.rts.Json.render(m),"binding",null,null,"v",n,null,o);}
  static Ident con(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","data_con");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"data_con","main","Demo","v",n,null,-1);}
  static Binder bd(Ident i){return new Binder(i,List.of(Rep.LIFTED),false);}
  static Closure fun(List<Binder> a,Expr b){return new Closure("reentrant","none",List.of(),List.copyOf(a),b,List.of(Rep.LIFTED),false);}
  static VarArg v(Ident i){return new VarArg(i);}
  static Expr force(Ident i){return new App(i,List.of());}
  static Expr conE(String c,Arg... as){return new ConE(con(c),List.of(as),List.of());}
  static AltType alg(){return new AltType("alg",0,null,Rep.LIFTED);}
  static Doc docOf(List<Item> items){Map<String,Constructor> c=new LinkedHashMap<>();Ident ty=top("Ty"),ty2=top("Ty2");
    for(String n:List.of("Nil","Leaf"))c.put(con(n).key(),new Constructor(con(n),ty,0,0,List.of(),null));
    for(String n:List.of("Cons","Left","Right","Inner","MkV","MkW"))c.put(con(n).key(),new Constructor(con(n),ty,1,1,List.of(Rep.LIFTED),null));
    c.put(con("Outer").key(),new Constructor(con("Outer"),ty2,0,1,List.of(Rep.LIFTED),null));
    c.put(con("Other").key(),new Constructor(con("Other"),ty2,1,0,List.of(),null));
    c.put(con("Oth1").key(),new Constructor(con("Oth1"),ty2,2,0,List.of(),null));
    c.put(con("Oth2").key(),new Constructor(con("Oth2"),ty2,3,0,List.of(),null));
    Ident term=top("term");Map<String,External> ex=Map.of(term.key(),new External(term,2,"x","",List.of(Rep.LIFTED,Rep.LIFTED),false));
    return new Doc("main","Demo",List.of(),List.copyOf(items),c,Map.of(),ex,new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
  static BindGroup grp(Ident id,Closure c){return new BindGroup(false,List.of(new Bind(bd(id),c)));}
  static int[] cnt(Expr e){int[] r={0,0,0};walk(e,x->{if(x instanceof CaseE ce){r[0]++;for(Alt a:ce.alts())if(a.c().equals("default"))r[1]++;}if(x instanceof TickE)r[2]++;});return r;}
  static void walk(Expr e,java.util.function.Consumer<Expr> w){w.accept(e);
    if(e instanceof CaseE c){walk(c.scrut(),w);for(Alt a:c.alts())walk(a.rhs(),w);}
    else if(e instanceof LetE l){for(Bind b:l.binds())if(b.rhs() instanceof Closure cl)walk(cl.body(),w);walk(l.body(),w);}
    else if(e instanceof TickE t)walk(t.body(),w);}
  static Expr bodyOf(Doc d,String name){for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().equals(name)&&b.rhs() instanceof Closure c)return c.body();return null;}
  static Doc run(Doc d,JstgPass p){return JstgOpt.runPasses(d,List.of(p),new OptCtx(true,4));}
  static boolean calls(Expr e,String n){boolean[] f={false};walk(e,x->{if(x instanceof App a&&a.fun().name().equals(n))f[0]=true;});return f[0];}
  static Doc nestedDoc(int B,int mode){Ident fc=top("fc"),other=top("fother");
    Ident x=loc("xo",B),z=loc("zo",B+1),scr=loc("scr",B+2),h=loc("h",B+3),t=loc("t",B+4),oscr=loc("oscr",B+5),r=loc("r",B+6),e=loc("e",B+7),dfl=loc("zo",B+1);
    Expr inner=new CaseE(force(x),bd(scr),alg(),List.of(new Alt("data",con("Nil"),null,List.of(),conE("Right",v(z))),new Alt("data",con("Cons"),null,List.of(bd(h),bd(t)),conE("Left",v(h)))));
    List<Alt> outer=new ArrayList<>();
    if(mode!=1)outer.add(new Alt("data",con("Right"),null,List.of(bd(r)),force(r)));
    outer.add(new Alt("data",con("Left"),null,List.of(bd(e)),force(e)));
    if(mode==0)outer.add(new Alt("default",null,null,List.of(),force(dfl)));
    if(mode==2){outer.add(new Alt("data",con("Oth1"),null,List.of(),force(dfl)));outer.add(new Alt("data",con("Oth2"),null,List.of(),force(dfl)));outer.add(new Alt("default",null,null,List.of(),force(dfl)));}
    Expr body=new CaseE(inner,bd(oscr),alg(),List.copyOf(outer));
    return docOf(List.of(grp(fc,fun(List.of(bd(x),bd(z)),body)),grp(other,fun(List.of(bd(z)),force(z)))));}
  static void foldMix(){Doc out=run(nestedDoc(100,0),new FoldCasePass());JstgVerify.verify(out);int[] n=cnt(bodyOf(out,"fc"));
    System.out.println("p-fold-cases "+n[0]);System.out.println("p-fold-defaults "+n[1]);}
  static void foldNeg(){Doc out=run(nestedDoc(200,1),new FoldCasePass());int[] n=cnt(bodyOf(out,"fc"));System.out.println("n-fold-cases "+n[0]);}
  static void cspMix(){Doc out=run(nestedDoc(300,2),new ConstructorSpecializePass());JstgVerify.verify(out);int[] n=cnt(bodyOf(out,"fc"));
    System.out.println("p-csp-cases "+n[0]);System.out.println("p-csp-defaults "+n[1]);}
  static Doc tickDoc(int B,boolean bad){Ident fc=top("fc"),x=loc("xo",B),z=loc("zo",B+1),scr=loc("scr",B+2),r=loc("r",B+3);
    Expr hit=bad?force(scr):force(r);
    Expr body=new CaseE(new TickE("tk",conE("Right",v(z))),bd(scr),alg(),List.of(new Alt("data",con("Right"),null,List.of(bd(r)),hit),new Alt("default",null,null,List.of(),force(z))));
    return docOf(List.of(grp(fc,fun(List.of(bd(x),bd(z)),body))));}
  static void cspTick(){Doc out=run(tickDoc(400,false),new ConstructorSpecializePass());JstgVerify.verify(out);int[] n=cnt(bodyOf(out,"fc"));
    System.out.println("p-tick-cases "+n[0]);System.out.println("p-tick-ticks "+n[2]);}
  static void cspTickNeg(){Doc out=run(tickDoc(500,true),new ConstructorSpecializePass());int[] n=cnt(bodyOf(out,"fc"));System.out.println("n-tick-cases "+n[0]);}
  static Doc satDoc(int B,boolean collide){Ident w0=top("w0"),w1=top("w1"),caller=top("fc1"),term=top("term");
    Ident s0=loc("s0",B),acc0=loc("acc0",B+1),b0=loc("b",B+2),c0=loc("cs0",B+3);
    Ident s1=loc("s1",B+10),acc1=loc("acc1",B+11),a1=loc("a",B+12),c1=loc("cs1",B+13);
    Ident armB=collide?loc("a",B+12):b0;
    Expr w0body=new CaseE(force(s0),bd(c0),alg(),List.of(new Alt("data",con("MkV"),null,List.of(bd(armB)),new App(term,List.of(v(armB),v(acc0))))));
    Expr w1body=new CaseE(force(s1),bd(c1),alg(),List.of(new Alt("data",con("MkW"),null,List.of(bd(a1)),new App(w0,List.of(v(a1),v(acc1))))));
    Ident cs=loc("cs",B+20),ca=loc("ca",B+21);
    return docOf(List.of(grp(w0,fun(List.of(bd(s0),bd(acc0)),w0body)),grp(w1,fun(List.of(bd(s1),bd(acc1)),w1body)),grp(caller,fun(List.of(bd(cs),bd(ca)),new App(w1,List.of(v(cs),v(ca)))))));}
  static void satChain(){Doc out=run(satDoc(600,false),new SaturatedTailCallPass());JstgVerify.verify(out);Expr b=bodyOf(out,"fc1");
    System.out.println("p-sat-cases "+cnt(b)[0]);System.out.println("p-sat-term "+calls(b,"term"));System.out.println("p-sat-w1 "+calls(b,"w1"));}
  static void satNeg(){Doc out=run(satDoc(700,true),new SaturatedTailCallPass());Expr b=bodyOf(out,"fc1");
    System.out.println("n-sat-term "+calls(b,"term"));System.out.println("n-sat-w1 "+calls(b,"w1"));}
  public static void main(String[] a){foldMix();foldNeg();cspMix();cspTick();cspTickNeg();satChain();satNeg();System.out.println("w290e09-probe ok");}
}
"""
EXPECTED={"p-fold-cases":"1","p-fold-defaults":"0","n-fold-cases":"2",
"p-csp-cases":"1","p-csp-defaults":"0","p-tick-cases":"0","p-tick-ticks":"1",
"n-tick-cases":"1","p-sat-cases":"2","p-sat-term":"true","p-sat-w1":"false",
"n-sat-term":"false","n-sat-w1":"true"}
class ConspecSaturatedFoldTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir():
            raise unittest.SkipTest("needs javac and built compiler classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w290e09-",dir="/tmp") as td:
            src=Path(td)/"W290E09Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts"),str(BUILD/"validator")]
            classes=cached_javac([src,OPT/"FoldCasePass.java",OPT/"ConstructorSpecializePass.java",OPT/"SaturatedTailCallPass.java"],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W290E09Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:]+"\n"+out.stdout[-1000:])
        self.assertIn("w290e09-probe ok",out.stdout)
        return dict(l.split(" ",1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items(): self.assertEqual(got.get(k),w,f"{k}: want {w}, legs={got}")
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()),140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]),[])
    def test_guards_present(self):
        fc=(OPT/"FoldCasePass.java").read_text(encoding="utf-8");cs=(OPT/"ConstructorSpecializePass.java").read_text(encoding="utf-8");st=(OPT/"SaturatedTailCallPass.java").read_text(encoding="utf-8")
        for m in ("hitsByTag","collapseNestedKnownTag"): self.assertIn(m,fc)
        for m in ("hitsByTag","tryKnownTagSpecialize","tryConReduce"): self.assertIn(m,cs)
        for m in ("Composed forcing frames","composeFrames","composeResolvedPatterns"): self.assertIn(m,st)
        self.assertNotIn("w290e09probe",(fc+cs+st).lower())
if __name__=="__main__": unittest.main()
