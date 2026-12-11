#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w286-e14): nested known-tag switches + strict-worker unbox.

Regression: FoldCasePass returned a substituted arm whose nested case over a
now-known constructor field stayed unfolded (no fixpoint); ConstructorSpecialize
case-float duplicated the outer case incl. its default into every inner arm;
SaturatedTailCallPass refused strict workers behind two forcing cases.
Fix: known-tag specialization picks the single outer hit arm per inner arm
(no duplicated default branches) in FoldCase + ConstructorSpecialize (the
latter before case-float); FoldCase refolds substituted nested cases;
SaturatedTailCall registers chained single-arm forcing frames and rebuilds
them nested at saturated sites.
Positive: same-tag inner (Left/Right arms both Right) collapses outer;
two-layer strict worker retargets to the external terminus.
Negative: mixed-tag inner arms never specialize; a worker whose second
forcing scrutinee is neither formal nor arm binder never registers.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
import sys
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
  static VarArg v(Ident i){return new VarArg(i);}
  static Expr force(Ident i){return new App(i,List.of());}
  static Expr conE(String c,Arg... as){return new ConE(con(c),List.of(as),List.of());}
  static AltType alg(){return new AltType("alg",0,null,Rep.LIFTED);}
  static Doc docOf(List<Item> items){Map<String,Constructor> c=new LinkedHashMap<>();Ident ty=top("Ty"),ty2=top("Ty2");
    for(String n:List.of("Nil","Leaf"))c.put(con(n).key(),new Constructor(con(n),ty,0,0,List.of(),null));
    for(String n:List.of("Cons","Left","Right","Inner","MkV","MkW"))c.put(con(n).key(),new Constructor(con(n),ty,1,1,List.of(Rep.LIFTED),null));
    c.put(con("Outer").key(),new Constructor(con("Outer"),ty2,0,1,List.of(Rep.LIFTED),null));
    c.put(con("Other").key(),new Constructor(con("Other"),ty2,1,0,List.of(),null));
    Ident term=top("term");Map<String,External> ex=Map.of(term.key(),new External(term,2,"x","",List.of(Rep.LIFTED,Rep.LIFTED),false));
    return new Doc("main","Demo",List.of(),List.copyOf(items),c,Map.of(),ex,new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
  static BindGroup grp(Ident id,Closure c){return new BindGroup(false,List.of(new Bind(bd(id),c)));}
  static int[] cnt(Expr e){int[] r={0,0};walk(e,x->{if(x instanceof CaseE ce){r[0]++;for(Alt a:ce.alts())if(a.c().equals("default"))r[1]++;}});return r;}
  static void walk(Expr e,java.util.function.Consumer<Expr> w){w.accept(e);
    if(e instanceof CaseE c){walk(c.scrut(),w);for(Alt a:c.alts())walk(a.rhs(),w);}
    else if(e instanceof LetE l){for(Bind b:l.binds())if(b.rhs() instanceof Closure cl)walk(cl.body(),w);walk(l.body(),w);}
    else if(e instanceof TickE t)walk(t.body(),w);}
  static Expr bodyOf(Doc d,String name){for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().equals(name)&&b.rhs() instanceof Closure c)return c.body();return null;}
  static Doc run(Doc d,JstgPass p,boolean lint){return JstgOpt.runPasses(d,List.of(p),new OptCtx(lint,4));}
  static Doc nestedDoc(int B,boolean mixed){Ident fc=top("fc"),other=top("fother");
    Ident x=loc("xo",B),z=loc("zo",B+1),scr=loc("scr",B+2),h=loc("h",B+3),t=loc("t",B+4),oscr=loc("oscr",B+5),r=loc("r",B+6),e=loc("e",B+7),dfl=loc("zo",B+1);
    Expr in2=mixed?conE("Left",v(h)):conE("Right",v(h));
    Expr inner=new CaseE(force(x),bd(scr),alg(),List.of(new Alt("data",con("Nil"),null,List.of(),conE("Right",v(z))),new Alt("data",con("Cons"),null,List.of(bd(h),bd(t)),in2)));
    Expr outer=new CaseE(inner,bd(oscr),alg(),List.of(new Alt("data",con("Left"),null,List.of(bd(e)),force(e)),new Alt("data",con("Right"),null,List.of(bd(r)),force(r)),new Alt("default",null,null,List.of(),force(dfl))));
    return docOf(List.of(grp(fc,fun(List.of(bd(x),bd(z)),outer)),grp(other,fun(List.of(bd(z)),force(z)))));}
  static void foldNested(){Doc out=run(nestedDoc(100,false),new FoldCasePass(),true);JstgVerify.verify(out);int[] n=cnt(bodyOf(out,"fc"));
    System.out.println("p-fold-cases "+n[0]);System.out.println("p-fold-defaults "+n[1]);}
  static void foldMixed(){Doc out=run(nestedDoc(200,true),new FoldCasePass(),true);int[] n=cnt(bodyOf(out,"fc"));System.out.println("n-mixed-cases "+n[0]);}
  static void conNested(){Doc out=run(nestedDoc(300,false),new ConstructorSpecializePass(),true);JstgVerify.verify(out);int[] n=cnt(bodyOf(out,"fc"));
    System.out.println("p-csp-cases "+n[0]);System.out.println("p-csp-defaults "+n[1]);}
  static void conField(){int B=400;Ident fc=top("cc"),x=loc("x",B),scr=loc("scr",B+1),f=loc("f",B+2),scr2=loc("scr2",B+3),y=loc("y",B+4);
    Expr inner=new CaseE(conE("Inner",v(f)),bd(scr2),alg(),List.of(new Alt("data",con("Inner"),null,List.of(bd(y)),force(y))));
    Expr body=new CaseE(conE("Outer",v(x)),bd(scr),alg(),List.of(new Alt("data",con("Outer"),null,List.of(bd(f)),inner),new Alt("data",con("Other"),null,List.of(),force(x))));
    Doc out=run(docOf(List.of(grp(fc,fun(List.of(bd(x)),body)))),new FoldCasePass(),true);JstgVerify.verify(out);
    System.out.println("p-confield-cases "+cnt(bodyOf(out,"cc"))[0]);}
  static Doc satDoc(int B,boolean bad){Ident w=top("w1"),caller=top("fc1"),term=top("term");
    Ident s=loc("s",B),acc=loc("acc",B+1),a=loc("a",B+2),b=loc("b",B+3),scr=loc("scr",B+4),scr2=loc("scr2",B+5),cs=loc("cs",B+6),ca=loc("ca",B+7);
    Expr scrut2=bad?new App(term,List.of(v(a),v(acc))):force(a);
    Expr inner=new CaseE(scrut2,bd(scr2),alg(),List.of(new Alt("data",con("MkV"),null,List.of(bd(b)),new App(term,List.of(v(b),v(acc))))));
    Expr body=new CaseE(force(s),bd(scr),alg(),List.of(new Alt("data",con("MkW"),null,List.of(bd(a)),inner)));
    Doc d=docOf(List.of(grp(w,fun(List.of(bd(s),bd(acc)),body)),grp(caller,fun(List.of(bd(cs),bd(ca)),new App(w,List.of(v(cs),v(ca)))))));
    return d;}
  static void sat(){Doc out=run(satDoc(500,false),new SaturatedTailCallPass(),true);JstgVerify.verify(out);Expr b=bodyOf(out,"fc1");
    boolean[] w1={false},term={false};walk(b,e->{if(e instanceof App a){if(a.fun().name().equals("w1"))w1[0]=true;if(a.fun().name().equals("term"))term[0]=true;}});
    System.out.println("p-sat-cases "+cnt(b)[0]);System.out.println("p-sat-w1 "+w1[0]);System.out.println("p-sat-term "+term[0]);}
  static void satNeg(){Doc out=run(satDoc(600,true),new SaturatedTailCallPass(),true);Expr b=bodyOf(out,"fc1");
    boolean[] term={false};walk(b,e->{if(e instanceof App a&&a.fun().name().equals("term"))term[0]=true;});
    System.out.println("n-sat-term "+term[0]);}
  public static void main(String[] a){foldNested();foldMixed();conNested();conField();sat();satNeg();System.out.println("w286-probe ok");}
}
"""
EXPECTED={"p-fold-cases":"1","p-fold-defaults":"0","n-mixed-cases":"2",
"p-csp-cases":"1","p-csp-defaults":"0","p-confield-cases":"0",
"p-sat-cases":"2","p-sat-w1":"false","p-sat-term":"true","n-sat-term":"false"}
class W286ENestedTagTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir():
            raise unittest.SkipTest("needs javac and built compiler classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w286-",dir="/tmp") as td:
            src=Path(td)/"W286Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts"),str(BUILD/"validator")]
            classes=cached_javac([src,OPT/"FoldCasePass.java",OPT/"ConstructorSpecializePass.java",OPT/"SaturatedTailCallPass.java"],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W286Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:])
        self.assertIn("w286-probe ok",out.stdout)
        return dict(l.split(" ",1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items(): self.assertEqual(got.get(k),w,f"{k}: want {w}, legs={got}")
    def test_guards_present(self):
        fc=(OPT/"FoldCasePass.java").read_text(encoding="utf-8");cs=(OPT/"ConstructorSpecializePass.java").read_text(encoding="utf-8");st=(OPT/"SaturatedTailCallPass.java").read_text(encoding="utf-8")
        for m in ("nested-known-tag","collapseNestedKnownTag"): self.assertIn(m,fc)
        for m in ("known-tag-specialize","tryKnownTagSpecialize"): self.assertIn(m,cs)
        for m in ("Chained forcing frames","registerFramedChain"): self.assertIn(m,st)
        self.assertNotIn("w286probe",(fc+cs+st).lower())
if __name__=="__main__": unittest.main()
