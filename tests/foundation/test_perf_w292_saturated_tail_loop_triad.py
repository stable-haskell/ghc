#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w292-e06): let-stepped saturated forwarding + prim tuple tails.

Regression: a strict worker stepping its accumulator in a plain let
before its tail call (`\\s acc -> case s of MkW a -> let acc1 = acc +# a
in w0 acc1`) never registered, so every saturated site kept the
trampoline entry; TailLoop refused a bare multi-lane unboxed-tuple
field and a manifest unboxed-tuple construction under a prim outer,
so the box/unbox tower stayed nested. Positive: the let-stepped
framed worker forwards straight to the external terminus with both
frames rebuilt and the let re-wrapped around the call; a manifest
`(#a#,b#)` arm floats and settles under the prim tuple dispatch; a
bare tuple-field arm floats. Negative: a let binder colliding with a
frame arm binder refuses registration; a tuple field that is not the
inner alt's own field, and a bare non-field variable, keep their nest.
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
public final class W292E06Probe {
  static Ident top(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"binding","main","Demo","v",n,null,-1);}
  static Ident loc(String n,int o){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("name",n);m.put("ns","v");m.put("ord",o);return new Ident(ghcjvm.rts.Json.render(m),"binding",null,null,"v",n,null,o);}
  static Ident con(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","data_con");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"data_con","main","Demo","v",n,null,-1);}
  static Binder bd(Ident i){return new Binder(i,List.of(Rep.LIFTED),false);}
  static Binder bdR(Ident i,Rep... rs){return new Binder(i,List.of(rs),false);}
  static Closure fun(List<Binder> a,Expr b){return new Closure("reentrant","none",List.of(),List.copyOf(a),b,List.of(Rep.LIFTED),false);}
  static VarArg v(Ident i){return new VarArg(i);}
  static Expr force(Ident i){return new App(i,List.of());}
  static Expr conE(String c,List<List<Rep>> ar,Arg... as){return new ConE(con(c),List.of(as),ar);}
  static AltType alg(){return new AltType("alg",0,null,Rep.LIFTED);}
  static AltType prim(int n){return new AltType("prim",n,null,Rep.INT);}
  static Doc docOf(List<Item> items){Map<String,Constructor> c=new LinkedHashMap<>();Ident ty=top("Ty");
    for(String n:List.of("MkV","MkW"))c.put(con(n).key(),new Constructor(con(n),ty,1,1,List.of(Rep.LIFTED),null));
    c.put(con("MkBox").key(),new Constructor(con("MkBox"),ty,2,2,List.of(Rep.INT,Rep.INT),null));
    c.put(con("MkI").key(),new Constructor(con("MkI"),ty,3,1,List.of(Rep.INT),null));
    c.put(con("Tup").key(),new Constructor(con("Tup"),ty,4,2,List.of(Rep.INT,Rep.INT),null));
    Ident term=top("term");Map<String,External> ex=Map.of(term.key(),new External(term,2,"x","",List.of(Rep.LIFTED,Rep.LIFTED),false));
    return new Doc("main","Demo",List.of(),List.copyOf(items),c,Map.of(),ex,new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
  static BindGroup grp(Ident id,Closure c){return new BindGroup(false,List.of(new Bind(bd(id),c)));}
  static void walk(Expr e,java.util.function.Consumer<Expr> w){w.accept(e);
    if(e instanceof CaseE c){walk(c.scrut(),w);for(Alt a:c.alts())walk(a.rhs(),w);}
    else if(e instanceof LetE l){for(Bind b:l.binds())if(b.rhs() instanceof Closure cl)walk(cl.body(),w);walk(l.body(),w);}
    else if(e instanceof TickE t)walk(t.body(),w);}
  static int cnt(Expr e,String k){int[] r={0};walk(e,x->{if(x instanceof CaseE&&k.equals("case"))r[0]++;if(x instanceof LetE&&k.equals("let"))r[0]++;});return r[0];}
  static boolean calls(Expr e,String n){boolean[] f={false};walk(e,x->{if(x instanceof App a&&a.fun().name().equals(n))f[0]=true;});return f[0];}
  static boolean caseOver(Expr e,String n){boolean[] f={false};walk(e,x->{if(x instanceof CaseE c&&c.scrut() instanceof App a&&a.fun().name().equals(n))f[0]=true;});return f[0];}
  static Expr bodyOf(Doc d,String name){for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().equals(name)&&b.rhs() instanceof Closure c)return c.body();return null;}
  static Doc run(Doc d,JstgPass p){return JstgOpt.runPasses(d,List.of(p),new OptCtx(true,4));}
  static Doc satDoc(int B,boolean collide){Ident w0=top("w0"),w1=top("w1"),caller=top("fc1"),term=top("term");
    Ident s0=loc("s0",B),acc0=loc("acc0",B+1),b0=loc("b",B+2),c0=loc("cs0",B+3);
    Ident s1=loc("s1",B+10),acc1=loc("acc1",B+11),a1=loc("a",B+12),c1=loc("cs1",B+13);
    Ident stepK=collide?a1:loc("acc2",B+14);
    Op plus=new Op("primop","+#",null,null,null,null,null);
    Expr step=new OpE(plus,List.of(v(acc1),v(a1)),List.of(Rep.INT),null);
    Closure thunk=new Closure("single-entry","none",List.of(acc1,a1),List.of(),step,List.of(Rep.INT),false);
    Expr w1body=new CaseE(force(s1),bd(c1),alg(),List.of(new Alt("data",con("MkW"),null,List.of(bd(a1)),
      new LetE(false,false,List.of(new Bind(bdR(stepK,Rep.INT),thunk)),new App(w0,List.of(v(a1),v(stepK)))))));
    Expr w0body=new CaseE(force(s0),bd(c0),alg(),List.of(new Alt("data",con("MkV"),null,List.of(bd(b0)),new App(term,List.of(v(b0),v(acc0))))));
    Ident cs=loc("cs",B+20),ca=loc("ca",B+21);
    return docOf(List.of(grp(w0,fun(List.of(bd(s0),bd(acc0)),w0body)),grp(w1,fun(List.of(bd(s1),bd(acc1)),w1body)),grp(caller,fun(List.of(bd(cs),bd(ca)),new App(w1,List.of(v(cs),v(ca)))))));}
  static void satPos(){Doc out=run(satDoc(600,false),new SaturatedTailCallPass());JstgVerify.verify(out);Expr b=bodyOf(out,"fc1");
    System.out.println("p-sat-cases "+cnt(b,"case"));System.out.println("p-sat-lets "+cnt(b,"let"));
    System.out.println("p-sat-term "+calls(b,"term"));System.out.println("p-sat-w1 "+calls(b,"w1"));}
  static void satNeg(){Doc out=run(satDoc(700,true),new SaturatedTailCallPass());Expr b=bodyOf(out,"fc1");
    System.out.println("n-sat-term "+calls(b,"term"));System.out.println("n-sat-w1 "+calls(b,"w1"));}
  static Doc tupleDoc(int B,int mode){Ident fc=top("fc"),term=top("term"),x=loc("xo",B),z=loc("zo",B+1);
    Binder aB=bdR(loc("a",B+2),Rep.INT),bB=bdR(loc("b",B+3),Rep.INT),tB=bdR(loc("t",B+2),Rep.INT,Rep.INT),xB=bdR(loc("x",B+2),Rep.INT);
    Binder pB=bdR(loc("p",B+4),Rep.INT),qB=bdR(loc("q",B+5),Rep.INT);
    Expr armRhs;AltType outT;Binder outB;
    if(mode==0){armRhs=conE("Tup",List.of(List.of(Rep.INT),List.of(Rep.INT)),v(aB.id()),v(bB.id()));outT=prim(2);outB=bdR(loc("oscr",B+6),Rep.INT,Rep.INT);}
    else if(mode==1){armRhs=conE("Tup",List.of(List.of(Rep.INT),List.of(Rep.INT)),v(aB.id()),v(z));outT=prim(2);outB=bdR(loc("oscr",B+6),Rep.INT,Rep.INT);}
    else if(mode==2){armRhs=force(tB.id());outT=prim(2);outB=bdR(loc("oscr",B+6),Rep.INT,Rep.INT);}
    else if(mode==3){armRhs=force(z);outT=prim(2);outB=bdR(loc("oscr",B+6),Rep.INT,Rep.INT);}
    else{armRhs=force(xB.id());outT=prim(1);outB=bdR(loc("oscr",B+6),Rep.INT);}
    List<Binder> innerBinders=mode==2?List.of(tB):mode==4?List.of(xB):List.of(aB,bB);
    String innerCon=mode==4?"MkI":"MkBox";
    Expr inner=new CaseE(force(x),bd(loc("scr",B+7)),alg(),List.of(new Alt("data",con(innerCon),null,innerBinders,armRhs)));
    Expr outerRhs=mode==4?new App(term,List.of(v(outB.id()),v(z))):new App(term,List.of(v(pB.id()),v(qB.id())));
    Alt outerAlt=mode==4?new Alt("default",null,null,List.of(),outerRhs):new Alt("data",con("Tup"),null,List.of(pB,qB),outerRhs);
    Expr body=new CaseE(inner,outB,outT,List.of(outerAlt));
    return docOf(List.of(grp(fc,fun(List.of(bd(x),bd(z)),body))));}
  static void tuplePos(){Doc out=run(tupleDoc(100,0),new TailLoopPass());JstgVerify.verify(out);Expr b=bodyOf(out,"fc");
    System.out.println("p-tup-cases "+cnt(b,"case"));System.out.println("p-tup-term "+calls(b,"term"));}
  static void tupleNeg(){Doc out=run(tupleDoc(200,1),new TailLoopPass());Expr b=bodyOf(out,"fc");
    System.out.println("n-tup-cases "+cnt(b,"case"));}
  static void bareTuple(){Doc out=run(tupleDoc(300,2),new TailLoopPass());JstgVerify.verify(out);Expr b=bodyOf(out,"fc");
    System.out.println("p-bare-cases "+cnt(b,"case"));System.out.println("p-bare-over "+caseOver(b,"t"));}
  static void bareNeg(){Doc out=run(tupleDoc(400,3),new TailLoopPass());Expr b=bodyOf(out,"fc");
    System.out.println("n-bare-cases "+cnt(b,"case"));System.out.println("n-bare-over "+caseOver(b,"zo"));}
  static void bareLane(){Doc out=run(tupleDoc(500,4),new TailLoopPass());JstgVerify.verify(out);Expr b=bodyOf(out,"fc");
    System.out.println("p-lane-cases "+cnt(b,"case"));System.out.println("p-lane-over "+caseOver(b,"x"));}
  public static void main(String[] a){satPos();satNeg();tuplePos();tupleNeg();bareTuple();bareNeg();bareLane();System.out.println("w292e06-probe ok");}
}
"""
EXPECTED={"p-sat-cases":"2","p-sat-lets":"1","p-sat-term":"true","p-sat-w1":"false",
"n-sat-term":"false","n-sat-w1":"true","p-tup-cases":"1","p-tup-term":"true",
"n-tup-cases":"2","p-bare-cases":"2","p-bare-over":"true","n-bare-cases":"2",
"n-bare-over":"false","p-lane-cases":"2","p-lane-over":"true"}
class SaturatedTailLoopTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir():
            raise unittest.SkipTest("needs javac and built compiler classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w292e06-",dir="/tmp") as td:
            src=Path(td)/"W292E06Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts"),str(BUILD/"validator")]
            classes=cached_javac([src,OPT/"SaturatedTailCallPass.java",OPT/"TailLoopPass.java"],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W292E06Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:]+"\n"+out.stdout[-1000:])
        self.assertIn("w292e06-probe ok",out.stdout)
        return dict(l.split(" ",1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items(): self.assertEqual(got.get(k),w,f"{k}: want {w}, legs={got}")
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()),140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]),[])
    def test_guards_present(self):
        st=(OPT/"SaturatedTailCallPass.java").read_text(encoding="utf-8");tl=(OPT/"TailLoopPass.java").read_text(encoding="utf-8")
        for m in ("LetAt","peelPlainLetBinds","wrapLets","Let-stepped strict accumulators"): self.assertIn(m,st)
        for m in ("isPrimTupleConArm","isUnboxedLanes","Prim tuple-constructor tail"): self.assertIn(m,tl)
        self.assertNotIn("w292e06probe",(st+tl).lower())
if __name__=="__main__": unittest.main()
