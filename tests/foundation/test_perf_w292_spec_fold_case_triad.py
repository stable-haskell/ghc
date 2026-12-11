#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w292-e03): let-manifest folding + worker specialization.

Regression: a recursive worker threading a boxed ``Just (a, rest)`` (or a
manifest literal) through a let-bound satellite
(``let sat = Just p in case sat of Just p -> case p of (a, r) -> go r``)
kept both allocations and both dispatches: FoldCase folded only direct
manifest scrutinees, and ConstructorSpecialize scrutinee-inline refused
any ticked callee body (freshening returned null on ``TickE``), so a
saturated ticked worker returning ``Just`` never specialized at its
case-scrutinee call in the loop; its satellite scan likewise missed a
tick-wrapped satellite scrutinee.
Positive: the let satellite folds away (one case left, bind dropped);
the literal satellite narrows to the single lit arm over the manifest
literal with the bind dropped; the ticked worker inlines at the
saturated scrutinee call and con-reduces through (tick re-wrapped
once), leaving one case; the ticked satellite scrutinee inlines and
reduces the same way.
Negative: a satellite used twice (scrutinee + arm body) never folds
(boxed and literal forms); a dead-end ticked worker never inlines.
All positive outputs pass JstgVerify.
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
public final class W292E03Probe {
  static Ident top(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"binding","main","Demo","v",n,null,-1);}
  static Ident loc(String n,int o){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("name",n);m.put("ns","v");m.put("ord",o);return new Ident(ghcjvm.rts.Json.render(m),"binding",null,null,"v",n,null,o);}
  static Ident con(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","data_con");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"data_con","main","Demo","v",n,null,-1);}
  static Binder bd(Ident i){return new Binder(i,List.of(Rep.LIFTED),false);}
  static Binder bdI(Ident i){return new Binder(i,List.of(Rep.INT),false);}
  static Closure fun(List<Ident> fr,List<Binder> a,Expr b){return new Closure("reentrant","none",List.copyOf(fr),List.copyOf(a),b,List.of(Rep.LIFTED),false);}
  static VarArg v(Ident i){return new VarArg(i);}
  static Expr force(Ident i){return new App(i,List.of());}
  static Expr conE(String c,Arg... as){return new ConE(con(c),List.of(as),List.of());}
  static AltType alg(){return new AltType("alg",0,null,Rep.LIFTED);}
  static AltType prim(){return new AltType("prim",0,null,Rep.INT);}
  static Lit lit3(){return new Lit("number","int","3",null,null,null,null,null);}
  static Doc docOf(List<Item> items){Map<String,Constructor> c=new LinkedHashMap<>();Ident ty=top("Ty");
    for(String n:List.of("Nothing"))c.put(con(n).key(),new Constructor(con(n),ty,0,0,List.of(),null));
    for(String n:List.of("Just","Pair2","Cons","Nil"))c.put(con(n).key(),new Constructor(con(n),ty,1,1,List.of(Rep.LIFTED),null));
    Ident term=top("term");Map<String,External> ex=Map.of(term.key(),new External(term,2,"x","",List.of(Rep.LIFTED,Rep.LIFTED),false));
    return new Doc("main","Demo",List.of(),List.copyOf(items),c,Map.of(),ex,new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
  static BindGroup grp(Ident id,Closure c){return new BindGroup(false,List.of(new Bind(bd(id),c)));}
  static BindGroup grpR(Ident id,Closure c){return new BindGroup(true,List.of(new Bind(bd(id),c)));}
  static void walk(Expr e,java.util.function.Consumer<Expr> w){w.accept(e);
    if(e instanceof CaseE c){walk(c.scrut(),w);for(Alt a:c.alts())walk(a.rhs(),w);}
    else if(e instanceof LetE l){for(Bind b:l.binds())if(b.rhs() instanceof Closure cl)walk(cl.body(),w);walk(l.body(),w);}
    else if(e instanceof TickE t)walk(t.body(),w);}
  static int cases(Expr e){int[] r={0};walk(e,x->{if(x instanceof CaseE)r[0]++;});return r[0];}
  static boolean hasBind(Expr e,String n){boolean[] f={false};walk(e,x->{if(x instanceof LetE l)for(Bind b:l.binds())if(b.binder().id().name().equals(n))f[0]=true;});return f[0];}
  static Expr bodyOf(Doc d,String name){for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().equals(name)&&b.rhs() instanceof Closure c)return c.body();return null;}
  static Doc run(Doc d,JstgPass p){return JstgOpt.runPasses(d,List.of(p),new OptCtx(true,4));}
  static Doc foldDoc(int B,boolean twice){return foldDoc(B,twice,false);}
  static Doc foldDoc(int B,boolean twice,boolean tickSat){Ident go=top("go"),pair=loc("pair",B),acc=loc("acc",B+1),sat=loc("sat",B+2);
    Ident scr=loc("scr",B+3),p=loc("p",B+4),pscr=loc("pscr",B+5),a=loc("a",B+6),r=loc("r",B+7);
    Expr hitBody=new CaseE(force(p),bd(pscr),alg(),List.of(new Alt("data",con("Pair2"),null,List.of(bd(a),bd(r)),new App(go,List.of(v(r),v(a))))));
    if(twice)hitBody=force(sat);
    Expr scrutE=tickSat?new TickE("tk",force(sat)):force(sat);
    Expr caseE=new CaseE(scrutE,bd(scr),alg(),List.of(new Alt("data",con("Just"),null,List.of(bd(p)),hitBody),new Alt("data",con("Nothing"),null,List.of(),force(acc))));
    Expr body=new LetE(false,false,List.of(new Bind(bd(sat),new ConRhs("none",con("Just"),List.of(v(pair)),List.of()))),caseE);
    return docOf(List.of(grpR(go,fun(List.of(),List.of(bd(pair),bd(acc)),body))));}
  static void foldPos(){Doc out=run(foldDoc(100,false),new FoldCasePass());JstgVerify.verify(out);Expr b=bodyOf(out,"go");
    System.out.println("p-fold-cases "+cases(b));System.out.println("p-fold-sat "+hasBind(b,"sat"));}
  static void foldNeg(){Doc out=run(foldDoc(200,true),new FoldCasePass());Expr b=bodyOf(out,"go");
    System.out.println("n-fold-cases "+cases(b));System.out.println("n-fold-sat "+hasBind(b,"sat"));}
  static Doc litDoc(int B,boolean twice){Ident gol=top("gol"),x=loc("x",B),n=loc("n",B+1),scr=loc("scr",B+2);
    Rhs satRhs=new Closure("reentrant","none",List.of(),List.of(),new LitE(lit3()),List.of(Rep.INT),false);
    Expr arm3=twice?force(n):new App(gol,List.of(v(x)));
    Expr caseE=new CaseE(force(n),bdI(scr),prim(),List.of(new Alt("lit",null,lit3(),List.of(),arm3),new Alt("default",null,null,List.of(),force(x))));
    Expr body=new LetE(false,false,List.of(new Bind(bdI(n),satRhs)),caseE);
    return docOf(List.of(grpR(gol,fun(List.of(),List.of(bd(x)),body))));}
  static void litPos(){Doc out=run(litDoc(300,false),new FoldCasePass());JstgVerify.verify(out);Expr b=bodyOf(out,"gol");
    CaseE ce=b instanceof LetE l&&l.body() instanceof CaseE c?c:b instanceof CaseE c?c:null;
    System.out.println("p-lit-alts "+(ce==null?-1:ce.alts().size()));System.out.println("p-lit-scrutlit "+(ce!=null&&ce.scrut() instanceof LitE));
    System.out.println("p-lit-nbind "+hasBind(b,"n"));}
  static void litNeg(){Doc out=run(litDoc(400,true),new FoldCasePass());Expr b=bodyOf(out,"gol");
    CaseE ce=b instanceof LetE l&&l.body() instanceof CaseE c?c:null;
    System.out.println("n-lit-alts "+(ce==null?-1:ce.alts().size()));}
  static int ticks(Expr e){int[] r={0};walk(e,x->{if(x instanceof TickE)r[0]++;});return r[0];}
  static Doc cspDoc(int B,boolean dead){Ident go=top("go"),mk=top("mk"),rest=loc("rest",B),acc=loc("acc",B+1);
    Ident q=loc("q",B+2),scr=loc("scr",B+3),p=loc("p",B+4),pscr=loc("pscr",B+5),a=loc("a",B+6),r=loc("r",B+7);
    Closure mkCl=new Closure("reentrant","none",List.of(),List.of(bd(q)),new TickE("tk",conE("Just",v(q))),List.of(Rep.LIFTED),dead);
    Expr tupleCase=new CaseE(force(p),bd(pscr),alg(),List.of(new Alt("data",con("Pair2"),null,List.of(bd(a),bd(r)),new App(go,List.of(v(r),v(a))))));
    Expr body=new CaseE(new App(mk,List.of(v(rest))),bd(scr),alg(),List.of(new Alt("data",con("Just"),null,List.of(bd(p)),tupleCase),new Alt("data",con("Nothing"),null,List.of(),force(acc))));
    return docOf(List.of(grp(mk,mkCl),grpR(go,fun(List.of(),List.of(bd(rest),bd(acc)),body))));}
  static void cspPos(){Doc out=run(cspDoc(500,false),new ConstructorSpecializePass());JstgVerify.verify(out);Expr b=bodyOf(out,"go");
    System.out.println("p-csp-cases "+cases(b));System.out.println("p-csp-ticks "+ticks(b));}
  static void cspNeg(){Doc out=run(cspDoc(600,true),new ConstructorSpecializePass());Expr b=bodyOf(out,"go");
    System.out.println("n-csp-cases "+cases(b));}
  static void cspSat(){Doc out=run(foldDoc(700,false,true),new ConstructorSpecializePass());JstgVerify.verify(out);Expr b=bodyOf(out,"go");
    System.out.println("p-satsat-cases "+cases(b));System.out.println("p-satsat-sat "+hasBind(b,"sat"));}
  public static void main(String[] x){foldPos();foldNeg();litPos();litNeg();cspPos();cspNeg();cspSat();System.out.println("w292e03-probe ok");}
}
"""
EXPECTED={"p-fold-cases":"1","p-fold-sat":"false","n-fold-cases":"1","n-fold-sat":"true",
"p-lit-alts":"1","p-lit-scrutlit":"true","p-lit-nbind":"false","n-lit-alts":"2",
"p-csp-cases":"1","p-csp-ticks":"1","n-csp-cases":"2",
"p-satsat-cases":"1","p-satsat-sat":"false"}
class SpecFoldCaseTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not shutil.which("javac") or not (BUILD/"compiler").is_dir():
            raise unittest.SkipTest("needs javac and built compiler classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w292e03-",dir="/tmp") as td:
            src=Path(td)/"W292E03Probe.java"; src.write_text(PROBE,encoding="utf-8")
            cp=[str(BUILD/"compiler"),str(BUILD/"rts"),str(BUILD/"validator")]
            classes=cached_javac([src,OPT/"FoldCasePass.java",OPT/"ConstructorSpecializePass.java"],classpath=cp)
            env={k:v for k,v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN","SECRET","PASSWORD"))}
            out=subprocess.run([shutil.which("java"),"-cp",os.pathsep.join([str(classes)]+cp),"ghcjvm.compiler.W292E03Probe"],capture_output=True,text=True,timeout=120,env=env,check=False)
        self.assertEqual(out.returncode,0,out.stderr[-1000:]+"\n"+out.stdout[-1000:])
        self.assertIn("w292e03-probe ok",out.stdout)
        return dict(l.split(" ",1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got=self._run()
        for k,w in EXPECTED.items(): self.assertEqual(got.get(k),w,f"{k}: want {w}, legs={got}")
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()),140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]),[])
    def test_guards_present(self):
        fc=(OPT/"FoldCasePass.java").read_text(encoding="utf-8");cs=(OPT/"ConstructorSpecializePass.java").read_text(encoding="utf-8")
        for m in ("LET_MANIFEST","tryLetManifestScrutinee","countScatteredUses"): self.assertIn(m,fc)
        for m in ("Note [Ticked worker specialization]","Note [Ticked satellite scrutinee]"): self.assertIn(m,cs)
        self.assertNotIn("w292e03probe",(fc+cs).lower())
if __name__=="__main__": unittest.main()
