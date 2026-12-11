#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w289-e09): nested known-tag collapse under ticks +
framed saturated forwarding through a plain wrapper.
Regression: FoldCase refused a tick-wrapped inner scrutinee;
ConstructorSpecialize refused tick-wrapped inner Con arms and a tick-wrapped
outer scrutinee; SaturatedTailCall refused ticks inside a forcing frame and
a framed wrapper forwarding to a plain local wrapper. Positive: plain forms
still collapse/retarget. Negative: mixed tags under ticks, hit-body capture,
and framed->framed forwarding stay refused. After fast build (probe compiles
the three owned sources directly)."""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
import sys
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build" / "jvm"
OPT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.*;
import java.util.*;
public final class W289Probe {
  static Ident top(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"binding","main","Demo","v",n,null,-1);}
  static Ident loc(String n,int o){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("name",n);m.put("ns","v");m.put("ord",o);return new Ident(ghcjvm.rts.Json.render(m),"binding",null,null,"v",n,null,o);}
  static Ident con(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","data_con");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"data_con","main","Demo","v",n,null,-1);}
  static Binder bd(Ident i){return new Binder(i,List.of(Rep.LIFTED),false);}
  static Closure fun(List<Binder> a,Expr b){return new Closure("reentrant","none",List.of(),List.copyOf(a),b,List.of(Rep.LIFTED),false);}
  static VarArg v(Ident i){return new VarArg(i);}
  static Expr force(Ident i){return new App(i,List.of());}
  static Expr conE(String c,Arg... as){return new ConE(con(c),List.of(as),List.of());}
  static AltType alg(){return new AltType("alg",0,null,Rep.LIFTED);}
  static Doc docOf(List<Item> items){Map<String,Constructor> c=new LinkedHashMap<>();Ident ty=top("Ty");
    for(String n:List.of("Nil","Leaf"))c.put(con(n).key(),new Constructor(con(n),ty,0,0,List.of(),null));
    for(String n:List.of("Cons","Left","Right","MkV","MkW"))c.put(con(n).key(),new Constructor(con(n),ty,1,1,List.of(Rep.LIFTED),null));
    Ident term=top("term");Map<String,External> ex=Map.of(term.key(),new External(term,2,"x","",List.of(Rep.LIFTED,Rep.LIFTED),false));
    return new Doc("main","Demo",List.of(),List.copyOf(items),c,Map.of(),ex,new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
  static BindGroup grp(Ident id,Closure c){return new BindGroup(false,List.of(new Bind(bd(id),c)));}
  static List<String> bad=new ArrayList<>();
  static void ck(boolean c,String n){System.out.println((c?"ok ":"FAIL ")+n);if(!c)bad.add(n);}
  static void walk(Expr e,java.util.function.Consumer<Expr> w){if(e==null)return;w.accept(e);
    if(e instanceof CaseE c){walk(c.scrut(),w);for(Alt a:c.alts())walk(a.rhs(),w);}
    else if(e instanceof LetE l){for(Bind b:l.binds())if(b.rhs() instanceof Closure cl)walk(cl.body(),w);walk(l.body(),w);}
    else if(e instanceof TickE t)walk(t.body(),w);}
  static int cnt(Expr e,String k){int[] n={0};walk(e,x->{if(k.equals("case")&&x instanceof CaseE)n[0]++;if(k.equals("tick")&&x instanceof TickE)n[0]++;});return n[0];}
  static boolean hasCall(Expr e,String name){boolean[] f={false};walk(e,x->{if(x instanceof App a&&a.fun().name().equals(name))f[0]=true;});return f[0];}
  static Expr bodyOf(Doc d,String name){for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().equals(name)&&b.rhs() instanceof Closure c)return c.body();return null;}
  static Doc run(Doc d,JstgPass p){return JstgOpt.runPasses(d,List.of(p),new OptCtx(true,4));}
  static Doc nestedDoc(int B,boolean mixed,boolean tickScrut,boolean tickArms,boolean capture){Ident fc=top("fc"),other=top("fother");
    Ident x=loc("xo",B),z=loc("zo",B+1),scr=loc("scr",B+2),h=loc("h",B+3),t=loc("t",B+4),oscr=loc("oscr",B+5),r=loc("r",B+6),e=loc("e",B+7);
    Expr c1=conE("Right",v(z)),c2=mixed?conE("Left",v(h)):conE("Right",v(h));
    if(tickArms){c1=new TickE("tk1",c1);c2=new TickE("tk2",c2);}
    Expr inner=new CaseE(force(x),bd(scr),alg(),List.of(new Alt("data",con("Nil"),null,List.of(),c1),new Alt("data",con("Cons"),null,List.of(bd(h),bd(t)),c2)));
    Expr hitR=capture?new App(h,List.of(v(r))):force(r);
    Expr outer=new CaseE(tickScrut?new TickE("tk0",inner):inner,bd(oscr),alg(),List.of(new Alt("data",con("Left"),null,List.of(bd(e)),force(e)),new Alt("data",con("Right"),null,List.of(bd(r)),hitR),new Alt("default",null,null,List.of(),force(z))));
    return docOf(List.of(grp(fc,fun(List.of(bd(x),bd(z),bd(h)),outer)),grp(other,fun(List.of(bd(z)),force(z)))));}
  static Doc satDoc(int B,int mode){Ident w=top("w1"),w2=top("w2"),caller=top("fc1"),term=top("term");
    Ident s=loc("s",B),acc=loc("acc",B+1),a=loc("a",B+2),scr=loc("scr",B+4),p=loc("p",B+8),q=loc("q",B+9),b=loc("b",B+10),scr2=loc("scr2",B+11),cs=loc("cs",B+12),ca=loc("ca",B+13);
    Expr tail=switch(mode){case 1->new TickE("tk",new App(term,List.of(v(a),v(acc))));
      case 2->new App(w2,List.of(v(a),v(acc)));case 3->new App(w2,List.of(v(a),v(acc)));
      default->new App(term,List.of(v(a),v(acc)));};
    Expr body=new CaseE(force(s),bd(scr),alg(),List.of(new Alt("data",con("MkW"),null,List.of(bd(a)),tail)));
    List<Item> items=new ArrayList<>(List.of(grp(w,fun(List.of(bd(s),bd(acc)),body))));
    if(mode==2)items.add(grp(w2,fun(List.of(bd(p),bd(q)),new App(term,List.of(v(q),v(p))))));
    if(mode==3){Expr b2=new CaseE(force(p),bd(scr2),alg(),List.of(new Alt("data",con("MkV"),null,List.of(bd(b)),new App(term,List.of(v(b),v(q))))));
      items.add(grp(w2,fun(List.of(bd(p),bd(q)),b2)));}
    items.add(grp(caller,fun(List.of(bd(cs),bd(ca)),new App(w,List.of(v(cs),v(ca))))));
    return docOf(items);}
  public static void main(String[] a){
    Doc o1=run(nestedDoc(100,false,true,false,false),new FoldCasePass());JstgVerify.verify(o1);Expr b1=bodyOf(o1,"fc");
    ck(cnt(b1,"case")==1&&cnt(b1,"tick")==1,"regression fold tick-scrut nested collapses");
    Doc o2=run(nestedDoc(200,false,false,false,false),new FoldCasePass());JstgVerify.verify(o2);
    ck(cnt(bodyOf(o2,"fc"),"case")==1,"positive fold plain nested collapses");
    Doc o3=run(nestedDoc(300,true,true,false,false),new FoldCasePass());
    ck(cnt(bodyOf(o3,"fc"),"case")==2,"negative fold tick-scrut mixed tags refused");
    Doc o4=run(nestedDoc(400,false,false,true,false),new ConstructorSpecializePass());JstgVerify.verify(o4);Expr b4=bodyOf(o4,"fc");
    ck(cnt(b4,"case")==1&&cnt(b4,"tick")==2,"regression csp tick-arm nested collapses");
    Doc o5=run(nestedDoc(500,false,true,false,false),new ConstructorSpecializePass());JstgVerify.verify(o5);Expr b5=bodyOf(o5,"fc");
    ck(cnt(b5,"case")==1&&cnt(b5,"tick")==1,"regression csp tick-scrut nested collapses");
    Doc o6=run(nestedDoc(600,false,false,false,false),new ConstructorSpecializePass());JstgVerify.verify(o6);
    ck(cnt(bodyOf(o6,"fc"),"case")==1,"positive csp plain nested collapses");
    Doc o7=run(nestedDoc(700,false,false,true,true),new ConstructorSpecializePass());
    ck(cnt(bodyOf(o7,"fc"),"case")>=2,"negative csp tick-arm hit capture refused");
    Doc s1=run(satDoc(800,1),new SaturatedTailCallPass());JstgVerify.verify(s1);Expr sb1=bodyOf(s1,"fc1");
    ck(hasCall(sb1,"term")&&!hasCall(sb1,"w1")&&cnt(sb1,"tick")==1,"regression sat framed tick retargets");
    Doc s0=run(satDoc(900,0),new SaturatedTailCallPass());JstgVerify.verify(s0);Expr sb0=bodyOf(s0,"fc1");
    ck(hasCall(sb0,"term")&&!hasCall(sb0,"w1"),"positive sat framed plain retargets");
    Doc s2=run(satDoc(1000,2),new SaturatedTailCallPass());JstgVerify.verify(s2);Expr sb2=bodyOf(s2,"fc1");
    ck(hasCall(sb2,"term")&&!hasCall(sb2,"w1")&&!hasCall(sb2,"w2"),"regression sat framed via plain wrapper");
    Doc s3=run(satDoc(1100,3),new SaturatedTailCallPass());Expr sb3=bodyOf(s3,"fc1");
    ck(hasCall(sb3,"w1")&&!hasCall(sb3,"term"),"negative sat framed via framed refused");
    if(!bad.isEmpty()){System.out.println("failed: "+bad);System.exit(1);}
    System.out.println("w289-probe ok");}
}
'''
def _run() -> str:
    if not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w289-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W289Probe.java"; f.write_text(PROBE, encoding="utf-8")
    cp = [str(BUILD / "compiler"), str(BUILD / "rts"), str(BUILD / "validator")]
    classes = cached_javac([f, OPT / "FoldCasePass.java", OPT / "ConstructorSpecializePass.java",
                            OPT / "SaturatedTailCallPass.java"], classpath=cp)
    env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
    p = subprocess.run([shutil.which("java") or "java", "-cp", os.pathsep.join([str(classes)] + cp),
                        "ghcjvm.compiler.W289Probe"], capture_output=True, text=True, timeout=120,
                       cwd=str(ROOT), env=env)
    if p.returncode != 0:
        raise AssertionError(p.stdout + p.stderr)
    return p.stdout
class FoldConSpecTailTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_positive_and_regression(self) -> None:
        for leg in ("regression fold tick-scrut nested collapses", "positive fold plain nested collapses",
                    "regression csp tick-arm nested collapses", "regression csp tick-scrut nested collapses",
                    "positive csp plain nested collapses", "regression sat framed tick retargets",
                    "positive sat framed plain retargets", "regression sat framed via plain wrapper"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("negative fold tick-scrut mixed tags refused", "negative csp tick-arm hit capture refused",
                    "negative sat framed via framed refused"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_loc_and_guards(self) -> None:
        p = Path(__file__)
        self.assertLessEqual(len(p.read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([p]), [])
        txt = "".join((OPT / n).read_text() for n in
                      ("FoldCasePass.java", "ConstructorSpecializePass.java", "SaturatedTailCallPass.java"))
        for m in ("peelTicks", "Ticked forcing frames"):
            self.assertIn(m, txt)
        for m in ("nested-known-tag", "tryKnownTagSpecialize", "registerFramedChain"):
            self.assertIn(m, txt)
if __name__ == "__main__": unittest.main()
