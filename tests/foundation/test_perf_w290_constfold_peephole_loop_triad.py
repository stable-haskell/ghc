#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w290-e11): or/xor bitmask composition, shifted-out mask
annihilation and extremal Int#/Word# compare folding (IntWordConstFoldPass);
loop-invariant compare float (PeepholeLicmPass); multi-lit prim guard and
multi-arm alg projection hoists (LoopBodyNormalizePass). Regression legs
failed before; positives retain prior folds; negatives refuse cross-lane or
live-bit masks, non-extremal compares, formal compares/guards. Fast build."""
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
public final class W290Probe {
  static Ident top(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"binding","main","Demo","v",n,null,-1);}
  static Ident loc(String n,int o){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("name",n);m.put("ns","v");m.put("ord",o);return new Ident(ghcjvm.rts.Json.render(m),"binding",null,null,"v",n,null,o);}
  static Ident con(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","data_con");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"data_con","main","Demo","v",n,null,-1);}
  static Binder bd(Ident i){return new Binder(i,List.of(Rep.LIFTED),false);}
  static Binder bdI(Ident i){return new Binder(i,List.of(Rep.INT),false);}
  static Closure fun(List<Ident> fr,List<Binder> a,Expr b){return new Closure("reentrant","none",List.copyOf(fr),List.copyOf(a),b,List.of(Rep.LIFTED),false);}
  static VarArg v(Ident i){return new VarArg(i);}
  static LitArg litA(String t,String x){return new LitArg(new Lit("number",t,x,null,null,null,null,null));}
  static Expr force(Ident i){return new App(i,List.of());}
  static OpE opE(String n,Rep r,Arg... as){return new OpE(new Op("primop",n,null,null,null,null,null),List.of(as),List.of(r),null);}
  static Closure thunk(Expr b,Ident... fr){return new Closure("reentrant","none",List.of(fr),List.of(),b,List.of(Rep.INT),false);}
  static AltType alg(){return new AltType("alg",0,null,Rep.LIFTED);}
  static AltType prim(){return new AltType("prim",0,null,Rep.INT);}
  static Doc docOf(List<Item> items){Map<String,Constructor> c=new LinkedHashMap<>();Ident ty=top("Ty");
    for(String n:List.of("Nil","Leaf","I#"))c.put(con(n).key(),new Constructor(con(n),ty,0,0,List.of(),null));for(String n:List.of("Cons","Left","Right","MkV","MkW"))c.put(con(n).key(),new Constructor(con(n),ty,1,1,List.of(Rep.LIFTED),null));
    Ident term=top("term");Map<String,External> ex=Map.of(term.key(),new External(term,2,"x","",List.of(Rep.LIFTED,Rep.LIFTED),false));
    return new Doc("main","Demo",List.of(),List.copyOf(items),c,Map.of(),ex,new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
  static BindGroup grp(Ident id,Closure c){return new BindGroup(false,List.of(new Bind(bd(id),c)));}
  static List<String> bad=new ArrayList<>();static void ck(boolean c,String n){System.out.println((c?"ok ":"FAIL ")+n);if(!c)bad.add(n);}
  static Expr bodyOf(Doc d,String name){for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().equals(name)&&b.rhs() instanceof Closure c)return c.body();return null;}
  static Doc run(Doc d,JstgPass p){return JstgOpt.runPasses(d,List.of(p),new OptCtx(true,4));}
  static Expr letBody(Expr e){return e instanceof LetE l?l.body():null;}
  static String opLit(Expr e,int i){return e instanceof OpE o&&o.args().size()>i&&o.args().get(i) instanceof LitArg la?la.lit().value():"?";}
  static String opName(Expr e){return e instanceof OpE o?o.op().name():"?";}
  static boolean topBindIs(Expr e,String n,boolean rec){return e instanceof LetE l&&l.rec()==rec&&!l.binds().isEmpty()&&l.binds().get(0).binder().id().name().equals(n);}
  static boolean caseHoisted(Expr e,int n){return e instanceof CaseE c&&c.alts().size()==n&&c.alts().stream().allMatch(a->a.rhs() instanceof LetE l&&l.rec());}
  static Doc nestedDoc(int B,int mode){Ident x=loc("xo",B),m=loc("mo",B+1);
    Expr inner,outer;
    if(mode==1){inner=opE("xorI#",Rep.INT,v(x),litA("int","5"));outer=opE("xorI#",Rep.INT,v(m),litA("int","5"));}
    else if(mode==2){inner=opE("uncheckedIShiftL#",Rep.INT,v(x),litA("int","2"));outer=opE("andI#",Rep.INT,v(m),litA("int","3"));}
    else if(mode==3){inner=opE("orI#",Rep.INT,v(x),litA("int","8"));outer=opE("or#",Rep.WORD,v(m),litA("word","15"));}
    else if(mode==4){inner=opE("uncheckedIShiftL#",Rep.INT,v(x),litA("int","2"));outer=opE("andI#",Rep.INT,v(m),litA("int","12"));}
    else{inner=opE("orI#",Rep.INT,v(x),litA("int","8"));outer=opE("orI#",Rep.INT,v(m),litA("int","3"));}
    Expr body=new LetE(false,false,List.of(new Bind(bdI(m),thunk(inner,x))),outer);
    return docOf(List.of(grp(top("fc"),fun(List.of(),List.of(bdI(x)),body))));}
  static Doc cmpDoc(int B,int mode){Ident x=loc("xo",B);
    Expr body=mode==1?opE("ltWord#",Rep.INT,v(x),litA("word","0")):mode==2?opE("<#",Rep.INT,v(x),litA("int","5")):mode==3?opE(">#",Rep.INT,v(x),litA("int","5")):mode==4?opE(">=#",Rep.INT,v(x),litA("int","5")):mode==5?opE(">#",Rep.INT,v(x),litA("int","-9223372036854775808")):opE("<#",Rep.INT,v(x),litA("int","-9223372036854775808"));
    return docOf(List.of(grp(top("fc"),fun(List.of(),List.of(bdI(x)),body))));}
  static Doc licmDoc(int B,int mode){Ident seed=loc("seed",B),n=loc("no",B+1),co=loc("co",B+2),go=loc("go",B+3),w=loc("wo",B+4);
    Bind tb=mode==1?new Bind(bdI(w),thunk(opE("+#",Rep.INT,v(w),litA("int","1")),w))
      :new Bind(bdI(co),thunk(opE("<#",Rep.INT,v(mode==2?n:seed),litA("int","5")),mode==2?n:seed));
    Ident tk=mode==1?w:co;
    Expr goBody=new LetE(false,false,List.of(tb),new App(go,List.of(v(tk))));
    Expr fBody=new LetE(false,true,List.of(new Bind(bd(go),fun(mode==1?List.of(seed,w,go):List.of(seed,go),List.of(bdI(n)),goBody))),new App(go,List.of(litA("int","0"))));
    return docOf(List.of(grp(top("fc"),fun(List.of(),List.of(bdI(seed),bdI(w)),fBody))));}
  static Doc lbDoc(int B,int mode){Ident seed=loc("seed",B),acc=loc("acc",B+1),cb=loc("cb",B+2),go=loc("go",B+3),f=loc("fo",B+4);
    Expr hdr;
    if(mode==3){hdr=new CaseE(force(seed),bd(cb),alg(),List.of(
      new Alt("data",con("Nil"),null,List.of(),new App(go,List.of(litA("int","0")))),
      new Alt("data",con("Cons"),null,List.of(bd(f)),new App(go,List.of(v(acc))))));}
    else{Ident scr=mode==2?acc:seed;
      List<Alt> alts=new ArrayList<>(List.of(new Alt("lit",null,litA("int","0").lit(),List.of(),new App(go,List.of(litA("int","0"))))));
      if(mode==0)alts.add(new Alt("lit",null,litA("int","-1").lit(),List.of(),new App(go,List.of(litA("int","1")))));
      alts.add(new Alt("default",null,null,List.of(),new App(go,List.of(v(acc)))));
      hdr=new CaseE(force(scr),bdI(cb),prim(),alts);}
    Expr fBody=new LetE(false,true,List.of(new Bind(bd(go),fun(List.of(seed,go),List.of(bdI(acc)),hdr))),new App(go,List.of(litA("int","0"))));
    return docOf(List.of(grp(top("fc"),fun(List.of(),List.of(bdI(seed)),fBody))));}
  public static void main(String[] a){
    Doc o0=run(nestedDoc(100,0),new IntWordConstFoldPass());JstgVerify.verify(o0);Expr b0=letBody(bodyOf(o0,"fc"));ck("orI#".equals(opName(b0))&&"11".equals(opLit(b0,1)),"regression nested or-mask composes to 11");
    Doc o1=run(nestedDoc(200,1),new IntWordConstFoldPass());JstgVerify.verify(o1);Expr b1=letBody(bodyOf(o1,"fc"));ck(b1 instanceof App ap&&ap.fun().key().equals(loc("xo",200).key()),"regression nested xor cancels to var");
    Doc o2=run(nestedDoc(300,2),new IntWordConstFoldPass());JstgVerify.verify(o2);Expr b2=letBody(bodyOf(o2,"fc"));ck(b2 instanceof LitE le&&"0".equals(le.lit().value()),"regression shifted-out mask annihilates");
    Doc c0=run(cmpDoc(400,0),new IntWordConstFoldPass());JstgVerify.verify(c0);ck(bodyOf(c0,"fc")instanceof LitE le&&"0".equals(le.lit().value()),"regression extremal signed compare folds");
    Doc c1=run(cmpDoc(500,1),new IntWordConstFoldPass());JstgVerify.verify(c1);ck(bodyOf(c1,"fc")instanceof LitE le&&"0".equals(le.lit().value()),"regression unsigned extremal compare folds");
    Doc p0=run(docOf(List.of(grp(top("fc"),fun(List.of(),List.of(bdI(loc("px",600))),opE("andI#",Rep.INT,litA("int","255"),litA("int","15")))))),new IntWordConstFoldPass());JstgVerify.verify(p0);ck(bodyOf(p0,"fc")instanceof LitE le&&"15".equals(le.lit().value()),"positive plain const mask folds");
    Doc n3=run(nestedDoc(700,3),new IntWordConstFoldPass());ck("or#".equals(opName(letBody(bodyOf(n3,"fc")))),"negative cross-lane or refused");
    Doc n4=run(nestedDoc(800,4),new IntWordConstFoldPass());Expr b4=letBody(bodyOf(n4,"fc"));ck("andI#".equals(opName(b4))&&"12".equals(opLit(b4,1)),"negative live-bit mask refused");
    Doc n5=run(cmpDoc(900,2),new IntWordConstFoldPass());ck("<#".equals(opName(bodyOf(n5,"fc"))),"negative non-extremal compare refused");
    Doc n6=run(cmpDoc(910,3),new IntWordConstFoldPass());ck(">#".equals(opName(bodyOf(n6,"fc"))),"negative non-extremal gt compare refused");
    Doc n7=run(cmpDoc(920,4),new IntWordConstFoldPass());ck(">=#".equals(opName(bodyOf(n7,"fc"))),"negative non-extremal ge compare refused");
    Doc c2=run(cmpDoc(930,5),new IntWordConstFoldPass());ck(bodyOf(c2,"fc")instanceof LitE le&&"1".equals(le.lit().value()),"positive gt min compare folds");
    Doc l0=run(licmDoc(1000,0),new PeepholeLicmPass());JstgVerify.verify(l0);ck(topBindIs(bodyOf(l0,"fc"),"co",false),"regression licm floats invariant compare");
    Doc l1=run(licmDoc(1100,1),new PeepholeLicmPass());JstgVerify.verify(l1);ck(topBindIs(bodyOf(l1,"fc"),"wo",false),"positive licm primop float retained");
    Doc l2=run(licmDoc(1200,2),new PeepholeLicmPass());ck(topBindIs(bodyOf(l2,"fc"),"go",true),"negative licm compare over formal refused");
    Doc g0=run(lbDoc(1300,0),new LoopBodyNormalizePass());JstgVerify.verify(g0);ck(caseHoisted(bodyOf(g0,"fc"),3),"regression multi-lit prim guard hoists");
    Doc g3=run(lbDoc(1400,3),new LoopBodyNormalizePass());JstgVerify.verify(g3);ck(caseHoisted(bodyOf(g3,"fc"),2),"regression multi-arm projection hoists");
    Doc g1=run(lbDoc(1500,1),new LoopBodyNormalizePass());JstgVerify.verify(g1);ck(caseHoisted(bodyOf(g1,"fc"),2),"positive single-lit prim guard retained");
    Doc g2=run(lbDoc(1600,2),new LoopBodyNormalizePass());ck(topBindIs(bodyOf(g2,"fc"),"go",true),"negative guard on formal refused");
    if(!bad.isEmpty()){System.out.println("failed: "+bad);System.exit(1);}
    System.out.println("w290-probe ok");}
}
'''
def _run() -> str:
    if not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w290-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W290Probe.java"; f.write_text(PROBE, encoding="utf-8")
    cp = [str(BUILD / "compiler"), str(BUILD / "rts"), str(BUILD / "validator")]
    classes = cached_javac([f, OPT / "IntWordConstFoldPass.java", OPT / "PeepholeLicmPass.java",
                            OPT / "LoopBodyNormalizePass.java"], classpath=cp)
    env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
    p = subprocess.run([shutil.which("java") or "java", "-cp", os.pathsep.join([str(classes)] + cp),
                        "ghcjvm.compiler.W290Probe"], capture_output=True, text=True, timeout=120,
                       cwd=str(ROOT), env=env)
    if p.returncode != 0:
        raise AssertionError(p.stdout + p.stderr)
    return p.stdout
class ConstFoldLoopTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_positive_and_regression(self) -> None:
        for leg in ("regression nested or-mask composes to 11", "regression nested xor cancels to var", "regression shifted-out mask annihilates", "regression extremal signed compare folds", "regression unsigned extremal compare folds", "positive plain const mask folds", "positive gt min compare folds", "regression licm floats invariant compare", "positive licm primop float retained", "regression multi-lit prim guard hoists", "regression multi-arm projection hoists", "positive single-lit prim guard retained"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("negative cross-lane or refused", "negative live-bit mask refused", "negative non-extremal compare refused", "negative non-extremal gt compare refused", "negative non-extremal ge compare refused", "negative licm compare over formal refused", "negative guard on formal refused"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_loc_and_guards(self) -> None:
        p = Path(__file__)
        self.assertLessEqual(len(p.read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([p]), [])
        txt = "".join((OPT / n).read_text() for n in
                      ("IntWordConstFoldPass.java", "PeepholeLicmPass.java", "LoopBodyNormalizePass.java"))
        for m in ("bitmask-fold", "licm-compare-float", "hoistMultiArmProjection"):
            self.assertIn(m, txt)
if __name__ == "__main__": unittest.main()
