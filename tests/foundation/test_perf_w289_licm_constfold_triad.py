#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w289-e11): nested shift/mask reassociation, invariant
unboxed-read float in LICM, and invariant-read hoist below variant header lets.
Regression: let-bound (x<<3)<<4 and (x&255)&15 stayed two ops; a loop-invariant
case-unpack read thunk was rebuilt per iteration; an invariant read let below
an accumulator let stayed in the loop. Positive: plain const fold, plain primop
float, prefix invariant hoist still fire. Negative: shift sums >=64, cross-lane
mask, reads over loop formals / accumulator stay refused. After fast build
(probe compiles the three owned sources directly)."""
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
    for(String n:List.of("Nil","Leaf","I#"))c.put(con(n).key(),new Constructor(con(n),ty,0,0,List.of(),null));
    for(String n:List.of("Cons","Left","Right","MkV","MkW"))c.put(con(n).key(),new Constructor(con(n),ty,1,1,List.of(Rep.LIFTED),null));
    Ident term=top("term");Map<String,External> ex=Map.of(term.key(),new External(term,2,"x","",List.of(Rep.LIFTED,Rep.LIFTED),false));
    return new Doc("main","Demo",List.of(),List.copyOf(items),c,Map.of(),ex,new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
  static BindGroup grp(Ident id,Closure c){return new BindGroup(false,List.of(new Bind(bd(id),c)));}
  static List<String> bad=new ArrayList<>();
  static void ck(boolean c,String n){System.out.println((c?"ok ":"FAIL ")+n);if(!c)bad.add(n);}
  static Expr bodyOf(Doc d,String name){for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().equals(name)&&b.rhs() instanceof Closure c)return c.body();return null;}
  static Doc run(Doc d,JstgPass p){return JstgOpt.runPasses(d,List.of(p),new OptCtx(true,4));}
  static Expr letBody(Expr e){return e instanceof LetE l?l.body():null;}
  static String opLit(Expr e,int i){return e instanceof OpE o&&o.args().size()>i&&o.args().get(i) instanceof LitArg la?la.lit().value():"?";}
  static String opName(Expr e){return e instanceof OpE o?o.op().name():"?";}
  static boolean topBindIs(Expr e,String n,boolean rec){return e instanceof LetE l&&l.rec()==rec&&!l.binds().isEmpty()&&l.binds().get(0).binder().id().name().equals(n);}
  static Expr readCase(Ident scr,Ident sx,Ident cb){return new CaseE(force(scr),bd(cb),alg(),List.of(new Alt("data",con("I#"),null,List.of(bdI(sx)),force(sx))));}
  static Doc nestedDoc(int B,int mode){Ident x=loc("xo",B),m=loc("mo",B+1);
    Expr inner,outer;
    if(mode==2){inner=opE("uncheckedIShiftL#",Rep.INT,v(x),litA("int","40"));outer=opE("uncheckedIShiftL#",Rep.INT,v(m),litA("int","40"));}
    else if(mode==3){inner=opE("andI#",Rep.INT,v(x),litA("int","255"));outer=opE("and#",Rep.WORD,v(m),litA("word","15"));}
    else if(mode==1){inner=opE("andI#",Rep.INT,v(x),litA("int","63"));outer=opE("andI#",Rep.INT,v(m),litA("int","255"));}
    else{inner=opE("uncheckedIShiftL#",Rep.INT,v(x),litA("int","3"));outer=opE("uncheckedIShiftL#",Rep.INT,v(m),litA("int","4"));}
    Expr body=new LetE(false,false,List.of(new Bind(bdI(m),thunk(inner,x))),outer);
    return docOf(List.of(grp(top("fc"),fun(List.of(),List.of(bdI(x)),body))));}
  static Doc licmDoc(int B,int mode){Ident seed=loc("seed",B),n=loc("no",B+1),mm=loc("mo",B+2),sx=loc("sx",B+3),cb=loc("cb",B+4),go=loc("go",B+5),w=loc("wo",B+6);
    Closure readTh=new Closure("reentrant","none",List.of(mode==1?n:seed),List.of(),readCase(mode==1?n:seed,sx,cb),List.of(Rep.INT),false);
    Closure ppTh=thunk(opE("+#",Rep.INT,v(w),litA("int","1")),w);
    Ident tk=mode==2?w:mm;
    Expr goBody=new LetE(false,false,List.of(new Bind(bdI(tk),mode==2?ppTh:readTh)),new App(go,List.of(v(tk))));
    Expr fBody=new LetE(false,true,List.of(new Bind(bd(go),fun(List.of(seed,w,go),List.of(bdI(n)),goBody))),new App(go,List.of(litA("int","0"))));
    return docOf(List.of(grp(top("fc"),fun(List.of(),List.of(bd(seed),bdI(w)),fBody))));}
  static Doc lbDoc(int B,int mode){Ident seed=loc("seed",B),acc=loc("acc",B+1),a1=loc("a1",B+2),mm=loc("mo",B+3),sx=loc("sx",B+4),cb=loc("cb",B+5),go=loc("go",B+6),cb2=loc("cb2",B+7);
    Ident scr=mode==1?a1:seed;
    Closure readTh=new Closure("reentrant","none",List.of(scr),List.of(),readCase(scr,sx,cb),List.of(Rep.INT),false);
    Expr tail=new CaseE(force(mm),bdI(cb2),prim(),List.of(new Alt("default",null,null,List.of(),new App(go,List.of(v(a1))))));
    Expr accLet=new LetE(false,false,List.of(new Bind(bdI(a1),thunk(opE("+#",Rep.INT,v(acc),litA("int","1")),acc))),tail);
    Expr below=new LetE(false,false,List.of(new Bind(bdI(mm),readTh)),tail);
    Expr goBody=mode==2?new LetE(false,false,List.of(new Bind(bdI(mm),readTh)),accLet):new LetE(false,false,List.of(new Bind(bdI(a1),thunk(opE("+#",Rep.INT,v(acc),litA("int","1")),acc))),below);
    Expr fBody=new LetE(false,true,List.of(new Bind(bd(go),fun(List.of(seed,go),List.of(bdI(acc)),goBody))),new App(go,List.of(litA("int","0"))));
    return docOf(List.of(grp(top("fc"),fun(List.of(),List.of(bd(seed)),fBody))));}
  public static void main(String[] a){
    Doc o0=run(nestedDoc(100,0),new IntWordConstFoldPass());JstgVerify.verify(o0);Expr b0=letBody(bodyOf(o0,"fc"));
    ck("uncheckedIShiftL#".equals(opName(b0))&&"7".equals(opLit(b0,1)),"regression nested shift folds to 7");
    Doc o1=run(nestedDoc(200,1),new IntWordConstFoldPass());JstgVerify.verify(o1);Expr b1=letBody(bodyOf(o1,"fc"));
    ck("andI#".equals(opName(b1))&&"63".equals(opLit(b1,1)),"regression nested mask folds to 63");
    Doc o4=run(docOf(List.of(grp(top("fc"),fun(List.of(),List.of(bdI(loc("px",300))),opE("uncheckedIShiftL#",Rep.INT,litA("int","2"),litA("int","3")))))),new IntWordConstFoldPass());JstgVerify.verify(o4);
    ck(bodyOf(o4,"fc")instanceof LitE le&&"16".equals(le.lit().value()),"positive plain const shift folds");
    Doc o2=run(nestedDoc(400,2),new IntWordConstFoldPass());Expr b2=letBody(bodyOf(o2,"fc"));
    ck("40".equals(opLit(b2,1)),"negative shift sum >=64 refused");
    Doc o3=run(nestedDoc(500,3),new IntWordConstFoldPass());Expr b3=letBody(bodyOf(o3,"fc"));
    ck("and#".equals(opName(b3)),"negative cross-lane mask refused");
    Doc p0=run(licmDoc(600,0),new PeepholeLicmPass());JstgVerify.verify(p0);
    ck(topBindIs(bodyOf(p0,"fc"),"mo",false),"regression licm floats invariant unboxed read");
    Doc p2=run(licmDoc(700,2),new PeepholeLicmPass());JstgVerify.verify(p2);
    ck(topBindIs(bodyOf(p2,"fc"),"wo",false),"positive licm floats invariant primop");
    Doc p1=run(licmDoc(800,1),new PeepholeLicmPass()); ck(topBindIs(bodyOf(p1,"fc"),"go",true),"negative licm read over formal refused");
    Doc l0=run(lbDoc(900,0),new LoopBodyNormalizePass());JstgVerify.verify(l0);
    ck(topBindIs(bodyOf(l0,"fc"),"mo",false),"regression loop hoists read below accumulator");
    Doc l2=run(lbDoc(1000,2),new LoopBodyNormalizePass());JstgVerify.verify(l2);
    ck(topBindIs(bodyOf(l2,"fc"),"mo",false),"positive loop prefix invariant hoist");
    Doc l1=run(lbDoc(1100,1),new LoopBodyNormalizePass()); ck(topBindIs(bodyOf(l1,"fc"),"go",true),"negative loop read over accumulator refused");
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
    classes = cached_javac([f, OPT / "IntWordConstFoldPass.java", OPT / "PeepholeLicmPass.java",
                            OPT / "LoopBodyNormalizePass.java"], classpath=cp)
    env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
    p = subprocess.run([shutil.which("java") or "java", "-cp", os.pathsep.join([str(classes)] + cp),
                        "ghcjvm.compiler.W289Probe"], capture_output=True, text=True, timeout=120,
                       cwd=str(ROOT), env=env)
    if p.returncode != 0:
        raise AssertionError(p.stdout + p.stderr)
    return p.stdout
class LicmConstFoldTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_positive_and_regression(self) -> None:
        for leg in ("regression nested shift folds to 7", "regression nested mask folds to 63",
                    "positive plain const shift folds", "regression licm floats invariant unboxed read",
                    "positive licm floats invariant primop", "regression loop hoists read below accumulator",
                    "positive loop prefix invariant hoist"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("negative shift sum >=64 refused", "negative cross-lane mask refused",
                    "negative licm read over formal refused", "negative loop read over accumulator refused"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_loc_and_guards(self) -> None:
        p = Path(__file__)
        self.assertLessEqual(len(p.read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([p]), [])
        txt = "".join((OPT / n).read_text() for n in
                      ("IntWordConstFoldPass.java", "PeepholeLicmPass.java", "LoopBodyNormalizePass.java"))
        for m in ("nested-shift-mask", "licm-unboxed-read-float", "isHoistableBelowVariantLet"):
            self.assertIn(m, txt)
if __name__ == "__main__": unittest.main()
