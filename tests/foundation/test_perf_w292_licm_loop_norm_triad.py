#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w292-e02): LICM below-variant spine float (pure scalar
compare / shift-mask guard / sizeof length read) and LoopBodyNormalize
induction peel through chained variant header lets + prim-guard read shape.
Regression: invariant compare below an accumulator let, a shift-mask guard
thunk, and a guard read below variant lets all stayed per-iteration.
Positive: top-level sizeof length float. Negative: formal/variant operands
and quotInt# guards stay refused. After fast build (probe compiles the two
owned sources directly)."""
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
public final class W292Probe {
  static Ident top(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"binding","main","Demo","v",n,null,-1);}
  static Ident loc(String n,int o){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("name",n);m.put("ns","v");m.put("ord",o);return new Ident(ghcjvm.rts.Json.render(m),"binding",null,null,"v",n,null,o);}
  static Ident con(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","data_con");m.put("module","Demo");m.put("name",n);m.put("ns","v");m.put("unit","main");return new Ident(ghcjvm.rts.Json.render(m),"data_con","main","Demo","v",n,null,-1);}
  static Binder bd(Ident i){return new Binder(i,List.of(Rep.LIFTED),false);}
  static Binder bdI(Ident i){return new Binder(i,List.of(Rep.INT),false);}
  static Closure fun(List<Ident> fr,List<Binder> a,Expr b){return new Closure("reentrant","none",List.copyOf(fr),List.copyOf(a),b,List.of(Rep.LIFTED),false);}
  static VarArg v(Ident i){return new VarArg(i);}
  static LitArg litA(String t,String x){return new LitArg(new Lit("number",t,x,null,null,null,null,null));}
  static Expr force(Ident i){return new App(i,List.of());}
  static OpE opE(String n,Arg... as){return new OpE(new Op("primop",n,null,null,null,null,null),List.of(as),List.of(Rep.INT),null);}
  static Closure thunk(Expr b,Ident... fr){return new Closure("reentrant","none",List.of(fr),List.of(),b,List.of(Rep.INT),false);}
  static AltType prim(){return new AltType("prim",0,null,Rep.INT);}
  static Doc docOf(List<Item> items){Map<String,Constructor> c=new LinkedHashMap<>();Ident ty=top("Ty");
    for(String n:List.of("Nil","Leaf","I#"))c.put(con(n).key(),new Constructor(con(n),ty,0,0,List.of(),null));
    Ident term=top("term");Map<String,External> ex=Map.of(term.key(),new External(term,2,"x","",List.of(Rep.LIFTED,Rep.LIFTED),false));
    return new Doc("main","Demo",List.of(),List.copyOf(items),c,Map.of(),ex,new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
  static BindGroup grp(Ident id,Closure c){return new BindGroup(false,List.of(new Bind(bd(id),c)));}
  static List<String> bad=new ArrayList<>();
  static void ck(boolean c,String n){System.out.println((c?"ok ":"FAIL ")+n);if(!c)bad.add(n);}
  static Expr bodyOf(Doc d,String name){for(Item it:d.bindings())if(it instanceof BindGroup g)for(Bind b:g.binds())if(b.binder().id().name().equals(name)&&b.rhs() instanceof Closure c)return c.body();return null;}
  static Doc run(Doc d,JstgPass p){return JstgOpt.runPasses(d,List.of(p),new OptCtx(true,4));}
  static boolean topBindIs(Expr e,String n,boolean rec){return e instanceof LetE l&&l.rec()==rec&&!l.binds().isEmpty()&&l.binds().get(0).binder().id().name().equals(n);}
  static Expr guardCase(Ident scr,int mask,Ident rb){
    return new CaseE(opE("andI#",v(scr),litA("int",Integer.toString(mask))),bdI(rb),prim(),
      List.of(new Alt("lit",null,new Lit("number","int","0",null,null,null,null,null),List.of(),force(scr)),
              new Alt("default",null,null,List.of(),force(rb))));}
  static LetE let1(Ident b,Closure th,Expr body){return new LetE(false,false,List.of(new Bind(bdI(b),th)),body);}
  static Doc licmDoc(int B,int mode){
    Ident seed=loc("seed",B),w=loc("wo",B+1),bytes=loc("bytes",B+2),n=loc("no",B+3),go=loc("go",B+4);
    Ident a1=loc("a1",B+5),cand=loc("cand",B+6),rb=loc("rb",B+7);
    Closure th;String cn;
    if(mode==1){th=thunk(opE("sizeofByteArray#",v(bytes)),bytes);cn="lo";}
    else if(mode==2){cand=loc("gd",B+6);th=thunk(guardCase(w,255,rb),w);cn="gd";}
    else if(mode==3){cand=loc("gd",B+6);th=thunk(guardCase(n,255,rb),n);cn="gd";}
    else if(mode==4){th=thunk(opE("quotInt#",v(w),litA("int","0")),w);cn="qd";}
    else if(mode==5){th=thunk(opE("<#",v(n),litA("int","100")),n);cn="cm";}
    else{th=thunk(opE("<#",v(w),litA("int","100")),w);cn="cm";}
    if(mode==0||mode==1||mode==2||mode==4)cand=loc(cn,B+6);
    Expr tail=new App(go,List.of(v(cand)));
    Expr spine=(mode==0||mode==5)?let1(a1,thunk(opE("+#",v(n),litA("int","1")),n),let1(cand,th,tail)):let1(cand,th,tail);
    Expr fBody=new LetE(false,true,List.of(new Bind(bd(go),fun(List.of(seed,w,bytes,go),List.of(bdI(n)),spine))),new App(go,List.of(litA("int","0"))));
    return docOf(List.of(grp(top("fc"),fun(List.of(),List.of(bd(seed),bdI(w),bd(bytes)),fBody))));}
  static Doc lbDoc(int B,int mode){
    Ident seed=loc("seed",B),w=loc("wo",B+1),acc=loc("acc",B+2),go=loc("go",B+3);
    Ident a1=loc("a1",B+4),m1=loc("m1",B+5),cand=loc("cand",B+6),rb=loc("rb",B+7);
    Closure th;Expr body;
    if(mode==0){cand=loc("gd",B+6);th=thunk(guardCase(w,255,rb),w);
      body=let1(cand,th,new App(go,List.of(v(cand))));}
    else if(mode==1){cand=loc("cm",B+6);th=thunk(opE("<#",v(w),litA("int","100")),w);
      body=let1(m1,thunk(opE("andI#",v(a1),litA("int","255")),a1),let1(cand,th,new App(go,List.of(v(cand)))));}
    else if(mode==2){cand=loc("gd",B+6);th=thunk(guardCase(a1,255,rb),a1);
      body=let1(cand,th,new App(go,List.of(v(cand))));}
    else{cand=loc("qd",B+6);
      Expr gc=new CaseE(opE("quotInt#",v(w),litA("int","8")),bdI(rb),prim(),
        List.of(new Alt("lit",null,new Lit("number","int","0",null,null,null,null,null),List.of(),force(w)),
                new Alt("default",null,null,List.of(),force(rb))));
      th=thunk(gc,w);body=let1(cand,th,new App(go,List.of(v(cand))));}
    Expr goBody=let1(a1,thunk(opE("+#",v(acc),litA("int","1")),acc),body);
    Expr fBody=new LetE(false,true,List.of(new Bind(bd(go),fun(List.of(seed,w,go),List.of(bdI(acc)),goBody))),new App(go,List.of(litA("int","0"))));
    return docOf(List.of(grp(top("fc"),fun(List.of(),List.of(bd(seed),bdI(w)),fBody))));}
  static boolean floats(Doc d,JstgPass p,String name){Doc o=run(d,p);JstgVerify.verify(o);return topBindIs(bodyOf(o,"fc"),name,false);}
  static boolean stays(Doc d,JstgPass p){Doc o=run(d,p);return topBindIs(bodyOf(o,"fc"),"go",true);}
  public static void main(String[] a){
    ck(floats(licmDoc(100,0),new PeepholeLicmPass(),"cm"),"positive licm compare below variant floats");
    ck(floats(licmDoc(200,1),new PeepholeLicmPass(),"lo"),"positive licm sizeof length floats");
    ck(floats(licmDoc(300,2),new PeepholeLicmPass(),"gd"),"positive licm shift-mask guard floats");
    ck(stays(licmDoc(400,3),new PeepholeLicmPass()),"negative licm guard over formal refused");
    ck(stays(licmDoc(500,4),new PeepholeLicmPass()),"negative licm quot thunk refused");
    ck(stays(licmDoc(600,5),new PeepholeLicmPass()),"negative licm compare over formal refused");
    ck(floats(lbDoc(700,0),new LoopBodyNormalizePass(),"gd"),"regression loop guard read below variant hoists");
    ck(floats(lbDoc(800,1),new LoopBodyNormalizePass(),"cm"),"positive loop compare below two variants hoists");
    ck(stays(lbDoc(900,2),new LoopBodyNormalizePass()),"negative loop guard over variant refused");
    ck(stays(lbDoc(1000,3),new LoopBodyNormalizePass()),"negative loop quot guard refused");
    if(!bad.isEmpty()){System.out.println("failed: "+bad);System.exit(1);}
    System.out.println("w292-probe ok");}
}
'''
def _run() -> str:
    if not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    with tempfile.TemporaryDirectory(prefix="w292-") as td:
        f = Path(td) / "W292Probe.java"; f.write_text(PROBE, encoding="utf-8")
        cp = [str(BUILD / "compiler"), str(BUILD / "rts"), str(BUILD / "validator")]
        classes = cached_javac([f, OPT / "PeepholeLicmPass.java",
                                OPT / "LoopBodyNormalizePass.java"], classpath=cp)
        env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
        p = subprocess.run([shutil.which("java") or "java", "-cp", os.pathsep.join([str(classes)] + cp),
                            "ghcjvm.compiler.W292Probe"], capture_output=True, text=True, timeout=120,
                           cwd=str(ROOT), env=env)
    if p.returncode != 0:
        raise AssertionError(p.stdout + p.stderr)
    return p.stdout
class LicmLoopNormTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_positive_and_regression(self) -> None:
        for leg in ("positive licm compare below variant floats", "positive licm sizeof length floats",
                    "positive licm shift-mask guard floats", "regression loop guard read below variant hoists",
                    "positive loop compare below two variants hoists"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("negative licm guard over formal refused", "negative licm quot thunk refused",
                    "negative licm compare over formal refused", "negative loop guard over variant refused",
                    "negative loop quot guard refused"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_loc_and_guards(self) -> None:
        p = Path(__file__)
        self.assertLessEqual(len(p.read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([p]), [])
        txt = "".join((OPT / n).read_text() for n in
                      ("PeepholeLicmPass.java", "LoopBodyNormalizePass.java"))
        for m in ("licm-shift-mask-guard-float", "sizeofByteArray#", "isHoistableBelowVariantLet"):
            self.assertIn(m, txt)
if __name__ == "__main__": unittest.main()
