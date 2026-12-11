#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w293-e09): pow2 mul/quot/rem + neg-identity and nested
add/sub/mul/negate reassociation in int-word-const-fold, lazy identity-stable
rewrite walks in lambda-lift, zero-prefix alias completion in staged-pap.
Regression: andI#0/const folds, canonical forwarder flatten, 1-prefix PAP.
Positive: x*#8->x<<3, x*#-1->negate, quot/rem-by-1, quotWord/remWord pow2,
(t:=x+5) t-3 -> x+2, (t:=x*3) t*5 -> x*15, double-negate, captured-var
closureEnv reassoc, unchanged Alt identity, zero-prefix + alias-chain PAP.
Negative: x*#12, signed quotInt#8, remInt#-1 (MIN edge), non-pow2 word
quot/rem, rec-thunk and uncaptured-var reassoc, permuted/data forwarder,
under-saturated/value/exported zero-prefix PAP."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build" / "jvm"
OPT = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "opt"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*; import ghcjvm.compiler.opt.*; import ghcjvm.rts.Json; import java.util.*;
public final class W293E09 {
  static final List<Rep> INT = List.of(Rep.INT), WORD = List.of(Rep.WORD);
  static Ident lid(String n,int o){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("name",n);m.put("ns","v");m.put("ord",o);return new Ident(Json.render(m),"binding",null,null,"v",n,null,o);}
  static Ident gid(String n){Map<String,Object> m=new LinkedHashMap<>();m.put("entity","binding");m.put("module","W293E09");m.put("name",n);m.put("ns","d");m.put("unit","w293e09");return new Ident(Json.render(m),"binding","w293e09","W293E09","d",n,null,-1);}
  static Lit il(String v){return new Lit("number","int",v,null,null,null,null,null);}
  static Lit wl(String v){return new Lit("number","word",v,null,null,null,null,null);}
  static OpE bin(String n,Arg a,Arg b,List<Rep> r){return new OpE(new Op("primop",n,null,null,null,null,null),List.of(a,b),r,null);}
  static OpE un(String n,Arg a){return new OpE(new Op("primop",n,null,null,null,null,null),List.of(a),INT,null);}
  static Binder bd(Ident i,List<Rep> r){return new Binder(i,r,false);}
  static AltType prim(){return new AltType("prim",0,null,Rep.INT);}
  static void ck(String n,boolean c,String d){if(!c)throw new AssertionError(n+": "+d);}
  static Ident X=lid("x",1),W=lid("w",3);
  static Doc doc(Expr b){Bind t=new Bind(new Binder(gid("main"),INT,true),new Closure("reentrant","none",List.of(),List.of(bd(X,INT),bd(W,WORD)),b,INT,false));return new Doc("w293e09","W293E09",List.of(),List.of(new BindGroup(false,List.of(t))),Map.of(),Map.of(),Map.of(),new Interface("a".repeat(32),Map.of()));}
  static Expr fold(Expr e){Doc p=doc(e);JstgVerify.verify(p);Doc q=new IntWordConstFoldPass().apply(new OptCtx(true,4),p);JstgVerify.verify(q);return ((Closure)((BindGroup)q.bindings().get(0)).binds().get(0).rhs()).body();}
  static void ckOp(String n,Expr e,String name,Ident v,String lt,String lv){ck(n,e instanceof OpE o&&o.op().name().equals(name)&&o.args().size()==2&&o.args().get(0) instanceof VarArg va&&va.id().key().equals(v.key())&&o.args().get(1) instanceof LitArg la&&la.lit().type().equals(lt)&&la.lit().value().equals(lv),String.valueOf(e));}
  static void ckVar(String n,Expr e,Ident v){ck(n,e instanceof App a&&a.args().isEmpty()&&a.fun().key().equals(v.key()),String.valueOf(e));}  static void ckLit(String n,Expr e,String t,String v){ck(n,e instanceof LitE l&&l.lit().type().equals(t)&&l.lit().value().equals(v),String.valueOf(e));}
  static Expr letThunk(String n,OpE th,Expr body,boolean rec){Ident t=lid(n,9);return new LetE(false,rec,List.of(new Bind(bd(t,INT),new Closure("updatable","none",List.of(X),List.of(),th,INT,false))),body);}
  static Expr nestedAddsub(boolean cap){Ident v=lid("v",41),j=lid("j",42);
    var inner=new Closure("reentrant","none",cap?List.of(v,X):List.of(v),List.of(),bin("-#",new VarArg(v),new LitArg(il("3")),INT),INT,false);
    Expr body=new CaseE(bin("+#",new VarArg(X),new LitArg(il("5")),INT),bd(v,INT),prim(),List.of(new Alt("default",null,null,List.of(),new LetE(false,false,List.of(new Bind(bd(j,INT),inner)),new App(j,List.of())))));
    return ((CaseE)fold(body)).alts().get(0).rhs();}
  static Doc papDoc(String kind){
    var F=gid("callee"); Ident a1=lid("a1",21),a2=lid("a2",22),p=lid("p",10),q=lid("q",11);
    List<Arg> pre=kind.startsWith("zero")?List.of():List.of(new VarArg(a1)); var staging=new Bind(bd(p,INT),new Closure("updatable","none",pre.isEmpty()?List.of():List.of(a1),List.of(),new App(F,pre),INT,false));
    if(kind.equals("zeroexport")) staging=new Bind(new Binder(p,INT,true),staging.rhs());
    Expr body=switch(kind){
      case "prefix1"->new App(p,List.of(new VarArg(a2)));
      case "zerounder"->new App(p,List.of(new VarArg(a1)));
      case "zerovalue"->new App(a1,List.of(new VarArg(p)));
      default->new App(p,List.of(new VarArg(a1),new VarArg(a2)));};
    Expr inner=new LetE(false,false,List.of(staging),body);
    if(kind.equals("zerochain")){var qb=new Bind(bd(q,INT),new Closure("updatable","none",List.of(p),List.of(),new App(p,List.of()),INT,false));
      inner=new LetE(false,false,List.of(staging),new LetE(false,false,List.of(qb),new App(q,List.of(new VarArg(a1),new VarArg(a2)))));}
    var fBind=new Bind(new Binder(F,INT,true),new Closure("reentrant","none",List.of(),List.of(bd(lid("f1",31),INT),bd(lid("f2",32),INT)),new App(lid("f1",31),List.of()),INT,false));
    var eBind=new Bind(new Binder(gid("entry"),INT,true),new Closure("reentrant","none",List.of(),List.of(bd(a1,INT),bd(a2,INT)),inner,INT,false));
    return new Doc("w293e09","W293E09",List.of(),List.of(new BindGroup(false,List.of(fBind,eBind))),Map.of(),Map.of(),Map.of(),new Interface("b".repeat(32),Map.of()));}
  static Expr papRun(String kind){Doc p=papDoc(kind);JstgVerify.verify(p);Doc q=new StagedPapCompletePass().apply(new OptCtx(true,4),p);JstgVerify.verify(q);return ((Closure)((BindGroup)q.bindings().get(0)).binds().get(1).rhs()).body();}
  static Ident ll(String n){return new Ident(n,"binder",null,null,"v",n,null,0);}  static Doc liftDoc(Expr letBody,int shape,Alt keepAlt){
    var hB=new Bind(bd(ll("h"),List.of(Rep.LIFTED)),new Closure("reentrant","none",List.of(),List.of(bd(ll("hy"),List.of(Rep.LIFTED))),new App(ll("hy"),List.of()),null,false));
    List<Arg> fwd=shape==1?List.of(new VarArg(ll("gy")),new VarArg(ll("gx"))):List.of(new VarArg(ll("gx")));
    var gB=new Bind(bd(ll("g"),List.of(Rep.LIFTED)),new Closure("reentrant","none",List.of(ll("h")),shape==1?List.of(bd(ll("gx"),List.of(Rep.LIFTED)),bd(ll("gy"),List.of(Rep.LIFTED))):List.of(bd(ll("gx"),List.of(Rep.LIFTED))),shape==2?new App(ll("use"),List.of(new VarArg(ll("g")))):new App(ll("h"),fwd),null,false));
    Expr gBody=shape==2?new App(ll("use"),List.of(new VarArg(ll("g")))):new App(ll("g"),shape==1?List.of(new VarArg(ll("av")),new VarArg(ll("bv"))):List.of(new VarArg(ll("av"))));
    Expr body=letBody;
    if(shape==0) body=new CaseE(new App(ll("c"),List.of()),bd(ll("cb"),Rep.INT==null?INT:INT),prim(),List.of(new Alt("lit",null,il("0"),List.of(),gBody),keepAlt));
    var mainB=new Bind(bd(gid("main"),List.of(Rep.LIFTED)),new Closure("reentrant","none",List.of(),List.of(),new LetE(false,false,List.of(hB),new LetE(false,false,List.of(gB),body)),null,false));
    return new Doc("u","M",List.of(),List.of(new BindGroup(false,List.of(mainB))),Map.of(),Map.of(),Map.of(),null);}
  static Expr liftBody(Doc d){return ((Closure)((BindGroup)d.bindings().get(0)).binds().get(0).rhs()).body();}  public static void main(String[] z){
    switch(z[0]){
    case "regression"->{
      ckLit("and0",fold(bin("andI#",new VarArg(X),new LitArg(il("0")),INT)),"int","0");
      ckLit("const",fold(bin("+#",new LitArg(il("2")),new LitArg(il("3")),INT)),"int","5");
      ck("pap-prefix1",papRun("prefix1") instanceof App a&&a.fun().key().equals(gid("callee").key())&&a.args().size()==2,"prefix1");
      Doc d=liftDoc(null,0,new Alt("default",null,null,List.of(),new App(ll("other"),List.of()))); Doc q=new LambdaLiftPass().apply(new OptCtx(false,4),d);
      ck("fwd-canon",liftBody(q) instanceof LetE le&&le.body() instanceof CaseE c&&c.alts().get(0).rhs() instanceof App a&&a.fun().key().equals("h"),String.valueOf(liftBody(q)));}
    case "positive"->{
      ckOp("mulpow",fold(bin("*#",new VarArg(X),new LitArg(il("8")),INT)),"uncheckedIShiftL#",X,"int","3");
      ckOp("mulpow-comm",fold(bin("*#",new LitArg(il("8")),new VarArg(X),INT)),"uncheckedIShiftL#",X,"int","3");
      Expr ng=fold(bin("*#",new VarArg(X),new LitArg(il("-1")),INT));
      ck("mulneg",ng instanceof OpE o&&o.op().name().equals("negateInt#"),String.valueOf(ng));
      ckOp("mulpoww",fold(bin("timesWord#",new VarArg(W),new LitArg(wl("8")),WORD)),"uncheckedShiftL#",W,"int","3");
      ckVar("quot1",fold(bin("quotInt#",new VarArg(X),new LitArg(il("1")),INT)),X);
      ckLit("rem1",fold(bin("remInt#",new VarArg(X),new LitArg(il("1")),INT)),"int","0");
      ckOp("quotwpow",fold(bin("quotWord#",new VarArg(W),new LitArg(wl("16")),WORD)),"uncheckedShiftRL#",W,"int","4");
      ckOp("remwpow",fold(bin("remWord#",new VarArg(W),new LitArg(wl("16")),WORD)),"and#",W,"word","15");
      Ident t=lid("t",9);
      Expr e1=fold(letThunk("t",bin("+#",new VarArg(X),new LitArg(il("5")),INT),bin("-#",new VarArg(t),new LitArg(il("3")),INT),false));
      ck("addsub",e1 instanceof LetE l&&l.body() instanceof OpE,""+e1); ckOp("addsub-body",((LetE)e1).body(),"+#",X,"int","2");
      Expr e2=fold(letThunk("t",bin("-#",new VarArg(X),new LitArg(il("3")),INT),bin("+#",new VarArg(t),new LitArg(il("3")),INT),false));
      ckVar("subcancel",((LetE)e2).body(),X);
      Expr e3=fold(letThunk("t",bin("*#",new VarArg(X),new LitArg(il("3")),INT),bin("*#",new VarArg(t),new LitArg(il("5")),INT),false));
      ckOp("mulreassoc",((LetE)e3).body(),"*#",X,"int","15");
      Expr e4=fold(letThunk("t",un("negateInt#",new VarArg(X)),un("negateInt#",new VarArg(t)),false));
      ckVar("dblneg",((LetE)e4).body(),X);
      Expr cap=((LetE)nestedAddsub(true)).binds().get(0).rhs() instanceof Closure cl?cl.body():null; ckOp("capture-pos",cap,"+#",X,"int","2");
      ck("pap-zero",papRun("zero") instanceof App a&&a.fun().key().equals(gid("callee").key())&&a.args().size()==2,"zero");
      ck("pap-zerochain",papRun("zerochain") instanceof App a&&a.fun().key().equals(gid("callee").key())&&a.args().size()==2,"zerochain");
      Alt keep=new Alt("default",null,null,List.of(),new App(ll("other"),List.of()));
      Doc d=liftDoc(null,0,keep); Doc q=new LambdaLiftPass().apply(new OptCtx(false,4),d);
      ck("fwd-alt-identity",liftBody(q) instanceof LetE le&&le.body() instanceof CaseE c&&c.alts().size()==2&&c.alts().get(1)==keep,String.valueOf(liftBody(q)));}
    case "negative"->{
      Expr[] bad={bin("*#",new VarArg(X),new LitArg(il("12")),INT),bin("quotInt#",new VarArg(X),new LitArg(il("8")),INT),
        bin("remInt#",new VarArg(X),new LitArg(il("-1")),INT),bin("quotInt#",new VarArg(X),new LitArg(il("-1")),INT),
        bin("quotWord#",new VarArg(W),new LitArg(wl("12")),WORD),bin("remWord#",new VarArg(W),new LitArg(wl("12")),WORD)};
      for(Expr e:bad) ck("neg-direct",fold(e)==e,"must stay: "+e);
      Ident t=lid("t",9);
      Expr rec=fold(letThunk("t",bin("+#",new VarArg(X),new LitArg(il("5")),INT),bin("-#",new VarArg(t),new LitArg(il("3")),INT),true));
      ck("neg-rec-thunk",rec instanceof LetE l&&l.body() instanceof OpE o&&o.op().name().equals("-#"),String.valueOf(rec));
      Expr uncap=((LetE)nestedAddsub(false)).binds().get(0).rhs() instanceof Closure cl?cl.body():null;
      ck("neg-capture",uncap instanceof OpE oo&&oo.op().name().equals("-#"),String.valueOf(uncap));
      ck("neg-pap-under",papRun("zerounder") instanceof LetE,"zerounder must stay");
      ck("neg-pap-value",papRun("zerovalue") instanceof LetE,"zerovalue must stay");
      ck("neg-pap-export",papRun("zeroexport") instanceof LetE,"zeroexport must stay");
      Doc dp=new LambdaLiftPass().apply(new OptCtx(false,4),liftDoc(null,1,null)); ck("neg-fwd-permuted",liftBody(dp) instanceof LetE l&&l.body() instanceof LetE,String.valueOf(liftBody(dp)));
      Doc dd=new LambdaLiftPass().apply(new OptCtx(false,4),liftDoc(null,2,null));
      ck("neg-fwd-data",liftBody(dd) instanceof LetE l&&l.body() instanceof LetE,String.valueOf(liftBody(dd)));}
    default->throw new AssertionError(z[0]);}
    System.out.println("CASE-OK "+z[0]);}
}
'''
class W293ConstfoldLambdaliftTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not all((BUILD / m).is_dir() for m in ("compiler", "rts")):
            r=subprocess.run(["make","compiler-build-fast"],cwd=str(ROOT),capture_output=True,text=True,timeout=900); assert r.returncode==0,(r.stdout+r.stderr)[-2000:]
        cls.java=str(Path(resolve_javac()).parent/"java")
        with tempfile.TemporaryDirectory() as td:
            src=Path(td)/"W293E09.java"; src.write_text(JAVA,encoding="utf-8"); pre=[BUILD/"compiler",BUILD/"rts"]
            cls.classes=cached_javac([OPT/"IntWordConstFoldPass.java",OPT/"LambdaLiftPass.java",OPT/"StagedPapCompletePass.java",src],classpath=pre,timeout_s=300)
        cls.cp=os.pathsep.join([str(cls.classes),*[str(x) for x in pre]])
    def run_case(self,case:str)->None:
        r=subprocess.run([self.java,"-cp",self.cp,"ghcjvm.compiler.W293E09",case],cwd=str(ROOT),capture_output=True,text=True,timeout=300)
        self.assertEqual(r.returncode,0,r.stdout[-2000:]+r.stderr[-2000:]); self.assertIn(f"CASE-OK {case}",r.stdout)
    def test_regression(self)->None: self.run_case("regression")
    def test_positive(self)->None: self.run_case("positive")
    def test_negative(self)->None:
        self.run_case("negative"); self.assertEqual(find_banned_git_log_s([Path(__file__)]),[]); self.assertLessEqual(len(Path(__file__).read_text().splitlines()),140)
if __name__=="__main__": unittest.main()
