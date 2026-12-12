#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w296-e03: IntWord same-var add->shift, MIN-minus->plus, mul/shift
compose, sign-known compares; StreamFold inclusive counted bounds; Counted trips 64->128.
Regression: andI#0, >=# stream, stride-16 unroll. Positive: x+x->x<<1, x-MIN->x+MIN,
(x<<3)*4->x<<5, sign-known compares, >#/<=# fusions, 101-trip unroll.
Negative: distinct +, shift64, MIN-first, t*#3, mask-1, polarity mismatch, stride 0/17, 129 trips."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
OPT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
COMP = ROOT / ".build/jvm/compiler"; RTS = ROOT / ".build/jvm/rts"
POS = ("reg-and0", "reg-stream-ge", "reg-unroll16", "pos-double-int", "pos-double-word", "pos-minus-min", "pos-minus-word-min", "pos-mulshift", "pos-signcmp-mask", "pos-signcmp-shift-mirror", "pos-stream-inclusive-exit", "pos-stream-inclusive-cont", "pos-unroll-101")
NEG = ("neg-distinct-add", "neg-shift64", "neg-minus-min-first", "neg-mulshift3", "neg-signcmp-negmask", "neg-stream-incl-mismatch", "neg-stream-stride0", "neg-stream-minus-swapped", "neg-unroll-129", "neg-unroll-stride17")
JAVA = r"""
package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*; import ghcjvm.rts.Json; import java.util.*;
public final class W296E03 {
  static final List<Rep> INT=List.of(Rep.INT), WORD=List.of(Rep.WORD); static int fails;
  static Ident lid(String n,int o){Map<String,Object>m=new LinkedHashMap<>();m.put("entity","binding");m.put("name",n);m.put("ns","v");m.put("ord",o);return new Ident(Json.render(m),"binding",null,null,"v",n,null,o);}
  static Ident gid(String n){Map<String,Object>m=new LinkedHashMap<>();m.put("entity","binding");m.put("module","W296E03");m.put("name",n);m.put("ns","d");m.put("unit","w296");return new Ident(Json.render(m),"binding","w296","W296E03","d",n,null,-1);}
  static Ident plain(String k){return new Ident(k,"binding",null,null,"v",k,null,0);}
  static Ident cid(String k,String n){return new Ident(k,"constructor",null,null,"d",n,null,-1);}
  static Lit il(String v){return new Lit("number","int",v,null,null,null,null,null);}
  static Lit wl(String v){return new Lit("number","word",v,null,null,null,null,null);}
  static VarArg vv(Ident i){return new VarArg(i);} static LitArg la(Lit l){return new LitArg(l);}
  static OpE bin(String n,Arg a,Arg b,List<Rep>r){return new OpE(new Op("primop",n,null,null,null,null,null),List.of(a,b),r,null);}
  static Binder bd(Ident i,List<Rep>r){return new Binder(i,r,false);}
  static Ident X=lid("x",1),W=lid("w",3),Y=lid("y",4);
  static Doc idoc(Expr b){Bind t=new Bind(new Binder(gid("main"),INT,true),new Closure("reentrant","none",List.of(),List.of(bd(X,INT),bd(W,WORD),bd(Y,INT)),b,INT,false));return new Doc("w296","M",List.of(),List.of(new BindGroup(false,List.of(t))),Map.of(),Map.of(),Map.of(),new Interface("a".repeat(32),Map.of()));}
  static Expr ifold(Expr e){Doc p=idoc(e);JstgVerify.verify(p);Doc q=new IntWordConstFoldPass().apply(new OptCtx(true,4),p);JstgVerify.verify(q);return ((Closure)((BindGroup)q.bindings().get(0)).binds().get(0).rhs()).body();}
  static void ck(String n,boolean c,String d){if(!c)throw new AssertionError(n+": "+d);}
  static void ckOp(String n,Expr e,String name,Ident v,String lt,String lv){ck(n,e instanceof OpE o&&o.op().name().equals(name)&&o.args().size()==2&&o.args().get(0) instanceof VarArg va&&va.id().key().equals(v.key())&&o.args().get(1) instanceof LitArg l2&&l2.lit().type().equals(lt)&&l2.lit().value().equals(lv),String.valueOf(e));}
  static void ckLit(String n,Expr e,String t,String v){ck(n,e instanceof LitE l&&l.lit().type().equals(t)&&l.lit().value().equals(v),String.valueOf(e));}
  static Expr thunkBody(OpE th,Expr body){Ident t=lid("t",9);Expr b2=body;return new LetE(false,false,List.of(new Bind(bd(t,INT),new Closure("updatable","none",List.of(X),List.of(),th,INT,false))),b2);}
  static Ident T=lid("t",9); static Expr letBody(Expr e){return ((LetE)e).body();}
  static VarArg v(String k){return new VarArg(plain(k));} static LitArg lit(String x){return new LitArg(il(x));} static Binder b(String k,Rep r){return new Binder(plain(k),List.of(r),false);}
  static OpE op(String n,List<Arg>a,Rep r){return new OpE(new Op("primop",n,null,null,null,null,null),a,List.of(r),null);}
  static Alt dft(Expr e){return new Alt("default",null,null,List.of(),e);} static Alt litA(String x,Expr e){return new Alt("lit",null,il(x),List.of(),e);}
  static AltType prim(Rep r){return new AltType("prim",0,null,r);} static CaseE pcase(Expr s,String bk,Rep r,Expr rhs){return new CaseE(s,b(bk,r),prim(r),List.of(dft(rhs)));}
  static Doc topDoc(Expr body,List<Binder>ta,Map<String,Constructor>ctors){Bind t=new Bind(b("top",Rep.LIFTED),new Closure("non-updatable",null,List.of(),ta,body,List.of(),false));return new Doc("u","M",List.of(),List.of(new BindGroup(false,List.of(t))),ctors,Map.of(),Map.of(),null);}
  static Doc streamDoc(String foldOp,boolean sw,String genOp,boolean genRev,boolean contTrue,String stride){
    Ident nilC=cid("nilc","[]"),consC=cid("consc",":");
    Map<String,Constructor>ctors=Map.of(nilC.key(),new Constructor(nilC,plain("List"),0,0,List.of(),null),consC.key(),new Constructor(consC,plain("List"),1,2,List.of(),null));
    Expr goTail=new App(plain("go"),List.of(v("fb"),v("ys")));
    List<Arg>fargs=sw?List.of(v("y"),v("ab")):List.of(v("ab"),v("y"));
    Expr fold=pcase(op(foldOp,fargs,Rep.INT),"fb",Rep.INT,goTail);
    Expr strict=pcase(new App(plain("acc"),List.of()),"ab",Rep.INT,fold);
    Closure go=new Closure("reentrant","current",List.of(),List.of(b("acc",Rep.INT),b("xs",Rep.LIFTED)),new CaseE(new App(plain("xs"),List.of()),b("xb",Rep.LIFTED),new AltType("alg",0,null,null),List.of(new Alt("data",nilC,null,List.of(),new App(plain("acc"),List.of())),new Alt("data",consC,null,List.of(b("y",Rep.INT),b("ys",Rep.LIFTED)),strict))),List.of(Rep.INT),false);
    App genTail=new App(plain("gen"),List.of(v("sb"),v("hi"),v("arr")));
    Closure thunk=new Closure("non-updatable","current",List.of(plain("gen")),List.of(),genTail,List.of(),false);
    Expr consE=new ConE(consC,List.of(v("elem"),v("thk")),List.of());
    Expr step=pcase(op("+#",List.of(v("i"),lit(stride)),Rep.INT),"sb",Rep.INT,new LetE(false,false,List.of(new Bind(b("thk",Rep.LIFTED),thunk)),consE));
    return topDoc(genStep(step,genOp,genRev,contTrue,go),List.of(b("init0",Rep.INT),b("hi0",Rep.INT),b("arr0",Rep.UNLIFTED)),ctors);}
  static Expr genStep(Expr step,String genOp,boolean genRev,boolean contTrue,Closure go){
    Expr load=new CaseE(op("indexArray#",List.of(v("arr"),v("i")),Rep.LIFTED),b("tb",Rep.LIFTED),new AltType("alg",0,null,null),List.of(new Alt("data",cid("tup","(#,#)"),null,List.of(b("elem",Rep.INT)),step)));
    Expr nilE=new ConE(cid("nilc","[]"),List.of(),List.of());
    List<Arg>bargs=genRev?List.of(v("hi"),v("i")):List.of(v("i"),v("hi"));
    List<Alt>balts=contTrue?List.of(litA("1",load),litA("0",nilE)):List.of(litA("1",nilE),dft(load));
    Expr genExit=new CaseE(op(genOp,bargs,Rep.INT),b("gb",Rep.INT),prim(Rep.INT),balts);
    Closure gen=new Closure("reentrant","current",List.of(),List.of(b("i",Rep.INT),b("hi",Rep.INT),b("arr",Rep.UNLIFTED)),genExit,List.of(),false);
    Expr entry=new CaseE(new App(plain("gen"),List.of(lit("0"),v("hi0"),v("arr0"))),b("xs0",Rep.LIFTED),new AltType("alg",0,null,null),List.of(dft(new App(plain("go"),List.of(v("init0"),v("xs0"))))));
    return new LetE(true,true,List.of(new Bind(b("go",Rep.LIFTED),go),new Bind(b("gen",Rep.LIFTED),gen)),entry);}
  static boolean hasLit(Expr e,String val){
    if(e instanceof OpE o){for(Arg a:o.args())if(a instanceof LitArg l&&val.equals(l.lit().value()))return true;}
    if(e instanceof App a){for(Arg ar:a.args())if(ar instanceof LitArg l&&val.equals(l.lit().value()))return true;}
    if(e instanceof CaseE c){if(hasLit(c.scrut(),val))return true;for(Alt x:c.alts())if(hasLit(x.rhs(),val))return true;}
    if(e instanceof LetE l){if(hasLit(l.body(),val))return true;for(Bind x:l.binds())if(x.rhs() instanceof Closure cl&&hasLit(cl.body(),val))return true;}
    if(e instanceof TickE t)return hasLit(t.body(),val); return false;}
  static Expr topBody(Doc d){return ((Closure)((BindGroup)d.bindings().get(0)).binds().get(0).rhs()).body();}
  static Doc countDoc(String first,String stride,String last){
    Expr step=new CaseE(op("+#",List.of(v("idx"),lit(stride)),Rep.INT),b("idx2",Rep.INT),prim(Rep.INT),List.of(dft(new App(plain("wgo"),List.of(v("idx2"),v("acc2"))))));
    Expr fold=new CaseE(op("+#",List.of(v("acc"),v("idx")),Rep.INT),b("acc2",Rep.INT),prim(Rep.INT),List.of(dft(step)));
    Expr disp=new CaseE(new App(plain("idx"),List.of()),b("wild",Rep.INT),new AltType("alg",0,null,null),List.of(dft(fold),new Alt("lit",null,il(last),List.of(),new App(plain("exit"),List.of(v("acc"))))));
    Expr pre=new CaseE(op("+#",List.of(v("acc"),v("idx")),Rep.INT),b("accPre",Rep.INT),prim(Rep.INT),List.of(dft(disp)));
    Closure w=new Closure("non-updatable",null,List.of(),List.of(b("idx",Rep.INT),b("acc",Rep.INT)),pre,List.of(),false);
    Expr nest=new LetE(false,true,List.of(new Bind(b("wgo",Rep.LIFTED),w)),new App(plain("wgo"),List.of(lit(first),lit("0"))));
    return topDoc(nest,List.of(),Map.of());}
  static void leg(String n,Runnable r){try{r.run();System.out.println("ok "+n);}catch(Throwable t){fails++;System.out.println("FAIL "+n+" "+t);}}
  public static void main(String[] args){
    IntWordConstFoldPass iw=new IntWordConstFoldPass(); StreamFoldFusionPass sf=new StreamFoldFusionPass(); CountedArrayLoopPass ca=new CountedArrayLoopPass();
    leg("reg-and0",()->ckLit("reg-and0",ifold(bin("andI#",vv(X),la(il("0")),INT)),"int","0"));
    leg("pos-double-int",()->ckOp("pos-double-int",ifold(bin("+#",vv(X),vv(X),INT)),"uncheckedIShiftL#",X,"int","1"));
    leg("pos-double-word",()->ckOp("pos-double-word",ifold(bin("plusWord#",vv(W),vv(W),WORD)),"uncheckedShiftL#",W,"int","1"));
    leg("pos-minus-min",()->ckOp("pos-minus-min",ifold(bin("-#",vv(X),la(il("-9223372036854775808")),INT)),"+#",X,"int","-9223372036854775808"));
    leg("pos-minus-word-min",()->ckOp("pos-minus-word-min",ifold(bin("minusWord#",vv(W),la(wl("9223372036854775808")),WORD)),"plusWord#",W,"word","9223372036854775808"));
    leg("pos-mulshift",()->ckOp("pos-mulshift",letBody(ifold(thunkBody(bin("uncheckedIShiftL#",vv(X),la(il("3")),INT),bin("*#",vv(T),la(il("4")),INT)))),"uncheckedIShiftL#",X,"int","5"));
    leg("pos-signcmp-mask",()->ckLit("pos-signcmp-mask",letBody(ifold(thunkBody(bin("andI#",vv(X),la(il("255")),INT),bin(">=#",vv(T),la(il("0")),INT)))),"int","1"));
    leg("pos-signcmp-shift-mirror",()->ckLit("pos-signcmp-shift-mirror",letBody(ifold(thunkBody(bin("uncheckedIShiftRL#",vv(X),la(il("5")),INT),bin("<=#",la(il("0")),vv(T),INT)))),"int","1"));
    leg("neg-distinct-add",()->{Expr e=bin("+#",vv(X),vv(Y),INT);ck("neg-distinct-add",ifold(e)==e||ifold(e).toString().equals(e.toString()),"distinct-var add changed");});
    leg("neg-shift64",()->{Expr e=bin("uncheckedIShiftL#",vv(X),la(il("64")),INT);ck("neg-shift64",ifold(e).toString().equals(e.toString()),"shift64 changed");});
    leg("neg-minus-min-first",()->{Expr e=bin("-#",la(il("-9223372036854775808")),vv(X),INT);ck("neg-minus-min-first",ifold(e).toString().equals(e.toString()),"MIN-first minus changed");});
    leg("neg-mulshift3",()->{Expr o=letBody(ifold(thunkBody(bin("uncheckedIShiftL#",vv(X),la(il("3")),INT),bin("*#",vv(T),la(il("3")),INT))));ck("neg-mulshift3",o instanceof OpE p&&p.op().name().equals("*#")&&p.args().get(0) instanceof VarArg va&&va.id().key().equals(T.key()),String.valueOf(o));});
    leg("neg-signcmp-negmask",()->{Expr o=letBody(ifold(thunkBody(bin("andI#",vv(X),la(il("-1")),INT),bin(">=#",vv(T),la(il("0")),INT))));ck("neg-signcmp-negmask",o instanceof OpE p&&p.op().name().equals(">=#"),String.valueOf(o));});
    leg("reg-stream-ge",()->{Doc d=streamDoc("+#",true,">=#",false,false,"3");Doc o=sf.apply(new OptCtx(),d);ck("reg-stream-ge",o!=d&&o.toString().contains("sffused"),"canonical >=# fusion lost");});
    leg("pos-stream-inclusive-exit",()->{Doc d=streamDoc("+#",true,">#",false,false,"2");Doc o=sf.apply(new OptCtx(),d);ck("pos-stream-inclusive-exit",o!=d&&o.toString().contains("sffused")&&o.toString().contains(">#"),"inclusive ># fusion missing");});
    leg("pos-stream-inclusive-cont",()->{Doc d=streamDoc("xorI#",true,"<=#",false,true,"1");Doc o=sf.apply(new OptCtx(),d);ck("pos-stream-inclusive-cont",o!=d&&o.toString().contains("sffused")&&o.toString().contains("<=#"),"inclusive <=# fusion missing");});
    leg("neg-stream-incl-mismatch",()->{Doc d=streamDoc("+#",true,">#",false,true,"1");ck("neg-stream-incl-mismatch",sf.apply(new OptCtx(),d)==d,"polarity mismatch fused");});
    leg("neg-stream-stride0",()->{Doc d=streamDoc("+#",true,">=#",false,false,"0");ck("neg-stream-stride0",sf.apply(new OptCtx(),d)==d,"stride0 fused");});
    leg("neg-stream-minus-swapped",()->{Doc d=streamDoc("-#",true,">=#",false,false,"1");ck("neg-stream-minus-swapped",sf.apply(new OptCtx(),d)==d,"swapped minus fused");});
    leg("reg-unroll16",()->{Doc d=countDoc("0","16","32");Doc o=ca.apply(new OptCtx(),d);ck("reg-unroll16",o!=d&&hasLit(topBody(o),"16"),"stride16 unroll lost");});
    leg("pos-unroll-101",()->{Doc d=countDoc("0","2","200");Doc o=ca.apply(new OptCtx(),d);ck("pos-unroll-101",o!=d&&hasLit(topBody(o),"200"),"101-trip unroll missing");});
    leg("neg-unroll-129",()->{Doc d=countDoc("0","2","256");ck("neg-unroll-129",ca.apply(new OptCtx(),d)==d,"129-trip unroll fused");});
    leg("neg-unroll-stride17",()->{Doc d=countDoc("0","17","34");ck("neg-unroll-stride17",ca.apply(new OptCtx(),d)==d,"stride17 unroll fused");});
    System.out.println(fails==0?"W296 SUMMARY ok":"W296 SUMMARY failures="+fails); if(fails!=0)System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_notes_and_pins(self) -> None:
        iw=(OPT/"IntWordConstFoldPass.java").read_text(); sf=(OPT/"StreamFoldFusionPass.java").read_text(); ca=(OPT/"CountedArrayLoopPass.java").read_text()
        self.assertIn("compares (w296)]", iw); self.assertIn("foldSignKnownCompare", iw); self.assertIn('case "+#", "plusWord#" -> shiftBy', iw); self.assertIn("minusIdentity", iw); self.assertIn("mul-shift compose", iw); self.assertIn("inclusive forward spellings", sf)
        self.assertIn("s.exitOnTrue()", sf); self.assertIn("s.boundOp()", sf); self.assertIn("stride < 1 || stride > 8", sf); self.assertIn("trips > 128", ca)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        srcs = [OPT / n for n in ("IntWordConstFoldPass.java", "StreamFoldFusionPass.java", "CountedArrayLoopPass.java")]
        cf = COMP / "ghcjvm/compiler/opt/IntWordConstFoldPass.class"
        stale = not cf.is_file() or any(s.stat().st_mtime > cf.stat().st_mtime_ns / 1e9 for s in srcs)
        if stale:
            p = subprocess.run(["javac", "-cp", f"{COMP}:{RTS}", "-d", str(COMP), *[str(s) for s in srcs]], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w296-e03-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W296E03.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.opt.W296E03"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-4000:] + p.stdout[-4000:])
        for m in POS + NEG:
            self.assertIn("ok " + m, p.stdout, "missing leg: " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
