# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w279-s2c): hot non-escaping Con/Tuple scalarizes for PEA.

Regression: an all-literal ``let x = (1,2)`` only scrutinized by a covering
case classified ESCAPING (constant-legacy) and a literal ``case (1,2) of``
never folded, so the box materialized in the hot method where Graal PEA
must eliminate it; Tuple5-8 (5-8 ref/word fields) were ineligible outright
(V1 cap 4); a pure-Con default arm was outlined behind a call boundary.
Positive: case-only constant Con lets and literal ConE scrutinees fold
(VIRTUAL / folded), 5-8 field constructors classify VIRTUAL, and
HotMethodOutliner.isPeaFriendlyShape admits <=16-field shapes whose helper
estimate fits FreqInlineSize. Negative: value-escaping constants, 9-field
constructors, unfoldable scrutinees, malformed PEA shapes, and ineligible
9-arg Con arms (still outlined) refuse/fail closed as before.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402
BUILD = REPO / ".build" / "jvm"
PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.rts.*;
import java.util.*;
public final class EscProbe {
  static Ident lid(String n){Map<String,Object>m=new LinkedHashMap<>(Map.of(
    "entity","binding","name",n,"ns","v","unit","u"));
    return new Ident(Json.render(m),"binding","u",null,"v",n,null,0);}
  static Ident cid(String n){Map<String,Object>m=new LinkedHashMap<>(Map.of(
    "entity","data","module","GHC.Tuple","name",n,"ns","d","unit","ghc-internal"));
    return new Ident(Json.render(m),"data","ghc-internal","GHC.Tuple","d",n,null,-1);}
  static Lit lit(int v){return new Lit("number","int",""+v,null,null,null,null,null);}
  static Binder lb(Ident i,Rep r){return new Binder(i,List.of(r),false);}
  static Map<String,Constructor> ctors(Ident c,List<Rep> reps){
    return Map.of(c.key(),new Constructor(c,null,0,reps.size(),reps,null));}
  static CaseE patCase(Expr scrut,Ident con,List<Rep> reps,Ident f){
    List<Binder>bs=new ArrayList<>();List<Arg>as=new ArrayList<>();
    for(int i=0;i<reps.size();i++){Ident p=lid("p"+i);bs.add(lb(p,reps.get(i)));as.add(new VarArg(p));}
    return new CaseE(scrut,lb(lid("ds"),Rep.LIFTED),new AltType("alg",0,null,Rep.LIFTED),
      List.of(new Alt("data",con,null,List.copyOf(bs),new App(f,List.copyOf(as)))));}
  static RegionEscapeLowering.Decision cls(Ident con,String nm,List<Arg>args,Expr body,List<Rep>reps){
    Bind b=new Bind(lb(lid(nm),Rep.LIFTED),new ConRhs("none",con,args,List.of()));
    return RegionEscapeLowering.classifyLetCon(b,List.of(),body,ctors(con,reps));}
  static void must(boolean ok,String w){if(!ok)throw new AssertionError(w);}
  static List<Arg> vars(Ident s,int n){List<Arg>l=new ArrayList<>();for(int i=0;i<n;i++)l.add(new VarArg(s));return l;}
  static Doc doc(Expr dflt,Map<String,Constructor>m){return doc(dflt,m,Rep.INT);}
  static Doc doc(Expr dflt,Map<String,Constructor>m,Rep sr){Ident s=lid("s");
    List<Alt>alts=new ArrayList<>();
    for(int k=0;k<3;k++)alts.add(new Alt("lit",null,lit(k),List.of(),new App(s,List.of())));
    alts.add(new Alt("default",null,null,List.of(),dflt));
    CaseE c=new CaseE(new App(s,List.of()),lb(lid("ds"),Rep.INT),new AltType("alg",0,null,Rep.INT),List.copyOf(alts));
    Bind f=new Bind(new Binder(lid("dispatch"),List.of(Rep.INT),true),
      new Jstg.Closure("reentrant","none",List.of(),List.of(lb(s,sr)),c,List.of(sr),false));
    return new Doc("u","M",List.of(),List.of(new BindGroup(false,List.of(f))),
      m,Map.of(),Map.of(),new Interface("a".repeat(64),Map.of()));}
  public static void main(String[] x){
    Ident s=lid("s"),f=lid("f"),xx=lid("x");
    Ident t2=cid("Tuple2"),t6=cid("Tuple6"),w6=cid("Wide6"),t9=cid("Tuple9"),oth=cid("Other");
    List<Rep>rr2=List.of(Rep.LIFTED,Rep.LIFTED),rr6=Collections.nCopies(6,Rep.LIFTED);
    List<Rep>rw6=Collections.nCopies(6,Rep.INT),rr9=Collections.nCopies(9,Rep.LIFTED);
    List<Arg>lits=List.of(new LitArg(lit(1)),new LitArg(lit(2)));
    // Regression: all-literal let-Con only scrutinized -> VIRTUAL (never materializes).
    must(cls(t2,"x",lits,patCase(new App(xx,List.of()),t2,rr2,f),rr2).outcome()
      == RegionEscapeLowering.Outcome.VIRTUAL,"constant case-only not virtual");
    // Regression: literal ConE scrutinee folds away under rewriteLet.
    List<List<Rep>>areps=List.of(List.of(Rep.LIFTED),List.of(Rep.LIFTED));
    Expr litCase=patCase(new ConE(t2,lits,areps),t2,rr2,f);
    LetE let=new LetE(false,false,List.of(),litCase);
    LetE out=RegionEscapeLowering.rewriteLet(let,ctors(t2,rr2),Set.of());
    must(!(out.body() instanceof CaseE),"literal ConE case not folded: "+out.body());
    // Positive: Tuple6/Wide6 (fields 5-8) case-only lets are VIRTUAL.
    must(cls(t6,"x",vars(s,6),patCase(new App(xx,List.of()),t6,rr6,f),rr6).outcome()
      == RegionEscapeLowering.Outcome.VIRTUAL,"Tuple6 not virtual");
    must(cls(w6,"x",vars(s,6),patCase(new App(xx,List.of()),w6,rw6,f),rw6).outcome()
      == RegionEscapeLowering.Outcome.VIRTUAL,"Wide6 not virtual");
    // Negative: constant escaping as a value, 9-field ctor, unfoldable case.
    must(cls(t2,"x",lits,new App(xx,List.of()),rr2).outcome()
      == RegionEscapeLowering.Outcome.ESCAPING,"escaping constant folded");
    must(cls(t9,"x",vars(s,9),patCase(new App(xx,List.of()),t9,rr9,f),rr9).outcome()
      == RegionEscapeLowering.Outcome.ESCAPING,"Tuple9 folded");
    Expr bad=new CaseE(new App(xx,List.of()),lb(lid("ds"),Rep.LIFTED),
      new AltType("alg",0,null,Rep.LIFTED),
      List.of(new Alt("data",oth,null,List.of(lb(lid("q"),Rep.LIFTED)),new App(f,List.of()))));
    must(cls(t2,"x",lits,bad,rr2).outcome()==RegionEscapeLowering.Outcome.ESCAPING,"unfoldable folded");
    // Positive/negative: PEA shape gate on HotMethodOutliner.
    must(HotMethodOutliner.isPeaFriendlyShape(8,8)&&HotMethodOutliner.isPeaFriendlyShape(1,0)
      &&HotMethodOutliner.isPeaFriendlyShape(0,6),"pea shapes admitted");
    must(!HotMethodOutliner.isPeaFriendlyShape(0,0)&&!HotMethodOutliner.isPeaFriendlyShape(-1,1)
      &&!HotMethodOutliner.isPeaFriendlyShape(9,8)&&!HotMethodOutliner.isPeaFriendlyShape(16,16)
      &&!HotMethodOutliner.isPeaFriendlyShape(Integer.MAX_VALUE,1),"pea shapes refused");
    // Regression: pure-Con default arm stays inline for PEA (no call boundary).
    List<List<Rep>>a6=Collections.nCopies(6,List.of(Rep.LIFTED));
    Doc d6=doc(new ConE(t6,vars(s,6),a6),ctors(t6,rr6));
    must(ColdArmOutlining.rewrite(d6,new Admission(Map.of("M",d6)),id->false).added().isEmpty(),
      "pure-Con default outlined");
    // Positive control: non-Con default still outlines; ineligible 9-arg Con still outlines.
    Doc ap=doc(new App(s,vars(s,12)),Map.of());
    must(!ColdArmOutlining.rewrite(ap,new Admission(Map.of("M",ap)),id->false).added().isEmpty(),
      "App default not outlined");
    List<List<Rep>>a9=Collections.nCopies(9,List.of(Rep.LIFTED));
    Doc d9=doc(new ConE(t9,vars(s,9),a9),ctors(t9,rr9),Rep.LIFTED);
    must(!ColdArmOutlining.rewrite(d9,new Admission(Map.of("M",d9)),id->false).added().isEmpty(),
      "ineligible Con default not outlined");
    System.out.println("ESC_OK");
  }
}
'''
class EscapeScalarOutlineTriad(unittest.TestCase):
    def test_source_pins(self) -> None:
        base = REPO / "jvm/compiler/src/ghcjvm/compiler"
        region = (base / "RegionEscapeLowering.java").read_text(encoding="utf-8")
        hot = (base / "HotMethodOutliner.java").read_text(encoding="utf-8")
        cold = (base / "ColdArmOutlining.java").read_text(encoding="utf-8")
        for pin in ("MAX_WORD_FIELDS = 8", "MAX_REF_FIELDS = 8", "isPeaScalarizable", "case-only-constant"):
            self.assertIn(pin, region)
        self.assertIn("isPeaFriendlyShape", hot)
        self.assertIn("isPeaScalarizable", cold)
    def test_probe_compile_and_run(self) -> None:
        cp = [BUILD / "rts", BUILD / "compiler"]
        for p in cp:
            self.assertTrue(p.is_dir(), f"missing built classes: {p} (run make compiler-build-fast)")
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "ghcjvm" / "compiler" / "EscProbe.java"
            src.parent.mkdir(parents=True); src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=cp)
            java = shutil.which("java"); self.assertIsNotNone(java)
            run_cp = ":".join([str(classes), *(str(p) for p in cp)])
            proc = subprocess.run([java, "-Xverify:all", "-cp", run_cp, "ghcjvm.compiler.EscProbe"],
                                  capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertIn("ESC_OK", proc.stdout)
if __name__ == "__main__":
    unittest.main()
