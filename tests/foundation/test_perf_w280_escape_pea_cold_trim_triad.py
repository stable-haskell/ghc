# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w280-s2c): cold allocation tails must not bar PEA.

Regression: HotMethodOutliner.isPeaFriendlyShape admitted one-lane shapes
up to 16 fields ((9,0), (0,16), (9,7)) that RegionEscapeLowering never
scalarizes (per-lane cap 8), so hot helpers were minted expecting Tier-2
escape analysis that could never fire; ColdArmOutlining's PEA guard only
saw a bare top-level ConE arm, so a cold default arm ending in
``let .. in Con(...)`` was outlined behind a call boundary and its
allocation tail escaped the hot method's PEA graph.
Positive: per-lane <=8 shapes (total <=16) stay PEA-friendly and mixed
8w+8r constructors scalarize; bare-Con and let-tail-Con default arms stay
inline. Negative: (0,0)/negative/lane>8 shapes, null/9-field descriptors,
and ineligible let-tail Con arms refuse/fail closed (still outlined).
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
public final class PeaColdProbe {
  static Ident lid(String n){Map<String,Object>m=new LinkedHashMap<>(Map.of(
    "entity","binding","name",n,"ns","v","unit","u"));
    return new Ident(Json.render(m),"binding","u",null,"v",n,null,0);}
  static Ident cid(String n){Map<String,Object>m=new LinkedHashMap<>(Map.of(
    "entity","data","module","GHC.Tuple","name",n,"ns","d","unit","ghc-internal"));
    return new Ident(Json.render(m),"data","ghc-internal","GHC.Tuple","d",n,null,-1);}
  static Lit lit(int v){return new Lit("number","int",""+v,null,null,null,null,null);}
  static Binder lb(Ident i,Rep r){return new Binder(i,List.of(r),false);}
  static void must(boolean ok,String w){if(!ok)throw new AssertionError(w);}
  static List<Arg> vars(Ident s,int n){List<Arg>l=new ArrayList<>();for(int i=0;i<n;i++)l.add(new VarArg(s));return l;}
  static Map<String,Constructor> ctors(Ident c,List<Rep> reps){
    return Map.of(c.key(),new Constructor(c,null,0,reps.size(),reps,null));}
  static Expr letTail(Ident s,Expr tail){List<Bind>bs=new ArrayList<>();
    for(int i=0;i<12;i++)bs.add(new Bind(lb(lid("d"+i),Rep.INT),
      new Jstg.Closure("updatable","none",List.of(s),List.of(),new App(s,List.of()),List.of(Rep.INT),false)));
    return new LetE(false,false,List.copyOf(bs),tail);}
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
  static boolean outlined(Doc d){return !ColdArmOutlining.rewrite(d,new Admission(Map.of("M",d)),id->false).added().isEmpty();}
  public static void main(String[] x){
    Ident s=lid("s");
    Ident t6=cid("Tuple6"),t9=cid("Tuple9"),mix=cid("Mix16");
    List<Rep>rr6=Collections.nCopies(6,Rep.LIFTED),rr9=Collections.nCopies(9,Rep.LIFTED);
    List<Rep>rmix=new ArrayList<>(Collections.nCopies(8,Rep.INT));rmix.addAll(Collections.nCopies(8,Rep.LIFTED));
    List<Rep>rw9=Collections.nCopies(9,Rep.INT);
    // Regression: one-lane >8 shapes were PEA-friendly but never scalarize.
    must(!HotMethodOutliner.isPeaFriendlyShape(9,0)&&!HotMethodOutliner.isPeaFriendlyShape(0,9)
      &&!HotMethodOutliner.isPeaFriendlyShape(9,7)&&!HotMethodOutliner.isPeaFriendlyShape(16,0)
      &&!HotMethodOutliner.isPeaFriendlyShape(0,16),"lane>8 pea-friendly");
    // Positive: per-lane <=8 within total 16 admit; mixed 8w+8r scalarizes.
    must(HotMethodOutliner.isPeaFriendlyShape(8,8)&&HotMethodOutliner.isPeaFriendlyShape(8,0)
      &&HotMethodOutliner.isPeaFriendlyShape(0,8)&&HotMethodOutliner.isPeaFriendlyShape(1,6),"pea shapes refused");
    must(RegionEscapeLowering.isPeaScalarizable(new Constructor(mix,null,0,16,rmix,null),vars(s,16))
      &&RegionEscapeLowering.isPeaScalarizable(new Constructor(t6,null,0,6,rr6,null),vars(s,6)),"pea ctor refused");
    // Negative: malformed shapes and descriptors fail closed.
    must(!HotMethodOutliner.isPeaFriendlyShape(0,0)&&!HotMethodOutliner.isPeaFriendlyShape(-1,1)
      &&!HotMethodOutliner.isPeaFriendlyShape(8,9)&&!HotMethodOutliner.isPeaFriendlyShape(Integer.MAX_VALUE,1),"bad pea shapes admitted");
    must(!RegionEscapeLowering.isPeaScalarizable(null,vars(s,1))
      &&!RegionEscapeLowering.isPeaScalarizable(new Constructor(t9,null,0,9,rw9,null),vars(s,9))
      &&!RegionEscapeLowering.isPeaScalarizable(new Constructor(t6,null,0,6,rr6,null),null),"bad pea ctors admitted");
    // Regression: let-tail Con default arm stays inline (no call boundary).
    List<List<Rep>>a6=Collections.nCopies(6,List.of(Rep.LIFTED));
    must(!outlined(doc(letTail(s,new ConE(t6,vars(s,6),a6)),ctors(t6,rr6))),"let-tail Con outlined");
    must(!outlined(doc(new ConE(t6,vars(s,6),a6),ctors(t6,rr6))),"bare Con outlined");
    // Positive control: let-tail App and ineligible 9-arg let-tail Con outline.
    must(outlined(doc(letTail(s,new App(s,vars(s,12))),Map.of())),"let-tail App kept inline");
    List<List<Rep>>a9=Collections.nCopies(9,List.of(Rep.LIFTED));
    must(outlined(doc(letTail(s,new ConE(t9,vars(s,9),a9)),ctors(t9,rr9),Rep.LIFTED)),"ineligible let-tail Con kept inline");
    System.out.println("PEA_COLD_OK");
  }
}
'''
class EscapePeaColdTrimTriad(unittest.TestCase):
    def test_source_pins(self) -> None:
        base = REPO / "jvm/compiler/src/ghcjvm/compiler"
        region = (base / "RegionEscapeLowering.java").read_text(encoding="utf-8")
        hot = (base / "HotMethodOutliner.java").read_text(encoding="utf-8")
        cold = (base / "ColdArmOutlining.java").read_text(encoding="utf-8")
        for pin in ("MAX_PEA_TOTAL_FIELDS", "isPeaScalarizable"):
            self.assertIn(pin, region)
        self.assertIn("RegionEscapeLowering.MAX_WORD_FIELDS", hot)
        self.assertIn("RegionEscapeLowering.MAX_REF_FIELDS", hot)
        self.assertIn("peaTailCon", cold)
    def test_probe_compile_and_run(self) -> None:
        cp = [BUILD / "rts", BUILD / "compiler"]
        for p in cp:
            self.assertTrue(p.is_dir(), f"missing built classes: {p} (run make compiler-build-fast)")
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "ghcjvm" / "compiler" / "PeaColdProbe.java"
            src.parent.mkdir(parents=True); src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=cp)
            java = shutil.which("java"); self.assertIsNotNone(java)
            run_cp = ":".join([str(classes), *(str(p) for p in cp)])
            proc = subprocess.run([java, "-Xverify:all", "-cp", run_cp, "ghcjvm.compiler.PeaColdProbe"],
                                  capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertIn("PEA_COLD_OK", proc.stdout)
if __name__ == "__main__":
    unittest.main()
