# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w278-s2d): cold failure arms strictly out-of-line.

Regression: a small prim case (3 trivial lit arms + a medium default
failure arm (nested binary chain), below tier-1 24 and residual budget 400) lifted
nothing pre-fix, so the failure branch stayed inline in the hot dispatch
method, bloating the Graal/C2 Tier-2 graph; HotMethodOutliner.helperMt
also accepted negative/over-register shapes (cryptic array errors).
Positive: tier-3 lifts the unshadowed default arm at/above the floor
(6) in any qualifying alg/prim case; the module compiles via
Main.compileModule, loads under -Xverify:all, helper shapes are cached
identically and fit the 8000 Tier-2 huge-method budget.
Negative: tiny (<6) defaults, unliftable ghost-ref defaults, non-alg/
prim cases stay inline; negative/over-capacity helper shapes refuse
with IllegalArgumentException; fitsHotInline(325) is false.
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
import java.lang.classfile.*;
import java.lang.classfile.attribute.CodeAttribute;
import java.util.*;
public final class XLProbe {
  static Ident gid(String n){Map<String,Object>m=new LinkedHashMap<>(Map.of(
    "entity","binding","module","M","name",n,"ns","v","unit","u"));
    return new Ident(Json.render(m),"binding","u","M","v",n,null,-1);}
  static Ident lid(String n){Map<String,Object>m=new LinkedHashMap<>(Map.of(
    "entity","binding","name",n,"ns","v","unit","u"));
    return new Ident(Json.render(m),"binding","u",null,"v",n,null,0);}
  static Lit lit(String v){return new Lit("number","int",v,null,null,null,null,null);}
  static Op plus(){return new Op("primop","+#",null,null,null,null,null);}
  static final List<Rep> INT=List.of(Rep.INT);
  static Binder lb(Ident i){return new Binder(i,INT,false);}
  static Expr chain(Ident who,int depth){Expr e=new App(who,List.of());
    for(int i=depth;i>=1;i--){Ident prev=i==1?who:lid("t"+(i-1)),cur=lid("t"+i);
      e=new CaseE(new OpE(plus(),List.of(new VarArg(prev),new LitArg(lit(""+i))),INT,null),
        lb(cur),new AltType("prim",0,null,Rep.INT),
        List.of(new Alt("default",null,null,List.of(),e)));}
    return e;}
  static Doc doc(String type,Expr dflt){Ident s=lid("s");
    List<Alt>alts=new ArrayList<>();
    for(int k=0;k<3;k++)alts.add(new Alt("lit",null,lit(""+k),List.of(),new App(s,List.of())));
    alts.add(new Alt("default",null,null,List.of(),dflt));
    CaseE c=new CaseE(new App(s,List.of()),lb(lid("ds")),new AltType(type,0,null,Rep.INT),List.copyOf(alts));
    Bind f=new Bind(new Binder(gid("dispatch"),INT,true),
      new Jstg.Closure("reentrant","none",List.of(),List.of(lb(s)),c,INT,false));
    return new Doc("u","M",List.of(),List.of(new BindGroup(false,List.of(f))),
      Map.of(),Map.of(),Map.of(),new Interface("a".repeat(64),Map.of()));}
  static void must(boolean ok,String w){if(!ok)throw new AssertionError(w);}
  static CaseE dispatchCase(Doc d){Bind b=((BindGroup)d.bindings().get(0)).binds().get(0);
    return (CaseE)((Jstg.Closure)b.rhs()).body();}
  static String iae(Runnable r){try{r.run();return "none";}
    catch(IllegalArgumentException e){return "iae";}catch(Throwable t){return t.getClass().getSimpleName();}}
  public static void main(String[] x) throws Exception {
    Ident s=lid("s");
    // Regression: medium failure default in a small case lifts (tier 3).
    Doc d=doc("prim",chain(s,2));
    ColdArmOutlining.Result r=ColdArmOutlining.rewrite(d,new Admission(Map.of("M",d)),id->false);
    must(!r.added().isEmpty(),"default not lifted");
    CaseE rc=dispatchCase(r.doc());
    must(rc.alts().get(3).rhs() instanceof App,"default stays inline");
    String dk=((App)rc.alts().get(3).rhs()).fun().key();
    must(r.added().stream().anyMatch(b->b.binder().id().key().equals(dk)
      && b.binder().id().name().contains("$arm")),"default call target "+dk);
    must(rc.alts().get(0).rhs()==dispatchCase(d).alts().get(0).rhs(),"hot lit arm rewritten");
    // Positive: real compile + Tier-2 size budgets on emitted class.
    Map<String,byte[]>out=Main.compileModule(new Admission(Map.of("M",d)),d,null,null,null,null);
    byte[]cls=null;String nm=null;
    for(var e:out.entrySet())if(e.getKey().endsWith(".class")){cls=e.getValue();nm=e.getKey().substring(0,e.getKey().length()-6);}
    must(cls!=null,"no class");
    int pool=((cls[8]&255)<<8)|(cls[9]&255),mx=0;
    for(MethodModel mm:ClassFile.of().parse(cls).methods()){
      if(mm.code().isPresent()&&mm.code().get() instanceof CodeAttribute a)mx=Math.max(mx,a.codeLength());}
    must(pool<=ClassLimits.POOL_SAFE&&mx<=ClassLimits.METHOD_CODE_MAX,"pool/code "+pool+"/"+mx);
    new Loader(Map.of(nm,cls)).load(nm,nm);
    // Negative: tiny default, ghost-ref default, non-prim case stay inline.
    Doc t=doc("prim",new App(s,List.of()));
    must(ColdArmOutlining.rewrite(t,new Admission(Map.of("M",t)),id->false).added().isEmpty(),"tiny lifted");
    Doc g=doc("prim",chain(lid("ghost"),2));
    must(ColdArmOutlining.rewrite(g,new Admission(Map.of("M",g)),id->false).added().isEmpty(),"ghost lifted");
    List<Arg>oa=new ArrayList<>();for(int i=0;i<12;i++)oa.add(new VarArg(s));
    Expr od=new App(s,List.copyOf(oa)); Doc o=doc("other",od);
    ColdArmOutlining.Result orr=ColdArmOutlining.rewrite(o,new Admission(Map.of("M",o)),id->false);
    must(dispatchCase(orr.doc()).alts().get(3).rhs()==od,"other-type default rewritten");
    // Positive: helper shapes cached, names stable, budgets fit.
    must(HotMethodOutliner.helperMt(2,1,true)==HotMethodOutliner.helperMt(2,1,true),"mt not cached");
    HotMethodOutliner h=new HotMethodOutliner();
    must(h.pushRetHelper(2,1).equals("slowPushRet$2w1r")&&h.bounceHelper(0,0).equals("slowBounce$0w0r"),"names");
    must(HotMethodOutliner.TIER2_HUGE_METHOD_LIMIT==8000,"huge budget");
    must(HotMethodOutliner.fitsHotInline(324)&&!HotMethodOutliner.fitsHotInline(325)&&!HotMethodOutliner.fitsHotInline(0),"hot inline");
    must(HotMethodOutliner.fitsTier2Compile(Abi.REGISTER_CAPACITY,Abi.REGISTER_CAPACITY,true),"cap fits tier2");
    must(!HotMethodOutliner.fitsTier2Compile(100000,0,true),"absurd fits tier2");
    must(HotMethodOutliner.estimatedHelperBytes(3,3,true)>HotMethodOutliner.estimatedHelperBytes(1,1,true),"estimate monotonic");
    // Negative: malformed shapes refuse deterministically as IAE.
    must(iae(()->HotMethodOutliner.helperMt(-1,0,false)).equals("iae"),"neg words");
    must(iae(()->HotMethodOutliner.helperMt(0,-1,true)).equals("iae"),"neg refs");
    must(iae(()->HotMethodOutliner.helperMt(Abi.REGISTER_CAPACITY+1,0,false)).equals("iae"),"over cap");
    must(iae(()->new HotMethodOutliner().bounceHelper(-1,0)).equals("iae"),"neg bounce");
    System.out.println("XL_OK pool="+pool+" maxCode="+mx);
  }
}
'''
class ColdOutlinerGraalBudgetTriad(unittest.TestCase):
    def test_source_pins(self) -> None:
        base = REPO / "jvm/compiler/src/ghcjvm/compiler"
        hot = (base / "HotMethodOutliner.java").read_text(encoding="utf-8")
        cold = (base / "ColdArmOutlining.java").read_text(encoding="utf-8")
        for pin in ("TIER2_HUGE_METHOD_LIMIT = 8000", "fitsHotInline", "fitsTier2Compile",
                    "estimatedHelperBytes", "requireShape"):
            self.assertIn(pin, hot)
        for pin in ("coldDefault", "ARM_LIFT_FLOOR_WEIGHT", "$arm"):
            self.assertIn(pin, cold)
    def test_probe_compile_and_run(self) -> None:
        cp = [BUILD / "rts", BUILD / "compiler"]
        for p in cp:
            self.assertTrue(p.is_dir(), f"missing built classes: {p} (run make compiler-build-fast)")
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "ghcjvm" / "compiler" / "XLProbe.java"
            src.parent.mkdir(parents=True); src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=cp)
            java = shutil.which("java"); self.assertIsNotNone(java)
            run_cp = ":".join([str(classes), *(str(p) for p in cp)])
            proc = subprocess.run([java, "-Xverify:all", "-cp", run_cp, "ghcjvm.compiler.XLProbe"],
                                  capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertIn("XL_OK", proc.stdout)
if __name__ == "__main__":
    unittest.main()
