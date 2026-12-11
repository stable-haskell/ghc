# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w271-s2d): adaptive ColdArm tier-2 + pool headroom.

Regression: a mega prim-case of 40 medium arms (weight ~17, below the
tier-1 threshold 24) lifted nothing pre-fix, so the whole switch stayed
inline in one method heading for METHOD_CODE_MAX / Stage-1 refusal.
Positive: tier 2 lifts largest medium arms until residual <=
ClassLimits.INLINE_CASE_WEIGHT_MAX (400); the module then compiles via
Main.compileModule, parses, loads under -Xverify:all, pool <= POOL_SAFE.
Negative: ClassLimits still refuses pool/method-code over the caps, and a
small case rewrites to itself (no spurious lifts).
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402

LIMITS = REPO / "jvm/compiler/src/ghcjvm/compiler/ClassLimits.java"
COLD = REPO / "jvm/compiler/src/ghcjvm/compiler/ColdArmOutlining.java"
CODEGEN = REPO / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
BUILD = REPO / ".build" / "jvm"

PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.rts.*;
import java.lang.classfile.*;
import java.lang.classfile.attribute.CodeAttribute;
import java.util.*;
public final class ColdPoolProbe {
  static Ident gid(String n) { Map<String,Object> m=new LinkedHashMap<>(Map.of(
    "entity","binding","module","M","name",n,"ns","v","unit","u"));
    return new Ident(Json.render(m),"binding","u","M","v",n,null,-1); }
  static Ident lid(String n) { Map<String,Object> m=new LinkedHashMap<>(Map.of(
    "entity","binding","name",n,"ns","v","unit","u"));
    return new Ident(Json.render(m),"binding","u",null,"v",n,null,0); }
  static Lit lit(String v){ return new Lit("number","int",v,null,null,null,null,null); }
  static Op plus(){ return new Op("primop","+#",null,null,null,null,null); }
  static Binder lb(Ident i,List<Rep> r){ return new Binder(i,r,false); }
  static final List<Rep> INT=List.of(Rep.INT);
  static Bind fun(Ident id,List<Binder> fs,Expr b){ return new Bind(new Binder(id,INT,true),
    new Jstg.Closure("reentrant","none",List.of(),fs,b,INT,false)); }
  static Expr chain(Ident base,int k,int n){ Expr e=new OpE(plus(),
      List.of(new VarArg(lid("t"+n+"_"+k)),new LitArg(lit(""+k))),INT,null);
    for(int i=n;i>=1;i--){ Ident prev=i==1?base:lid("t"+(i-1)+"_"+k), cur=lid("t"+i+"_"+k);
      e=new CaseE(new OpE(plus(),List.of(new VarArg(prev),new LitArg(lit(""+(100*i+k)))),INT,null),
        lb(cur,INT),new AltType("prim",0,null,Rep.INT),List.of(new Alt("default",null,null,List.of(),e))); }
    return e; }
  static Doc doc(int arms,int depth){ Ident s=lid("s"); List<Alt> alts=new ArrayList<>();
    for(int k=0;k<arms;k++) alts.add(new Alt("lit",null,lit(""+k),List.of(),chain(s,k,depth)));
    alts.add(new Alt("default",null,null,List.of(),new App(s,List.of())));
    CaseE c=new CaseE(new App(s,List.of()),lb(lid("ds"),INT),new AltType("prim",0,null,Rep.INT),List.copyOf(alts));
    Ident x=lid("x"); CaseE loop=new CaseE(new App(x,List.of()),lb(lid("xs"),INT),
      new AltType("prim",0,null,Rep.INT),List.of(new Alt("default",null,null,List.of(),
        new App(gid("spin"),List.of(new VarArg(x))))));
    return new Doc("u","M",List.of(),List.of(new BindGroup(false,List.of(
      fun(gid("spin"),List.of(lb(x,INT)),loop),
      fun(gid("dispatch"),List.of(lb(s,INT)),c)))) ,Map.of(),Map.of(),Map.of(),
      new Interface("a".repeat(64),Map.of())); }
  static void must(boolean ok,String w){ if(!ok) throw new AssertionError(w); }
  public static void main(String[] args) throws Exception {
    Doc mega=doc(40,3); Admission adm=new Admission(Map.of("M",mega));
    ColdArmOutlining.Result r=ColdArmOutlining.rewrite(mega,adm,id->false);
    must(r.added().size()>=10,"tier2 lifted "+r.added().size());
    // Positive: real compile path emits a valid, in-limits class.
    Map<String,byte[]> out=Main.compileModule(adm,mega,null,null,null,null);
    byte[] cls=null; String name=null;
    for(var e:out.entrySet()) if(e.getKey().endsWith(".class")){
      cls=e.getValue(); name=e.getKey().substring(0,e.getKey().length()-6); }
    must(cls!=null,"no class emitted: "+out.keySet());
    int pool=((cls[8]&255)<<8)|(cls[9]&255), maxCode=0;
    for(MethodModel mm:ClassFile.of().parse(cls).methods())
      if(mm.code().isPresent()&&mm.code().get() instanceof CodeAttribute a)
        maxCode=Math.max(maxCode,a.codeLength());
    must(pool<=ClassLimits.POOL_SAFE,"pool "+pool);
    must(maxCode<=ClassLimits.METHOD_CODE_MAX,"code "+maxCode);
    new Loader(Map.of(name,cls)).load(name,name);
    // Negative: caps still refuse fail-closed; small case untouched.
    try { ClassLimits.requireStage1Footprint("t",ClassLimits.POOL_SAFE+1,0);
      throw new AssertionError("pool cap accepted"); }
    catch(Codegen.Failure f){ must(f.getMessage().contains("POOL_SAFE"),f.getMessage()); }
    try { ClassLimits.requireMethodCode("t",ClassLimits.METHOD_CODE_MAX+1);
      throw new AssertionError("code cap accepted"); }
    catch(Codegen.Failure f){ must(f.getMessage().contains("METHOD_CODE_MAX"),f.getMessage()); }
    Doc small=doc(2,1); // w286-e01: 259B estimate, below the 260B comfortable target (doc(3,1) estimates 365B and rightly lifts)
    ColdArmOutlining.Result sr=ColdArmOutlining.rewrite(small,
      new Admission(Map.of("M",small)),id->false);
    must(sr.added().isEmpty()&&sr.doc()==small,"small case rewritten");
    System.out.println("COLD_POOL_OK lifted="+r.added().size()+" pool="+pool+" maxCode="+maxCode);
  }
}
'''


class ColdOutliningPoolTriad(unittest.TestCase):
    def test_source_pins(self):
        limits, cold, codegen = LIMITS.read_text(), COLD.read_text(), CODEGEN.read_text()
        for pin in ("INLINE_CASE_WEIGHT_MAX = 400", "ARM_LIFT_FLOOR_WEIGHT = 6",
                    "CONDY_POOL_HEADROOM = 16", "POOL_SAFE = 60000"):
            self.assertIn(pin, limits)
        self.assertIn("CASE_WEIGHT_BUDGET = ClassLimits.INLINE_CASE_WEIGHT_MAX", cold)
        self.assertIn("POOL_SAFE - ClassLimits.CONDY_POOL_HEADROOM", codegen)
        self.assertIn("is not a valid index", codegen)
        self.assertIn("requireStage1Footprint(null, ClassLimits.POOL_MAX + 1", codegen)

    def test_probe_compile_and_run(self):
        cp = [BUILD / "rts", BUILD / "compiler"]
        for p in cp:
            self.assertTrue(p.is_dir(), f"missing built classes: {p} (run make compiler-build-fast)")
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "ghcjvm" / "compiler" / "ColdPoolProbe.java"
            src.parent.mkdir(parents=True)
            src.write_text(PROBE)
            classes = cached_javac([src], classpath=cp)
            java = shutil.which("java")
            self.assertIsNotNone(java)
            run_cp = ":".join([str(classes), *(str(p) for p in cp)])
            proc = subprocess.run([java, "-Xverify:all", "-cp", run_cp,
                                   "ghcjvm.compiler.ColdPoolProbe"],
                                  capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertIn("COLD_POOL_OK", proc.stdout)
            for marker in ("Traceback", "Exception in thread", "AssertionError"):
                self.assertNotIn(marker, proc.stderr)


if __name__ == "__main__":
    unittest.main()
