#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w275-s1c): closure-archive primop/label shapes.

Regression: (1) ``<#`` over a WORD8 formal (hofspec-specialized Char
compare) refused as int-vs-word lane mismatch though both ride the
long word lane; (2) allocation-counter setters refused
``expects a void-only result`` because the frontend elides the void
result (``[]``) or spells the unboxed void tuple (``[VOID, VOID]``)
while the handler demanded exactly ``[VOID]``; (3) the bytestring
lower-hex data label refused ``literal label is not supported``.
Positive (+): all three shapes compile via ``Main.compileModule``.
Negative (-): FLOAT to ``<#``, INT setter result, and an unknown data
label still refuse with their attributed messages.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402

CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
ADMISSION = ROOT / "jvm/compiler/src/ghcjvm/compiler/Admission.java"
BUILD = ROOT / ".build" / "jvm"

PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.rts.Json;
import java.util.*;
public final class W275PrimopProbe {
  static Ident gid(String n){Map<String,Object>m=new LinkedHashMap<>(Map.of(
    "entity","binding","module","M","name",n,"ns","v","unit","u"));
    return new Ident(Json.render(m),"binding","u","M","v",n,null,-1);}
  static Ident lid(String n){Map<String,Object>m=new LinkedHashMap<>(Map.of(
    "entity","binding","name",n,"ns","v","unit","u"));
    return new Ident(Json.render(m),"binding","u",null,"v",n,null,0);}
  static Lit num(String v){return new Lit("number","int",v,null,null,null,null,null);}
  static Lit label(String n){return new Lit("label",null,null,null,null,null,n,"data");}
  static Binder lb(Ident i,List<Rep>r){return new Binder(i,r,false);}
  static final List<Rep> INT=List.of(Rep.INT), WORD8=List.of(Rep.WORD8),
    FLOAT=List.of(Rep.FLOAT), INT64=List.of(Rep.INT64), VOID=List.of(Rep.VOID),
    ADDR=List.of(Rep.ADDR);
  static Bind fun(Ident id,List<Binder>fs,List<Rep>res,Expr b){return new Bind(
    new Binder(id,res,true),new Jstg.Closure("reentrant","none",List.of(),fs,b,res,false));}
  static void must(boolean ok,String w){if(!ok)throw new AssertionError(w);}
  static Doc docOf(Bind... binds){
    List<Bind> all=new ArrayList<>(List.of(binds));
    Ident x=lid("x");
    CaseE loop=new CaseE(new App(x,List.of()),lb(lid("xs"),INT),
      new AltType("prim",0,null,Rep.INT),List.of(new Alt("default",null,null,
        List.of(),new App(gid("spin"),List.of(new VarArg(x))))));
    all.add(fun(gid("spin"),List.of(lb(x,INT)),INT,loop));
    return new Doc("u","M",List.of(),List.of(new BindGroup(false,List.copyOf(all))),
      Map.of(),Map.of(),Map.of(),new Interface("a".repeat(64),Map.of()));}
  static Expr primCase(Expr scrut){
    return new CaseE(scrut,lb(lid("r"),INT),new AltType("prim",0,null,Rep.INT),
      List.of(new Alt("default",null,null,List.of(),
        new App(gid("spin"),List.of(new VarArg(lid("r")))))));}
  static OpE lt(String var){return new OpE(new Op("primop","<#",null,null,null,null,null),
    List.of(new VarArg(lid(var)),new LitArg(num("10"))),INT,null);}
  static Bind ltFun(String name,List<Rep>rep){return fun(gid(name),
    List.of(lb(lid("w"),rep)),INT,primCase(lt("w")));}
  static Bind setter(String name,List<Rep>res){return fun(gid(name),
    List.of(lb(lid("v"),INT64),lb(lid("s"),VOID)),VOID,
    new OpE(new Op("primop","setThreadAllocationCounter#",null,null,null,null,null),
      List.of(new VarArg(lid("v")),new VarArg(lid("s"))),res,null));}
  static Bind hexFun(String name,String lbl){return fun(gid(name),List.of(lb(lid("u"),INT)),ADDR,
    new LitE(label(lbl)));}
  static String runCompile(Doc d)throws Exception{
    java.io.PrintStream old=System.err;
    java.io.ByteArrayOutputStream buf=new java.io.ByteArrayOutputStream();
    System.setErr(new java.io.PrintStream(buf));
    try{
      Map<String,byte[]> out=Main.compileModule(new Admission(Map.of("M",d)),d,null,null,null,null);
      must(out.keySet().stream().anyMatch(k->k.endsWith(".class")),"no class emitted");
    }catch(Throwable t){
      System.setErr(old);
      String m=buf+" | "+t;
      for(Throwable c=t.getCause();c!=null;c=c.getCause()) m+=" | "+c;
      return m;
    }
    System.setErr(old);
    return buf.toString();}
  static void compiles(Doc d,String w)throws Exception{
    String diag=runCompile(d);
    must(!diag.contains("refused"),"positive shape refused ("+w+"): "+diag);}
  static void refuses(Doc d,String needle,String w)throws Exception{
    String diag=runCompile(d);
    must(diag.contains(needle),"refusal lost attribution ("+w+"): "+diag);}
  public static void main(String[] args)throws Exception{
    String hex="hs_bytestring_lower_hex_table";
    // Regression + positive: WORD8 formal to <#; elided [] and (# #)
    // void-tuple setter results; pinned hex data label.
    compiles(docOf(ltFun("fw",WORD8)),"word8 <#");
    compiles(docOf(setter("sv0",List.of())),"setter [] result");
    compiles(docOf(setter("sv2",List.of(Rep.VOID,Rep.VOID))),"setter (# #) result");
    compiles(docOf(hexFun("hx",hex)),"hex label");
    // Negative: FLOAT lane to <#; INT setter result; unknown data label.
    refuses(docOf(ltFun("ff",FLOAT)),"<#","float <#");
    refuses(docOf(setter("sb",INT)),"setThreadAllocationCounter#","int setter result");
    refuses(docOf(hexFun("hb","someUnknownLabel")),"literal label","unknown label");
    System.out.println("W275_PRIMOP_OK");
  }
}
'''


class ClosurePrimopLitlabelTriad(unittest.TestCase):
    def test_source_pins(self) -> None:
        adm = ADMISSION.read_text()
        cg = CODEGEN.read_text()
        self.assertIn("hs_bytestring_lower_hex_table", adm)
        self.assertIn("hs_bytestring_lower_hex_table", cg)
        self.assertIn("0123456789abcdef", cg)
        self.assertIn("voidTupleResult", cg)
        self.assertIn("integerLaneForCompare", adm)

    def test_probe_compile_and_run(self) -> None:
        cp = [BUILD / "rts", BUILD / "compiler"]
        for p in cp:
            self.assertTrue(p.is_dir(), f"missing built classes: {p} (run make compiler-build-fast)")
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "ghcjvm" / "compiler" / "W275PrimopProbe.java"
            src.parent.mkdir(parents=True)
            src.write_text(PROBE)
            classes = cached_javac([src], classpath=cp)
            java = shutil.which("java")
            self.assertIsNotNone(java)
            run_cp = ":".join([str(classes), *(str(p) for p in cp)])
            proc = subprocess.run([java, "-Xverify:all", "-cp", run_cp,
                                   "ghcjvm.compiler.W275PrimopProbe"],
                                  capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertIn("W275_PRIMOP_OK", proc.stdout)
            for marker in ("Traceback", "Exception in thread", "AssertionError"):
                self.assertNotIn(marker, proc.stderr)


if __name__ == "__main__":
    unittest.main()
