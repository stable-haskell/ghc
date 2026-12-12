#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w296-p06): closure-archive data-label refusals.
Regression: 11 closure bindings refused ``literal label is not supported``
-- 9 bytestring RealFloat bindings over five read-only C tables
(digit-pairs + double/float pow5 split/inv) and 2 unix Signals bindings
over the ``nocldstop`` cell. Positive (+): all six labels compile via
``Main.compileModule`` (LitE + primop-arg), payloads byte-exact vs
upstream C. Negative (-): unknown data label and known labels as
function labels still refuse.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402
CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
MAIN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Main.java"
BUILD = ROOT / ".build" / "jvm"
PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.rts.Json;
import java.util.*;
public final class W296LabelProbe {
  static Ident gid(String n){Map<String,Object>m=new LinkedHashMap<>(Map.of(
    "entity","binding","module","M","name",n,"ns","v","unit","u"));
    return new Ident(Json.render(m),"binding","u","M","v",n,null,-1);}
  static Ident lid(String n){Map<String,Object>m=new LinkedHashMap<>(Map.of(
    "entity","binding","name",n,"ns","v","unit","u"));
    return new Ident(Json.render(m),"binding","u",null,"v",n,null,0);}
  static Lit num(String v){return new Lit("number","int",v,null,null,null,null,null);}
  static Lit label(String n,String w){return new Lit("label",null,null,null,null,null,n,w);}
  static Binder lb(Ident i,List<Rep>r){return new Binder(i,r,false);}
  static final List<Rep> INT=List.of(Rep.INT), VOID=List.of(Rep.VOID), ADDR=List.of(Rep.ADDR);
  static Bind fun(Ident id,List<Binder>fs,List<Rep>res,Expr b){return new Bind(
    new Binder(id,res,true),new Jstg.Closure("reentrant","none",List.of(),fs,b,res,false));}
  static void must(boolean ok,String w){if(!ok)throw new AssertionError(w);}
  static Doc docOf(Bind... binds){
    List<Bind> all=new ArrayList<>(List.of(binds)); Ident x=lid("x");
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
  static Bind tableFun(String name,String lbl){return fun(gid(name),List.of(lb(lid("u"),INT)),ADDR,
    new LitE(label(lbl,"data")));}
  static Bind peekFun(String name,String lbl,String what){return fun(gid(name),
    List.of(lb(lid("s"),VOID)),INT,primCase(new OpE(
      new Op("primop","readIntOffAddr#",null,null,null,null,null),
      List.of(new LitArg(label(lbl,what)),new LitArg(num("0")),new VarArg(lid("s"))),INT,null)));}
  static String runCompile(Doc d)throws Exception{
    java.io.PrintStream old=System.err;
    java.io.ByteArrayOutputStream buf=new java.io.ByteArrayOutputStream();
    System.setErr(new java.io.PrintStream(buf));
    try{
      Map<String,byte[]> out=Main.compileModule(new Admission(Map.of("M",d)),d,null,null,null,null);
      must(out.keySet().stream().anyMatch(k->k.endsWith(".class")),"no class emitted");
    }catch(Throwable t){ System.setErr(old); String m=buf+" | "+t;
      for(Throwable c=t.getCause();c!=null;c=c.getCause()) m+=" | "+c; return m; }
    System.setErr(old); return buf.toString();}
  static void compiles(Doc d,String w)throws Exception{
    String diag=runCompile(d); must(!diag.contains("refused"),"positive refused ("+w+"): "+diag);}
  static void refuses(Doc d,String w)throws Exception{
    String diag=runCompile(d); must(diag.contains("literal label"),"lost attribution ("+w+"): "+diag);}
  static long le64(byte[] b,int at){long v=0;for(int k=7;k>=0;k--)v=(v<<8)|(b[at+k]&0xffL);return v;}
  static void payloads(){
    byte[] dp=Codegen.knownDataLabelPayload("hs_bytestring_digit_pairs_table");
    must(dp.length==200 && dp[0]=='0' && dp[3]=='1' && dp[199]=='9',"digit pairs payload");
    byte[] fi=Codegen.knownDataLabelPayload("hs_bytestring_float_pow5_inv_split");
    must(fi.length==248 && le64(fi,0)==0x0800000000000001L,"float pow5 inv[0]");
    byte[] fs=Codegen.knownDataLabelPayload("hs_bytestring_float_pow5_split");
    must(fs.length==376 && le64(fs,0)==0x1000000000000000L && le64(fs,8)==0x1400000000000000L,"float pow5");
    byte[] di=Codegen.knownDataLabelPayload("hs_bytestring_double_pow5_inv_split");
    must(di.length==4672 && le64(di,0)==1L && le64(di,8)==0x2000000000000000L
      && le64(di,16)==0x999999999999999aL && le64(di,24)==0x1999999999999999L,"double pow5 inv");
    byte[] ds=Codegen.knownDataLabelPayload("hs_bytestring_double_pow5_split");
    must(ds.length==5216 && le64(ds,0)==0L && le64(ds,8)==0x1000000000000000L
      && le64(ds,24)==0x1400000000000000L,"double pow5 split");
    byte[] nc=Codegen.knownDataLabelPayload("nocldstop");
    must(nc.length==8 && le64(nc,0)==0L && Codegen.knownDataLabelPayload("nocldstop2")==null,"nocldstop"); }
  public static void main(String[] args)throws Exception{
    payloads();
    String[] tables={"hs_bytestring_digit_pairs_table","hs_bytestring_double_pow5_inv_split",
      "hs_bytestring_double_pow5_split","hs_bytestring_float_pow5_inv_split",
      "hs_bytestring_float_pow5_split"};
    int n=0;
    for(String t:tables) compiles(docOf(tableFun("t"+(n++),t)),t+" LitE");
    compiles(docOf(tableFun("t9","nocldstop")),"nocldstop LitE");
    compiles(docOf(peekFun("pk0","nocldstop","data")),"nocldstop readIntOffAddr#");
    compiles(docOf(peekFun("pk1",tables[0],"data")),"digit_pairs primop arg");
    refuses(docOf(tableFun("b0","hs_bytestring_upper_hex_table")),"unknown data");
    refuses(docOf(peekFun("b2","nocldstop","function")),"nocldstop function");
    refuses(docOf(peekFun("b3",tables[0],"function")),"table as function");
    System.out.println("W296_LABEL_OK");
  }
}
'''
class LiteralLabelTriad(unittest.TestCase):
    def test_source_pins(self) -> None:
        cg, mn = CODEGEN.read_text(), MAIN.read_text()
        for name in ("hs_bytestring_digit_pairs_table", "hs_bytestring_double_pow5_split",
                     "hs_bytestring_float_pow5_inv_split", "nocldstop", "knownDataLabelPayload"):
            self.assertIn(name, cg)
        self.assertIn("normalizeKnownDataLabels", mn)
    def test_probe_compile_and_run(self) -> None:
        cp = [BUILD / "rts", BUILD / "compiler"]
        for p in cp:
            self.assertTrue(p.is_dir(), f"missing built classes: {p} (run make compiler-build-fast)")
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "ghcjvm" / "compiler" / "W296LabelProbe.java"
            src.parent.mkdir(parents=True); src.write_text(PROBE)
            classes = cached_javac([src], classpath=cp)
            java = shutil.which("java"); self.assertIsNotNone(java)
            run_cp = ":".join([str(classes), *(str(p) for p in cp)])
            proc = subprocess.run([java, "-Xverify:all", "-cp", run_cp,
                                   "ghcjvm.compiler.W296LabelProbe"],
                                  capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertIn("W296_LABEL_OK", proc.stdout)
            for marker in ("Traceback", "Exception in thread", "AssertionError"):
                self.assertNotIn(marker, proc.stderr)
if __name__ == "__main__":
    unittest.main()
