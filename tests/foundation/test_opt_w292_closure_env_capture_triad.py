#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w292): IntWordConstFoldPass closure-boundary capture
projection and extremalCompare non-extremal null safety. Fast build."""
from __future__ import annotations
import os, shutil, subprocess, unittest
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
  static Binder bdI(Ident i){return new Binder(i,List.of(Rep.INT),false);}
  static Closure fun(List<Ident> fr,List<Binder> a,Expr b){return new Closure("reentrant","none",List.copyOf(fr),List.copyOf(a),b,List.of(Rep.INT),false);}
  static OpE opE(String n,Arg... as){return new OpE(new Op("primop",n,null,null,null,null,null),List.of(as),List.of(Rep.INT),null);}
  static Arg litA(String t,String v){return new LitArg(new Lit("number",t,v,null,null,null,null,null));}
  static Doc docOf(Closure c){return new Doc("main","Demo",List.of(),List.of(new BindGroup(false,List.of(new Bind(bdI(top("fc")),c)))),Map.of(),Map.of(),Map.of(),new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",Map.of()));}
  static Expr run(Closure c){Doc d=JstgOpt.runPasses(docOf(c),List.of(new IntWordConstFoldPass()),new OptCtx(true,4));JstgVerify.verify(d);return ((Closure)((BindGroup)d.bindings().get(0)).binds().get(0).rhs()).body();}
  static Expr nestedBody(int B,boolean captureY,boolean shadowY){Ident y=loc("y",B),v=loc("v",B+1),j=loc("j",B+2),a=loc("a",B+3);
    List<Ident> fr=captureY?List.of(v,y):List.of(v);List<Binder> args=shadowY?List.of(bdI(y)):List.of(bdI(a));
    Closure inner=fun(fr,args,opE("notI#",new VarArg(v)));
    Expr letJ=new LetE(false,false,List.of(new Bind(bdI(j),inner)),new App(j,List.of(new VarArg(y))));
    return run(fun(List.of(),List.of(bdI(y)),new CaseE(opE("notI#",new VarArg(y)),bdI(v),new AltType("prim",0,null,Rep.INT),List.of(new Alt("default",null,null,List.of(),letJ)))));}
  static void ck(boolean ok,String s){System.out.println((ok?"ok ":"FAIL ")+s);if(!ok)System.exit(1);}
  public static void main(String[] a){
    LetE r1=(LetE)((CaseE)nestedBody(10,false,false)).alts().get(0).rhs();
    ck(((Closure)r1.binds().get(0).rhs()).body() instanceof OpE,"regression uncaptured outer local skips rewrite");
    LetE p1=(LetE)((CaseE)nestedBody(30,true,false)).alts().get(0).rhs();
    ck(((Closure)p1.binds().get(0).rhs()).body() instanceof App ap&&ap.fun().key().equals(loc("y",30).key()),"positive captured outer local rewrites");
    LetE n1=(LetE)((CaseE)nestedBody(50,true,true)).alts().get(0).rhs();
    ck(((Closure)n1.binds().get(0).rhs()).body() instanceof OpE,"negative shadowed arg refuses outer rewrite");
    Ident x=loc("x",70);
    ck(run(fun(List.of(),List.of(bdI(x)),opE(">#",new VarArg(x),litA("int","5")))) instanceof OpE,"regression non-extremal gt safe");
    ck(run(fun(List.of(),List.of(bdI(x)),opE(">=#",new VarArg(x),litA("int","5")))) instanceof OpE,"regression non-extremal ge safe");
    System.out.println("w292-probe ok");
  }
}
'''

def _run() -> str:
    if not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w292-src"
    src.mkdir(parents=True, exist_ok=True)
    f = src / "W292Probe.java"
    f.write_text(PROBE, encoding="utf-8")
    cp = [str(BUILD / "compiler"), str(BUILD / "rts"), str(BUILD / "validator")]
    classes = cached_javac([f, OPT / "IntWordConstFoldPass.java"], classpath=cp)
    env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
    p = subprocess.run([shutil.which("java") or "java", "-cp", os.pathsep.join([str(classes)] + cp), "ghcjvm.compiler.W292Probe"],
                       capture_output=True, text=True, timeout=120, cwd=str(ROOT), env=env)
    if p.returncode != 0:
        raise AssertionError(p.stdout + p.stderr)
    return p.stdout

class ClosureEnvCaptureTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_triad(self) -> None:
        for leg in ("regression uncaptured outer local skips rewrite",
                    "positive captured outer local rewrites",
                    "negative shadowed arg refuses outer rewrite",
                    "regression non-extremal gt safe",
                    "regression non-extremal ge safe"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_guards(self) -> None:
        p = Path(__file__)
        self.assertLessEqual(len(p.read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([p]), [])

if __name__ == "__main__":
    unittest.main()
