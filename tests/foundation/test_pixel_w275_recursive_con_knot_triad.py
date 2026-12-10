#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w275-s1d): recursive let-bound constructor knots.

Regression: ``JvmDirectWorkerLowering`` denied (scan) and mis-emitted
(emitter) recursive ``ConRhs`` lets: the scan checked each member RHS
before scoping its binder, so ``repeat``'s ``xs = x : xs`` and mutual
``cycle`` cells denied ``LET_CON``; the emitter emitted members
sequentially, so a self/back-edge argument loaded an absent local
(refusal) or a null static field instead of a sealed holder.
Fix: the scan pre-scopes recursive constructor binders (rec-gated,
void/unboxed lanes still deny), and the emitter pre-registers one
``Thunk.linkHolder()`` per recursive constructor binder, emits each
``Con`` against the live holders, then ``publish``es it into its
holder -- the same phased knot-tying ``Codegen`` uses, so the
back-edge field always holds a resolvable indirection, never null.

* regression: pinned parent ``f48305134`` sources carry none of the
  knot markers; current sources carry the rec-gated pre-scope and
  the holder/publish emission.
* positive (+): self (``repeat``), mutual (``cycle``) and top-level
  mutual CAF knots compile, pass ``Loader.check``, link, and run
  under ``-Xverify:all`` to exact values; an escaping knot's
  back-edge field is the published holder ``Thunk``, not null.
* negative (-): a non-recursive self-referencing constructor let
  still refuses fail-closed (``unbound local``), never a CCE/null.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402
SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java"
BUILD = ROOT / ".build" / "jvm"
PINNED = "f48305134"
PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.rts.*;
import java.util.*;
public final class KnotProbe {
  static Ident gid(String m,String n){Map<String,Object>x=new LinkedHashMap<>(Map.of("entity","binding","module",m,"name",n,"ns","v","unit","u"));return new Ident(Json.render(x),"binding","u",m,"v",n,null,-1);}
  static Ident lid(String n){Map<String,Object>x=new LinkedHashMap<>(Map.of("entity","binding","name",n,"ns","v","unit","u"));return new Ident(Json.render(x),"binding","u",null,"v",n,null,0);}
  static Ident cid(String m,String n){Map<String,Object>x=new LinkedHashMap<>(Map.of("entity","constructor","module",m,"name",n,"ns","d","unit","u"));return new Ident(Json.render(x),"constructor","u",m,"d",n,null,-1);}
  static Binder lb(Ident i,List<Rep>r){return new Binder(i,r,false);}
  static Lit lit(String v){return new Lit("number","int",v,null,null,null,null,null);}
  static final List<Rep> L=List.of(Rep.LIFTED), I=List.of(Rep.INT);
  static ConE W(String m,Arg a){return new ConE(cid(m,"W"),List.of(a),List.of());}
  static CaseE cc(String m,Ident s,String w,String h,String t,Expr r){return new CaseE(new App(s,List.of()),lb(lid(w),L),new AltType("alg",0,null,null),List.of(new Alt("data",cid(m,"Cons"),null,List.of(lb(lid(h),I),lb(lid(t),L)),r)));}
  static Expr pw(Expr cur,String b,Expr r){return new CaseE(cur,lb(lid(b),I),new AltType("prim",0,null,Rep.INT),List.of(new Alt("default",null,null,List.of(),r)));}
  static OpE plus(String a,String b){return new OpE(new Op("primop","+#",null,null,null,null,null),List.of(new VarArg(lid(a)),new VarArg(lid(b))),I,null);}
  static Expr sum(String m,List<String> vs){
    Expr tail=pw(plus(vs.get(0),vs.get(1)),"s",W(m,new VarArg(lid("s"))));
    if(vs.size()>2) tail=pw(plus("s0",vs.get(2)),"s",W(m,new VarArg(lid("s"))));
    return vs.size()>2?pw(plus(vs.get(0),vs.get(1)),"s0",pw(plus("s0",vs.get(2)),"s",W(m,new VarArg(lid("s"))))):tail;}
  static Bind cb(Ident id,String m,int v,Ident tail){return new Bind(lb(id,L),new ConRhs("dont-care",cid(m,"Cons"),List.of(new LitArg(lit(""+v)),new VarArg(tail)),List.of()));}
  static Bind fun(Ident id,Expr b){return new Bind(new Binder(id,L,true),new Jstg.Closure("reentrant","none",List.of(),List.of(lb(lid("s0"),List.of())),b,L,false));}
  static Doc doc(String m,List<Bind> top){Map<String,Constructor> ct=new LinkedHashMap<>();
    var c1=new Constructor(cid(m,"Cons"),null,1,2,List.of(Rep.INT,Rep.LIFTED),null);ct.put(c1.id().key(),c1);
    var c2=new Constructor(cid(m,"W"),null,1,1,List.of(Rep.INT),null);ct.put(c2.id().key(),c2);
    return new Doc("u",m,List.of(),List.of(new BindGroup(true,top)),ct,Map.of(),Map.of(),new Interface("a".repeat(64),Map.of()));}
  static Doc make(String mode){
    String m="W275"+mode; Ident xs=lid("xs"),a=lid("a"),b=lid("b"); Expr body; List<Bind> binds=new ArrayList<>();
    if(mode.equals("self")||mode.equals("negref")){ binds.add(cb(xs,m,5,xs));
      body=cc(m,xs,"w1","h1","t1",cc(m,lid("t1"),"w2","h2","t2",sum(m,List.of("h1","h2")))); }
    else if(mode.equals("escape")){ binds.add(cb(xs,m,5,xs)); body=new App(xs,List.of()); }
    else if(mode.equals("topmutual")){ Ident ga=gid(m,"a"),gb=gid(m,"b");
      Bind ta=new Bind(new Binder(ga,L,true),new ConRhs("dont-care",cid(m,"Cons"),List.of(new LitArg(lit("1")),new VarArg(gb)),List.of()));
      Bind tb=new Bind(new Binder(gb,L,true),new ConRhs("dont-care",cid(m,"Cons"),List.of(new LitArg(lit("2")),new VarArg(ga)),List.of()));
      body=cc(m,ga,"w1","h1","t1",cc(m,lid("t1"),"w2","h2","t2",cc(m,lid("t2"),"w3","h3","t3",sum(m,List.of("h1","h2","h3")))));
      return doc(m,List.of(ta,tb,fun(gid(m,"entry"),body))); }
    else { binds.add(cb(a,m,1,b)); binds.add(cb(b,m,2,a));
      body=cc(m,a,"w1","h1","t1",cc(m,lid("t1"),"w2","h2","t2",cc(m,lid("t2"),"w3","h3","t3",sum(m,List.of("h1","h2","h3"))))); }
    boolean rec=!mode.equals("negref");
    return doc(m,List.of(fun(gid(m,"entry"),new LetE(false,rec,binds,body)))); }
  public static void main(String[] args) throws Exception {
    Doc d=make(args[0]); String m=d.module();
    Admission adm=new Admission(Map.of(m,d)); Map<String,Admission.Verdict> vs=new LinkedHashMap<>();
    for(Item it:d.bindings()) if(it instanceof BindGroup g) for(Bind b:g.binds()){
      var v=adm.admitBind(d,b); if(v.refusal()!=null){System.out.println("REFUSED "+v.refusal());return;} vs.put(v.id().key(),v); }
    Codegen cg=new Codegen(adm,d,vs); byte[] bytes=cg.compile();
    Loader.check(cg.className,cg.className,bytes);
    Map<String,byte[]> files=new LinkedHashMap<>(); files.put(cg.className+".class",bytes);
    files.put(cg.className+".link.json",cg.manifest(new ArrayList<>(vs.values())).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    Info e=new Linker(files).link(m,"entry",1,List.of(),List.of("lifted"));
    Fiber f=new Fiber(1000,1<<20,true); f.pushInfo(Stop.frame(1,0)); f.next=e;
    int st=Dispatcher.run(f); while(st==Abi.YIELD) st=Dispatcher.run(f);
    Object val=f.r[0];
    System.out.println("STATUS="+st+" VAL="+(val instanceof Con.W1 w?"W("+w.word(0)+")":String.valueOf(val)));
    if(val instanceof Con c&&c.refCount()>0) System.out.println("ESCWORD="+c.word(0)+" ESCREF="+(c.ref(0)==null?"null":c.ref(0).getClass().getSimpleName()));
  }
}
'''
class KnotTriad(unittest.TestCase):
    def test_regression_pins(self) -> None:
        cur = SRC.read_text()
        for marker in ("knotHolders", "MT_THUNK_LINK_HOLDER", "MT_THUNK_PUBLISH", "linkHolder"):
            self.assertIn(marker, cur)
        self.assertIn("W275 knot-tying: a recursive group scopes", cur)
        old = subprocess.run(["git", "-C", str(ROOT), "show", f"{PINNED}:jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java"], capture_output=True, text=True, timeout=120)
        self.assertEqual(old.returncode, 0, old.stderr)
        self.assertNotIn("knotHolders", old.stdout)
    def test_positive_execution(self) -> None:
        cp = [BUILD / "rts", BUILD / "compiler"]
        for p in cp: self.assertTrue(p.is_dir(), f"missing built classes: {p} (run make compiler-build-fast)")
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "ghcjvm" / "compiler" / "KnotProbe.java"; src.parent.mkdir(parents=True); src.write_text(PROBE)
            classes = cached_javac([src], classpath=cp)
            java = shutil.which("java"); self.assertIsNotNone(java)
            run_cp = ":".join([str(classes), *(str(p) for p in cp)])
            def run(mode: str) -> str:
                proc = subprocess.run([java, "-Xverify:all", "--enable-native-access=ALL-UNNAMED", "-cp", run_cp, "ghcjvm.compiler.KnotProbe", mode], capture_output=True, text=True, timeout=300)
                self.assertEqual(proc.returncode, 0, mode + proc.stdout + proc.stderr)
                return proc.stdout
            self.assertIn("VAL=W(10)", run("self"))       # repeat: 5+5 around the cycle
            self.assertIn("VAL=W(4)", run("mutual"))      # cycle [1,2]: 1+2+1
            self.assertIn("VAL=W(4)", run("topmutual"))   # top-level CAF cycle
            esc = run("escape")
            self.assertIn("ESCWORD=5", esc); self.assertIn("ESCREF=Thunk", esc)
            neg = run("negref")
            self.assertIn("REFUSED unbound local", neg); self.assertNotIn("ClassCastException", neg)
if __name__ == "__main__":
    unittest.main()
