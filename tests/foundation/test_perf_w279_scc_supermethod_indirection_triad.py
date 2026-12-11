# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w279-s2d): direct intra-SCC jumps, no Fiber.next hops.

Regression: mutual-recursion rings of 9-16 members (and callees wider than
8 slots) were refused supermethod admission, so every cross-member tail
turn bounced through the Dispatcher via ``Fiber.next`` closure hopping
instead of a direct ``goto`` + tableswitch dispatch inside ``scc$<id>``.
Positive: rings of 2..16 members (<=12 word/ref slots) admit one plan,
``Plan.indexOf`` resolves every member state exactly, and saturated
tail edges are collected. Negative: 17-member rings, acyclic chains,
over-wide callees, free-variable members, and the disabled kill switch
all refuse/fail closed (legacy per-block shape, never a wrong jump).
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
import java.util.*;
public final class SccProbe {
  static Ident lid(String n){return new Ident("M."+n,"binding","u","M","v",n,null,0);}
  static Binder lb(String n){return new Binder(lid(n),List.of(Rep.INT),false);}
  static Closure fn(Ident self,Ident next,int arity,boolean free){
    List<Binder>args=new ArrayList<>();List<Arg>vals=new ArrayList<>();
    for(int j=0;j<arity;j++){args.add(lb("x"+j));vals.add(new VarArg(lid("x"+j)));}
    List<Ident>fr=free?List.of(lid("ext")):List.of();
    return new Jstg.Closure("reentrant","none",fr,List.copyOf(args),
      new App(next,List.copyOf(vals)),List.of(Rep.INT),false);}
  record Fx(Doc doc,Map<String,Closure> cand,List<Ident> ids){}
  static Fx ring(int n,int arity,boolean freeFirst){
    List<Ident>ids=new ArrayList<>();List<Bind>binds=new ArrayList<>();
    Map<String,Closure>cand=new LinkedHashMap<>();
    for(int i=0;i<n;i++){Ident id=lid(String.format("f%02d",i));ids.add(id);}
    for(int i=0;i<n;i++){
      Closure c=fn(ids.get(i),ids.get((i+1)%n),arity,freeFirst&&i==0);
      cand.put(ids.get(i).key(),c);
      binds.add(new Bind(new Binder(ids.get(i),List.of(Rep.LIFTED),true),c));}
    Doc d=new Doc("u","M",List.of(),List.of(new BindGroup(true,List.copyOf(binds))),
      Map.of(),Map.of(),Map.of(),new Interface("a".repeat(64),Map.of()));
    return new Fx(d,cand,ids);}
  static Fx chain(int n){
    Fx r=ring(n,1,false);List<Bind>binds=new ArrayList<>();Map<String,Closure>cand=new LinkedHashMap<>();
    for(int i=0;i<n;i++){
      Ident nxt=i+1<n?r.ids().get(i+1):lid("ext");
      Closure c=fn(r.ids().get(i),nxt,1,false);
      cand.put(r.ids().get(i).key(),c);
      binds.add(new Bind(new Binder(r.ids().get(i),List.of(Rep.LIFTED),true),c));}
    Doc d=new Doc("u","M",List.of(),List.of(new BindGroup(true,List.copyOf(binds))),
      Map.of(),Map.of(),Map.of(),new Interface("a".repeat(64),Map.of()));
    return new Fx(d,cand,r.ids());}
  static void must(boolean ok,String w){if(!ok)throw new AssertionError(w);}
  public static void main(String[] x){
    // Regression: 12- and 16-member mutual rings admit (were refused >8).
    for(int n:new int[]{12,16}){
      Fx f=ring(n,1,false);
      List<SccSupermethodLowering.Plan>ps=SccSupermethodLowering.maybePlan(f.doc(),f.cand());
      must(ps.size()==1&&ps.get(0).members().size()==n,"ring "+n+" not admitted: "+ps);}
    // Positive: minimal ring admits; indexOf is exact for hits and misses.
    Fx f2=ring(2,1,false);
    var ps2=SccSupermethodLowering.maybePlan(f2.doc(),f2.cand());
    must(ps2.size()==1,"ring2 not admitted");
    var p=ps2.get(0);
    for(int i=0;i<p.members().size();i++)
      must(p.indexOf(p.members().get(i).key())==i,"indexOf mismatch at "+i);
    must(p.indexOf("M.nope")==-1&&p.indexOf("")==-1,"indexOf miss not -1");
    must(p.wordSlots()==1&&p.refSlots()==0,"lane widths wrong");
    // Positive: saturated tail edges point at the ring successor (direct jump).
    var edges=SccSupermethodLowering.tailEdges(f2.doc(),f2.cand());
    must(edges.get("M.f00").contains("M.f01")&&edges.get("M.f01").contains("M.f00"),
      "tail edges missing: "+edges);
    // Positive: widest admitted shape (12 word slots) still admits.
    must(SccSupermethodLowering.maybePlan(ring(2,12,false).doc(),
      ring(2,12,false).cand()).size()==1,"12-slot ring not admitted");
    // Negative: 17-member ring exceeds the dispatch fan-out cap.
    Fx f17=ring(17,1,false);
    must(SccSupermethodLowering.maybePlan(f17.doc(),f17.cand()).isEmpty(),"ring17 admitted");
    // Negative: acyclic chain forms no SCC plan (legacy shape kept).
    Fx ch=chain(4);
    must(SccSupermethodLowering.maybePlan(ch.doc(),ch.cand()).isEmpty(),"chain admitted");
    // Negative: 13 word slots exceed the union frame cap.
    Fx w=ring(2,13,false);
    must(SccSupermethodLowering.maybePlan(w.doc(),w.cand()).isEmpty(),"13-slot ring admitted");
    // Negative: a member with free top-level refs refuses the whole SCC.
    Fx fr=ring(2,1,true);
    must(SccSupermethodLowering.maybePlan(fr.doc(),fr.cand()).isEmpty(),"free-var ring admitted");
    // Negative: kill switch off -> no plan, legacy Fiber.next path.
    System.setProperty("ghcjvm.sccSupermethod","false");
    try{must(SccSupermethodLowering.maybePlan(f2.doc(),f2.cand()).isEmpty(),"disabled admitted");}
    finally{System.clearProperty("ghcjvm.sccSupermethod");}
    System.out.println("SCC_OK");
  }
}
'''
class SccSupermethodIndirectionTriad(unittest.TestCase):
    def test_source_pins(self) -> None:
        src = (REPO / "jvm/compiler/src/ghcjvm/compiler/SccSupermethodLowering.java").read_text(encoding="utf-8")
        for pin in ("MAX_MEMBERS = 16", "MAX_WORD_SLOTS = 12", "MAX_REF_SLOTS = 12"):
            self.assertIn(pin, src)
        self.assertLessEqual(len(PROBE.splitlines()), 145)
    def test_probe_compile_and_run(self) -> None:
        cp = [BUILD / "rts", BUILD / "compiler"]
        for p in cp:
            self.assertTrue(p.is_dir(), f"missing built classes: {p} (run make compiler-build-fast)")
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "ghcjvm" / "compiler" / "SccProbe.java"
            src.parent.mkdir(parents=True); src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=cp)
            java = shutil.which("java"); self.assertIsNotNone(java)
            run_cp = ":".join([str(classes), *(str(p) for p in cp)])
            proc = subprocess.run([java, "-Xverify:all", "-cp", run_cp, "ghcjvm.compiler.SccProbe"],
                                  capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertIn("SCC_OK", proc.stdout)
if __name__ == "__main__":
    unittest.main()
