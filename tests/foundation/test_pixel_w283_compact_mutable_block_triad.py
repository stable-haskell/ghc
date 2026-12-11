# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w283-s1c ghc-compact exit-3 cluster
(compact_bench/gc/loop/serialize/simple_array).

Root causes: (1) CompactBlockOps refused block export for any region holding a
copied graph, so the serialize walk (first/next block) faulted after the first
compactAdd#; utilized sizes also ignored placement cursors. Fix: utilized bytes
are the storage per-group free-word cursor framing (empty groups read exactly
the pinned 104/24-byte headers), resolved live across resize and GC.
(2) CompactGraphOps copied payload-slot MutVar/MVar/pinned ByteArray values
as-is into owned copies (silent mutable aliasing) and refused closure-slot
mutables only mid-copy with cursor holes. Fix: a pre-session identity scan
deterministically refuses MutVar/MVar/TVar/pinned-ByteArray closures before
any placement, charging nothing.
Regression: pre-fix payload-MutVar adds RETURN shared; charged firstBlock FAULTs.
Positive (+): sharing identity, charged cursor framing, resize+GC walk
termination, member GC survival, empty-header framing.
Negative (-): mutable/pinned roots, closure-slot and payload-slot occurrences
all refuse with the kind named and storage words/cursors/members unchanged.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
public final class W283Probe {
  static final Info LEAF = Info.constructor("P.Leaf",1,new byte[]{Abi.REP_INT},new String[]{"int"});
  static final Info PAIR = Info.constructor("P.Pair",1,new byte[]{Abi.REP_REF,Abi.REP_REF},new String[]{"lifted","lifted"});
  static final Info PAY = Info.constructor("P.Pay",1,new byte[]{Abi.REP_REF},new String[]{"addr"});
  static int failures;
  static void check(String n, boolean ok){ System.out.println((ok?"ok ":"FAIL ")+n); if(!ok) failures++; }
  static Con leaf(long v){ return Con.make(LEAF,new long[]{v},new Object[0]); }
  static Con pair(Object a,Object b){ return Con.make(PAIR,new long[0],new Object[]{a,b}); }
  static Con pay(Object a){ return Con.make(PAY,new long[0],new Object[]{a}); }
  static boolean isNullAddr(Object o){ return o instanceof Addr a && a.profile()==Addr.Profile.PURE && a.token==0; }
  static Object memberOnly(){ Fiber f=new Fiber(1000,1000,false); Object r=CompactRegionOps.newRegion(0);
    CompactBlockOps.add(f,r,pair(leaf(1),leaf(2))); return f.r[0]; }
  static void refused(Fiber f,Object region,Object root,String kind,String leg){
    CompactGraphStorage s=CompactGraphStorage.forRegion(region);
    long used=s.usedWords(), free=s.groupFreeOffset(0); int members=s.memberCount();
    int st=CompactBlockOps.add(f,region,root);
    check(leg+"-fault", st==Abi.FAULT && f.faultMessage()!=null && f.faultMessage().contains(kind));
    check(leg+"-unchanged", s.usedWords()==used && s.groupFreeOffset(0)==free && s.memberCount()==members);
  }
  public static void main(String[] a){
    Fiber f=new Fiber(1000,1000,false);
    Object reg=CompactRegionOps.newRegion(0);
    check("pos-empty-first", CompactBlockOps.firstBlock(f,reg)==Abi.RETURN && f.w[0]==104);
    Con shared=leaf(9);
    check("pos-sharing-add", CompactBlockOps.addWithSharing(f,reg,pair(shared,shared))==Abi.RETURN);
    Con copy=(Con)f.r[0];
    check("pos-sharing-same", copy.ref(0)==copy.ref(1) && CompactGraphOps.regionOf(copy)==reg);
    CompactGraphStorage s=CompactGraphStorage.forRegion(reg);
    check("pos-charged-cursor", CompactBlockOps.firstBlock(f,reg)==Abi.RETURN && f.w[0]==s.groupFreeOffset(0)*8 && f.w[0]>104);
    Object g0=f.r[0];
    CompactRegionOps.resize(reg,0); System.gc();
    check("pos-resize-gc-next", CompactBlockOps.nextBlock(f,reg,g0)==Abi.RETURN && f.w[0]==24);
    Object g1=f.r[0];
    check("pos-walk-end", CompactBlockOps.nextBlock(f,reg,g1)==Abi.RETURN && isNullAddr(f.r[0]) && f.w[0]==0);
    Object member=memberOnly(); System.gc();
    check("pos-member-gc", CompactGraphOps.regionOf(member)!=null);
    Object neg=CompactRegionOps.newRegion(0); new CompactGraphStorage(neg);
    MutVar mv=new MutVar(leaf(1)); ByteArray pinned=new ByteArray(8,true);
    refused(f,neg,mv,"MutVar","neg-mutvar-root");
    refused(f,neg,new MVar(),"MVar","neg-mvar-root");
    refused(f,neg,pinned,"pinned","neg-pinned-root");
    refused(f,neg,pair(mv,leaf(2)),"MutVar","neg-pair-mutvar");
    refused(f,neg,pay(mv),"MutVar","neg-pay-mutvar");
    refused(f,neg,pay(pinned),"pinned","neg-pay-pinned");
    refused(f,neg,pair(leaf(1),pay(new MVar())),"MVar","neg-deep-mvar");
    if(failures!=0){ System.out.println("w283-probe FAIL "+failures); System.exit(1); }
    System.out.println("w283-probe PASS");
  }
}
"""
def _java() -> str:
  home = os.environ.get("JAVA_HOME","")
  if home and (Path(home)/"bin"/"java").is_file(): return str(Path(home)/"bin"/"java")
  hits = sorted(glob.glob("/nix/store/*-temurin-bin-25*/bin/java"))
  return hits[-1] if hits else (shutil.which("java") or "java")
def _run(cp: str) -> subprocess.CompletedProcess:
  env = {k:v for k,v in os.environ.items() if "fastRuntime" not in k}; env.pop("JAVA_TOOL_OPTIONS",None)
  return subprocess.run([_java(),"--enable-native-access=ALL-UNNAMED","-Xmx512m","-cp",cp,
    "ghcjvm.rts.W283Probe"],cwd=str(ROOT),capture_output=True,text=True,timeout=120,env=env)
class W283CompactMutableBlockTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES/"ghcjvm"/"rts"/"CompactBlockOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    if not os.environ.get("JAVA_HOME"):
      hits=sorted(glob.glob("/nix/store/*-temurin-bin-25*"))
      if hits: os.environ["JAVA_HOME"]=str(Path(hits[-1]))
    cls._tmp=tempfile.TemporaryDirectory(); work=Path(cls._tmp.name)
    (work/"W283Probe.java").write_text(PROBE,encoding="utf-8")
    cls.probe_dir=cached_javac([work/"W283Probe.java"],classpath=[RTS_CLASSES],cache_root=work/"cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
  def test_positive_cursor_and_sharing(self):
    p=self._probe(); self.assertEqual(p.returncode,0,p.stdout+p.stderr)
    for leg in ("pos-empty-first","pos-sharing-same","pos-charged-cursor","pos-resize-gc-next","pos-walk-end","pos-member-gc"):
      self.assertIn(f"ok {leg}",p.stdout)
  def test_negative_mutable_refusal(self):
    p=self._probe()
    for leg in ("neg-mutvar-root","neg-mvar-root","neg-pinned-root","neg-pair-mutvar","neg-pay-mutvar","neg-pay-pinned","neg-deep-mvar"):
      self.assertIn(f"ok {leg}-fault",p.stdout); self.assertIn(f"ok {leg}-unchanged",p.stdout)
  def test_regression_source_pins(self):
    graph=(RTS_SRC/"CompactGraphOps.java").read_text(encoding="utf-8")
    block=(RTS_SRC/"CompactBlockOps.java").read_text(encoding="utf-8")
    self.assertIn("refusedMutable",graph); self.assertIn("utilizedBytes",block)
    self.assertNotIn("holding a copied graph",block)
if __name__=="__main__": unittest.main()
