# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w294-p05 ghc-compact/ghc-heap rc=3/4 cluster
(compact_pinned, compact_mutable, closure_size, closure_size_noopt).

Root causes: (1) CompactGraphOps mutable/pinned refusal returned a bare
FAULT with no f.raised, so generated code exited rc=3 with REFUSED text
instead of the pinned rc=1 CompactionFailed uncaught rendering (the
function arm already raised). Fix: record f.raised with CP-2 placeholder
payloads carrying the exact pinned display text; FAULT text unchanged.
(2) HeapClosureOps.closureSize refused Pap/FUN, HsArray, and ByteArray
carriers, faulting the exact sizes closure_size{,_noopt} assert. Fix:
admit Pap (1 + packed captures, no floor), HsArray (3 + elements), and
ByteArray (2 + ceil(bytes/8)) at pinned sizes.
Regression: pre-fix mutable/pinned adds left raised null; pre-fix
closureSize on Pap/ByteArray/HsArray FAULTed.
Positive (+): exact TopHandler rendering, sized region 32768, PapW1=2,
FUN=1, ByteArray 0->2 / 9->4, HsArray 0->3 / 5->8, autoexpand growth.
Negative (-): MutVar size refusal, unknown Pap lane refusal, and deep
mutable refusal all fault with storage unchanged.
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
public final class W294Probe {
  static final Info LEAF = Info.constructor("P.Leaf",1,new byte[]{Abi.REP_INT},new String[]{"int"});
  static final Info PAIR = Info.constructor("P.Pair",1,new byte[]{Abi.REP_REF,Abi.REP_REF},new String[]{"lifted","lifted"});
  static final Info CONS = Info.constructor("P.Cons",1,new byte[]{Abi.REP_INT,Abi.REP_REF},new String[]{"int","lifted"});
  static final Info NIL = Info.constructor("P.Nil",1,new byte[0],new String[0]);
  public static final class HoCode extends Code {
    @Override public int run(int l, Fiber f) { return Abi.DONE; }
    @Override public Info info(int l) { return null; } }
  static int failures;
  static void check(String n, boolean ok){ System.out.println((ok?"ok ":"FAIL ")+n); if(!ok) failures++; }
  static Con leaf(long v){ return Con.make(LEAF,new long[]{v},new Object[0]); }
  static Con pair(Object a,Object b){ return Con.make(PAIR,new long[0],new Object[]{a,b}); }
  static String top(Fiber f){ return f.raised==null?"<null>":TopHandler.report("prog",f.raised.payload()); }
  static boolean sizeIs(Fiber f,Object o,long want){
    f.r[0]="stale"; int st=HeapClosureOps.closureSize(f,o);
    return st==Abi.RETURN && f.w[0]==want && f.r[0]==null; }
  public static void main(String[] a){
    Fiber f=new Fiber(100000,100000,false);
    Object reg=CompactRegionOps.newRegion(31268);
    check("pos-size31268", CompactRegionOps.size(reg)==32768);
    check("pos-add", CompactBlockOps.add(f,reg,pair(leaf(1),leaf(2)))==Abi.RETURN);
    Object mreg=CompactRegionOps.newRegion(0); new CompactGraphStorage(mreg);
    MutVar mv=new MutVar(leaf(1));
    CompactGraphStorage ms=CompactGraphStorage.forRegion(mreg);
    long used=ms.usedWords(); int members=ms.memberCount();
    int stm=CompactBlockOps.add(f,mreg,mv);
    check("reg-mutvar-raised", stm==Abi.FAULT && f.raised!=null
      && top(f).equals("prog: Uncaught exception ghc-internal:GHC.Internal.IO.Exception.CompactionFailed:\n\ncompaction failed: cannot compact mutable objects\n"));
    check("reg-mutvar-unchanged", ms.usedWords()==used && ms.memberCount()==members);
    int stp=CompactBlockOps.add(f,mreg,new ByteArray(8,true));
    check("reg-pinned-raised", stp==Abi.FAULT && f.raised!=null
      && top(f).equals("prog: Uncaught exception ghc-internal:GHC.Internal.IO.Exception.CompactionFailed:\n\ncompaction failed: cannot compact pinned objects\n"));
    int std=CompactBlockOps.add(f,mreg,pair(leaf(1),mv));
    check("neg-deep-mutable", std==Abi.FAULT && f.raised!=null && ms.usedWords()==used && ms.memberCount()==members);
    Info fun=Info.block(new HoCode(),7,Abi.FUNCTION,"P.f7",2,0,2,0);
    Pap p7=Pap.ofW1(Pap.derivedInfo(fun),fun,40L,new byte[]{Abi.REP_INT},1);
    check("pos-papw1-2", sizeIs(f,p7,2));
    check("pos-fun-1", sizeIs(f,Pap.ofFunction(fun),1));
    check("pos-ba0-2", sizeIs(f,new ByteArray(0,false),2));
    check("pos-ba9-4", sizeIs(f,new ByteArray(9,false),4));
    check("pos-arr0-3", sizeIs(f,new HsArray(0),3));
    check("pos-arr5-8", sizeIs(f,new HsArray(5),8));
    f.r[0]="stale";
    check("neg-mutvar-size", HeapClosureOps.closureSize(f,mv)==Abi.FAULT && f.faultMessage()!=null && f.faultMessage().contains("REFUSED"));
    try {
      Pap bad=Pap.ofN(Pap.derivedInfo(fun),fun,new long[]{1},new Object[0],new byte[]{99},1);
      check("neg-badlane", HeapClosureOps.closureSize(f,bad)==Abi.FAULT && f.faultMessage()!=null && f.faultMessage().contains("unknown lane 99"));
    } catch (Throwable t) { check("neg-badlane", false); }
    Object list=Con.make(NIL,new long[0],new Object[0]);
    for(int i=0;i<4096;i++) list=Con.make(CONS,new long[]{7},new Object[]{list});
    Object areg=CompactRegionOps.newRegion(1);
    check("pos-autoexpand", CompactBlockOps.addWithSharing(f,areg,list)==Abi.RETURN && CompactRegionOps.size(areg)>4096);
    if(failures!=0){ System.out.println("w294-probe FAIL "+failures); System.exit(1); }
    System.out.println("w294-probe PASS");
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
    "ghcjvm.rts.W294Probe"],cwd=str(ROOT),capture_output=True,text=True,timeout=120,env=env)
class W294CompactHeapClusterTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES/"ghcjvm"/"rts"/"CompactBlockOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    if not os.environ.get("JAVA_HOME"):
      hits=sorted(glob.glob("/nix/store/*-temurin-bin-25*"))
      if hits: os.environ["JAVA_HOME"]=str(Path(hits[-1]))
    cls._tmp=tempfile.TemporaryDirectory(); work=Path(cls._tmp.name)
    (work/"W294Probe.java").write_text(PROBE,encoding="utf-8")
    cls.probe_dir=cached_javac([work/"W294Probe.java"],classpath=[RTS_CLASSES],cache_root=work/"cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
  def test_positive_sizes_and_growth(self):
    p=self._probe(); self.assertEqual(p.returncode,0,p.stdout+p.stderr)
    for leg in ("pos-size31268","pos-papw1-2","pos-fun-1","pos-ba0-2","pos-ba9-4","pos-arr0-3","pos-arr5-8","pos-autoexpand"):
      self.assertIn(f"ok {leg}",p.stdout)
  def test_regression_raised_delivery(self):
    p=self._probe()
    for leg in ("reg-mutvar-raised","reg-mutvar-unchanged","reg-pinned-raised"):
      self.assertIn(f"ok {leg}",p.stdout)
  def test_negative_refusals(self):
    p=self._probe()
    for leg in ("neg-deep-mutable","neg-mutvar-size","neg-badlane"):
      self.assertIn(f"ok {leg}",p.stdout)
  def test_regression_source_pins(self):
    graph=(RTS_SRC/"CompactGraphOps.java").read_text(encoding="utf-8")
    heap=(RTS_SRC/"HeapClosureOps.java").read_text(encoding="utf-8")
    self.assertIn("cannot compact mutable objects",graph); self.assertIn("cannot compact pinned objects",graph)
    self.assertIn("papSizeWords",heap); self.assertIn("instanceof HsArray",heap); self.assertIn("instanceof ByteArray",heap)
if __name__=="__main__": unittest.main()
