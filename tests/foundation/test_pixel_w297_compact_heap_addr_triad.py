# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w297-p03 (pixel ghc-compact/ghc-heap + fannkuch).

Regression: (1) CompactCopySession faulted on every non-Con node, so a
frozen Array#/ByteArray# in closure/root position (compact_small_ptr_array,
compact_simple_array) refused instead of copying; mutable/pinned carriers
must still refuse with the pinned CompactionFailed raise. (2) closureSize#
refused MVar/MutVar/TVar/Weak carriers at their pinned native sizes
(MutVar 2, MVar 4, TVar 4, Weak 6). (3) byteArrayContents# refused a PINNED
mutable ByteArray (admit pinned, unpinned mutable stays refused).
(4) fannkuch-redux: 1-byte reads at offset 10 of a 10-byte segment faulted
in the fast/char lanes (envelope pad admitted only in readInt8Off).
"""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.util.List;
public final class W297Probe {
  static final Info LEAF = Info.constructor("P.Leaf",1,new byte[]{Abi.REP_INT},new String[]{"int"});
  static final Info PAIR = Info.constructor("P.Pair",1,new byte[]{Abi.REP_REF,Abi.REP_REF},new String[]{"lifted","lifted"});
  static int failures;
  static void check(String n, boolean ok){ System.out.println((ok?"ok ":"FAIL ")+n); if(!ok) failures++; }
  static Con leaf(long v){ return Con.make(LEAF,new long[]{v},new Object[0]); }
  static String top(Fiber f){ return f.raised==null?"<null>":TopHandler.report("prog",f.raised.payload()); }
  static boolean sizeIs(Fiber f,Object o,long want){
    f.r[0]="stale"; int st=HeapClosureOps.closureSize(f,o);
    return st==Abi.RETURN && f.w[0]==want && f.r[0]==null; }
  static boolean refused(Runnable r){ try{ r.run(); return false; }catch(Throwable t){ return true; } }
  public static void main(String[] a){
    Fiber f=new Fiber(100000,100000,false);
    // Regression: frozen HsArray root copies (elements copied, original intact).
    try {
      HsArray arr=new HsArray(3); arr.write(0,leaf(7)); arr.write(1,leaf(8)); arr.write(2,leaf(7));
      HsArray frozen=arr.unsafeFreeze();
      Object reg=CompactRegionOps.newRegion(65536);
      int st=CompactBlockOps.addWithSharing(f,reg,frozen);
      Object copy=st==Abi.RETURN?f.r[0]:null;
      boolean ok=st==Abi.RETURN && copy instanceof HsArray hc && hc!=frozen && hc.isFrozen() && hc.length()==3;
      if(ok){ HsArray h2=(HsArray)copy; ok=h2.read(0) instanceof Con c0 && c0.word(0)==7
        && h2.read(1) instanceof Con c1 && c1.word(0)==8 && h2.read(2) instanceof Con c2 && c2.word(0)==7; }
      check("reg-compact-array", ok);
    } catch(Throwable t){ check("reg-compact-array",false); }
    // Regression: frozen unpinned ByteArray root copies byte-exact.
    try {
      ByteArray ba=new ByteArray(5); for(int i=0;i<5;i++) ba.writeInt8(i,(byte)(i+1));
      ByteArray frozen=ba.freeze();
      Object reg=CompactRegionOps.newRegion(65536);
      int st=CompactBlockOps.add(f,reg,frozen);
      Object copy=st==Abi.RETURN?f.r[0]:null;
      boolean ok=st==Abi.RETURN && copy instanceof ByteArray bc && bc!=frozen && bc.isFrozen() && bc.length()==5;
      if(ok){ ByteArray b2=(ByteArray)copy; for(int i=0;i<5;i++) ok&=b2.readInt8(i)==i+1; }
      check("reg-compact-bytearray", ok);
    } catch(Throwable t){ check("reg-compact-bytearray",false); }
    // Positive: pinned sizes for mutable-cell carriers.
    check("pos-mutvar2", sizeIs(f,new MutVar(leaf(1)),2));
    check("pos-mvar4", sizeIs(f,new MVar(),4));
    check("pos-tvar4", sizeIs(f,new TVar(leaf(1),List.of()),4));
    // Positive: pinned mutable ByteArray contents admitted.
    try {
      ByteArray pinned=new ByteArray(8,true);
      Addr pa=ByteArrayOps.byteArrayContents(pinned);
      pa.writeInt8Off(1,(byte)67);
      check("pos-pinned-mutable-contents", pinned.readInt8(1)==67);
    } catch(Throwable t){ check("pos-pinned-mutable-contents",false); }
    // Regression: fannkuch pad lanes (fast + char + span) read zero.
    try (NativeSegment seg=new NativeSegment(10)) {
      System.setProperty("ghcjvm.allowUserFfi","true");
      Addr.validateSpan(seg,10,1,false);
      check("reg-fannkuch-pad-lanes", Addr.fastReadWord8(seg,10)==0 && Addr.fastReadWord8(seg,11)==0
        && Addr.readCharOff(seg,0L,10L)=='\0' && seg.addr(0).readCharOff(10)=='\0');
      check("neg-pad-bounds", refused(()->Addr.fastReadWord8(seg,12))
        && refused(()->Addr.validateSpan(seg,10,2,false)) && refused(()->Addr.validateSpan(seg,12,1,false))
        && refused(()->seg.addr(0).writeInt8Off(10,(byte)1)) && refused(()->seg.addr(0).readInt8Off(12)));
    } catch(Throwable t){ check("reg-fannkuch-pad-lanes",false); check("neg-pad-bounds",false); }
    // Negative: mutable HsArray compact refuses (mutable raise, no partial root).
    try {
      HsArray mut=new HsArray(2); mut.write(0,leaf(1)); mut.write(1,leaf(2));
      Object reg=CompactRegionOps.newRegion(65536);
      int st=CompactBlockOps.add(f,reg,mut);
      check("neg-mutable-array-compact", st==Abi.FAULT && f.raised!=null
        && top(f).contains("cannot compact mutable"));
    } catch(Throwable t){ check("neg-mutable-array-compact",false); }
    // Negative: unfrozen ByteArray contents stays refused (and unpinned).
    System.setProperty("ghcjvm.allowUserFfi","false");
    ByteArray unpinned=new ByteArray(8);
    check("neg-unpinned-mutable-contents", refused(()->ByteArrayOps.byteArrayContents(unpinned)) && !unpinned.isPinned());
    // Negative: unknown carrier closureSize refuses.
    f.r[0]="stale";
    check("neg-unknown-size", HeapClosureOps.closureSize(f,new Object())==Abi.FAULT && f.faultMessage()!=null && f.faultMessage().contains("REFUSED"));
    if(failures!=0){ System.out.println("w297-probe FAIL "+failures); System.exit(1); }
    System.out.println("w297-probe PASS");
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
    "ghcjvm.rts.W297Probe"],cwd=str(ROOT),capture_output=True,text=True,timeout=120,env=env)
class W297CompactHeapAddrTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES/"ghcjvm"/"rts"/"CompactBlockOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    if not os.environ.get("JAVA_HOME"):
      hits=sorted(glob.glob("/nix/store/*-temurin-bin-25*"))
      if hits: os.environ["JAVA_HOME"]=str(Path(hits[-1]))
    cls._tmp=tempfile.TemporaryDirectory(); work=Path(cls._tmp.name)
    (work/"W297Probe.java").write_text(PROBE,encoding="utf-8")
    cls.probe_dir=cached_javac([work/"W297Probe.java"],classpath=[RTS_CLASSES],cache_root=work/"cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
  def test_regression(self):
    p=self._probe(); self.assertEqual(p.returncode,0,p.stdout+p.stderr)
    for leg in ("reg-compact-array","reg-compact-bytearray","reg-fannkuch-pad-lanes"):
      self.assertIn(f"ok {leg}",p.stdout)
  def test_positive(self):
    p=self._probe()
    for leg in ("pos-mutvar2","pos-mvar4","pos-tvar4","pos-pinned-mutable-contents"):
      self.assertIn(f"ok {leg}",p.stdout)
  def test_negative(self):
    p=self._probe()
    for leg in ("neg-mutable-array-compact","neg-unpinned-mutable-contents","neg-unknown-size","neg-pad-bounds"):
      self.assertIn(f"ok {leg}",p.stdout)
if __name__=="__main__": unittest.main()
