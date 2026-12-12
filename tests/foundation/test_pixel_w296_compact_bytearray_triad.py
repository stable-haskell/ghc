# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w296-p05 pixel compact_pinned burn-down.

Upstream ghc-compact compact_pinned.hs is `compact (B.pack ['a'..'c'])`:
a ByteString whose ByteArray payload is pinned but immutable (frozen at
publication). Live darwin-5 job-1899 refused it ("REFUSED compact graph
copy of ByteArray", expected pass / actual fault). Root cause:
CompactGraphOps.mutableKind refused every pinned ByteArray in every
position, payload slots included, although a frozen ByteArray is
immutable data the copy already carries as-is (like every other payload).
Regression: pre-fix the B.pack-shaped graph faulted pinned below.
Positive (+): frozen pinned and frozen unpinned payload arrays copy with
bytes intact, sharing preserved, region membership by the copied graph.
Negative (-): bare pinned root (even frozen), an unfrozen pinned payload,
and a mutable payload still fault with the pinned/mutable CompactionFailed
raise recorded and storage unchanged.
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
public final class W296Probe {
  static final Info LEAF = Info.constructor("P.Leaf",1,new byte[]{Abi.REP_INT},new String[]{"int"});
  static final Info PAIR = Info.constructor("P.Pair",1,new byte[]{Abi.REP_REF,Abi.REP_REF},new String[]{"lifted","lifted"});
  static final Info PLAIN = Info.constructor("P.Plain",1,new byte[]{Abi.REP_REF},new String[]{"addr"});
  static final Info FPTR = Info.constructor("P.FPtr",1,new byte[]{Abi.REP_REF},new String[]{"lifted"});
  static final Info BS = Info.constructor("P.BS",1,new byte[]{Abi.REP_INT,Abi.REP_REF},new String[]{"int","lifted"});
  static int failures;
  static void check(String n, boolean ok){ System.out.println((ok?"ok ":"FAIL ")+n); if(!ok) failures++; }
  static Con leaf(long v){ return Con.make(LEAF,new long[]{v},new Object[0]); }
  static Con pair(Object a,Object b){ return Con.make(PAIR,new long[0],new Object[]{a,b}); }
  static Con plain(Object a){ return Con.make(PLAIN,new long[0],new Object[]{a}); }
  static ByteArray arr(int n, boolean pinned, String s){
    ByteArray b=new ByteArray(n,pinned);
    for(int i=0;i<s.length();i++) b.writeInt8(i,(byte)s.charAt(i));
    return b; }
  static boolean isBytes(Object o, String s){
    if(!(o instanceof ByteArray b) || b.length()!=s.length()) return false;
    for(int i=0;i<s.length();i++) if(b.readInt8(i)!=(byte)s.charAt(i)) return false;
    return true; }
  static String top(Fiber f){ return f.raised==null?"<null>":TopHandler.report("prog",f.raised.payload()); }
  static String pinnedText(){ return "prog: Uncaught exception ghc-internal:GHC.Internal.IO.Exception.CompactionFailed:\n\ncompaction failed: cannot compact pinned objects\n"; }
  static String mutableText(){ return "prog: Uncaught exception ghc-internal:GHC.Internal.IO.Exception.CompactionFailed:\n\ncompaction failed: cannot compact mutable objects\n"; }
  public static void main(String[] a){
    Fiber f=new Fiber(100000,100000,false);
    // Regression: B.pack-shaped BS -> FPtr -> PlainPtr(payload = frozen pinned arr).
    ByteArray frozenPinned=arr(3,true,"abc").freeze();
    Object bs=Con.make(BS,new long[]{3},new Object[]{Con.make(FPTR,new long[0],new Object[]{plain(frozenPinned)})});
    Object reg=CompactRegionOps.newRegion(0); new CompactGraphStorage(reg);
    int s0=CompactBlockOps.addWithSharing(f,reg,bs);
    check("reg-bs-pinned-copy", s0==Abi.RETURN);
    Con copy=s0==Abi.RETURN?(Con)f.r[0]:null;
    check("reg-bs-member", copy!=null && CompactGraphOps.regionOf(copy)==reg);
    Object payload=(copy==null||!(copy.ref(0) instanceof Con fp)||!(fp.ref(0) instanceof Con pp))?null:pp.ref(0);
    check("reg-bs-bytes", isBytes(payload,"abc") && payload instanceof ByteArray b && b.isFrozen() && b.isPinned());
    // Positive: frozen unpinned payload, and a shared frozen pinned payload.
    ByteArray frozenPlain=arr(2,false,"xy").freeze();
    check("pos-frozen-unpinned", CompactBlockOps.add(f,reg,plain(frozenPlain))==Abi.RETURN && isBytes(((Con)f.r[0]).ref(0),"xy"));
    int ss=CompactBlockOps.addWithSharing(f,reg,pair(plain(frozenPinned),plain(frozenPinned)));
    check("pos-shared-pinned", ss==Abi.RETURN && isBytes(((Con)f.r[0]).ref(0) instanceof Con p1?p1.ref(0):null,"abc"));
    // Negative: bare pinned root refuses even frozen; unfrozen pinned payload
    // and mutable payload refuse; storage unchanged, raise recorded.
    Object nreg=CompactRegionOps.newRegion(0); new CompactGraphStorage(nreg); CompactGraphStorage ns=CompactGraphStorage.forRegion(nreg);
    long used=ns.usedWords(); int members=ns.memberCount();
    int r1=CompactBlockOps.add(f,nreg,frozenPinned);
    check("neg-root-frozen-pinned", r1==Abi.FAULT && top(f).equals(pinnedText()) && ns.usedWords()==used && ns.memberCount()==members);
    int r2=CompactBlockOps.add(f,nreg,plain(arr(3,true,"abc")));
    check("neg-pay-unfrozen-pinned", r2==Abi.FAULT && top(f).equals(pinnedText()) && ns.usedWords()==used && ns.memberCount()==members);
    int r3=CompactBlockOps.add(f,nreg,plain(new MutVar(leaf(1))));
    check("neg-pay-mutvar", r3==Abi.FAULT && top(f).equals(mutableText()) && ns.usedWords()==used && ns.memberCount()==members);
    if(failures!=0){ System.out.println("w296-probe FAIL "+failures); System.exit(1); }
    System.out.println("w296-probe PASS");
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
    "ghcjvm.rts.W296Probe"],cwd=str(ROOT),capture_output=True,text=True,timeout=120,env=env)
class W296CompactByteArrayTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES/"ghcjvm"/"rts"/"CompactBlockOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    if not os.environ.get("JAVA_HOME"):
      hits=sorted(glob.glob("/nix/store/*-temurin-bin-25*"))
      if hits: os.environ["JAVA_HOME"]=str(Path(hits[-1]))
    cls._tmp=tempfile.TemporaryDirectory(); work=Path(cls._tmp.name)
    (work/"W296Probe.java").write_text(PROBE,encoding="utf-8")
    cls.probe_dir=cached_javac([work/"W296Probe.java"],classpath=[RTS_CLASSES],cache_root=work/"cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
  def test_regression_bs_pinned_copy(self):
    p=self._probe()
    for leg in ("reg-bs-pinned-copy","reg-bs-member","reg-bs-bytes"):
      self.assertIn(f"ok {leg}",p.stdout)
  def test_positive_frozen_payloads(self):
    p=self._probe()
    for leg in ("pos-frozen-unpinned","pos-shared-pinned"):
      self.assertIn(f"ok {leg}",p.stdout)
  def test_negative_refusals_raise(self):
    p=self._probe()
    for leg in ("neg-root-frozen-pinned","neg-pay-unfrozen-pinned","neg-pay-mutvar"):
      self.assertIn(f"ok {leg}",p.stdout)
  def test_regression_source_pin(self):
    graph=(RTS_SRC/"CompactGraphOps.java").read_text(encoding="utf-8")
    self.assertIn("payloadKind",graph); self.assertIn("isFrozen",graph)
    self.assertIn("cannot compact pinned objects",graph); self.assertIn("cannot compact mutable objects",graph)
if __name__=="__main__": unittest.main()
