# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w273-s3e (compact_autoexpand, compact_function,
cloneMyStack, stm055). Defects: compact copy refused unevaluated thunks
(lazy replicate tails could not auto-expand) and met functions with a
generic fault; nested atomically# silently nested (stm055); cloned lazy2
atomically frames decoded RET_SMALL. Fix: in-place thunk evaluation
(pinned eval loop, MallocOps sub-fiber precedent), pinned
cannotCompactFunction/nestedAtomically USER raises rendered exactly by
TopHandler (restart bypasses), lazy2 decodes ATOMICALLY_FRAME.
Regression: pre-fix push=true, no raised payload, lazy tag 30.
Positive (+): lazy/evaluated 512-lists copy exact, region grows; clone
tags 36,34,30,30, lazy2 55. Negative (-): function shapes fault pinned
+ rollback; blocking/raising thunks, null root fail closed.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
public final class W273Probe {
  static int failures;
  static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg); if (!ok) failures++;
  }
  static final Info CONS = Info.constructor("W273.Cons", 1,
      new byte[] {Abi.REP_REF, Abi.REP_INT}, new String[] {"lifted", "int"});
  static final Info NIL = Info.constructor("W273.Nil", 2, new byte[0], new String[0]);
  static final Info HF = Info.constructor("W273.HiddenFunction", 1,
      new byte[] {Abi.REP_REF}, new String[] {"lifted"});
  static final class ConstCode extends Code {
    final Object v; final int st;
    ConstCode(Object v) { this(v, Abi.RETURN); }
    ConstCode(Object v, int s) { this.v = v; st = s; }
    public int run(int l, Fiber f) { f.r[0] = v; return st; }
    public Info info(int l) { return null; }
  }
  static final class RaiseCode extends Code {
    final Con p; RaiseCode(Con p) { this.p = p; }
    public int run(int l, Fiber f) { return f.raise(new HsException(HsException.USER, p)); }
    public Info info(int l) { return null; }
  }
  static Thunk thunk(Code c, String n) { return new Thunk(Info.thunk(c, 0, n), new long[0], new Object[0]); }
  static Fiber fiber() { return new Fiber(100000, 100000000, false, 4096); }
  static Object list(int n, boolean lazy) {
    Object cur = Con.make(NIL, new long[0], new Object[0]);
    for (int i = 0; i < n; i++) {
      Object cons = Con.make(CONS, new long[] {7}, new Object[] {cur});
      cur = lazy ? thunk(new ConstCode(cons), "W273.tail") : cons;
    }
    return cur;
  }
  static int walk(Object o, long[] sum) {
    int n = 0; Object cur = o;
    while (cur instanceof Con c && c.info == CONS) { var x = (CompactOwned.W1R1) cur; sum[0] += x.w0; cur = x.r0; n++; }
    return n;
  }
  public static void main(String[] a) throws Exception {
    { Object r = CompactRegionOps.newRegion(1); Fiber f = fiber();
      int st = CompactBlockOps.addWithSharing(f, r, list(512, true)); long[] s = {0};
      check("pos-lazy-autoexpand", st == Abi.RETURN && walk(f.r[0], s) == 512 && s[0] == 3584
          && CompactRegionOps.size(r) > 4096 && CompactGraphOps.regionOf(f.r[0]) == r); }
    { Object r = CompactRegionOps.newRegion(1); Fiber f = fiber();
      int st = CompactBlockOps.add(f, r, list(512, false)); long[] s = {0};
      check("pos-eval-copy", st == Abi.RETURN && walk(f.r[0], s) == 512 && s[0] == 3584); }
    { Fiber f = fiber();
      check("pos-first-push", AtomicallyFrame.push(f, new Object()) && f.currentTxn != null); }
    { Fiber f = fiber(); Code d = new ConstCode(null);
      f.pushInfo(Stop.frame(0, 0)); f.pushW(0); f.pushR("h"); f.pushInfo(CatchFrame.frame());
      f.pushR("a"); f.pushInfo(Info.block(d, 0, Abi.RETURN_POINT, "<ret>", 0, 0, 0, 1));
      f.pushR("b"); f.pushInfo(Info.block(d, 0, Abi.RETURN_POINT, "<ret>", 0, 0, 0, 1));
      StringBuilder b = new StringBuilder();
      for (var fr : StackClone.snapshot(f).framesBottomFirst())
        b.append(StackDecodeItbl.nativeTypeFor(fr.info(), fr.words().length, fr.refs().length)).append(',');
      check("pos-clone-tags", b.toString().equals("36,34,30,30,"));
      Fiber g = fiber(); g.pushInfo(Stop.frame(0, 0));
      AtomicallyFrame.pushLazy2(g, Info.block(d, 0, Abi.FUNCTION, "<act>", 0, 0, 0, 0), "c0", "c1", 2, 0);
      var top = StackClone.snapshot(g).framesTopFirst().get(0);
      check("reg-lazy2-tag", StackDecodeItbl.nativeTypeFor(top.info(), top.words().length, top.refs().length) == 55); }
    { Fiber f = fiber(); AtomicallyFrame.push(f, new Object()); StmTxn outer = f.currentTxn;
      boolean ok = AtomicallyFrame.push(f, new Object());
      String rep = f.raised == null ? "" : TopHandler.report("stm055", f.raised.payload());
      check("reg-nested-push", !ok && f.currentTxn == outer && f.raised != null
          && f.raised.payload() == RtsExceptions.nestedAtomically()
          && rep.equals("stm055: Uncaught exception ghc-internal:GHC.Internal.Control.Exception.Base.NestedAtomically:\n\nControl.Concurrent.STM.atomically was nested\n")); }
    { Object r = CompactRegionOps.newRegion(0);
      Info fun = Info.block(new ConstCode(null), 0, Abi.FUNCTION, "W273.plus1", 1, 0, 0, 0);
      Con hf = Con.make(HF, new long[0], new Object[] {new Pap.C0(fun, 1)});
      Fiber f = fiber(); int st = CompactBlockOps.addWithSharing(f, r, hf);
      var storage = CompactGraphStorage.forRegion(r);
      String rep = f.raised == null ? "" : TopHandler.report("compact_function", f.raised.payload());
      check("reg-function-raise", st == Abi.FAULT && f.raised != null
          && f.raised.payload() == RtsExceptions.cannotCompactFunction() && f.r[0] == null
          && rep.equals("compact_function: Uncaught exception ghc-internal:GHC.Internal.IO.Exception.CompactionFailed:\n\ncompaction failed: cannot compact functions\n")
          && storage.memberCount() == 0 && storage.usedWords() == 0); }
    { Object r = CompactRegionOps.newRegion(0);
      Info fun = Info.block(new ConstCode(null), 0, Abi.FUNCTION, "W273.plus1", 1, 0, 0, 0);
      Fiber f = fiber();
      check("neg-bare-function", CompactBlockOps.add(f, r, fun) == Abi.FAULT && f.raised != null
          && f.raised.payload() == RtsExceptions.cannotCompactFunction());
      Fiber g = fiber();
      check("neg-blocking-thunk", CompactBlockOps.add(g, r, thunk(new ConstCode(null, Abi.BLOCK), "W273.block")) == Abi.FAULT
          && g.raised == null && g.faultMessage() != null && g.faultMessage().contains("did not reach WHNF"));
      Con boom = Con.make(Info.constructor("W273.Boom", 1, new byte[0]), new long[0], new Object[0]);
      Fiber h = fiber();
      check("neg-raising-thunk", CompactBlockOps.add(h, r, thunk(new RaiseCode(boom), "W273.boom")) == Abi.FAULT
          && h.raised != null && h.raised.payload() == boom);
      Fiber i = fiber();
      check("neg-null-root", CompactBlockOps.add(i, r, null) == Abi.FAULT && i.raised == null && i.r[0] == null); }
    if (failures != 0) { System.out.println("w273-probe FAIL " + failures); System.exit(1); }
    System.out.println("w273-probe PASS");
  }
}
"""
def _run(cp: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}; env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, "ghcjvm.rts.W273Probe"], cwd=str(ROOT), capture_output=True, text=True, timeout=120, env=env)
class W273RtsCompactStmTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "CompactCopySession.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    (work / "W273Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([work / "W273Probe.java"], classpath=[RTS_CLASSES], cache_root=work / "cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
  def test_positive(self):
    p = self._probe(); self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("w273-probe PASS", p.stdout)
  def test_negative_fail_closed(self):
    p = self._probe()
    for leg in ("neg-bare-function", "neg-blocking-thunk", "neg-raising-thunk", "neg-null-root"):
      self.assertIn(f"ok {leg}", p.stdout)
  def test_regression(self):
    p = self._probe()
    for leg in ("reg-nested-push", "reg-function-raise", "reg-lazy2-tag"):
      self.assertIn(f"ok {leg}", p.stdout)
    self.assertIn("raiseNested", (RTS_SRC / "AtomicallyFrame.java").read_text(encoding="utf-8"))
    self.assertIn("forceThunk", (RTS_SRC / "CompactCopySession.java").read_text(encoding="utf-8"))
if __name__ == "__main__": unittest.main()
