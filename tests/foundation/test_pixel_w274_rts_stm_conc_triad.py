# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w274-s3b (stm055, throwto003, tryReadMVar2, Chan001).
Defect (stm055): AtomicallyFrame.unwind discarded ANY non-retry raise under
an inconsistent read set as spurious and re-entered — but nested-atomically
is deterministic (depends only on a live transaction), so re-entry re-raises
forever or commits where exit 1 is owed. Fix: propagate it. Regression:
pre-fix unwind returns reenter, raised cleared. Positive (+): masked take
defers kill until unmask (throwto003), MI blocked take delivers, cancelled
reader leaves cell fillable (Chan), contended tryRead sees resident+refill
(tryReadMVar2), sync-fast rounds exact. Negative (-): lazy2 nested push
refuses frameless, masked putter survives deferred kill, stale cancel LOST."""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
public final class W274Probe {
  static int failures;
  static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg); if (!ok) failures++; }
  static final Code RET = new Code() {
    public int run(int l, Fiber f) { return Abi.RETURN; }
    public Info info(int l) { return null; }
  };
  static Fiber fiber() {
    Fiber f = new Fiber(100000, 100000000, false, 4096);
    f.next = Info.block(RET, 0, Abi.RETURN_POINT, "<ret>", 0, 0, 0, 0);
    f.state = FiberState.RUNNING; return f;
  }
  static int put(MVar m, Object v) { Fiber f = fiber(); f.r[1] = v; return m.put(f); }
  static int take(MVar m, Fiber f) { f.state = FiberState.RUNNING; return m.take(f); }
  static int read(MVar m, Fiber f) { f.state = FiberState.RUNNING; return m.read(f); }
  static boolean nestedKept(Fiber f) {
    return f.raised != null && f.raised.payload() == RtsExceptions.nestedAtomically(); }
  public static void main(String[] a) throws Exception {
    { Fiber f = fiber(); AtomicallyFrame.push(f, new Object());
      TVar tv = new TVar("a", new java.util.ArrayList<>());
      f.currentTxn.read(tv);
      Fiber g = fiber(); StmTxn t2 = StmTxn.acquire(g, StmTxn.NO_TRACE);
      g.currentTxn = t2; t2.write(tv, "b"); t2.finish(g, false); g.currentTxn = null;
      boolean validBefore = f.currentTxn.validate();
      boolean inner = AtomicallyFrame.push(f, new Object());
      int st = AtomicallyFrame.frame().code.unwind(f);
      check("reg-nested-inconsistent", !validBefore && !inner
          && st == Abi.RAISE && nestedKept(f) && f.currentTxn == null); }
    { MVar m = new MVar(); Fiber r = fiber(); take(m, r);
      Object kill = new Object(); r.mask = Abi.MASKED_UNINTERRUPTIBLE;
      r.enqueueAsync(new AsyncReq(1, new HsException(HsException.USER, kill), null));
      int d1 = Dispatcher.pollAsync(r, "probe");
      boolean intact = d1 == -1 && r.raised == null && r.blockedOn == m && m.waiters() == 1;
      r.mask = Abi.UNMASKED;
      int d2 = Dispatcher.pollAsync(r, "probe2");
      check("pos-masked-take-defer", intact && d2 == Abi.RAISE && r.raised != null
          && r.raised.payload() == kill && m.waiters() == 0); }
    { MVar m = new MVar(); Fiber r = fiber(); take(m, r);
      r.mask = Abi.MASKED_INTERRUPTIBLE;
      r.enqueueAsync(new AsyncReq(2, new HsException(HsException.USER, "k"), null));
      int d = Dispatcher.pollAsync(r, "probe");
      check("pos-mi-take-deliver", d == Abi.RAISE && r.raised != null && m.waiters() == 0); }
    { MVar m = new MVar(); Fiber r = fiber(); read(m, r);
      CancelResult cr = r.clearBlockForAsync(); int pst = put(m, "v1");
      Fiber t = fiber(); int tst = take(m, t);
      check("pos-reader-cancel-put", cr == CancelResult.REMOVED && pst == Abi.CONTINUE
          && tst == Abi.CONTINUE && "v1".equals(t.r[0]) && m.isEmpty()); }
    { MVar m = new MVar(); put(m, "v1");
      Fiber pw = fiber(); pw.r[1] = "v2"; int pst = m.put(pw);
      Fiber tr = fiber(); int s1 = m.tryRead(tr);
      Fiber t = fiber(); take(m, t);
      Fiber tr2 = fiber(); int s2 = m.tryRead(tr2);
      check("pos-contended-tryread-refill", pst == Abi.BLOCK && s1 == Abi.CONTINUE
          && tr.w[0] == 1 && "v1".equals(tr.r[0]) && "v1".equals(t.r[0])
          && s2 == Abi.CONTINUE && tr2.w[0] == 1 && "v2".equals(tr2.r[0]) && m.isFull()); }
    { Scheduler sched = new Scheduler(1);
      try {
        Fiber f = new Fiber(1000000, 1 << 16, false);
        f.scheduler = sched; f.capId = 0; f.mountedCap = sched.caps.get(0);
        f.state = FiberState.RUNNING;
        f.next = Info.block(RET, 0, Abi.RETURN_POINT, "<ret>", 0, 0, 0, 0);
        MVar m = new MVar(); boolean ok = true;
        for (int i = 0; i < 20000 && ok; i++) {
          String v = "v" + i;
          ok = m.tryPutSyncFast(f, v) && v.equals(m.tryReadSyncFast(f));
          f.r[1] = v; ok = ok && m.take(f) == Abi.CONTINUE && v.equals(f.r[0]);
          if (i % 5000 == 0) { f.fuel = 1000000; }
        }
        check("pos-syncfast-stress", ok && m.isEmpty());
      } finally { sched.shutdown(); } }
    { Fiber f = fiber(); AtomicallyFrame.push(f, new Object());
      int depth = f.stackDepthRefs();
      boolean ok = AtomicallyFrame.pushLazy2(f,
          Info.block(RET, 0, Abi.FUNCTION, "<act>", 0, 0, 0, 0), null, null, 0, 0);
      check("neg-nested-lazy2", !ok && nestedKept(f) && f.stackDepthRefs() == depth); }
    { MVar m = new MVar(); put(m, "v1");
      Fiber pw = fiber(); pw.r[1] = "v2"; int pst = m.put(pw);
      pw.mask = Abi.MASKED_UNINTERRUPTIBLE;
      pw.enqueueAsync(new AsyncReq(3, new HsException(HsException.USER, "k"), null));
      int d = Dispatcher.pollAsync(pw, "probe");
      Fiber t = fiber(); take(m, t); Object refill = m.tryReadSyncFast(t);
      check("neg-masked-putter", pst == Abi.BLOCK && d == -1 && pw.raised == null
          && "v1".equals(t.r[0]) && "v2".equals(refill) && m.isFull()); }
    { MVar m = new MVar(); Fiber r = fiber(); take(m, r);
      CancelResult stale = m.cancel(r, new Object()); int w1 = m.waiters();
      CancelResult real = m.cancel(r, r.waitToken);
      check("neg-cancel-stale-token", stale == CancelResult.LOST && w1 == 1
          && real == CancelResult.REMOVED && m.waiters() == 0); }
    if (failures != 0) { System.out.println("w274-probe FAIL " + failures); System.exit(1); }
    System.out.println("w274-probe PASS");
  }
}
"""
def _run(cp: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}; env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, "ghcjvm.rts.W274Probe"], cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=env)
class W274RtsStmConcTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "AtomicallyFrame.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    (work / "W274Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([work / "W274Probe.java"], classpath=[RTS_CLASSES], cache_root=work / "cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
  def test_positive(self):
    p = self._probe(); self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("w274-probe PASS", p.stdout)
  def test_negative_fail_closed(self):
    p = self._probe()
    for leg in ("neg-nested-lazy2", "neg-masked-putter", "neg-cancel-stale-token"):
      self.assertIn(f"ok {leg}", p.stdout)
  def test_regression(self):
    p = self._probe()
    for leg in ("reg-nested-inconsistent", "pos-masked-take-defer",
                "pos-mi-take-deliver", "pos-reader-cancel-put",
                "pos-contended-tryread-refill", "pos-syncfast-stress"):
      self.assertIn(f"ok {leg}", p.stdout)
    self.assertIn("f.raised.payload() != RtsExceptions.nestedAtomically()",
                  (RTS_SRC / "AtomicallyFrame.java").read_text(encoding="utf-8"))
if __name__ == "__main__": unittest.main()
