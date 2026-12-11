#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w294-p07 (throwto003/Timeout/qsemn family).
Defect: ``putIntoEmptyLocked`` handed a put value directly into a parked taker's
``r[0]`` and left the cell EMPTY; an async exception delivered after the wake
but before the taker resumed (killThread loops around ``modifyMVar_``) discarded
that register with the unwind — value lost, MVar hung empty. Fix (See Note
[Handed-off taker recovery on async delivery] in ``MVar.java``): keep the direct
hand-off, register a recovery record at put time, restore it on the Stm.cancel
async funnel, always stage the take resume (label 1 drops the record).
Regression: killed pre-resume taker leaves the value in the cell for the next taker
(fails pre-fix). (+): resumed taker consumes once, reader broadcast intact, putter
refill. (-): parked-taker kill removes only the waiter, stale-token cancel is LOST,
stray re-resume consumes nil.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r'''
package ghcjvm.rts;
public final class W294Probe {
  static int failures;
  static void check(String leg, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + leg + " :: " + detail);
    if (!ok) failures++;
  }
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
  static int resumeTake(Fiber f) { return MVarPutResume.takeFrame().code.run(1, f); }
  static int kill(Fiber f, String tag) {
    f.mask = Abi.UNMASKED;
    f.enqueueAsync(new AsyncReq(7, new HsException(HsException.USER, tag), null));
    return Dispatcher.pollAsync(f, "w294probe");
  }
  public static void main(String[] a) {
    { // regression: async in the wake-to-resume window must not lose the value
      MVar m = new MVar(); Fiber taker = fiber();
      int s1 = m.take(taker); // parks; take resume now always staged
      boolean staged = taker.next == MVarPutResume.takeFrame() && taker.r[1] == m;
      int s2 = put(m, "v1"); // direct hand-off: EMPTY cell, value in r[0], recovery registered
      boolean published = s2 == Abi.CONTINUE && m.isEmpty() && "v1".equals(taker.r[0]);
      int d = kill(taker, "kill"); // delivered before the taker resumes
      Fiber next = fiber(); int s3 = m.take(next); // value survived for this taker
      check("reg-handedoff-taker-async", staged && s1 == Abi.BLOCK && published
          && d == Abi.RAISE && s3 == Abi.CONTINUE && "v1".equals(next.r[0]) && m.isEmpty(),
          "staged=" + staged + " pub=" + published + " d=" + d + " s3=" + s3);
    }
    { // positive: resumed taker consumes exactly once; stray re-resume is a no-op
      MVar m = new MVar(); Fiber taker = fiber(); m.take(taker); put(m, "v1");
      int rs = resumeTake(taker); // MVarPutResume label 1 -> take() -> RETURN
      boolean once = rs == Abi.RETURN && "v1".equals(taker.r[0]) && m.isEmpty();
      put(m, "v2"); int rs2 = resumeTake(taker); // r[1] cleared: must not consume v2
      check("pos-resume-consumes-once", once && rs2 == Abi.RETURN
          && "v2".equals(m.tryReadSyncFast(fiber())), "rs=" + rs + " rs2=" + rs2);
    }
    { // positive: reader broadcast copy intact beside the taker publish
      MVar m = new MVar(); Fiber reader = fiber(); int rs1 = m.read(reader);
      Fiber taker = fiber(); m.take(taker); put(m, "v1");
      int rs2 = resumeTake(taker);
      check("pos-reader-broadcast", rs1 == Abi.BLOCK
          && "v1".equals(reader.r[0]) && rs2 == Abi.RETURN && "v1".equals(taker.r[0]) && m.isEmpty(),
          "reader=" + reader.r[0] + " taker=" + taker.r[0]);
    }
    { // positive: contended take still refills from the queued putter
      MVar m = new MVar(); put(m, "v1");
      Fiber pw = fiber(); pw.r[1] = "v2"; int pst = m.put(pw);
      Fiber t = fiber(); int tst = m.take(t);
      check("pos-putter-refill", pst == Abi.BLOCK && tst == Abi.CONTINUE
          && "v1".equals(t.r[0]) && "v2".equals(m.tryReadSyncFast(fiber())),
          "pst=" + pst + " tst=" + tst);
    }
    { // negative: async to a still-parked taker removes only the waiter
      MVar m = new MVar(); Fiber taker = fiber(); m.take(taker);
      int d = kill(taker, "kill");
      boolean gone = d == Abi.RAISE && m.waiters() == 0 && m.isEmpty();
      put(m, "next"); Fiber t = fiber(); int tst = m.take(t);
      check("neg-parked-taker-kill", gone && tst == Abi.CONTINUE
          && "next".equals(t.r[0]), "d=" + d + " tst=" + tst);
    }
    { // negative: stale-token cancel is LOST and never resurrects a waiter
      MVar m = new MVar(); Fiber taker = fiber(); m.take(taker);
      CancelResult stale = m.cancel(taker, new Object()); int w1 = m.waiters();
      CancelResult real = m.cancel(taker, taker.waitToken);
      check("neg-cancel-stale-token", stale == CancelResult.LOST && w1 == 1
          && real == CancelResult.REMOVED && m.waiters() == 0 && m.isEmpty(), stale + "/" + real);
    }
    if (failures != 0) { System.out.println("w294-probe FAIL " + failures); System.exit(1); }
    System.out.println("w294-probe PASS");
  }
}
'''
def _run_probe(test: unittest.TestCase) -> str:
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "MVar.class").is_file():
        test.skipTest("built RTS classes unavailable (.build/jvm/rts); run make rts-build-fast first")
    with tempfile.TemporaryDirectory(prefix="w294-") as td:
        pkg = Path(td) / "ghcjvm" / "rts"; pkg.mkdir(parents=True)
        src = pkg / "W294Probe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([src], classpath=[RTS_CLASSES], cache_root=Path(td) / "cache")
        proc = subprocess.run([shutil.which("java") or "java", "--enable-native-access=ALL-UNNAMED",
                               "-Xmx512m", "-cp", f"{classes}{os.pathsep}{RTS_CLASSES}",
                               "ghcjvm.rts.W294Probe"], capture_output=True, text=True,
                              timeout=180, cwd=str(ROOT))
        test.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        return proc.stdout
class TriadTests(unittest.TestCase):
    def test_regression(self) -> None:
        out = _run_probe(self)
        self.assertIn("ok reg-handedoff-taker-async", out)
        src = (RTS_SRC / "MVar.java").read_text(encoding="utf-8")
        body = src[src.index("private void putIntoEmptyLocked"):]
        body = body[:body.index("\n  }\n")]
        self.assertIn("Handed-off taker recovery on async delivery", src)
        self.assertIn("noteHandedOff(taker.fiber, this, encodedV)", body)
        self.assertIn("MVar.recoverHandedOff(fiber)", (RTS_SRC / "Stm.java").read_text(encoding="utf-8"))
    def test_positive(self) -> None:
        out = _run_probe(self)
        for leg in ("pos-resume-consumes-once", "pos-reader-broadcast", "pos-putter-refill"):
            self.assertIn("ok " + leg, out)
        self.assertIn("w294-probe PASS", out)
    def test_negative_and_hygiene(self) -> None:
        out = _run_probe(self)
        for leg in ("neg-parked-taker-kill", "neg-cancel-stale-token"):
            self.assertIn("ok " + leg, out)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
