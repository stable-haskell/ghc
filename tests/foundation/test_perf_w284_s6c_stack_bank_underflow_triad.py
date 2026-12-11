#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w284-s6c: thread-local bank recycling + fused underflow pop.

StackBankPool gains a one-pair thread-local stash: same-thread release/acquire
skips the synchronized global pool and its monitor (scrub-before-retention and
shape refusal unchanged, INV-HEAP-002/INV-STACK-003). Stack gains fused
popUnderflowLink (one causal truncate for the 2-slot underflow frame, same
end state as two popR calls, INV-STACK-002); UnderflowFrame run/unwind share
one transition over it, broken links still fault fail-closed.
Regression: pre-fix sources lack popUnderflowLink and stash release in the
shared pool (pooledPairs()==1 after release). Positive (+): TL round-trip,
global overflow drain, underflow run/unwind restore, concurrent per-thread
round-trips. Negative (-): wrong-shape/null release declined unscrubbed,
junk underflow link faults with both slots popped."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
FILES = tuple(SRC / n for n in ("Stack.java", "StackBankPool.java", "UnderflowFrame.java"))
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
public final class W284StackBankCheck {
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n);
    if (!b) throw new AssertionError(n);
  }
  private static StackBankPool.BankPair pair(Object fill) {
    Object[] rs = new Object[Fiber.INITIAL_BANK_SLOTS];
    rs[0] = fill;
    return new StackBankPool.BankPair(new long[Fiber.INITIAL_BANK_SLOTS], rs);
  }
  public static void main(String[] a) throws Exception {
    StackBankPool p = new StackBankPool();
    StackBankPool.BankPair mine = pair("stale");
    ok("w284.tl-release", p.release(mine.ws(), mine.rs(), 1) && mine.rs()[0] == null);
    ok("w284.tl-not-global", p.pooledPairs() == 0);
    StackBankPool.BankPair got = p.acquire();
    ok("w284.tl-acquire-same", got != null && got.ws() == mine.ws() && got.rs() == mine.rs()
        && p.acquireHits() == 1);
    ok("w284.tl-miss", p.acquire() == null && p.acquireMisses() == 1);
    // Global overflow: 1 TL + MAX_PAIRS shared, next release declined.
    StackBankPool p2 = new StackBankPool();
    for (int i = 0; i < 1 + StackBankPool.MAX_PAIRS; i++) {
      StackBankPool.BankPair q = pair("x");
      ok("w284.fill" + i, p2.release(q.ws(), q.rs(), 1));
    }
    ok("w284.global-at-max", p2.pooledPairs() == StackBankPool.MAX_PAIRS);
    StackBankPool.BankPair extra = pair("keep");
    ok("w284.neg-full", !p2.release(extra.ws(), extra.rs(), 1) && "keep".equals(extra.rs()[0]));
    for (int i = 0; i < 1 + StackBankPool.MAX_PAIRS; i++) {
      ok("w284.drain" + i, p2.acquire() != null);
    }
    ok("w284.neg-drained", p2.acquire() == null && p2.pooledPairs() == 0);
    // Negative: wrong shape / null declined without touching caller arrays.
    Object[] badRs = new Object[3]; badRs[0] = "keep";
    ok("w284.neg-shape", !p.release(new long[Fiber.INITIAL_BANK_SLOTS], badRs, 1)
        && "keep".equals(badRs[0]) && !p.release(null, null, 0) && p.pooledPairs() == 0);
    // Concurrent per-thread round-trips on one shared pool.
    StackBankPool shared = new StackBankPool();
    Thread[] ts = new Thread[4];
    boolean[] good = {true, true, true, true};
    for (int t = 0; t < ts.length; t++) {
      int ti = t;
      ts[t] = new Thread(() -> {
        for (int i = 0; i < 250 && good[ti]; i++) {
          StackBankPool.BankPair q = pair("c");
          good[ti] = shared.release(q.ws(), q.rs(), 1);
          StackBankPool.BankPair back = shared.acquire();
          good[ti] = good[ti] && back != null && back.ws() == q.ws() && back.rs() == q.rs();
          if (back != null && back.ws() != q.ws()) { shared.release(back.ws(), back.rs(), 0); }
        }
      });
    }
    for (Thread th : ts) th.start();
    for (Thread th : ts) th.join();
    ok("w284.concurrent", good[0] && good[1] && good[2] && good[3]);
    // Fused underflow pop through the Stack SPI.
    Fiber f = new Fiber(100000L, 100000, false);
    f.reserve(0, 4);
    Object[] prs = new Object[Abi.INITIAL_STACK]; prs[0] = "restored";
    Fiber.SavedSegment seg = new Fiber.SavedSegment(new long[Abi.INITIAL_STACK], prs, 1, 1, 1);
    Stack s = f;
    s.pushR(seg); s.pushR(UnderflowFrame.frame());
    ok("w284.fused-pop", s.popUnderflowLink() == seg && s.depthRefs() == 0);
    // Underflow run/unwind restore the saved segment.
    s.pushR(seg); s.pushR(UnderflowFrame.frame());
    int st = UnderflowFrame.frame().code.run(0, f);
    ok("w284.uf-run", st == Abi.RETURN && f.rs == prs && f.depthRefs() == 0);
    Fiber f2 = new Fiber(100000L, 100000, false);
    f2.reserve(0, 4);
    f2.pushR(seg); f2.pushR(UnderflowFrame.frame());
    ok("w284.uf-unwind", UnderflowFrame.frame().code.unwind(f2) == Abi.RAISE
        && f2.rs == prs && f2.depthRefs() == 0);
    // Negative: junk link faults fail-closed, both slots popped.
    Fiber f3 = new Fiber(100000L, 100000, false);
    f3.reserve(0, 4);
    f3.pushR("junk"); f3.pushR(UnderflowFrame.frame());
    ok("w284.neg-junk-run", UnderflowFrame.frame().code.run(0, f3) == Abi.FAULT
        && f3.depthRefs() == 0);
    f3.pushR("junk"); f3.pushR(UnderflowFrame.frame());
    ok("w284.neg-junk-unwind", UnderflowFrame.frame().code.unwind(f3) == Abi.FAULT
        && f3.depthRefs() == 0);
    System.out.println("w284 all cases passed");
  }
}
"""
class W284Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/StackBankPool.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w284s6c-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W284StackBankCheck.java"; src.write_text(JAVA, encoding="utf-8")
        # Overlay-compile the three owned sources over the built RTS classes.
        cls.cp = cached_javac([*FILES, src], classpath=[RTS_CP])
    def test_regression_shape(self) -> None:
        st, pool, uf = (p.read_text(encoding="utf-8") for p in FILES)
        self.assertIn("popUnderflowLink", st); self.assertIn("popUnderflowLink", uf)
        self.assertIn("ThreadLocal", pool); self.assertNotIn("f.popR()", uf)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.W284StackBankCheck"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w284.tl-release", "ok w284.tl-not-global", "ok w284.tl-acquire-same",
                  "ok w284.global-at-max", "ok w284.neg-full", "ok w284.neg-shape",
                  "ok w284.concurrent", "ok w284.fused-pop", "ok w284.uf-run",
                  "ok w284.uf-unwind", "ok w284.neg-junk-run", "ok w284.neg-junk-unwind",
                  "w284 all cases passed"):
            self.assertIn(m, p.stdout)
if __name__ == "__main__":
    unittest.main()
