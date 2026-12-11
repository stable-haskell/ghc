#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w286-e05: StmTxn/Stm <=4-TVar small-log lane.

Regression: 3-4 TVar logs fell through the 1/2-TVar direct entries into
finishInlineGeneral/readFlatGeneral (8-wide indexOf/snapValAt/lockInlineN
dispatch + readsStalePlain pre-scan on every validate) instead of a
fixed-slot <=4 lane. Fix: readSmall4/writeSmall4 direct slots 0-3,
finishInline34 fused stale probe + lockSmall34 4-wide ordered locks +
direct publish, validateSmall34, presized collectWakes.
(+): 1/2/3/4-TVar commits, read-your-writes at slot 3, validate() fresh,
5-TVar boundary spill, traced 4-TVar general path all commit correctly.
(-): stale 3/4-TVar finish ABORTED with nothing published, stale
validate() false, null TVar read/write fail closed with NPE."""
from __future__ import annotations

import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build/jvm/rts"
SRC = ROOT / "jvm/rts/src/ghcjvm/rts"

JAVA = r'''
package ghcjvm.rts;
import java.util.*;
public class W286Small34Check {
  static void eq(Object got, Object want, String what) {
    if (!Objects.equals(got, want)) throw new AssertionError(what + ": got=" + got + " want=" + want);
  }
  static StmTxn tx() { return new StmTxn(StmTxn.NO_TRACE); }
  public static void main(String[] argv) {
    // (+) single-TVar commit
    TVar s = Stm.newTVar("s0"); StmTxn t = tx();
    eq(t.read(s), "s0", "single read"); t.write(s, "s1");
    eq(t.finish(null, false), StmTxn.Outcome.COMMITTED, "single commit");
    eq(s.readRaw(), "s1", "single value"); eq(s.version(), 2L, "single version");
    // (+) 2-TVar transfer (contended-bank shape)
    TVar x = Stm.newTVar(10), y = Stm.newTVar(0); t = tx();
    t.write(x, (Integer) t.read(x) - 3); t.write(y, (Integer) t.read(y) + 3);
    eq(t.finish(null, false), StmTxn.Outcome.COMMITTED, "pair commit");
    eq(x.readRaw(), 7, "pair x"); eq(y.readRaw(), 3, "pair y");
    // (+) 3-TVar commit + validate fresh
    TVar p = Stm.newTVar(1), q = Stm.newTVar(2), r = Stm.newTVar(3); t = tx();
    eq(t.read(p), 1, "3read p"); eq(t.read(q), 2, "3read q"); eq(t.read(r), 3, "3read r");
    if (!t.validate()) throw new AssertionError("3 validate fresh");
    t.write(p, 10); t.write(q, 20); t.write(r, 30);
    eq(t.finish(null, false), StmTxn.Outcome.COMMITTED, "3 commit");
    eq(p.readRaw(), 10, "3 p"); eq(q.readRaw(), 20, "3 q"); eq(r.readRaw(), 30, "3 r");
    // (+) 4-TVar commit, reverse-insertion order, read-your-writes slot 3
    TVar a = Stm.newTVar("a"), b = Stm.newTVar("b"), c = Stm.newTVar("c"), d = Stm.newTVar("d");
    t = tx(); t.read(d); t.read(c); t.read(b); t.read(a);
    if (!t.validate()) throw new AssertionError("4 validate fresh");
    t.write(d, "D"); eq(t.read(d), "D", "ryw slot0"); t.write(c, "C"); t.write(b, "B"); t.write(a, "A");
    eq(t.read(a), "A", "ryw slot3");
    eq(t.finish(null, false), StmTxn.Outcome.COMMITTED, "4 commit");
    eq(a.readRaw(), "A", "4 a"); eq(b.readRaw(), "B", "4 b"); eq(c.readRaw(), "C", "4 c"); eq(d.readRaw(), "D", "4 d");
    eq(a.version(), 2L, "4 a version"); eq(d.version(), 2L, "4 d version");
    // (+) 5-TVar boundary: small4 miss on full log spills to general, commits
    TVar[] v = new TVar[5]; t = tx();
    for (int i = 0; i < 5; i++) { v[i] = Stm.newTVar(i); t.read(v[i]); t.write(v[i], i * 100); }
    eq(t.finish(null, false), StmTxn.Outcome.COMMITTED, "5 commit");
    eq(v[4].readRaw(), 400, "5 last");
    // (+) traced 4-TVar commits via general traced path, notes intact
    List<String> trace = new ArrayList<>();
    TVar[] w = new TVar[4]; StmTxn tt = new StmTxn(trace);
    for (int i = 0; i < 4; i++) { w[i] = new TVar(i, trace); tt.read(w[i]); tt.write(w[i], i + 50); }
    eq(tt.finish(null, false), StmTxn.Outcome.COMMITTED, "traced 4 commit");
    if (!trace.contains("stm-commit")) throw new AssertionError("traced notes missing: " + trace);
    eq(w[3].readRaw(), 53, "traced value");
    // (-) stale 4-TVar: external bump aborts, nothing published (atomicity)
    TVar m = Stm.newTVar(1), n = Stm.newTVar(2), o = Stm.newTVar(3), e = Stm.newTVar(4);
    t = tx(); t.read(m); t.read(n); t.read(o); t.read(e);
    StmTxn ext = tx(); ext.read(e); ext.write(e, 44);
    eq(ext.finish(null, false), StmTxn.Outcome.COMMITTED, "ext bump");
    t.write(m, 111); t.write(n, 222);
    eq(t.finish(null, false), StmTxn.Outcome.ABORTED, "stale 4 abort");
    eq(m.readRaw(), 1, "stale m unpublished"); eq(n.readRaw(), 2, "stale n unpublished");
    // (-) stale 3-TVar validate() false
    t = tx(); t.read(p); t.read(q); t.read(r);
    ext = tx(); ext.read(q); ext.write(q, 99); ext.finish(null, false);
    if (t.validate()) throw new AssertionError("stale 3 validate must be false");
    // (-) null TVar fails closed on read and write
    try { tx().read(null); throw new AssertionError("null read accepted"); }
    catch (NullPointerException ok) { eq(ok.getMessage(), "readTVar# of null TVar", "null read msg"); }
    try { tx().write(null, 1); throw new AssertionError("null write accepted"); }
    catch (NullPointerException ok) { eq(ok.getMessage(), "writeTVar# of null TVar", "null write msg"); }
    System.out.println("W286OK");
  }
}
'''


class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        src = (SRC / "StmTxn.java").read_text(encoding="utf-8")
        for pin in ("readSmall4", "writeSmall4", "finishInline34(n)", "lockSmall34",
                    "validateSmall34", "new ArrayList<>(deferred.size())"):
            self.assertIn(pin, src)

    def test_triad_behavior(self) -> None:
        java = shutil.which("java")
        if not (java and RTS.is_dir()):
            self.skipTest("missing JDK or .build RTS classes")
        cls = cached_javac([SRC / "StmTxn.java", SRC / "TVar.java"], classpath=[RTS])
        with tempfile.TemporaryDirectory(prefix="w286small34-") as td:
            hp = Path(td) / "W286Small34Check.java"
            hp.write_text(JAVA, encoding="utf-8")
            hcls = cached_javac([hp], classpath=[cls, RTS])
            cp = f"{cls}:{hcls}:{RTS}"
            c = subprocess.run([java, "-cp", cp, "ghcjvm.rts.W286Small34Check"],
                               capture_output=True, text=True, timeout=120)
            self.assertEqual(c.returncode, 0, c.stdout + c.stderr)
            self.assertIn("W286OK", c.stdout)


if __name__ == "__main__":
    unittest.main()
