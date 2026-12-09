#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w266-10: UnliftedTVar2 / T9839_01 TVar gaps.

``UnliftedTVar2`` stores an unlifted ``U Int#`` payload in a ``TVar#``.
Admission's levpoly acceptance admits any non-void lane for the payload
positions, so word/addr coercions slip past Admission and die late in
Codegen/link (pixel ``bad exit code (3)``); ``T9839_01`` pins the
fail-closed RTS refusal family (retry outside ``atomically#`` faults
cleanly, never silently parks or crashes). Owned seams only.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMP_CLASSES = ROOT / ".build" / "jvm" / "compiler"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
COMP_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
PROBE = r'''
package ghcjvm.rts;
import ghcjvm.compiler.Admission;
import ghcjvm.compiler.Jstg.*;
import java.util.List;
import java.util.Map;
public final class W266Probe {
  static void ok(String n, boolean c) { if (!c) throw new AssertionError(n); System.out.println("PASS " + n); }
  static boolean throwsType(Runnable r, Class<? extends Throwable> t) {
    try { r.run(); } catch (Throwable e) { return t.isInstance(e); } return false; }
  static Admission.Verdict admit(String name, List<Rep> argReps, List<Rep> results) {
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    List<Binder> params = new java.util.ArrayList<>();
    List<Arg> args = new java.util.ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      Ident v = new Ident("a" + i, "id", "u", null, "value", "a" + i, null, i);
      params.add(new Binder(v, List.of(argReps.get(i)), false));
      args.add(new VarArg(v));
    }
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null), args, results, null);
    Rep selfRep = results.isEmpty() ? Rep.INT : results.get(0);
    Bind bind = new Bind(new Binder(f, List.of(selfRep), true),
        new ghcjvm.compiler.Jstg.Closure("reentrant", "none", List.of(), params, body, results, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }
  static boolean admits(String n, List<Rep> a, List<Rep> r) { return admit(n, a, r).refusal() == null; }
  public static void main(String[] x) {
    ok("admit-new-unlifted", admits("newTVar#", List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.UNLIFTED)));
    ok("admit-new-lifted", admits("newTVar#", List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.UNLIFTED)));
    ok("admit-read-unlifted", admits("readTVar#", List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.UNLIFTED)));
    ok("admit-readIO-unlifted", admits("readTVarIO#", List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.UNLIFTED)));
    ok("admit-write-unlifted", admits("writeTVar#", List.of(Rep.UNLIFTED, Rep.UNLIFTED, Rep.VOID), List.of()));
    ok("refuse-new-int", !admits("newTVar#", List.of(Rep.INT, Rep.VOID), List.of(Rep.UNLIFTED)));
    ok("refuse-write-addr", !admits("writeTVar#", List.of(Rep.UNLIFTED, Rep.ADDR, Rep.VOID), List.of()));
    ok("refuse-read-int-result", !admits("readTVar#", List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.INT)));
    ok("refuse-readIO-float-result", !admits("readTVarIO#", List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.FLOAT)));
    Object payload = new Object();
    TVar tv = Stm.newTVar(payload);
    ok("tvar-readIO", Stm.readTVarIO(tv) == payload);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    Object v2 = new Object();
    Stm.Result<Object> r = Stm.atomicallyValue(f, new java.util.ArrayList<>(), txn -> {
      Object cur = txn.read(tv); txn.write(tv, v2); return cur; });
    ok("tvar-atomically", r.outcome == StmTxn.Outcome.COMMITTED && r.value == payload
        && Stm.readTVarIO(tv) == v2);
    ok("retry-outside", Stm.retry(f) == Abi.FAULT
        && String.valueOf(f.faultMessage()).contains("retry# outside atomically#"));
    ok("read-outside", throwsType(() -> Stm.readTVar(f, tv), IllegalStateException.class));
    ok("write-outside", throwsType(() -> Stm.writeTVar(f, tv, v2), IllegalStateException.class));
    ok("new-null-refused", throwsType(() -> Stm.newTVar(null), NullPointerException.class));
    ok("write-null-refused", throwsType(() -> Stm.atomicallyValue(f, new java.util.ArrayList<>(), txn -> {
            f.currentTxn = txn;
            try { Stm.writeTVar(f, tv, null); } finally { f.currentTxn = null; }
            return null; }), NullPointerException.class));
    ok("readIO-null-refused", throwsType(() -> Stm.readTVarIO(null), NullPointerException.class));
    System.out.println("PROBE-OK");
  }
}
'''


def _run_probe(test: unittest.TestCase) -> str:
    if not (COMP_CLASSES / "ghcjvm" / "compiler" / "Admission.class").is_file():
        test.skipTest("built compiler classes unavailable (.build/jvm/compiler)")
    with tempfile.TemporaryDirectory(prefix="w266-") as td:
        pkg = Path(td) / "ghcjvm" / "rts"; pkg.mkdir(parents=True)
        src = pkg / "W266Probe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([src, COMP_SRC / "Admission.java", COMP_SRC / "Codegen.java",
                                RTS_SRC / "Stm.java", RTS_SRC / "TVar.java"],
                               classpath=[COMP_CLASSES, RTS_CLASSES])
        cp = str(classes) + os.pathsep + str(COMP_CLASSES) + os.pathsep + str(RTS_CLASSES)
        proc = subprocess.run([shutil.which("java") or "java", "-Xverify:all", "-cp", cp,
                               "ghcjvm.rts.W266Probe"], capture_output=True, text=True,
                              timeout=300, cwd=str(ROOT))
        test.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        return proc.stdout


class RegressionTests(unittest.TestCase):
    def test_unlifted_tvar_regression(self) -> None:
        out = _run_probe(self)
        for name in ("admit-new-unlifted", "admit-read-unlifted", "admit-write-unlifted",
                     "tvar-atomically"):
            self.assertIn("PASS " + name, out)


class PositiveTests(unittest.TestCase):
    def test_positive_tvar_stm(self) -> None:
        out = _run_probe(self)
        for name in ("admit-new-lifted", "admit-readIO-unlifted", "tvar-readIO"):
            self.assertIn("PASS " + name, out)
        self.assertIn("PROBE-OK", out)


class NegativeTests(unittest.TestCase):
    def test_negative_refusals(self) -> None:
        out = _run_probe(self)
        for name in ("refuse-new-int", "refuse-write-addr", "refuse-read-int-result",
                     "refuse-readIO-float-result", "retry-outside", "read-outside",
                     "write-outside", "new-null-refused", "write-null-refused",
                     "readIO-null-refused"):
            self.assertIn("PASS " + name, out)

    def test_hygiene(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 150)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
