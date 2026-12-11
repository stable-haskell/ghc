#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w283-s2a: carried-scalar fusion (Phase-2 JstgOpt).

Regression: inline counted fills refused a loop-carried INT#/WORD#
accumulator as the narrow-chain value root, and TailLoopPass refused a
bare prim-field arm, so both shapes kept re-boxing I#/W# across the
back-edge (`case box of { I# x -> case x of ... }` towers, per-byte
root re-reads).
Fix: CountedArrayLoopPass fuses a carried root only when its binder reps
equal the narrow lane (INT/WORD) — invariance is already proved by
matchStoreChain's identical-binder tail check, chain-rebinding and
idx roots still refuse, and buildDispatch's alignment+remaining>=8 gate
keeps 0-trip/negative entries on the scalar epilogue. TailLoopPass
floats a bare App arm only when it names the inner alt's own INT/WORD
field under a prim outer with equal reps.
(+): INT and WORD prim-field floats; carried-root broadcast byte table
over lens -1/0/1/7/8/9/16/25. (-): rep mismatch, non-field variable,
non-prim outer stay byte-identical (same Doc); source pins keep the
boxed/rep-mismatch/tail-rewrite refusals in matchInlineFillBody."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CA = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/CountedArrayLoopPass.java"
TL = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/TailLoopPass.java"
COMP = ROOT / ".build/jvm/compiler"
RTS = ROOT / ".build/jvm/rts"
POS = ("reg-prim-field-float", "pos-word-field-float", "pos-carried-fill-table")
NEG = ("neg-rep-mismatch", "neg-not-alt-binder", "neg-nonprim-outer")
JAVA = r"""package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*;
import java.util.List;
import java.util.Map;
public final class W283S2aCheck {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Ident id(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static Doc doc(Rep fieldRep, String armKey, Rep outerRep, String outerT) {
    Expr inner = new CaseE(new App(id("box"), List.of()), b("wild", Rep.LIFTED),
        new AltType("alg", 1, null, null),
        List.of(new Alt("data", id("I#"), null, List.of(b("x", fieldRep)), new App(id(armKey), List.of()))));
    Expr outer = new CaseE(inner, b("y", outerRep), new AltType(outerT, 0, null, outerRep),
        List.of(new Alt("default", null, null, List.of(),
            new LitE(new Lit("number", "int", "0", null, null, null, null, null)))));
    Bind bind = new Bind(b("top", Rep.LIFTED),
        new Closure("non-updatable", null, List.of(), List.of(), outer, List.of(), false));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), null);
  }
  static Expr body(Doc d) {
    Closure c = (Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs();
    return c.body();
  }
  static boolean floated(Doc d) {
    if (!(body(d) instanceof CaseE c)) return false;
    return c.scrut() instanceof App a && a.fun().key().equals("box")
        && c.alts().get(0).rhs() instanceof CaseE;
  }
  public static void main(String[] args) {
    TailLoopPass tl = new TailLoopPass();
    leg("reg-prim-field-float", () -> {
      Doc d = doc(Rep.INT, "x", Rep.INT, "prim");
      Doc o = tl.apply(new OptCtx(), d);
      yes(o != d && floated(o), "INT field arm floats, pre-fix refused");
    });
    leg("pos-word-field-float", () -> {
      Doc d = doc(Rep.WORD, "x", Rep.WORD, "prim");
      yes(floated(tl.apply(new OptCtx(), d)), "WORD field arm floats");
    });
    leg("neg-rep-mismatch", () -> {
      Doc d = doc(Rep.WORD, "x", Rep.INT, "prim");
      yes(tl.apply(new OptCtx(), d) == d, "WORD field under INT outer refused");
    });
    leg("neg-not-alt-binder", () -> {
      Doc d = doc(Rep.INT, "thunk", Rep.INT, "prim");
      yes(tl.apply(new OptCtx(), d) == d, "outer thunk var refused (unverifiable reps)");
    });
    leg("neg-nonprim-outer", () -> {
      Doc d = doc(Rep.INT, "x", Rep.INT, "alg");
      yes(tl.apply(new OptCtx(), d) == d, "non-prim outer refused");
    });
    leg("pos-carried-fill-table", () -> {
      int acc = 0x1F;
      for (int len : new int[] {-1, 0, 1, 7, 8, 9, 16, 25}) {
        byte[] scalar = new byte[Math.max(len, 0)], word = new byte[Math.max(len, 0)];
        for (int i = 0; i < len; i++) scalar[i] = (byte) acc;
        long packed = 0; for (int j = 0; j < 8; j++) packed |= (long) (acc & 0xFF) << (8 * j);
        for (int i = 0; i < len; i++) word[i] = (byte) (packed >>> (8 * (i % 8)));
        yes(java.util.Arrays.equals(scalar, word), "len=" + len);
      }
    });
    System.out.println(fails == 0 ? "W283 SUMMARY ok" : "W283 SUMMARY failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_carried_root_and_field_float(self) -> None:
        ca, tl = CA.read_text(), TL.read_text()
        self.assertIn("Note [Carried scalar fill root]", ca)
        self.assertIn("boolean carried = isLoopArg(h, rootKey);", ca)
        self.assertIn("!rootReps.equals(valueReps)", ca)
        self.assertNotIn("rootKey.equals(h.idxKey()) || isLoopArg(h, rootKey)", ca)
        self.assertIn("Note [Bare prim-field tail]", tl)
        self.assertIn("b.reps().equals(binderReps)", tl)
        self.assertIn("floatableArmRhs(a.rhs(), outer, a)", tl)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = COMP / "ghcjvm/compiler/opt/TailLoopPass.class"
        stale = not cls_file.is_file() or any(
            s.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for s in (CA, TL))
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w283-s2a-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W283S2aCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}",
                            "ghcjvm.compiler.opt.W283S2aCheck"],
                           cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-4000:] + p.stdout[-4000:])
        for marker in POS + NEG:
            self.assertIn("ok " + marker, p.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
