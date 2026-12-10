# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 +/-/regression triad (w278-s3c): selector/single-entry elision.

Regression: a strict record/tuple loop pays an updatable thunk wrapper for
a multi-constructor field selector (``case t of {A a b -> b; B c d -> d}``,
rejected by the old exactly-one-alternative shape) and a SingleEntry thunk
whose sole use is the forcing first argument of ``seq#`` (rejected as a
non-forcing call argument). Fix: ``SelectorThunkLowering.match`` admits
multi-data-alternative selectors only when every alternative projects a
reference field at the same ref index, all descriptors are present, share
one tycon with identical field reps, and the alternatives exhaust that
tycon; ``SingleEntryThunkLowering`` treats ``seq#`` arg 0 outside
constructors/closures as a forcing use. Positive: exhaustive same-index
multi-selectors and single ``seq#``/scrutinee uses stay eligible.
Negative: differing index/kind, missing descriptors, non-exhaustive tycon,
``seq#`` arg 1, double use, constructor/closure escape all refuse.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
REPO = Path(__file__).resolve().parents[2]
BUILD = REPO / ".build" / "jvm"
PROBE = r"""
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.List; import java.util.Map;
public final class W278Probe {
  private W278Probe() {}
  static Ident id(String k) { return new Ident(k, "value", null, null, "var", k, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static Constructor ctor(String c, String ty, List<Rep> rs) {
    return new Constructor(id(c), id(ty), 0, rs.size(), rs, null); }
  static Alt alt(String c, List<Binder> bs, String p) {
    return new Alt("data", id(c), null, bs, new App(id(p), List.of())); }
  static String sel(List<Alt> alts, Map<String, Constructor> ct) {
    try {
      Expr body = new CaseE(new App(id("tgt"), List.of()), null, null, alts);
      Bind bind = new Bind(b("sel", Rep.LIFTED),
          new Closure("updatable", "none", List.of(id("tgt")), List.of(), body, null, false));
      var o = SelectorThunkLowering.match(bind, ct);
      return o.isPresent() ? "present:" + o.get().fieldRefIndex() : "empty";
    } catch (Throwable t) { return "THROW:" + t.getClass().getSimpleName(); } }
  static Lit one() { return new Lit("number", "int", "1", null, null, null, null, null); }
  static String se(Expr body) {
    try {
      Bind xb = new Bind(b("x", Rep.LIFTED),
          new Closure("single-entry", "none", List.of(), List.of(), new App(id("k"), List.of()), null, false));
      return "" + SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(xb), body), xb);
    } catch (Throwable t) { return "THROW:" + t.getClass().getSimpleName(); } }
  static OpE seq(String a1, String a2) {
    return new OpE(new Op("primop", "seq#", null, null, null, null, null),
        List.of(new VarArg(id(a1)), new VarArg(id(a2))), List.of(Rep.LIFTED), null); }
  public static void main(String[] a) {
    var bs = List.of(b("a", Rep.LIFTED), b("b", Rep.LIFTED));
    var bs2 = List.of(b("c", Rep.LIFTED), b("d", Rep.LIFTED));
    var both = Map.of("A", ctor("A", "Rec", List.of(Rep.LIFTED, Rep.LIFTED)),
                      "B", ctor("B", "Rec", List.of(Rep.LIFTED, Rep.LIFTED)));
    System.out.println("p-multi " + sel(List.of(alt("A", bs, "b"), alt("B", bs2, "d")), both));
    System.out.println("p-single " + sel(List.of(alt("A", bs, "b")), Map.of("A", ctor("A", "Rec", List.of(Rep.LIFTED, Rep.LIFTED)))));
    System.out.println("r-diffidx " + sel(List.of(alt("A", bs, "b"), alt("B", bs2, "c")), both));
    System.out.println("r-nodesc " + sel(List.of(alt("A", bs, "b"), alt("B", bs2, "d")), Map.of()));
    var extra = Map.of("A", ctor("A", "Rec", List.of(Rep.LIFTED, Rep.LIFTED)),
        "B", ctor("B", "Rec", List.of(Rep.LIFTED, Rep.LIFTED)), "C", ctor("C", "Rec", List.of(Rep.LIFTED, Rep.LIFTED)));
    System.out.println("r-nonexh " + sel(List.of(alt("A", bs, "b"), alt("B", bs2, "d")), extra));
    var bsW = List.of(b("c", Rep.WORD), b("d", Rep.LIFTED), b("e", Rep.LIFTED));
    var bad = Map.of("A", ctor("A", "Rec", List.of(Rep.LIFTED, Rep.LIFTED)),
        "B", ctor("B", "Rec", List.of(Rep.WORD, Rep.LIFTED, Rep.LIFTED)));
    System.out.println("r-kind " + sel(List.of(alt("A", bs, "b"), alt("B", bsW, "e")), bad));
    System.out.println("p-seq " + se(seq("x", "y")));
    System.out.println("p-scrut " + se(new CaseE(new TickE("scc", new App(id("x"), List.of())), null, null,
        List.of(new Alt("default", null, null, List.of(), new LitE(one()))))));
    System.out.println("r-seq-arg1 " + se(seq("y", "x")));
    System.out.println("r-seq-twice " + se(seq("x", "x")));
    System.out.println("r-con " + se(new ConE(id("Pair"), List.of(new VarArg(id("x"))), List.of(List.of(Rep.LIFTED)))));
    var sib = new Bind(b("s", Rep.LIFTED), new Closure("updatable", "none", List.of(id("x")), List.of(), seq("x", "y"), null, false));
    System.out.println("r-closure " + se(new LetE(false, false, List.of(sib), new App(id("y"), List.of()))));
  }
}
"""
EXPECTED = {"p-multi": "present:1", "p-single": "present:1", "r-diffidx": "empty",
    "r-nodesc": "empty", "r-nonexh": "empty", "r-kind": "empty", "p-seq": "true",
    "p-scrut": "true", "r-seq-arg1": "false", "r-seq-twice": "false",
    "r-con": "false", "r-closure": "false"}

class W278SelectorSingleEntryTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not shutil.which("javac") or not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")

    def test_triad_legs(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w278s3c-", dir="/tmp") as td:
            src = Path(td) / "W278Probe.java"; src.write_text(PROBE, encoding="utf-8")
            cp = [str(BUILD / "compiler"), str(BUILD / "rts")]
            classes = cached_javac([src], classpath=cp)
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([shutil.which("java"), "-cp", os.pathsep.join([str(classes)] + cp),
                "ghcjvm.compiler.W278Probe"], capture_output=True, text=True, timeout=120, env=env, check=False)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:])
        got = dict(line.split(" ", 1) for line in out.stdout.splitlines() if " " in line)
        for key, want in EXPECTED.items():
            self.assertEqual(got.get(key), want, f"{key}: want {want}, legs={got}")

    def test_guards_present(self) -> None:
        base = REPO / "jvm/compiler/src/ghcjvm/compiler"
        self.assertIn("exhaustive", (base / "SelectorThunkLowering.java").read_text(encoding="utf-8"))
        self.assertIn('"seq#"', (base / "SingleEntryThunkLowering.java").read_text(encoding="utf-8"))

if __name__ == "__main__":
    unittest.main()
