# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 +/-/regression triad (w275-s2c): direct/selector lowering guards.

Regression: ``importSite`` dereferenced a null callee and minted
``ImportBootstrap`` ``$direct`` sites for exact boot identities whose
module may be absent from a partial boot package -- ``absentSumFieldError``
and Control.Monad ``unless``/``forever``/``replicateM_`` -- bypassing
Codegen's inline synthetic legs with an unresolvable bootstrap.
``SelectorThunkLowering.match`` trusted a descriptor's field count only,
so a lane-kind mismatch projected the wrong lane, and it matched a
selector over the absent-sum bottom. Fix: both fail closed to the legacy
path for those identities; ``match`` refuses rep-kind mismatches and
absent-sum targets. Positive: ordinary/user callees still mint sites and
sound selectors still match. Negative: the exact identities, null callee,
mismatches, and absent-sum target refuse cleanly (null/empty, no throw).
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402

REPO = Path(__file__).resolve().parents[2]
BUILD = REPO / ".build" / "jvm"
COMPILER_SRC = REPO / "jvm/compiler/src/ghcjvm/compiler"

PROBE = r"""
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.lang.constant.MethodTypeDesc;
import java.util.List;
import java.util.Map;
public final class W275Probe {
  private W275Probe() {}
  static Ident gid(String unit, String mod, String name) {
    return new Ident("k:" + mod + "." + name, "binding", unit, mod, "v", name, null, -1);
  }
  static Ident lid(String k) { return new Ident(k, "value", null, null, "var", k, null, 0); }
  static Binder binder(String k, Rep r) { return new Binder(lid(k), List.of(r), false); }
  static String site(Ident c, MethodTypeDesc mt) {
    try { return ImportDirectLowering.importSite(null, c, 1, mt) == null ? "null" : "site"; }
    catch (Throwable t) { return "THROW:" + t.getClass().getSimpleName(); }
  }
  static String usite(Ident c, MethodTypeDesc mt) {
    try { return ImportDirectLowering.importSiteUnboxed(null, c, 1, mt) == null ? "null" : "site"; }
    catch (Throwable t) { return "THROW:" + t.getClass().getSimpleName(); }
  }
  static String sel(Ident tgt, List<Binder> bs, String proj, Map<String, Constructor> ct) {
    try {
      Alt alt = new Alt("data", lid("Pair"), null, bs, new App(lid(proj), List.of()));
      Expr body = new CaseE(new App(tgt, List.of()), null, null, List.of(alt));
      Bind b = new Bind(binder("sel", Rep.LIFTED),
          new Closure("updatable", "none", List.of(tgt), List.of(), body, null, false));
      var o = SelectorThunkLowering.match(b, ct);
      return o.isPresent() ? "present:" + o.get().fieldRefIndex() : "empty";
    } catch (Throwable t) { return "THROW:" + t.getClass().getSimpleName(); }
  }
  static Constructor ctor(List<Rep> reps) {
    return new Constructor(lid("Pair"), lid("PairTy"), 0, reps.size(), reps, null);
  }
  public static void main(String[] a) {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "true");
    var mt = MethodTypeDesc.ofDescriptor("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Ljava/lang/Object;");
    var umt = MethodTypeDesc.ofDescriptor("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/UnboxedRet$Pair;");
    String cm = "GHC.Internal.Control.Monad";
    System.out.println("r-null-callee " + site(null, mt));
    System.out.println("r-unless " + site(gid("ghc-internal", cm, "unless"), mt));
    System.out.println("r-forever " + site(gid("ghc-internal", cm, "forever"), mt));
    System.out.println("r-replicate " + site(gid("ghc-internal", cm, "replicateM_"), mt));
    System.out.println("r-absent " + site(gid("ghc-internal", "GHC.Internal.Prim.Panic", "absentSumFieldError"), mt));
    System.out.println("r-unboxed-unless " + usite(gid("ghc-internal", cm, "unless"), umt));
    System.out.println("p-normal " + site(gid("main", "Lib", "foo"), mt));
    System.out.println("p-user-unless " + site(gid("ghc-internal", "My.Monad", "unless"), mt));
    System.out.println("p-other-unit " + site(gid("base", cm, "unless"), mt));
    var bs = List.of(binder("a", Rep.LIFTED), binder("b", Rep.LIFTED));
    var good = Map.of(lid("Pair").key(), ctor(List.of(Rep.LIFTED, Rep.LIFTED)));
    var bad = Map.of(lid("Pair").key(), ctor(List.of(Rep.WORD, Rep.LIFTED)));
    System.out.println("p-selector " + sel(lid("tgt"), bs, "b", good));
    System.out.println("p-selector-nodesc " + sel(lid("tgt"), bs, "b", Map.of()));
    System.out.println("r-desc-mismatch " + sel(lid("tgt"), bs, "b", bad));
    var bs2 = List.of(binder("a", Rep.LIFTED), binder("w", Rep.WORD));
    var bad2 = Map.of(lid("Pair").key(), ctor(List.of(Rep.WORD, Rep.LIFTED)));
    System.out.println("r-desc-mismatch2 " + sel(lid("tgt"), bs2, "a", bad2));
    System.out.println("r-absent-target " + sel(gid("ghc-internal", "GHC.Internal.Prim.Panic", "absentSumFieldError"), bs, "a", Map.of()));
  }
}
"""

EXPECTED = {
    "r-null-callee": "null", "r-unless": "null", "r-forever": "null",
    "r-replicate": "null", "r-absent": "null", "r-unboxed-unless": "null",
    "p-normal": "site", "p-user-unless": "site", "p-other-unit": "site",
    "p-selector": "present:1", "p-selector-nodesc": "present:1",
    "r-desc-mismatch": "empty", "r-desc-mismatch2": "empty", "r-absent-target": "empty",
}


class W275DirectSelectorTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not shutil.which("javac") or not (BUILD / "compiler").is_dir() \
                or not (BUILD / "rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
        cls.src = COMPILER_SRC / "ImportDirectLowering.java"; cls.sel = COMPILER_SRC / "SelectorThunkLowering.java"

    def _run_probe(self) -> dict[str, str]:
        with tempfile.TemporaryDirectory(prefix="w275-", dir="/tmp") as td:
            src = Path(td) / "W275Probe.java"
            src.write_text(PROBE, encoding="utf-8")
            cp = [str(BUILD / "compiler"), str(BUILD / "rts")]
            classes = cached_javac([src], classpath=cp)
            env = {k: v for k, v in os.environ.items()
                   if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run(
                [shutil.which("java"), "-cp", os.pathsep.join([str(classes)] + cp),
                 "ghcjvm.compiler.W275Probe"],
                capture_output=True, text=True, timeout=120, env=env, check=False)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:])
        return dict(line.split(" ", 1) for line in out.stdout.splitlines() if " " in line)

    def test_triad_legs(self) -> None:
        got = self._run_probe()
        for key, want in EXPECTED.items():
            self.assertEqual(got.get(key), want, f"{key}: want {want}, legs={got}")

    def test_regression_guards_present(self) -> None:
        imp = self.src.read_text(encoding="utf-8")
        sel = self.sel.read_text(encoding="utf-8")
        for marker in ("isSyntheticOnlyCallee", "replicateM_"):
            self.assertIn(marker, imp)
        for marker in ("descriptor reps disagree", "isAbsentSumBottom"):
            self.assertIn(marker, sel)


if __name__ == "__main__":
    unittest.main()
