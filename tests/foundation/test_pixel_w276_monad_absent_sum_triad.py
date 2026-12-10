#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w276-s1c): synthetic-monad/absent-sum direct edges.

Regression: ``isBottomArm`` ignored a zero-argument absent-sum arm, and
$jvmDirect workers had no deopt edge for Control.Monad
``unless``/``when``/``forever``/``replicateM_`` -- the scan denied them
(APP_UNKNOWN_TARGET) or the emitter refused "callee has no worker",
while Codegen minted static ``$sdirect``/``$unboxed`` sites for the
same identities and gated the synthetic unless leg on module absence
rather than binding absence. Positive: exact ghc-internal identities
are synthetic-only, saturated shapes carry the lifted lane, and a
zero-argument absent-sum constructor compiles end-to-end. Negative:
same-named user callees, wrong units, under/over-saturated shapes,
nulls, and argument-carrying absent constructors stay refused/legacy.
"""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMP = ROOT / "jvm/compiler/src/ghcjvm/compiler"
BUILD = ROOT / ".build/jvm"
def _bin(n):
    h = os.environ.get("JAVA_HOME", "")
    c = Path(h) / "bin" / n if h else None
    return str(c) if c and c.is_file() else shutil.which(n)
def _built():
    return all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator"))
def I(name, mod=None, unit=None, o=None):
    d = {"entity": "binding", "name": name, "ns": "v"}
    d.update({k: v for k, v in (("module", mod), ("unit", unit), ("ord", o)) if v is not None})
    return d
def _doc(mod, body):
    b = {"id": I("entry", mod, "main"), "reps": ["lifted"], "exported": True}
    clos = {"args": [{"id": I("s0", o=0), "reps": []}], "body": body, "ccs": "dont-care",
            "free": [], "kind": "closure", "type_reps": ["lifted"], "update": "reentrant"}
    return {"bindings": [{"binds": [{"binder": b, "rhs": clos}], "kind": "bind", "rec": False}],
      "constructors": [], "externals": [], "format": "jstg",
      "interface": {"hash": "a" * 32, "imports": []}, "module": {"name": mod, "unit": "main"},
      "opt": "-O0", "opt_flags": [], "producer": {"frontend": "w276", "ghc": "9.14"},
      "profile": {"jstg_abi": "jstg-2.0-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14",
        "source_profile": "stable-ghc-9.14", "word_bits": 64}, "requires": [], "tycons": [], "version": "2.0-draft"}
def _c(name, mod, unit): return {"entity": "constructor", "module": mod, "name": name, "ns": "d", "unit": unit}
PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.nio.file.Path;
import java.util.List;
public final class W276Probe {
  static Ident gid(String unit, String mod, String name) {
    return new Ident("k:" + mod + "." + name, "binding", unit, mod, "v", name, null, -1);
  }
  static Ident uid(String unit, String mod, String name) {
    return new Ident("k:" + mod + "." + name, "binding", unit, mod, "v", name, null, 0);
  }
  static App app(Ident f, int n) {
    java.util.List<Arg> a = new java.util.ArrayList<>();
    for (int i = 0; i < n; i++) a.add(new VarArg(uid("main", "M", "x" + i)));
    return new App(f, a);
  }
  static boolean arm(Ident f, int n) {
    try { return JvmDirectWorkerLowering.isBottomArm(new Alt("data", uid("main", "M", "C"), null, List.of(), app(f, n))); }
    catch (Throwable t) { return false; }
  }
  public static void main(String[] a) throws Exception {
    String cm = "GHC.Internal.Control.Monad", pm = "GHC.Internal.Prim.Panic";
    for (String n : new String[] {"unless", "when", "forever", "replicateM_"}) {
      System.out.println("p-monad-" + n + " " + JvmDirectWorkerLowering.isMonadSyntheticCall(gid("ghc-internal", cm, n)));
      System.out.println("r-user-" + n + " " + JvmDirectWorkerLowering.isMonadSyntheticCall(gid("main", "My.Monad", n)));
      System.out.println("r-unit-" + n + " " + JvmDirectWorkerLowering.isMonadSyntheticCall(gid("base", cm, n)));
      System.out.println("r-local-" + n + " " + JvmDirectWorkerLowering.isMonadSyntheticCall(uid("ghc-internal", cm, n)));
    }
    System.out.println("r-null " + JvmDirectWorkerLowering.isMonadSyntheticCall(null));
    System.out.println("p-app-unless3 " + JvmDirectWorkerLowering.isSyntheticMonadApp(app(gid("ghc-internal", cm, "unless"), 3)));
    System.out.println("r-app-unless2 " + JvmDirectWorkerLowering.isSyntheticMonadApp(app(gid("ghc-internal", cm, "unless"), 2)));
    System.out.println("p-app-forever2 " + JvmDirectWorkerLowering.isSyntheticMonadApp(app(gid("ghc-internal", cm, "forever"), 2)));
    System.out.println("r-app-forever3 " + JvmDirectWorkerLowering.isSyntheticMonadApp(app(gid("ghc-internal", cm, "forever"), 3)));
    System.out.println("p-app-replicate3 " + JvmDirectWorkerLowering.isSyntheticMonadApp(app(gid("ghc-internal", cm, "replicateM_"), 3)));
    System.out.println("r-app-user " + JvmDirectWorkerLowering.isSyntheticMonadApp(app(gid("main", "My.Monad", "unless"), 3)));
    System.out.println("p-arm-absent " + arm(gid("ghc-internal", pm, "absentSumFieldError"), 0));
    System.out.println("r-arm-absent-arg " + arm(gid("ghc-internal", pm, "absentSumFieldError"), 1));
    System.out.println("p-arm-divzero " + arm(gid("ghc-internal", "GHC.Internal.Real", "divZeroError"), 0));
    System.out.println("r-arm-normal " + arm(gid("main", "M", "foo"), 0));
    System.out.println("p-absent-name " + JvmDirectWorkerLowering.isAbsentSumCall(gid("main", "Main", "absentSumFieldError")));
    System.out.println("r-absent-other " + JvmDirectWorkerLowering.isAbsentSumCall(gid("main", "Main", "somethingElse")));
    for (String p : a[0].split(",")) {
      String tag = Path.of(p).getFileName().toString();
      try { Main.compile(List.of(Path.of(p))); System.out.println("OK " + tag); }
      catch (Throwable t) { System.out.println("REFUSED " + tag + " " + t.getMessage()); }
    }
  }
}
'''
EXPECT = {"r-null": "false", "p-app-unless3": "true", "r-app-unless2": "false",
  "p-app-forever2": "true", "r-app-forever3": "false", "p-app-replicate3": "true",
  "r-app-user": "false", "p-arm-absent": "true", "r-arm-absent-arg": "false",
  "p-arm-divzero": "true", "r-arm-normal": "false", "p-absent-name": "true", "r-absent-other": "false"}
for _n in ("unless", "when", "forever", "replicateM_"):
    EXPECT["p-monad-" + _n] = "true"
    EXPECT["r-user-" + _n] = EXPECT["r-unit-" + _n] = EXPECT["r-local-" + _n] = "false"
class W276Tests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _built() or not _bin("java") or not _bin("javac"):
            raise unittest.SkipTest("no built modules/JDK here")
        cls.td = tempfile.TemporaryDirectory()
        td = Path(cls.td.name)
        abs0 = _doc("W276Mod", {"arg_reps": [], "args": [],
            "con": _c("absentSumFieldError", "GHC.Internal.Prim.Panic", "ghc-internal"), "e": "con"})
        bad = _doc("W276Bad", {"arg_reps": [], "args": [],
            "con": _c("absentSumFieldError", "GHC.Internal.Prim.Panic", "other"), "e": "con"})
        docs = []
        for name, d in (("absentcon", abs0), ("badunit", bad)):
            p = td / f"{name}.jstg.json"; p.write_text(json.dumps(d, separators=(",", ":"), sort_keys=True), encoding="utf-8"); docs.append(str(p))
        src = td / "ghcjvm/compiler"; src.mkdir(parents=True)
        (src / "W276Probe.java").write_text(PROBE, encoding="utf-8")
        deps = [BUILD / m for m in ("compiler", "rts", "validator")]
        fresh = cached_javac([COMP / "Admission.java", COMP / "Codegen.java",
            COMP / "JvmDirectWorkerLowering.java", src / "W276Probe.java"],
            classpath=deps, extra_flags=("-nowarn",), timeout_s=600)
        cls.cp = os.pathsep.join(str(p) for p in [fresh] + deps)
        cls.docs = ",".join(docs)
    @classmethod
    def tearDownClass(cls): cls.td.cleanup()
    def _run(self):
        p = subprocess.run([_bin("java"), "-Xverify:all", "-cp", self.cp,
            "ghcjvm.compiler.W276Probe", self.docs],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-1500:])
        return p.stdout + p.stderr
    def test_triad_legs(self):
        out = self._run()
        got = dict(line.split(" ", 1) for line in out.splitlines() if " " in line)
        for k, want in EXPECT.items():
            self.assertEqual(got.get(k), want, f"{k}: want {want}, legs={got}")
        self.assertIn("OK absentcon.jstg.json", out, out); self.assertIn("refused", out)
    def test_source_pins(self):
        cg = (COMP / "Codegen.java").read_text(); jd = (COMP / "JvmDirectWorkerLowering.java").read_text()  # noqa
        for s in ("W276-s1c", "isSyntheticOnlyCallee(f)", "isMonadSyntheticCall"): self.assertTrue(s in cg or s in jd, s)
        self.assertIn("sameWordLane(lane, r)", jd)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
