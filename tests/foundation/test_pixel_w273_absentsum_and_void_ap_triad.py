#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w273): absentSumFieldError in constructor position
and zero-width (stg_ap_v) arguments in unknown/surplus applications.

Regression: ``absentSumFieldError`` as a ``{"entity":"constructor",...}``
ConE/ConRhs refused with "constructor ... has no descriptor", and a
zero-width surplus/unknown application refused with "zero-width argument
in an unknown/surplus application is not lowered". Positive: zero-arg
absent constructor lowers via ``ErrorBelchOps.absentSumFieldError``;
VOID-first/middle and known-oversat VOID-surplus applications lower
through marker-only void frames. Negative: absent constructor with
arguments, wrong unit, and unknown constructors still refuse.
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
def B(i, reps, exp=False):
    b = {"id": i, "reps": reps}
    if exp: b["exported"] = True
    return b
def doc(mod, binds):
    return {"bindings": binds, "constructors": [], "externals": [], "format": "jstg",
      "interface": {"hash": "a" * 32, "imports": []}, "module": {"name": mod, "unit": "main"},
      "opt": "-O0", "opt_flags": [], "producer": {"frontend": "w273", "ghc": "9.14"},
      "profile": {"jstg_abi": "jstg-2.0-draft", "machine_model": "jvm64",
        "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14",
        "word_bits": 64}, "requires": [], "tycons": [], "version": "2.0-draft"}
def clos(args, body):
    return {"args": args, "body": body, "ccs": "dont-care", "free": [], "kind": "closure",
      "type_reps": ["lifted"], "update": "reentrant"}
def bind1(b, rhs):
    return [{"binds": [{"binder": b, "rhs": rhs}], "kind": "bind", "rec": False}]
def C(name, mod, unit):
    return {"entity": "constructor", "module": mod, "name": name, "ns": "d", "unit": unit}
ABS = C("absentSumFieldError", "GHC.Internal.Prim.Panic", "ghc-internal")
def _docs(td):
    def one(body, args=None, mod="W273Mod"):
        a = args if args is not None else [B(I("s0", o=0), [])]
        return doc(mod, bind1(B(I("entry", mod, "main"), ["lifted"], True), clos(a, body)))
    con = lambda c, args: {"arg_reps": [], "args": args, "con": c, "e": "con"}  # noqa: E731
    var = lambda i: {"var": i}  # noqa: E731
    app = lambda f, args: {"args": args, "e": "app", "fun": f}  # noqa: E731
    lit1 = {"lit": {"l": "number", "type": "int", "value": "1"}}
    v, x, f = I("v", o=0), I("x", o=1), I("f", o=2)
    vf = [B(v, []), B(x, ["lifted"]), B(f, ["lifted"])]
    wk = I("worker", "W273Over", "main")
    over = doc("W273Over", bind1(B(I("entry", "W273Over", "main"), ["lifted"], True),
        clos([B(I("s0", o=0), []), B(I("yy", o=1), ["lifted"])],
             app(wk, [var(I("yy", o=1)), var(I("s0", o=0)), var(I("yy", o=1))])))
             + bind1(B(wk, ["lifted"]), clos([B(I("aa", o=0), ["lifted"])],
             app(I("aa", o=0), []))))
    out = {
      "absentcon": one(con(ABS, [])),
      "absentconarg": one(con(ABS, [lit1])),
      "badunit": one(con(C("absentSumFieldError", "GHC.Internal.Prim.Panic", "other"), [])),
      "unknowncon": one(con(C("Nope", "W273Mod", "main"), [])),
      "voidfirst": one(app(f, [var(v), var(x)]), vf, "W273VoidFirst"),
      "voidmid": one(app(f, [var(x), var(v), var(x)]), vf, "W273VoidMid"),
      "oversatvoid": over,
    }
    paths = {}
    for name, d in out.items():
        p = td / f"W273{name}.jstg.json"
        p.write_text(json.dumps(d, separators=(",", ":"), sort_keys=True), encoding="utf-8")
        paths[name] = p
    return paths
PROBE = r'''
package ghcjvm.compiler;
import java.nio.file.Path;
public final class W273Probe {
  public static void main(String[] a) throws Exception {
    try { Main.compile(java.util.Arrays.stream(a[0].split(",")).map(Path::of).toList());
      System.out.println("OK " + a[1]); }
    catch (Throwable t) { System.out.println("REFUSED " + a[1] + " " + t.getMessage()); }
  }
}
'''
class W273Tests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _built() or not _bin("java") or not _bin("javac"):
            raise unittest.SkipTest("no built modules/JDK here")
        cls.td = tempfile.TemporaryDirectory()
        cls.docs = _docs(Path(cls.td.name))
        src = Path(cls.td.name) / "ghcjvm/compiler"; src.mkdir(parents=True)
        (src / "W273Probe.java").write_text(PROBE, encoding="utf-8")
        deps = [BUILD / m for m in ("compiler", "rts", "validator")]
        fresh = cached_javac([COMP / "Admission.java", COMP / "Codegen.java",
            src / "W273Probe.java"], classpath=deps, extra_flags=("-nowarn",), timeout_s=600)
        cls.cp = os.pathsep.join(str(p) for p in [fresh] + deps)
    @classmethod
    def tearDownClass(cls):
        cls.td.cleanup()
    def _run(self, name):
        p = subprocess.run([_bin("java"), "-Xverify:all", "-cp", self.cp,
            "ghcjvm.compiler.W273Probe", str(self.docs[name]), name],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        return p.stdout + p.stderr
    def test_positive_absent_constructor(self):
        out = self._run("absentcon")
        self.assertIn("OK absentcon", out, out); self.assertNotIn("refused", out)
    def test_positive_void_applications(self):
        for n in ("voidfirst", "voidmid", "oversatvoid"):
            out = self._run(n)
            self.assertIn(f"OK {n}", out, out)
            self.assertNotIn("zero-width argument in an unknown", out)
            self.assertNotIn("refused", out)
    def test_negative_still_refused(self):
        # Per-binding refusals compile to stubs: Main succeeds but the
        # verdict diagnostic stays on stderr (w268 probe discipline).
        for n in ("absentconarg", "badunit", "unknowncon"):
            out = self._run(n)
            self.assertIn("refused", out, n)
            self.assertNotIn("zero-width argument in an unknown", out)
    def test_source_pins(self):
        adm = (COMP / "Admission.java").read_text(); cg = (COMP / "Codegen.java").read_text()
        self.assertIn("isAbsentSumBottom", adm)
        for s in ("emitAbsentSumBottom", "pushVoidFrame", "absentSumFieldError"):
            self.assertIn(s, cg)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
