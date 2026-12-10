#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w273-s2e): unboxed-sum tag lanes + UnalignedAddrPrimOps.
Regression: unarised sums carry a Word# tag formal with Int# tag literals
(and Int# case binders over Word# results), so exact rep equality threw
Inconsistent on unboxedsums3/6/9/11; UnalignedAddrPrimOps offset lanes cross
INT/WORD identically. Positive: sumtag/sumret/unaligned compile+verify.
Negative: INT into FLOAT/INT8 still Inconsistent; FLOAT value primop refuses.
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
def C(n): return {"entity": "constructor", "module": "W273X", "name": n, "ns": "d", "unit": "main"}
def doc(mod, binds, cons=()):
    tc = {"entity": "tycon", "module": "W273X", "name": "T#", "ns": "t", "unit": "main"}
    cs = [{"field_reps": [], "id": C(n), "rep_arity": 1, "tag": 1, "tycon": tc, "unboxed": "tuple"} for n in cons]
    tcs = [{"constructors": [{"id": C(n), "tag": 1} for n in cons], "id": tc}] if cons else []
    ext = [{"arity": 0, "details": "other", "id": I("void#", "GHC.Internal.Prim", "ghc-internal"), "lf": "absent", "reps": []}]
    return {"bindings": binds, "constructors": cs, "externals": ext, "format": "jstg",
      "interface": {"hash": "a" * 32, "imports": []}, "module": {"name": mod, "unit": "main"},
      "opt": "-O0", "opt_flags": [], "producer": {"frontend": "w273", "ghc": "9.14"},
      "profile": {"jstg_abi": "jstg-2.0-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14",
        "source_profile": "stable-ghc-9.14", "word_bits": 64},
      "requires": [], "tycons": tcs, "version": "2.0-draft"}
def clos(args, body, tr=None):
    return {"args": args, "body": body, "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": tr or ["lifted"], "update": "reentrant"}
def bind1(b, rhs): return [{"binds": [{"binder": b, "rhs": rhs}], "kind": "bind", "rec": False}]
def var(i): return {"var": i}
def val(i): return {"args": [], "e": "app", "fun": i}
def app(f, a): return {"args": a, "e": "app", "fun": f}
def lit(t, v): return {"lit": {"l": "number", "type": t, "value": v}}
def litexpr(t, v): return {"e": "lit", "lit": {"l": "number", "type": t, "value": v}}
def case(b, s, at, alts): return {"alt_type": at, "alts": alts, "binder": b, "e": "case", "scrut": s}
def alt(cn, bs, rhs): return {"binders": bs, "con": cn, "rhs": rhs}
def op(n, a, r): return {"args": a, "e": "op", "op": {"k": "primop", "name": n}, "result_reps": r}
VOID = I("void#", "GHC.Internal.Prim", "ghc-internal")
POLY, MULTI1, MULTI2 = {"t": "poly"}, {"arity": 1, "t": "multi"}, {"arity": 2, "t": "multi"}
def _sum_doc(mod, formal, ret, binder_reps, arg):
    fn = I("fn", mod, "main"); us = I("us", o=0)
    body = case(B(I("d", o=0), [ret]), app(fn, [var(us)]), POLY, [alt({"c": "default"}, [], val(I("d", o=0)))])
    callee = bind1(B(fn, ["lifted"], True), clos([B(us, [formal])], body, [ret]))
    caller = bind1(B(I("entry", mod, "main"), ["lifted"], True), clos([B(I("x", o=0), ["lifted"])],
        case(B(I("r", o=0), binder_reps), app(fn, [arg]), POLY, [alt({"c": "default"}, [], litexpr("int", "0"))])))
    return doc(mod, callee + caller)
def _docs(td):
    arr, off, v = I("arr", o=0), I("off", o=0), I("v", o=0)
    data = lambda: {"c": "data", "con": C("MkSolo#")}  # noqa: E731
    rd = case(B(I("t2", o=0), ["addr"]),
              op("readWord8OffAddrAsStablePtr#", [var(arr), var(off), var(VOID)], ["addr"]), MULTI2,
              [alt(data(), [B(I("s2", o=0), []), B(I("res", o=0), ["addr"])], val(I("res", o=0)))])
    wr = case(B(I("t1", o=0), []),
              op("writeWord8OffAddrAsAddr#", [var(arr), var(off), var(v), var(VOID)], []), MULTI1,
              [alt(data(), [B(I("s1", o=0), [])], rd)])
    unal = doc("W273Unal", bind1(B(I("entry", "W273Unal", "main"), ["lifted"], True),
        clos([B(arr, ["addr"]), B(off, ["word"]), B(v, ["addr"]), B(I("s", o=0), [])], wr, ["addr"])),
        cons=["MkSolo#"])
    bad = case(B(I("t1", o=0), []),
               op("writeWord8OffAddrAsInt64#",
                  [var(arr), var(I("i", o=0)), var(I("f", o=0)), var(VOID)], []), MULTI1,
               [alt(data(), [B(I("s1", o=0), [])], val(arr))])
    badwr = doc("W273BadWr", bind1(B(I("entry", "W273BadWr", "main"), ["lifted"], True),
        clos([B(arr, ["addr"]), B(I("i", o=0), ["int"]), B(I("f", o=0), ["float"]),
              B(I("s", o=0), [])], bad, ["addr"])), cons=["MkSolo#"])
    out = {"sumtag": _sum_doc("W273Sum", "word", "int", ["int"], lit("int", "2")),
      "sumret": _sum_doc("W273Ret", "lifted", "word", ["int"], var(I("x", o=0))),
      "unaligned": unal,
      "negfloat": _sum_doc("W273NegF", "float", "int", ["int"], lit("int", "2")),
      "negint8": _sum_doc("W273Neg8", "int8", "int", ["int"], lit("int", "2")),
      "negprim": badwr}
    paths = {}
    for name, d in out.items():
        p = td / f"{name}.jstg.json"; p.write_text(json.dumps(d, separators=(",", ":"), sort_keys=True), encoding="utf-8"); paths[name] = p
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
    def tearDownClass(cls): cls.td.cleanup()
    def _run(self, name):
        p = subprocess.run([_bin("java"), "-Xverify:all", "-cp", self.cp,
            "ghcjvm.compiler.W273Probe", str(self.docs[name]), name],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        return p.stdout + p.stderr
    def test_positive_int_word_tag_and_unaligned(self):
        for n in ("sumtag", "sumret", "unaligned"):
            out = self._run(n)
            self.assertIn(f"OK {n}", out, out)
            self.assertNotIn("Inconsistent", out, out)
            self.assertNotIn("refused", out, out)
    def test_negative_still_refused(self):
        for n, want in (("negfloat", "[float]"), ("negint8", "[int8]")):
            out = self._run(n)
            self.assertIn("passes representations [int], and the binding takes " + want, out)
        out = self._run("negprim")
        self.assertIn("OK negprim", out, out)
        self.assertIn("writeWord8OffAddrAsInt64# argument 2 expects INT64, got [FLOAT]", out)
    def test_source_pins(self):
        adm = (COMP / "Admission.java").read_text()
        for s in ("sameWordLane", "W273-s2e"):
            self.assertIn(s, adm)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
