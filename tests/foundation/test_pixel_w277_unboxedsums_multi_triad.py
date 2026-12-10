#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w277-s1b): unboxed-sum absent slots + mixed lanes.

Regression: ``Codegen.staticVal`` emitted the synthetic absent-sum
bottom leg and fell through to the constructor-descriptor lookup, so
every sum call passing ``absentSumFieldError`` in an unused pointer
slot (unboxedsums1, GHC-internal sum reconstructions) refused with
"constructor absentSumFieldError has no descriptor" at link time;
$jvmDirect scan/emitter likewise had no lane for the value-position
bottom. Positive: mixed pointer/word/float slots, nested tags,
zero-width enum/single tags, and word2Int# strict projection compile,
link, and run. Negative: a same-named user binding stays refused.
"""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMP = ROOT / "jvm/compiler/src/ghcjvm/compiler"; BUILD = ROOT / ".build/jvm"
def _bin(n):
    h = os.environ.get("JAVA_HOME", ""); c = Path(h) / "bin" / n if h else None
    return str(c) if c and c.is_file() else shutil.which(n)
def _built(): return all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator"))
def I(name, mod=None, unit=None, o=None):
    d = {"entity": "binding", "name": name, "ns": "v"}
    d.update({k: v for k, v in (("module", mod), ("unit", unit), ("ord", o)) if v is not None}); return d
def B(i, reps, exp=False):
    b = {"id": i, "reps": reps}
    if exp: b["exported"] = True
    return b
def doc(mod, binds, ext):
    return {"bindings": binds, "constructors": [], "externals": ext, "format": "jstg",
      "interface": {"hash": "a" * 32, "imports": []}, "module": {"name": mod, "unit": "main"},
      "opt": "-O0", "opt_flags": [], "producer": {"frontend": "w277", "ghc": "9.14"},
      "profile": {"jstg_abi": "jstg-2.0-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14",
        "source_profile": "stable-ghc-9.14", "word_bits": 64}, "requires": [], "tycons": [], "version": "2.0-draft"}
def clos(args, body, tr=None, upd="reentrant"):
    return {"args": args, "body": body, "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": tr or ["lifted"], "update": upd}
def bind1(b, rhs): return [{"binds": [{"binder": b, "rhs": rhs}], "kind": "bind", "rec": False}]
def E(i): return {"args": [], "e": "app", "fun": i}
def AV(i): return {"var": i}
def lit(t, v): return {"lit": {"l": "number", "type": t, "value": v}}
def LE(t, v): return {"e": "lit", "lit": {"l": "number", "type": t, "value": v}}
def case(b, s, at, alts): return {"alt_type": at, "alts": alts, "binder": b, "e": "case", "scrut": s}
def dalt(rhs): return {"binders": [], "con": {"c": "default"}, "rhs": rhs}
def lalt(v, rhs): return {"binders": [], "con": {"c": "lit", "lit": {"l": "number", "type": "int", "value": str(v)}}, "rhs": rhs}
def op(n, a, r): return {"args": a, "e": "op", "op": {"k": "primop", "name": n}, "result_reps": r}
PW, PI, POLY = {"rep": "word", "t": "prim"}, {"rep": "int", "t": "prim"}, {"t": "poly"}
VOID = I("void#", "GHC.Internal.Prim", "ghc-internal"); N, T = I("n", o=0), I("t", o=0)
ABS = I("absentSumFieldError", "GHC.Internal.Prim.Panic", "ghc-internal")
EXT0 = [{"arity": 0, "details": "other", "id": VOID, "lf": "absent", "reps": []}]
def ext(i): return {"arity": 0, "details": "other", "id": i, "lf": "absent", "reps": ["lifted"]}
def sumdoc(mod, formals, body, mkargs, exts=EXT0):
    fn = I("fn", mod, "main")
    callee = bind1(B(fn, ["lifted"], True), clos(formals, body, ["int"]))
    ret = case(B(I("r", o=0), ["int"]), {"args": mkargs, "e": "app", "fun": fn}, POLY, [dalt(E(I("r", o=0)))])
    thunk = {"binds": [{"binder": B(T, ["lifted"]), "rhs": clos([], E(fn), ["lifted"], "single-entry")}],
             "body": ret, "e": "let", "rec": False}
    caller = bind1(B(I("entry", mod, "main"), ["lifted"], True), clos([B(N, ["int"])], thunk, ["int"]))
    return doc(mod, callee + caller, exts)
def tagcase(tagid, alts, inner=None):
    return case(B(I("tb", o=0), ["int"]), E(tagid), PW, alts)
def _docs(td):
    tag, wp, fp, ptr = B(I("tag", o=0), ["word"]), B(I("wp", o=0), ["int"]), B(I("fp", o=0), ["float"]), B(I("ptr", o=0), ["lifted"])
    b3 = tagcase(tag["id"], [dalt(LE("int", "1")), lalt(2, E(wp["id"])), lalt(3, LE("int", "3"))])
    fl = {"lit": {"l": "float", "bits": "3fc00000"}}
    docs = {"W277Absent": sumdoc("W277Absent", [tag, ptr, wp, fp], b3, [AV(N), AV(ABS), lit("int", "41"), fl], EXT0 + [ext(ABS)]),
      "W277Mixed3": sumdoc("W277Mixed3", [tag, ptr, wp, fp], b3, [AV(N), AV(T), lit("int", "41"), fl])}
    tag2 = B(I("tag2", o=0), ["word"])
    inner = tagcase(tag2["id"], [dalt(E(wp["id"])), lalt(2, LE("int", "222"))])
    bn = tagcase(tag["id"], [dalt(inner), lalt(2, LE("int", "2"))])
    docs["W277Nested"] = sumdoc("W277Nested", [tag, tag2, wp, ptr], bn, [AV(N), lit("int", "2"), lit("int", "77"), AV(T)])
    docs["W277NestedIn"] = sumdoc("W277NestedIn", [tag, tag2, wp, ptr], bn, [AV(N), lit("int", "1"), lit("int", "77"), AV(T)])
    docs["W277Enum"] = sumdoc("W277Enum", [tag], tagcase(tag["id"], [dalt(LE("int", "11")), lalt(2, LE("int", "22"))]), [AV(N)])
    docs["W277Single"] = sumdoc("W277Single", [B(I("ztag", o=0), []), wp], E(wp["id"]), [AV(VOID), AV(N)])
    ww = B(I("ww", o=0), ["word"])
    proj = case(B(I("cst", o=0), ["int"]), op("word2Int#", [AV(ww["id"])], ["int"]), PI, [dalt(E(I("cst", o=0)))])
    docs["W277Proj"] = sumdoc("W277Proj", [tag, ww], tagcase(tag["id"], [dalt(proj), lalt(2, LE("int", "2"))]), [AV(N), lit("word", "123")])
    userabs = I("absentSumFieldError", "My.Panic", "main")
    docs["W277UserAbs"] = sumdoc("W277UserAbs", [tag, ptr, wp, fp], b3, [AV(N), AV(userabs), lit("int", "41"), fl], EXT0 + [ext(userabs)])
    out = {}
    for nm, d in docs.items():
        p = td / f"{nm}.jstg.json"; p.write_text(json.dumps(d, separators=(",", ":"), sort_keys=True), encoding="utf-8"); out[nm] = p
    return out
PROBE = r'''
package ghcjvm.compiler;
import java.nio.file.*;
import java.util.*;
import java.util.zip.*;
public final class W277Probe {
  public static void main(String[] a) throws Exception {
    for (String p : a[0].split(",")) {
      String tag = Path.of(p).getFileName().toString().replace(".jstg.json", "");
      try {
        Map<String, byte[]> es = Main.compile(List.of(Path.of(p)));
        try (ZipOutputStream z = new ZipOutputStream(Files.newOutputStream(Path.of(a[1], tag + ".jar")))) {
          for (var e : es.entrySet()) { z.putNextEntry(new ZipEntry(e.getKey())); z.write(e.getValue()); z.closeEntry(); }
        }
        System.out.println("OK " + tag);
      } catch (Throwable t) { System.out.println("REFUSED " + tag + " :: " + t.getMessage()); }
    }
  }
}
'''
CASES = {"W277Absent": [(1, "1"), (2, "41"), (3, "3"), (9, "1")], "W277Mixed3": [(2, "41")],
  "W277Nested": [(1, "222"), (2, "2")], "W277NestedIn": [(1, "77")], "W277Enum": [(2, "22"), (1, "11")],
  "W277Single": [(42, "42")], "W277Proj": [(1, "123"), (2, "2")]}
class W277Tests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _built() or not _bin("java") or not _bin("javac"):
            raise unittest.SkipTest("no built modules/JDK here")
        cls.td = tempfile.TemporaryDirectory(); td = Path(cls.td.name); cls.docs = _docs(td)
        src = td / "ghcjvm/compiler"; src.mkdir(parents=True); (src / "W277Probe.java").write_text(PROBE, encoding="utf-8")
        deps = [BUILD / m for m in ("compiler", "rts", "validator")]
        fresh = cached_javac([COMP / "Admission.java", COMP / "Codegen.java",
            COMP / "JvmDirectWorkerLowering.java", src / "W277Probe.java"], classpath=deps, extra_flags=("-nowarn",), timeout_s=600)
        cls.cp = os.pathsep.join(str(p) for p in [fresh] + deps); cls.outdir = td
        p = subprocess.run([_bin("java"), "-Xverify:all", "-cp", cls.cp, "ghcjvm.compiler.W277Probe",
            ",".join(str(x) for x in cls.docs.values()), str(td)], cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        cls.compile_out = p.stdout + p.stderr
    @classmethod
    def tearDownClass(cls): cls.td.cleanup()
    def _run(self, mod, n):
        p = subprocess.run([_bin("java"), "--enable-native-access=ALL-UNNAMED", "-cp", str(BUILD / "rts"),
            "ghcjvm.rts.Main", str(self.outdir / f"{mod}.jar"), f"{mod}.entry", str(n)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        return p.returncode, p.stdout.strip(), p.stdout + p.stderr
    def test_positive_compile_link_run(self):
        for mod in CASES: self.assertIn(f"OK {mod}", self.compile_out, self.compile_out)
        self.assertNotIn("has no descriptor", self.compile_out, self.compile_out)
        for mod, cases in CASES.items():
            for n, want in cases:
                rc, got, allout = self._run(mod, n)
                self.assertEqual((rc, got), (0, want), f"{mod} n={n}: {allout}")
    def test_negative_user_absent_refused(self):
        self.assertIn("refused W277UserAbs.entry: value My.Panic.absentSumFieldError", self.compile_out, self.compile_out)
        rc, got, allout = self._run("W277UserAbs", 1); self.assertNotEqual(rc, 0, allout)
    def test_source_pins(self):
        cg = (COMP / "Codegen.java").read_text(); jd = (COMP / "JvmDirectWorkerLowering.java").read_text()
        self.assertIn("W277-s1b", cg); self.assertIn("W277-s1b", jd)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
