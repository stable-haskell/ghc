#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w277-s1c): StablePtr#/Weak# carrier pointer lanes.
Regression: carrier positions refused the other pointer lane
(``makeStablePtr# result 1 expects ADDR, got UNLIFTED``; ``deRefWeak#
argument 0 expects UNLIFTED, got [ADDR]``), so UnliftedStablePtr /
UnliftedWeakPtr pixel cases died bad-exit-3. Fix: Admission admits
ADDR<->UNLIFTED at carrier slots only (Note [W277-s1c carrier pointer
lanes]); Codegen backstops the same lanes by name. Positive: unlifted
payload round-trips through stable pointers and weak pointers run.
Negative: word/int carriers and int weak values still refuse."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMP = ROOT / "jvm/compiler/src/ghcjvm/compiler"; BUILD = ROOT / ".build/jvm"
def _bin(n):
    c = Path(os.environ.get("JAVA_HOME", "")) / "bin" / n
    return str(c) if c.is_file() else shutil.which(n)
def _built(): return all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator"))
def I(name, mod=None, unit=None, o=None):
    d = {"entity": "binding", "name": name, "ns": "v"}
    d.update({k: v for k, v in (("module", mod), ("unit", unit), ("ord", o)) if v is not None}); return d
def B(i, reps, exp=False): return {"id": i, "reps": reps, **({"exported": True} if exp else {})}
def C(n): return {"entity": "constructor", "module": "W277X", "name": n, "ns": "d", "unit": "main"}
def doc(binds):
    tc = {"entity": "tycon", "module": "W277X", "name": "T#", "ns": "t", "unit": "main"}
    cs = [{"field_reps": [], "id": C("MkSolo#"), "rep_arity": 1, "tag": 1, "tycon": tc, "unboxed": "tuple"}]; tb = {"entity": "tycon", "module": "W277X", "name": "W277Box", "ns": "t", "unit": "main"}; cs.append({"field_reps": [], "id": C("MkBox"), "rep_arity": 0, "tag": 1, "tycon": tb})
    ext = [{"arity": 0, "details": "other", "id": I("void#", "GHC.Internal.Prim", "ghc-internal"), "lf": "absent", "reps": []}]
    return {"bindings": binds, "constructors": cs, "externals": ext, "format": "jstg",
      "interface": {"hash": "a" * 32, "imports": []}, "module": {"name": "Main", "unit": "main"},
      "opt": "-O0", "opt_flags": [], "producer": {"frontend": "w277", "ghc": "9.14"},
      "profile": {"jstg_abi": "jstg-2.0-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14",
        "source_profile": "stable-ghc-9.14", "word_bits": 64}, "requires": [],
      "tycons": [{"constructors": [{"id": C("MkSolo#"), "tag": 1}], "id": tc}, {"constructors": [{"id": C("MkBox"), "tag": 1}], "id": tb}], "version": "2.0-draft"}
def clos(args, body, tr, upd="reentrant"): return {"args": args, "body": body, "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": tr, "update": upd}
def bind1(b, rhs): return [{"binds": [{"binder": b, "rhs": rhs}], "kind": "bind", "rec": False}]
def var(i): return {"var": i}
def appE(i): return {"args": [], "e": "app", "fun": i}
def litI(v): return {"e": "lit", "lit": {"l": "number", "type": "int", "value": v}}
def case(b, s, at, alts): return {"alt_type": at, "alts": alts, "binder": b, "e": "case", "scrut": s}
def op(n, a, r): return {"args": a, "e": "op", "op": {"k": "primop", "name": n}, "result_reps": r}
def bnd(name, reps, o): return B(I(name, o=o), reps)
VOID = I("void#", "GHC.Internal.Prim", "ghc-internal")
def multi(opn, args, results, rhs, o):
    bs = [bnd("s", [], o)] + [bnd(f"r{i}", [r], o + 1 + i) for i, r in enumerate(results)]
    alt = {"binders": bs, "con": {"c": "data", "con": C("MkSolo#")}, "rhs": rhs}
    return case(bnd("t", [], o + 60), op(opn, args, results), {"arity": len(bs), "t": "multi"}, [alt])
def poly(opn, args, reps, rhs, o):
    return case(bnd("q", reps, o), op(opn, args, reps), {"t": "poly"},
                [{"binders": [], "con": {"c": "default"}, "rhs": rhs}])
def letb(binds, body): return {"binds": binds, "body": body, "e": "let", "rec": False}
def thunk(name, o): return {"binder": B(I(name, o=o), ["lifted"]), "rhs": clos([], {"arg_reps": [], "args": [], "con": C("MkBox"), "e": "con"}, ["lifted"], "single-entry")}
def entry(formals, body, extra=()): return doc(list(extra) + bind1(B(I("entry", "Main", "main"), ["lifted"], True), clos(formals, body, ["int"])))
def _docs():
    n = B(I("n", o=0), ["int"]); pay, sp, p2 = I("pay", o=0), I("r0", o=11), I("r0", o=21)
    stable = entry([n], letb([thunk("pay", 0)], multi("makeStablePtr#", [var(pay), var(VOID)], ["unlifted"], multi("deRefStablePtr#", [var(sp), var(VOID)], ["unlifted"], poly("reallyUnsafePtrEquality#", [var(pay), var(p2)], ["int"], appE(I("q", o=31)), 31), 20), 10)))
    k, v, w, flag = I("k", o=0), I("v", o=1), I("r0", o=11), I("r0", o=21)
    weakbody = multi("mkWeak#", [var(k), var(v), var(I("fin", o=2)), var(VOID)], ["addr"], multi("deRefWeak#", [var(w), var(VOID)], ["int", "lifted"], appE(flag), 20), 10)
    weak = entry([n], letb([thunk("k", 0)], letb([thunk("v", 1)], letb([{"binder": B(I("fin", o=2), ["lifted"]), "rhs": clos([B(I("fs", o=2), [])], litI("0"), ["int"])}], weakbody))))
    weaknfbody = multi("mkWeakNoFinalizer#", [var(k), var(v), var(VOID)], ["unlifted"], multi("deRefWeak#", [var(w), var(VOID)], ["int", "unlifted"], poly("reallyUnsafePtrEquality#", [var(v), var(I("r1", o=22))], ["int"], appE(I("q", o=31)), 31), 20), 10)
    weaknf = entry([n], letb([thunk("k", 0)], letb([thunk("v", 1)], weaknfbody)))
    spf = B(I("spf", o=0), ["addr"]); eq = entry([spf, B(I("sp2", o=1), ["unlifted"])],
        poly("eqStablePtr#", [var(I("spf", o=0)), var(I("sp2", o=1))], ["int"], appE(I("q", o=5)), 5))
    neg = {"NegStableIntArg": entry([B(I("spf", o=0), ["int"])],
             multi("deRefStablePtr#", [var(I("spf", o=0)), var(VOID)], ["lifted"], litI("0"), 10)),
       "NegStableIntResult": entry([B(I("u", o=0), ["unlifted"])],
             multi("makeStablePtr#", [var(I("u", o=0)), var(VOID)], ["int"], litI("0"), 10)),
       "NegWeakWordResult": entry([B(k, ["lifted"]), B(v, ["lifted"]), B(I("fin", o=2), ["lifted"])],
             multi("mkWeak#", [var(k), var(v), var(I("fin", o=2)), var(VOID)], ["word"], litI("0"), 10)),
       "NegWeakIntValue": entry([B(w, ["unlifted"])],
             multi("deRefWeak#", [var(w), var(VOID)], ["int", "int"], litI("0"), 10)),
       "NegWeakIntArg": entry([B(I("wf", o=0), ["int"])],
             multi("deRefWeak#", [var(I("wf", o=0)), var(VOID)], ["int", "lifted"], litI("0"), 10))}
    return {"StableRT": stable, "WeakRT": weak, "WeakNoFinRT": weaknf, "StableEq": eq, **neg}
PROBE = r'''
package ghcjvm.compiler;
import java.nio.file.*; import java.util.*; import java.util.zip.*;
public final class W277Probe {
  public static void main(String[] a) throws Exception {
    for (String p : a[0].split(",")) {
      String tag = Path.of(p).getFileName().toString().replace(".jstg.json", "");
      var capture = new java.io.ByteArrayOutputStream();
      java.io.PrintStream origErr = System.err; System.setErr(new java.io.PrintStream(capture, true));
      Map<String, byte[]> es;
      try { es = Main.compile(List.of(Path.of(p))); }
      catch (Throwable th) { System.setErr(origErr); System.out.println("REFUSED " + tag); continue; }
      finally { System.setErr(origErr); }
      String err = capture.toString(); if (!err.isEmpty()) System.err.print(err);
      boolean hasMain = es.keySet().stream().anyMatch(k -> k.contains("Main")) && !err.contains("refused");
      try (ZipOutputStream z = new ZipOutputStream(Files.newOutputStream(Path.of(a[1], tag + ".jar")))) {
        for (var e : es.entrySet()) { z.putNextEntry(new ZipEntry(e.getKey())); z.write(e.getValue()); z.closeEntry(); }
      }
      System.out.println((hasMain ? "OK " : "REFUSED ") + tag);
    }
  }
}
'''
RUN_OK = ("StableRT", "WeakRT", "WeakNoFinRT")
NEG = {"NegStableIntArg": "deRefStablePtr# argument 0 expects ADDR, got [INT]",
  "NegStableIntResult": "makeStablePtr# result 1 expects ADDR, got INT",
  "NegWeakWordResult": "mkWeak# result 1 expects UNLIFTED, got WORD",
  "NegWeakIntValue": "deRefWeak# result 2 expects a lifted or unlifted (boxed) value, got INT",
  "NegWeakIntArg": "deRefWeak# argument 0 expects UNLIFTED, got [INT]"}
class W277Tests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _built() or not _bin("java") or not _bin("javac"): raise unittest.SkipTest("no built modules/JDK here")
        cls.td = tempfile.TemporaryDirectory(); td = Path(cls.td.name); cls.outdir = td
        paths = {}
        for nm, d in _docs().items():
            p = td / f"{nm}.jstg.json"; p.write_text(json.dumps(d, separators=(",", ":"), sort_keys=True)); paths[nm] = p
        src = td / "ghcjvm/compiler"; src.mkdir(parents=True); (src / "W277Probe.java").write_text(PROBE)
        deps = [BUILD / m for m in ("compiler", "rts", "validator")]
        fresh = cached_javac([COMP / "Admission.java", COMP / "Codegen.java", src / "W277Probe.java"],
                             classpath=deps, extra_flags=("-nowarn",), timeout_s=600)
        pos = ",".join(str(paths[x]) for x in RUN_OK + ("StableEq",)); neg = ",".join(str(paths[x]) for x in NEG)
        cp = os.pathsep.join(str(x) for x in [fresh] + deps)
        cls.pos = subprocess.run([_bin("java"), "-Xverify:all", "-cp", cp, "ghcjvm.compiler.W277Probe", pos, str(td)],
                                 cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        cls.negout = subprocess.run([_bin("java"), "-cp", cp, "ghcjvm.compiler.W277Probe", neg, str(td)],
                                    cwd=str(ROOT), capture_output=True, text=True, timeout=600)
    @classmethod
    def tearDownClass(cls): cls.td.cleanup()
    def test_positive_compile_and_run(self):
        out = self.pos.stdout + self.pos.stderr; self.assertEqual(self.pos.returncode, 0, out)
        for tag in RUN_OK + ("StableEq",): self.assertIn(f"OK {tag}", self.pos.stdout, out)
        self.assertNotIn("refused", out, out)
        for tag in RUN_OK:
            r = subprocess.run([_bin("java"), "--enable-native-access=ALL-UNNAMED", "-cp", str(BUILD / "rts"),
                "ghcjvm.rts.Main", str(self.outdir / f"{tag}.jar"), "Main.entry", "0"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual((r.returncode, r.stdout.strip()), (0, "1"), tag + ": " + r.stdout + r.stderr)
    def test_negative_refusals(self):
        out = self.negout.stdout + self.negout.stderr
        for tag, msg in NEG.items():
            self.assertIn(f"REFUSED {tag}", self.negout.stdout, out); self.assertIn(msg, out, out)
    def test_source_pins(self):
        for f in ("Admission.java", "Codegen.java"):
            self.assertIn("W277-s1c carrier pointer lanes", (COMP / f).read_text())
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
