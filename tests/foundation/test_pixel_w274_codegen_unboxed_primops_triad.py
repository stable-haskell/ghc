#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w274-s1b): 16-bit Addr lane helper descriptors.
Regression: ``emitLaneRead``/``emitLaneWrite`` invoked static ``Addr.readInt16Off*``/``writeInt16Off*`` with ``short`` descriptors (``(Object,J,J)S``/``(Object,J,J,S)V``), but the RTS helpers are long lanes (``(Object,J,J)J``/``(Object,J,J,J)V``, sign-extended like ``OffAddr16Family`` virtual twins). Lane-carried 16-bit access (recursive pointer loops in UnalignedAddrPrimOps/ArithInt16/cgrun071..080) verified yet died at runtime with ``NoSuchMethodError``. Fix: mirror ``OffAddr16Family`` (long descriptor, ``i2s``/``i2l`` on stores, no ``i2l`` on loads); dead signed-Int8 lane arm drops its zero mask. Positive (+): 32-bit lane ops already long-descriptor, pinned here. Negative (-): FLOAT value lane refuses in Admission, emits no 16-bit call.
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
def B(i, reps, exp=False): return {"id": i, "reps": reps, **({"exported": True} if exp else {})}
def C(n): return {"entity": "constructor", "module": "W274X", "name": n, "ns": "d", "unit": "main"}
def doc(mod, binds, cons=()):
    tc = {"entity": "tycon", "module": "W274X", "name": "T#", "ns": "t", "unit": "main"}
    cs = [{"field_reps": [], "id": C(n), "rep_arity": 1, "tag": 1, "tycon": tc, "unboxed": "tuple"} for n in cons]
    tcs = [{"constructors": [{"id": C(n), "tag": 1} for n in cons], "id": tc}] if cons else []
    ext = [{"arity": 0, "details": "other", "id": I("void#", "GHC.Internal.Prim", "ghc-internal"), "lf": "absent", "reps": []}]
    return {"bindings": binds, "constructors": cs, "externals": ext, "format": "jstg", "interface": {"hash": "a" * 32, "imports": []},
      "module": {"name": mod, "unit": "main"}, "opt": "-O0", "opt_flags": [], "producer": {"frontend": "w274", "ghc": "9.14"},
      "profile": {"jstg_abi": "jstg-2.0-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64},
      "requires": [], "tycons": tcs, "version": "2.0-draft"}
def clos(args, body, tr=None): return {"args": args, "body": body, "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": tr or ["lifted"], "update": "reentrant"}
def bind1(b, rhs): return [{"binds": [{"binder": b, "rhs": rhs}], "kind": "bind", "rec": False}]
def var(i): return {"var": i}
def app(f, a): return {"args": a, "e": "app", "fun": f}
def lit(t, v): return {"lit": {"l": "number", "type": t, "value": v}}
def case(b, s, at, alts): return {"alt_type": at, "alts": alts, "binder": b, "e": "case", "scrut": s}
def alt(cn, bs, rhs): return {"binders": bs, "con": cn, "rhs": rhs}
def op(n, a, r): return {"args": a, "e": "op", "op": {"k": "primop", "name": n}, "result_reps": r}
def bnd(name, reps, o): return B(I(name, o=o), reps)
VOID = I("void#", "GHC.Internal.Prim", "ghc-internal")
MULTI1, MULTI2 = {"arity": 1, "t": "multi"}, {"arity": 2, "t": "multi"}
DATA = {"c": "data", "con": C("MkSolo#")}
def _docs(td):
    P, N, V, V32 = I("p", o=0), I("n", o=1), I("v", o=2), I("v32", o=3)
    GO, USE = I("go", o=0), I("use", "Main", "main")
    W = lambda opn, val, rhs, o, s, off="0": case(bnd("t", [], o), op(opn, [var(P), lit("int", off), val, var(VOID)], []), MULTI1, [alt(DATA, [bnd("s", [], s)], rhs)])  # noqa: E731
    R = lambda opn, bn, reps, rhs, o, s, b, off="0": case(bnd("t", reps, o), op(opn, [var(P), lit("int", off), var(VOID)], reps), MULTI2, [alt(DATA, [bnd("s", [], s), bnd(bn, reps, b)], rhs)])  # noqa: E731
    plus = case(bnd("next", ["addr"], 10), op("plusAddr#", [var(P), lit("int", "2")], ["addr"]), {"t": "poly"},
                [alt({"c": "default"}, [], app(GO, [var(I("next", o=10)), var(N), var(V), var(V32)]))])
    body = R("readWord32OffAddr#", "w32", ["word32"], plus, 18, 19, 20)
    body = R("readWord8OffAddrAsWord16#", "w16", ["word16"], body, 9, 11, 12, off="1")
    body = R("readInt16OffAddr#", "r16", ["int16"], body, 8, 13, 14)
    body = W("writeInt32OffAddr#", var(V32), body, 21, 22)
    body = W("writeWord8OffAddrAsInt16#", var(V), body, 7, 15, off="1")
    body = W("writeInt16OffAddr#", var(V), body, 6, 16)
    go_cl = clos([B(P, ["addr"]), B(N, ["int"]), B(V, ["int16"]), B(V32, ["int32"])], body, ["int16"]); go_cl["free"] = [GO]
    entry_body = {"binds": [{"binder": B(GO, ["lifted"]), "rhs": go_cl}], "body": app(USE, [var(GO)]), "e": "let", "rec": True}
    entry = bind1(B(I("entry", "Main", "main"), ["lifted"], True),
                  clos([B(I("arr", o=0), ["addr"]), B(I("ev", o=1), ["int16"]), B(I("ev32", o=2), ["int32"])], entry_body, ["int16"]))
    use_td = bind1(B(USE, ["lifted"], True), clos([B(I("u", o=0), ["lifted"])], {"e": "lit", "lit": {"l": "number", "type": "int16", "value": "0"}}, ["int16"]))
    lane = doc("Main", use_td + entry, cons=["MkSolo#"])
    arr, off, f = I("arr", o=0), I("off", o=0), I("f", o=0)
    bad = case(bnd("t1", [], 6), op("writeInt16OffAddr#", [var(arr), var(off), var(f), var(VOID)], []), MULTI1, [alt(DATA, [bnd("s1", [], 7)], app(arr, []))])
    badwr = doc("Main", bind1(B(I("entry", "Main", "main"), ["lifted"], True),
            clos([B(arr, ["addr"]), B(off, ["int"]), B(f, ["float"]), B(I("s", o=0), [])], bad, ["addr"])), cons=["MkSolo#"])
    paths = {}
    for name, d in (("lane", lane), ("bad", badwr)):
        p = td / f"{name}.jstg.json"; p.write_text(json.dumps(d, separators=(",", ":"), sort_keys=True), encoding="utf-8"); paths[name] = p
    return paths
PROBE = r'''
package ghcjvm.compiler;
import java.lang.classfile.ClassFile;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.file.Path;
import java.util.Map;
public final class W274Probe {
  public static void main(String[] a) throws Exception {
    Map<String, byte[]> classes;
    try { classes = Main.compile(java.util.List.of(Path.of(a[0]))); System.out.println("COMPILE-OK"); }
    catch (Throwable t) { System.out.println("REFUSED " + t); return; }
    for (Map.Entry<String, byte[]> e : classes.entrySet()) {
      if (!e.getKey().endsWith(".class")) continue;
      for (var mm : ClassFile.of().parse(e.getValue()).methods()) {
        if (mm.code().isEmpty()) continue;
        for (var el : mm.code().get()) {
          if (el instanceof InvokeInstruction inv && inv.owner().name().stringValue().endsWith("ghcjvm/rts/Addr")) {
            String n = inv.name().stringValue();
            if (n.contains("16") || n.contains("32") || n.contains("WideChar")) System.out.println("CALL " + n + inv.type().stringValue());
          }
        }
      }
    }
    System.out.println("PROBE-DONE");
  }
}
'''
class W274Tests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _built() or not _bin("java") or not _bin("javac"): raise unittest.SkipTest("no built modules/JDK here")
        cls.td = tempfile.TemporaryDirectory(); cls.docs = _docs(Path(cls.td.name))
        src = Path(cls.td.name) / "ghcjvm/compiler"; src.mkdir(parents=True)
        (src / "W274Probe.java").write_text(PROBE, encoding="utf-8")
        deps = [BUILD / m for m in ("compiler", "rts", "validator")]
        fresh = cached_javac([COMP / "Admission.java", COMP / "Codegen.java", src / "W274Probe.java"],
                             classpath=deps, extra_flags=("-nowarn",), timeout_s=600)
        cls.cp = os.pathsep.join(str(p) for p in [fresh] + deps)
        cls.out = {n: cls._run(p) for n, p in cls.docs.items()}
    @classmethod
    def tearDownClass(cls): cls.td.cleanup()
    @classmethod
    def _run(cls, path):
        p = subprocess.run([_bin("java"), "-Xverify:all", "-cp", cls.cp, "ghcjvm.compiler.W274Probe", str(path)],
                           cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        return p.stdout + p.stderr
    def test_regression_lane16_descriptors_resolve(self):
        out = self.out["lane"]; self.assertIn("COMPILE-OK", out, out); self.assertNotIn("refused", out, out)
        for want in ("CALL readInt16Off(Ljava/lang/Object;JJ)J", "CALL readInt16OffAt(Ljava/lang/Object;JJ)J",
                     "CALL writeInt16Off(Ljava/lang/Object;JJJ)V", "CALL writeInt16OffAt(Ljava/lang/Object;JJJ)V"):
            self.assertIn(want, out, out)
        for bad in ("readInt16Off(Ljava/lang/Object;JJ)S", "readInt16OffAt(Ljava/lang/Object;JJ)S",
                    "writeInt16Off(Ljava/lang/Object;JJS)V", "writeInt16OffAt(Ljava/lang/Object;JJS)V"):
            self.assertNotIn(bad, out, out)
    def test_positive_lane32_descriptors_resolve(self):
        for want in ("CALL readWideCharOff(Ljava/lang/Object;JJ)J", "CALL writeWideCharOff(Ljava/lang/Object;JJJ)V"):
            self.assertIn(want, self.out["lane"], self.out["lane"])
    def test_negative_float_value_refused(self):
        out = self.out["bad"]
        self.assertIn("writeInt16OffAddr# argument 2 expects INT16, got [FLOAT]", out, out)
        self.assertNotIn("CALL writeInt16", out, out)
    def test_source_pins(self):
        cg = (COMP / "Codegen.java").read_text()
        lane = cg.split("private void emitLaneRead", 1)[1].split("private void loadLaneAddrSide", 1)[0]
        self.assertNotIn("CD_short", lane); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
