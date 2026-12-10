#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w272-s2d): unsafeCoerce# runtime-coercion lowering.

Regression: GADT/generics/indexed-types should_run programs cast through
``unsafeCoerce#`` (Data.Typeable/GHC.Generics Rep casts) but neither
``Admission`` nor ``Codegen`` knew the primop (no Primops.Spec row), so
every reachable ``unsafeCoerce#`` refused the whole binding at link.
Positive (+): lifted->lifted GADT cast in scrutinee position, int->word
64-bit lane cast, and same-rep int32 cast run under -Xverify:all.
Negative (-): cross-lane (int->lifted, int32->word32) and wrong-arity
shapes refuse closed with the unsafeCoerce# needle, never miscompile.
"""
import json, subprocess, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
BUILD = REPO / ".build" / "jvm"
CP = ":".join(str(BUILD / m) for m in ("compiler", "rts", "validator"))
def I(name, o=None):
    d = {"entity": "binding", "name": name, "ns": "v"}
    if o is not None: d["ord"] = o
    return d
def B(i, reps, exp=False):
    b = {"id": i, "reps": reps}
    if exp: b["exported"] = True
    return b
def doc(mod, binds):
    prof = {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64}
    return {"bindings": binds, "constructors": DESCS, "externals": [], "format": "jstg",
            "interface": {"hash": "a" * 32, "imports": []}, "module": {"name": mod, "unit": "main"}, "opt": "-O0", "opt_flags": [],
            "producer": {"frontend": "w272", "ghc": "9.14"}, "profile": prof, "requires": [], "tycons": TCS, "version": "2.2-draft"}
def clos(args, body, treps):
    return {"args": args, "body": body, "ccs": "dont-care", "free": [], "kind": "closure",
            "type_reps": treps, "update": "reentrant"}
def grp(b): return [{"binds": [b], "kind": "bind", "rec": False}]
def lit(t, v): return {"lit": {"l": "number", "type": t, "value": str(v)}}
def var(n, o): return {"var": I(n, o)}
def op(name, args, rr): return {"args": args, "e": "op", "op": {"k": "primop", "name": name}, "result_reps": rr}
def CID(n, m): return {"entity": "constructor", "module": m, "name": n, "ns": "d", "unit": "ghc-internal"}
def TID(n, m): return {"entity": "tycon", "module": m, "name": n, "ns": "t", "unit": "ghc-internal"}
IBOX, ITC = CID("I#", "GHC.Internal.Types"), TID("Int#", "GHC.Internal.Types")
DESCS = [{"field_reps": ["int"], "id": IBOX, "rep_arity": 1, "tag": 1, "tycon": ITC}]
TCS = [{"constructors": [{"id": IBOX, "tag": 1}], "id": ITC}]
def conE(con, a): return {"args": [a], "arg_reps": [], "con": con, "e": "con"}
def entry(mod, body, trep):
    eid = {"entity": "binding", "module": mod, "name": "entry", "ns": "v", "unit": "main"}
    return doc(mod, grp({"binder": B(eid, ["lifted"], True),
                         "rhs": clos([B(I("s", 0), [])], body, [trep])}))
def gadtcast(mod, val):
    inner = {"alt_type": {"t": "alg", "tycon": ITC}, "alts": [
        {"binders": [B(I("f", 6), ["int"])], "con": {"c": "data", "con": IBOX},
         "rhs": op("+#", [var("f", 6), lit("int", 0)], ["int"])}],
        "binder": B(I("w", 6), ["lifted"]), "e": "case",
        "scrut": op("unsafeCoerce#", [var("v", 5)], ["lifted"])}
    outer = {"alt_type": {"t": "alg", "tycon": ITC}, "alts": [
        {"binders": [B(I("f", 5), ["int"])], "con": {"c": "data", "con": IBOX}, "rhs": inner}],
        "binder": B(I("v", 5), ["lifted"]), "e": "case", "scrut": conE(IBOX, lit("int", val))}
    return entry(mod, outer, "int")
PROBE = r"""
import ghcjvm.compiler.*; import ghcjvm.rts.*; import java.util.*;
public final class W272CoerceProbe {
  public static void main(String[] a) throws Exception {
    for (String spec : a) {
      String[] p = spec.split(":");
      Map<String, byte[]> entries = new HashMap<>();
      try (var jf = new java.util.jar.JarFile(p[1])) {
        for (var e : java.util.Collections.list(jf.entries()))
          try (var in = jf.getInputStream(e)) { entries.put(e.getName(), in.readAllBytes()); }
      }
      Info entry = new Linker(entries).link(p[0], "entry", 1, List.of(), List.of(p[2]));
      Fiber f = new Fiber(1000, 1 << 20, true); f.pushInfo(Stop.frame(0, 1)); f.next = entry; int st = Dispatcher.run(f);
      if (st != Abi.DONE || f.faultMessage() != null) throw new AssertionError(p[0] + " " + st + " " + f.faultMessage());
      if (f.w[0] != Long.parseLong(p[3])) throw new AssertionError(p[0] + " want " + p[3] + " got " + f.w[0]);
      System.out.println("OK " + p[0] + " " + f.w[0]);
    }
    System.out.println("W272_COERCE_OK");
  }
}
"""
class CoerceTriadTests(unittest.TestCase):
    def _jar(self, td, name, d):
        p = td / f"{name}.json"; p.write_text(json.dumps(d, sort_keys=True, separators=(",", ":")), encoding="utf-8")
        jar = td / f"{name}.jar"
        r = subprocess.run(["java", "-cp", CP, "ghcjvm.compiler.Main", "--jar", str(jar), str(p)],
                           capture_output=True, text=True, timeout=180)
        return r, jar
    def test_unsafe_coerce_triad(self):
        if not all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator")):
            self.skipTest("compiler/rts/validator not built (make compiler-build-fast)")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp); specs = []
            # Regression (+): GADT/generics lifted->lifted cast as case scrutinee.
            r, jar = self._jar(td, "GadtCast", gadtcast("GadtCast", 42))
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            specs.append(f"GadtCast:{jar}:int:42")
            # Positive (+): 64-bit word-lane cast int->word, same-rep int32 cast.
            r, jar = self._jar(td, "WordCast", entry("WordCast", op("unsafeCoerce#", [lit("int", 42)], ["word"]), "word"))
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            specs.append(f"WordCast:{jar}:word:42")
            r, jar = self._jar(td, "NarrowCast", entry("NarrowCast", op("unsafeCoerce#", [lit("int32", -5)], ["int32"]), "int32"))
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            specs.append(f"NarrowCast:{jar}:int32:-5")
            # Negative (-): cross-lane, float->int, and wrong arity refuse closed.
            negs = [
                entry("CrossLane", op("unsafeCoerce#", [lit("int", 1)], ["lifted"]), "lifted"),
                entry("NarrowCross", op("unsafeCoerce#", [lit("int32", 1)], ["word32"]), "word32"),
                entry("Arity2", op("unsafeCoerce#", [lit("int", 1), lit("int", 2)], ["int"]), "int"),
            ]
            for i, d in enumerate(negs):
                r, _ = self._jar(td, f"Neg{i}", d)
                self.assertIn("unsafeCoerce#", r.stdout + r.stderr)
            probe = td / "W272CoerceProbe.java"; probe.write_text(PROBE, encoding="utf-8")
            cls = cached_javac([probe], [BUILD / "compiler", BUILD / "rts", BUILD / "validator"])
            r = subprocess.run(["java", "-Xverify:all", "-cp", f"{cls}:{CP}", "W272CoerceProbe", *specs],
                               capture_output=True, text=True, timeout=180)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("W272_COERCE_OK", r.stdout)
if __name__ == "__main__":
    unittest.main()
