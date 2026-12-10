#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: wide (>64-lane) internal frames in Codegen.
Regression (ado004 / T24229-style wide-tuple shapes): a function value or
join point with 65..70 lanes was admitted by Admission at the physical
256-lane bank but refused by Codegen's frozen 64-lane `capacity` gate
("needs more than 64 registers per lane"). Internal thunk/function-value/
join blocks now use the physical `capacityPhysical` gate; the frozen 64
entry/materialize gates are unchanged.
"""
import json, subprocess, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402
BUILD = REPO / ".build" / "jvm"
CP = ":".join(str(BUILD / m) for m in ("compiler", "rts", "validator"))

def I(name, mod=None, **kw):
    d = {"entity": "binding", "name": name, "ns": "v"}
    if mod: d.update(module=mod, unit="main")
    return {**d, **kw}
def B(i, reps, exp=False):
    b = {"id": i, "reps": reps}
    if exp: b["exported"] = True
    return b
def doc(mod, binds, ctors, tcs):
    prof = {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14",
            "source_profile": "stable-ghc-9.14", "word_bits": 64}
    return {"bindings": binds, "constructors": ctors, "externals": [], "format": "jstg",
            "interface": {"hash": "a" * 32, "imports": []}, "module": {"name": mod, "unit": "main"},
            "opt": "-O0", "opt_flags": [], "producer": {"frontend": "w270", "ghc": "9.14"},
            "profile": prof, "requires": [], "tycons": tcs, "version": "2.2-draft"}
def clos(args, body, free=(), treps=("lifted",), upd="reentrant"):
    return {"args": args, "body": body, "ccs": "dont-care", "free": list(free), "kind": "closure",
            "type_reps": list(treps), "update": upd}
def bind1(binder, rhs): return [{"binds": [{"binder": binder, "rhs": rhs}], "kind": "bind", "rec": False}]
def var(name, o=0): return {"var": I(name, ord=o)}
def app(fun, o=0, args=()): return {"args": list(args), "e": "app", "fun": I(fun, ord=o)}
def nest(binds, body):
    for b in reversed(binds): body = {"binds": [b], "body": body, "e": "let", "rec": False}
    return body
def setup(mod, n):
    tc = {"entity": "tycon", "module": mod, "name": "T", "ns": "t", "unit": "main"}
    mk = {"entity": "constructor", "module": mod, "name": "Mk", "ns": "d", "unit": "main"}
    z = {"entity": "constructor", "module": mod, "name": "Z", "ns": "d", "unit": "main"}
    descs = [{"field_reps": ["lifted"] * n, "id": mk, "rep_arity": n, "tag": 1, "tycon": tc},
             {"field_reps": [], "id": z, "rep_arity": 0, "tag": 2, "tycon": tc}]
    tcs = [{"constructors": [{"id": mk, "tag": 1}, {"id": z, "tag": 2}], "id": tc}]
    binds = [{"binder": B(I(f"x{j}", ord=j), ["lifted"]),
              "rhs": {"args": [], "ccs": "current", "con": z, "kind": "con"}} for j in range(n)]
    return mk, z, descs, tcs, binds
def con_mk(mk, names, ords):
    return {"args": [var(x, o) for x, o in zip(names, ords)], "arg_reps": [], "con": mk, "e": "con"}
def entry(mod, body):
    return bind1(B(I("entry", mod), ["lifted"], True), clos([B(I("s0", ord=0), [])], body))
def funvalue_wide(mod, n):
    mk, z, descs, tcs, binds = setup(mod, n)
    mk1 = {"entity": "constructor", "module": mod, "name": "Mk1", "ns": "d", "unit": "main"}
    descs.append({"field_reps": ["lifted"], "id": mk1, "rep_arity": 1, "tag": 3, "tycon": descs[0]["tycon"]})
    tcs[0]["constructors"].append({"id": mk1, "tag": 3})
    g = {"binder": B(I("g", ord=999), ["lifted"]),
         "rhs": clos([B(I("a", ord=0), ["lifted"])], con_mk(mk, [f"x{j}" for j in range(n)], range(n)),
                     free=[I(f"x{j}", ord=j) for j in range(n)])}  # noqa: E501
    outer = {"args": [var("g", 999)], "arg_reps": [], "con": mk1, "e": "con"}
    return doc(mod, entry(mod, nest(binds + [g], outer)), descs, tcs)
def thunk_wide(mod, n):
    mk, z, descs, tcs, binds = setup(mod, n)
    t = {"binder": B(I("t", ord=900), ["lifted"]),
         "rhs": clos([], con_mk(mk, [f"x{j}" for j in range(n)], range(n)),
                     free=[I(f"x{j}", ord=j) for j in range(n)], upd="updatable")}
    return doc(mod, entry(mod, nest(binds + [t], app("t", 900))), descs, tcs)
def join_wide(mod, n):
    mk, z, descs, tcs, binds = setup(mod, n)
    jrhs = clos([B(I(f"y{j}", ord=100 + j), ["lifted"]) for j in range(n)],
                con_mk(mk, [f"y{j}" for j in range(n)], [100 + j for j in range(n)]))
    joinlet = {"binds": [{"binder": B(I("j", ord=999), ["lifted"]), "rhs": jrhs}],
               "body": app("j", 999, [var(f"x{j}", j) for j in range(n)]), "e": "let-no-escape", "rec": False}
    return doc(mod, entry(mod, nest(binds, joinlet)), descs, tcs)
def top_wide(mod, n):
    args = [B(I(f"x{j}", ord=j), ["lifted"]) for j in range(n)]
    body = {"e": "lit", "lit": {"l": "number", "type": "int32", "value": "7"}}
    return doc(mod, bind1(B(I("entry", mod), ["lifted"], True), clos(args, body, treps=("int32",))), [], [])
PROBE = r"""
import ghcjvm.compiler.*; import ghcjvm.rts.*; import java.util.*;
public final class W270WideProbe {
  public static void main(String[] a) throws Exception {
    for (String spec : a) {
      String[] p = spec.split(":"); String mod = p[0]; Map<String, byte[]> entries = new HashMap<>();
      try (var jf = new java.util.jar.JarFile(p[1])) {
        for (var e : java.util.Collections.list(jf.entries()))
          try (var in = jf.getInputStream(e)) { entries.put(e.getName(), in.readAllBytes()); }
      }
      Info entry = new Linker(entries).link(mod, "entry", 1, List.of(), List.of("lifted"));
      Fiber f = new Fiber(1000, 1 << 20, true); f.pushInfo(Stop.frame(0, 1)); f.next = entry;
      int st = Dispatcher.run(f);
      if (st != Abi.DONE || f.faultMessage() != null) throw new AssertionError(mod + " " + st + " " + f.faultMessage());
      if (f.stackDepthWords() != 0 || f.stackDepthRefs() != 0) throw new AssertionError(mod + " stack leak");
      Object r = f.r[0];
      if (mod.startsWith("Fun")) {
        if (!(r instanceof Con) || r.getClass().getField("r0").get(r) == null) throw new AssertionError(mod + " no Pap");
      } else {
        if (!(r instanceof Con.ConN c) || c.tag() != 1 || c.refCount() != 70) throw new AssertionError(mod + " not ConN70");
        for (int i = 0; i < 70; i++) if (!(c.ref(i) instanceof Con)) throw new AssertionError(mod + " lane " + i);
      }
      System.out.println("OK " + mod);
    }
    System.out.println("W270_WIDE_OK");
  }
}
"""
class WideFrameTriadTests(unittest.TestCase):
    def _compile(self, td, name, d):
        p, jar = td / f"{name}.json", td / f"{name}.jar"
        p.write_text(json.dumps(d, sort_keys=True, separators=(",", ":")), encoding="utf-8")
        r = subprocess.run(["java", "-cp", CP, "ghcjvm.compiler.Main", "--jar", str(jar), str(p)],
                           capture_output=True, text=True, timeout=180)
        return r, jar
    def test_wide_funvalue_join_thunk_exec_and_refusals(self):
        if not all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator")):
            self.skipTest("compiler/rts/validator not built (make compiler-build-fast)")
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp); jars = {}
            for mod, d in (("FunW70", funvalue_wide("FunW70", 70)), ("JoinW70", join_wide("JoinW70", 70)),
                           ("ThunkW70", thunk_wide("ThunkW70", 70))):
                r, jar = self._compile(td, mod, d)
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertNotIn("needs more than", r.stdout + r.stderr, mod)
                jars[mod] = jar
            for mod, d, needle in (("FunW300", funvalue_wide("FunW300", 300), "needs more than 256"),
                                   ("JoinW300", join_wide("JoinW300", 300), "needs more than 256"),
                                   ("TopW70", top_wide("TopW70", 70), "more arguments than registers (64 per lane)")):
                r, _ = self._compile(td, mod, d)
                self.assertIn(needle, r.stdout + r.stderr, mod)
            probe = td / "W270WideProbe.java"; probe.write_text(PROBE, encoding="utf-8")
            cls = cached_javac([probe], [BUILD / "compiler", BUILD / "rts", BUILD / "validator"])
            spec = [f"{m}:{jars[m]}" for m in ("FunW70", "JoinW70", "ThunkW70")]
            r = subprocess.run(["java", "-Xverify:all", "-cp", f"{cls}:{CP}", "W270WideProbe", *spec],
                               capture_output=True, text=True, timeout=180)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            for m in jars: self.assertIn(f"OK {m}", r.stdout)
            self.assertIn("W270_WIDE_OK", r.stdout)
if __name__ == "__main__":
    unittest.main()
