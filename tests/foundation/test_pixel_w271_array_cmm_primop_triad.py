#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: ByteArray#/MutableArray# + counted-loop lane. Regression:
LIFTED-keyed classifier + 2|3-arg site gate left the hoisted lane dead. Negative: INT8."""
import json, subprocess, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
BUILD = REPO / ".build" / "jvm"
CP = ":".join(str(BUILD / m) for m in ("compiler", "rts", "validator"))
_n = [100]
def I(name, o=0, mod=None):
    d = {"entity": "binding", "name": name, "ns": "v"}
    if mod: d["module"], d["unit"] = mod, "main"
    if o: d["ord"] = o
    return d
def Bv(name, reps):
    _n[0] += 1; return {"id": I(name, _n[0]), "reps": reps}
def doc(mod, binds, unit="main"):
    prof = {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64}
    return {"bindings": binds, "constructors": CONS, "externals": [], "format": "jstg", "interface": {"hash": "a" * 32, "imports": []},
            "module": {"name": mod, "unit": unit}, "opt": "-O0", "opt_flags": [], "producer": {"frontend": "w271", "ghc": "9.14"}, "profile": prof, "requires": [], "tycons": TCS, "version": "2.2-draft"}
def CID(n): return {"entity": "constructor", "module": "GHC.Internal.Types", "name": n, "ns": "d", "unit": "ghc-internal"}
def TID(n): return {"entity": "tycon", "module": "GHC.Internal.Types", "name": n, "ns": "t", "unit": "ghc-internal"}
SOLO, UNIT = CID("MkSolo#"), CID("(##)")
CONS = [{"id": SOLO, "rep_arity": 1, "tag": 1, "tycon": TID("Solo#"), "unboxed": "tuple"},
        {"id": UNIT, "rep_arity": 0, "tag": 1, "tycon": TID("Unit#"), "unboxed": "tuple"},
        {"field_reps": ["int"], "id": CID("I#"), "rep_arity": 1, "tag": 1, "tycon": TID("Int#")}]
TCS = [{"constructors": [{"id": SOLO, "tag": 1}], "id": TID("Solo#")}, {"constructors": [{"id": UNIT, "tag": 1}], "id": TID("Unit#")},
       {"constructors": [{"id": CONS[2]["id"], "tag": 1}], "id": CONS[2]["tycon"]}]
def clos(args, body, treps): return {"args": args, "body": body, "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": treps, "update": "reentrant"}
def lit(t, v): return {"lit": {"l": "number", "type": t, "value": str(v)}}
def var(id_): return {"var": id_}
def S(): return var(I("s", 1))
def opE(name, args, rr): return {"args": args, "e": "op", "op": {"k": "primop", "name": name}, "result_reps": rr}
def casePrim(scrut, brep, altBinders, rhs):
    con = SOLO if len(altBinders) == 1 else UNIT
    return {"alt_type": {"arity": len(altBinders), "t": "multi"}, "alts": [{"binders": altBinders, "con": {"c": "data", "con": con}, "rhs": rhs}], "binder": {"id": I("scrut"), "reps": brep}, "e": "case", "scrut": scrut}
def primCase(scrut, binder, alts):
    return {"alt_type": {"rep": binder["reps"][0], "t": "prim"}, "alts": [{"binders": [], "con": c, "rhs": r} for c, r in alts], "binder": binder, "e": "case", "scrut": scrut}
def entryDoc(mod, body, treps, extra=()):
    e = {"binder": {"exported": True, "id": I("entry", mod=mod), "reps": ["lifted"]}, "rhs": clos([{"id": I("s", 1), "reps": []}], body, treps)}
    return doc(mod, [{"binds": [e, *extra], "kind": "bind", "rec": False}])
def baChain(mod, wop, idx, warg, rop, rrep):
    arr, b = Bv("arr", ["unlifted"]), Bv("b", [rrep])
    w = [var(arr["id"]), lit("int", idx), warg, S()] if wop.startswith("write") else []
    rd = [var(arr["id"]), lit("int", idx), S()] if rop.startswith("read") else [var(arr["id"]), lit("int", idx)]
    body = casePrim(opE("newByteArray#", [lit("int", 64), S()], ["unlifted"]), ["unlifted"], [arr],
                    casePrim(opE(wop, w, []), [], [], opE(rop, rd, [rrep])))
    return entryDoc(mod, body, [rrep])
def maSizeDoc(mod):
    arr, box, fld = Bv("arr", ["unlifted"]), Bv("box", ["lifted"]), Bv("fld", ["int"])
    init = {"args": [lit("int", 7)], "arg_reps": [], "con": CONS[2]["id"], "e": "con"}
    inner = casePrim(opE("newArray#", [lit("int", 3), var(box["id"]), S()], ["unlifted"]), ["unlifted"], [arr],
                     opE("sizeofMutableArray#", [var(arr["id"])], ["int"]))
    body = {"alt_type": {"t": "alg", "tycon": CONS[2]["tycon"]}, "alts": [{"binders": [fld], "con": {"c": "data", "con": CONS[2]["id"]}, "rhs": inner}],
            "binder": box, "e": "case", "scrut": init}
    return entryDoc(mod, body, ["int"])
def loopDoc(mod):
    acc, arr, idx, b = Bv("acc", ["word8"]), Bv("arr", ["unlifted"]), Bv("i", ["int"]), Bv("b", ["word8"])
    acc2, i2, eqb = Bv("acc2", ["word8"]), Bv("i2", ["int"]), Bv("eq", ["int"])
    go_id = I("go", mod=mod)
    app = {"args": [var(acc2["id"]), var(arr["id"]), var(i2["id"]), S()], "e": "app", "fun": go_id}
    rec = primCase(opE("+#", [var(idx["id"]), lit("int", 1)], ["int"]), i2, [({"c": "default"}, app)])
    sm = primCase(opE("plusWord8#", [var(acc["id"]), var(b["id"])], ["word8"]), acc2, [({"c": "default"}, rec)])
    rd = casePrim(opE("readWord8Array#", [var(arr["id"]), var(idx["id"]), S()], ["word8"]), ["word8"], [b], sm)
    body = primCase(opE("==#", [var(idx["id"]), lit("int", 8)], ["int"]), eqb,
                    [({"c": "lit", "lit": lit("int", 1)["lit"]}, opE("plusWord8#", [var(acc["id"]), lit("word8", 0)], ["word8"])), ({"c": "default"}, rd)])
    go = {"binder": {"exported": True, "id": go_id, "reps": ["lifted"]}, "rhs": clos([acc, arr, idx, {"id": I("s", 1), "reps": []}], body, ["word8"])}
    earr = Bv("arr", ["unlifted"])
    w0 = opE("writeWord8Array#", [var(earr["id"]), lit("int", 0), lit("word8", 65), S()], [])
    w1 = opE("writeWord8Array#", [var(earr["id"]), lit("int", 1), lit("word8", 2), S()], [])
    call = {"args": [lit("word8", 0), var(earr["id"]), lit("int", 0), S()], "e": "app", "fun": go_id}
    eb = casePrim(opE("newByteArray#", [lit("int", 64), S()], ["unlifted"]), ["unlifted"], [earr],
                  casePrim(w0, [], [], casePrim(w1, [], [], call)))
    return entryDoc(mod, eb, ["word8"], extra=[go])
PROBE = r"""import ghcjvm.compiler.*; import ghcjvm.rts.*; import java.util.*;
public final class W271ArrProbeJ { public static void main(String[] a) throws Exception {
  for (String spec : a) { String[] p = spec.split(":"); String mod = p[0]; Map<String, byte[]> entries = new HashMap<>();
    try (var jf = new java.util.jar.JarFile(p[1])) { for (var e : java.util.Collections.list(jf.entries())) try (var in = jf.getInputStream(e)) { entries.put(e.getName(), in.readAllBytes()); } }
    Info entry = new Linker(entries).link(mod, "entry", 1, List.of(), List.of(p[2]));
    Fiber f = new Fiber(1000, 1 << 20, true); f.pushInfo(Stop.frame(0, 1)); f.next = entry; int st = Dispatcher.run(f);
    if (st != Abi.DONE || f.faultMessage() != null) throw new AssertionError(mod + " " + st + " " + f.faultMessage());
    if (f.w[0] != Long.parseLong(p[3])) throw new AssertionError(mod + " want " + p[3] + " got " + f.w[0]); System.out.println("OK " + mod + " " + f.w[0]); }
  System.out.println("W271_ARR_OK"); } }
"""
CLS_PROBE = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*; import java.util.*;
public final class W271ClsProbe {
  static Ident id(String n, int o) { return new Ident(n + "#" + o, "binding", null, null, "v", n, "", o); }
  static Binder B(Ident i, Rep r) { return new Binder(i, List.of(r), false); }
  static Closure loop(Ident fn, Rep arrRep, boolean secondUnlifted) {
    Ident acc = id("acc", 1), arr = id("arr", 2), i = id("i", 3), s = id("s", 4);
    List<Binder> args = new ArrayList<>(List.of(B(acc, Rep.INT), B(arr, arrRep), B(i, Rep.INT), new Binder(s, List.of(), false)));
    if (secondUnlifted) args.add(B(id("aux", 7), Rep.UNLIFTED));
    var read = new OpE(new Op("primop", "readWord8Array#", null, null, null, null, null), List.of(new VarArg(arr), new VarArg(i), new VarArg(s)), List.of(Rep.WORD8), null);
    var app = new App(fn, List.of(new VarArg(acc), new VarArg(arr), new VarArg(i), new VarArg(s)));
    var body = new CaseE(read, B(id("b", 5), Rep.WORD8), new AltType("multi", 1, null, null), List.of(new Alt("data", id("MkSolo#", 0), null, List.of(B(id("b2", 6), Rep.WORD8)), app)));
    return new Closure("reentrant", "dont-care", List.of(), args, body, List.of(Rep.WORD8), false);
  }
  public static void main(String[] a) {
    Ident fn = id("go", 0);
    boolean u = Codegen.isCountedByteLoopFn(fn, loop(fn, Rep.UNLIFTED, false));
    boolean l = Codegen.isCountedByteLoopFn(fn, loop(fn, Rep.LIFTED, false));
    boolean w = Codegen.isCountedByteLoopFn(fn, loop(fn, Rep.UNLIFTED, true));
    System.out.println("CLS unlifted=" + u + " lifted=" + l + " two-unlifted=" + w);
    if (!u || l || w) System.exit(1);
    System.out.println("W271_CLS_OK");
  }
}
"""
class ArrayCmmPrimopTriadTests(unittest.TestCase):
    def _jar(self, td, name, docs):
        paths = []
        for i, d in enumerate(docs):
            p = td / f"{name}{i}.json"; p.write_text(json.dumps(d, sort_keys=True, separators=(",", ":")), encoding="utf-8"); paths.append(str(p))
        jar = td / f"{name}.jar"
        return subprocess.run(["java", "-cp", CP, "ghcjvm.compiler.Main", "--jar", str(jar), *paths], capture_output=True, text=True, timeout=180), jar
    def test_array_bytearray_counted_loop_triad(self):
        if not all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator")):
            self.skipTest("compiler/rts/validator not built (make compiler-build-fast)")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp); specs = []
            cases = [
                ("BAInt", baChain("BAInt", "writeIntArray#", 0, lit("int", 305419896), "readIntArray#", "int"), "int", 305419896),
                ("BAFloat", baChain("BAFloat", "writeFloatArray#", 0, {"lit": {"bits": "3fc00000", "l": "float"}}, "indexFloatArray#", "float"), "float", 1069547520),
                ("MASize", maSizeDoc("MASize"), "int", 3),
                ("LoopSum", loopDoc("LoopSum"), "word8", 67),
            ]
            for mod, d, rep, want in cases:
                r, jar = self._jar(td, mod, [d]); self.assertEqual(r.returncode, 0, mod + ": " + r.stdout + r.stderr); specs.append(f"{mod}:{jar}:{rep}:{want}")
            bad = baChain("BadW8", "writeInt8Array#", 0, lit("int", 5), "indexInt8Array#", "int8")
            r, _ = self._jar(td, "BadW8", [bad]); self.assertIn("expects INT8", r.stdout + r.stderr)
            probe = td / "W271ArrProbeJ.java"; probe.write_text(PROBE, encoding="utf-8")
            cls = cached_javac([probe], [BUILD / "compiler", BUILD / "rts", BUILD / "validator"])
            r = subprocess.run(["java", "-Xverify:all", "-cp", f"{cls}:{CP}", "W271ArrProbeJ", *specs], capture_output=True, text=True, timeout=180)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr); self.assertIn("W271_ARR_OK", r.stdout)
            cprobe = td / "W271ClsProbe.java"; cprobe.write_text(CLS_PROBE, encoding="utf-8")
            ccls = cached_javac([cprobe], [BUILD / "compiler", BUILD / "rts", BUILD / "validator"])
            r = subprocess.run(["java", "-cp", f"{ccls}:{CP}", "ghcjvm.compiler.W271ClsProbe"], capture_output=True, text=True, timeout=180)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr); self.assertIn("W271_CLS_OK", r.stdout)
if __name__ == "__main__": unittest.main()
