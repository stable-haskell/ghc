#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: narrow Bits call-site path (Codegen.emitBaseBitsCallSite).
Regression: shifts emitted a long amount (JVM wants int; Loader rejected
the class) and signed narrow (Int32) results were zero-masked, breaking
Primops canonical sign-extension (complement 0 gave 4294967295, not -1).
Positive: Int32 complement/shiftL, Word32 shiftR, Int32 .&. control and
direct plusInt8# wrap run under -Xverify:all with native values.
Negative: int literal into plusInt8# refuses (expects INT8).
"""
import json, subprocess, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
BUILD = REPO / ".build" / "jvm"
CP = ":".join(str(BUILD / m) for m in ("compiler", "rts", "validator"))
def I(name, mod=None, unit=None, o=None):
    d = {"entity": "binding", "name": name, "ns": "v"}
    if mod: d["module"] = mod; d["unit"] = unit or "main"
    if o is not None: d["ord"] = o
    return d
def B(i, reps, exp=False):
    b = {"id": i, "reps": reps}
    if exp: b["exported"] = True
    return b
def doc(mod, binds, ctors=(), tcs=(), unit="main", ext=()):
    prof = {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64}
    return {"bindings": binds, "constructors": list(ctors), "externals": list(ext), "format": "jstg",
            "interface": {"hash": "a" * 32, "imports": []}, "module": {"name": mod, "unit": unit}, "opt": "-O0", "opt_flags": [],
            "producer": {"frontend": "w271", "ghc": "9.14"}, "profile": prof, "requires": [], "tycons": list(tcs), "version": "2.2-draft"}
def clos(args, body, treps):
    return {"args": args, "body": body, "ccs": "dont-care", "free": [], "kind": "closure",
            "type_reps": treps, "update": "reentrant"}
def grp(b): return [{"binds": [b], "kind": "bind", "rec": False}]
def lit(t, v): return {"lit": {"l": "number", "type": t, "value": str(v)}}
def var(n, o): return {"var": I(n, o=o)}
def op(name, args, rr): return {"args": args, "e": "op", "op": {"k": "primop", "name": name}, "result_reps": rr}
def CID(n, m): return {"entity": "constructor", "module": m, "name": n, "ns": "d", "unit": "ghc-internal"}
def TID(n, m): return {"entity": "tycon", "module": m, "name": n, "ns": "t", "unit": "ghc-internal"}
I32, T32 = CID("I32#", "GHC.Internal.Int"), TID("Int32#", "GHC.Internal.Int")
W32, WT32 = CID("W32#", "GHC.Internal.Word"), TID("Word32#", "GHC.Internal.Word")
IBOX, ITC = CID("I#", "GHC.Internal.Types"), TID("Int#", "GHC.Internal.Types")
DESCS = [{"field_reps": ["int32"], "id": I32, "rep_arity": 1, "tag": 1, "tycon": T32},
         {"field_reps": ["word32"], "id": W32, "rep_arity": 1, "tag": 1, "tycon": WT32}, {"field_reps": ["int"], "id": IBOX, "rep_arity": 1, "tag": 1, "tycon": ITC}]
TCS = [{"constructors": [{"id": I32, "tag": 1}], "id": T32}, {"constructors": [{"id": W32, "tag": 1}], "id": WT32},
       {"constructors": [{"id": IBOX, "tag": 1}], "id": ITC}]
def conE(con, a): return {"args": [a], "arg_reps": [], "con": con, "e": "con"}
def nest(con, tc, frep, o, body):
    return {"alt_type": {"t": "alg", "tycon": tc}, "alts": [
        {"binders": [B(I("fld", o=o), [frep])], "con": {"c": "data", "con": con["con"]}, "rhs": body}],
        "binder": B(I("v", o=o), ["lifted"]), "e": "case", "scrut": con}
def unbox(call, con, tc, frep, conv, cres):
    return {"alt_type": {"t": "alg", "tycon": tc}, "alts": [{"binders": [B(I("f", o=0), [frep])], "con": {"c": "data", "con": con}, "rhs": op(conv, [var("f", 0)], [cres])}], "binder": B(I("v", o=0), ["lifted"]), "e": "case", "scrut": call}
def bitsdoc(name, nargs):
    b = {"binder": B(I(name, "GHC.Internal.Bits", "ghc-internal"), ["lifted"]),
         "rhs": clos([B(I(f"a{i}", o=i), ["lifted"]) for i in range(nargs)],
                     conE(I32, lit("int32", 7)), ["lifted"])}
    return doc("GHC.Internal.Bits", grp(b), DESCS, TCS, unit="ghc-internal")
def bitscase(mod, meth, boxes, rcon, rtc, rrep, conv, cres):
    # boxes: [(con, tc, fieldrep, lit)]; returns entry doc + bits doc
    args = [var("v", 5 + i) for i in range(len(boxes))]
    call = {"args": args, "e": "app", "fun": I(f"$fBits{tcname(rtc)}_$c{meth}", "GHC.Internal.Bits", "ghc-internal")}
    body = unbox(call, rcon, rtc, rrep, conv, cres)
    for j in range(len(boxes) - 1, -1, -1):
        con, tc, frep, lt = boxes[j]
        body = nest(conE(con, lit(frep, lt)), tc, frep, 5 + j, body)
    ext = [{"arity": len(boxes), "details": "other",
            "id": I(f"$fBits{tcname(rtc)}_$c{meth}", "GHC.Internal.Bits", "ghc-internal"),
            "lf": "absent", "reps": ["lifted"] * len(boxes)}]
    trep = cres
    bind = {"binder": B(I("entry", mod), ["lifted"], True),
            "rhs": clos([B(I("s", o=0), [])], body, [trep])}
    return doc(mod, grp(bind), DESCS, TCS, ext=ext), bitsdoc(f"$fBits{tcname(rtc)}_$c{meth}", len(boxes))
def tcname(tc): return {"Int32#": "Int32", "Word32#": "Word32"}[tc["name"]]
PROBE = r"""
import ghcjvm.compiler.*; import ghcjvm.rts.*; import java.util.*;
public final class W271NarrowProbe {
  public static void main(String[] a) throws Exception {
    for (String spec : a) {
      String[] p = spec.split(":"); String mod = p[0];
      Map<String, byte[]> entries = new HashMap<>();
      try (var jf = new java.util.jar.JarFile(p[1])) {
        for (var e : java.util.Collections.list(jf.entries()))
          try (var in = jf.getInputStream(e)) { entries.put(e.getName(), in.readAllBytes()); }
      }
      Info entry = new Linker(entries).link(mod, "entry", 1, List.of(), List.of(p[2]));
      Fiber f = new Fiber(1000, 1 << 20, true); f.pushInfo(Stop.frame(0, 1)); f.next = entry; int st = Dispatcher.run(f);
      if (st != Abi.DONE || f.faultMessage() != null) throw new AssertionError(mod + " " + st + " " + f.faultMessage());
      if (f.w[0] != Long.parseLong(p[3])) throw new AssertionError(mod + " want " + p[3] + " got " + f.w[0]);
      System.out.println("OK " + mod + " " + f.w[0]);
    }
    System.out.println("W271_NARROW_OK");
  }
}
"""
class ArithNarrowTriadTests(unittest.TestCase):
    def _jar(self, td, name, docs):
        paths = []
        for i, d in enumerate(docs):
            p = td / f"{name}{i}.json"
            p.write_text(json.dumps(d, sort_keys=True, separators=(",", ":")), encoding="utf-8")
            paths.append(str(p))
        jar = td / f"{name}.jar"
        r = subprocess.run(["java", "-cp", CP, "ghcjvm.compiler.Main", "--jar", str(jar), *paths],
                           capture_output=True, text=True, timeout=180)
        return r, jar
    def test_bits_narrow_signed_canonical_and_shift_verify(self):
        if not all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator")):
            self.skipTest("compiler/rts/validator not built (make compiler-build-fast)")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp); specs = []
            cases = [
                ("Compl32", "complement", [(I32, T32, "int32", 0)], I32, T32, "int32", "int32ToInt#", "int", -1),
                ("Shl32", "shiftL", [(I32, T32, "int32", 1073741824), (IBOX, ITC, "int", 1)], I32, T32, "int32", "int32ToInt#", "int", -2147483648),
                ("ShrW32", "shiftR", [(W32, WT32, "word32", 2147483648), (IBOX, ITC, "int", 1)], W32, WT32, "word32", "word32ToWord#", "word", 1073741824),
                ("And32", ".&.", [(I32, T32, "int32", -1), (I32, T32, "int32", 305419896)], I32, T32, "int32", "int32ToInt#", "int", 305419896)]
            for mod, meth, boxes, rc_, rtc, rrep, conv, cres, exp in cases:
                d1, d2 = bitscase(mod, meth, boxes, rc_, rtc, rrep, conv, cres)
                r, jar = self._jar(td, mod, [d1, d2])
                self.assertEqual(r.returncode, 0, mod + ": " + r.stdout + r.stderr)
                specs.append(f"{mod}:{jar}:{cres}:{exp}")
            # direct narrow primop wrap (positive control, no Bits path)
            d = doc("PlusI8", grp({"binder": B(I("entry", "PlusI8"), ["lifted"], True),
                "rhs": clos([B(I("s", o=0), [])], op("plusInt8#", [lit("int8", 100), lit("int8", 100)], ["int8"]), ["int8"])}))
            r, jar = self._jar(td, "PlusI8", [d])
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            specs.append(f"PlusI8:{jar}:int8:-56")
            # negative: int-typed literal into plusInt8# must refuse closed
            d = doc("BadLit", grp({"binder": B(I("entry", "BadLit"), ["lifted"], True),
                "rhs": clos([B(I("s", o=0), [])], op("plusInt8#", [lit("int", 100), lit("int8", 100)], ["int8"]), ["int8"])}))
            r, _ = self._jar(td, "BadLit", [d])
            self.assertIn("expects INT8", r.stdout + r.stderr)
            probe = td / "W271NarrowProbe.java"; probe.write_text(PROBE, encoding="utf-8")
            cls = cached_javac([probe], [BUILD / "compiler", BUILD / "rts", BUILD / "validator"])
            r = subprocess.run(["java", "-Xverify:all", "-cp", f"{cls}:{CP}", "W271NarrowProbe", *specs],
                               capture_output=True, text=True, timeout=180)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("W271_NARROW_OK", r.stdout)
if __name__ == "__main__":
    unittest.main()
