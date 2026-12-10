# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: strict-actual prefetch evaluation order (w273-s2c).

Regression (``deSugar/should_run:dsrun014`` shape): ``f`` is strict in
both arguments (frontend ``S``/``S``, body seqs ``x`` before ``y``);
``g`` cases the call. ``strict-actual-prefetch`` wrapped the site in
``case w of _ -> case (f v w) of ...``, forcing ``w`` before ``v`` --
reversed trace order and divergence. Frontend ``S`` demand fixes no
evaluation order, so prefetching one of several strict actuals can
overtake the others the callee evaluates first.

Positive: a sole strict argument still prefetches (wrapper present,
output verifies). Negative: a ghost actual refuses at verify before
any pass; a null document fails closed.
"""
import json, subprocess, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402
BUILD = REPO / ".build" / "jvm"
def S(n, m=None, u=None, o=None, e="binding", ns="v"):
    d = {"entity": e, "name": n, "ns": ns}
    if m: d["module"] = m
    if u: d["unit"] = u
    if o is not None: d["ord"] = o
    return d
def B(s): return {"id": s, "reps": ["lifted"], "exported": False}
def V(s): return {"var": s}
def T(n): return S(n, "Main", "main")
X, Y, Vv, W, DS, BND = S("x", o=0), S("y", o=0), S("v", o=0), S("w", o=0), S("ds", o=0), S("b", o=0)
LIT = {"e": "lit", "lit": {"l": "number", "type": "int32", "value": "1"}}
def CL(args, body):
    return {"args": [B(a) for a in args], "body": body, "ccs": "dont-care", "free": [],
            "kind": "closure", "type_reps": ["lifted"], "update": "reentrant"}
def BD(n, rhs, strict=None):
    b = {"binder": {"exported": True, "id": T(n), "reps": ["lifted"]}, "rhs": rhs}
    if strict is not None: b["strictness"] = strict
    return b
def SITE(fun, actuals):
    return {"alt_type": {"t": "poly"}, "binder": B(DS),
            "alts": [{"binders": [], "con": {"c": "default"}, "rhs": LIT}],
            "e": "case", "scrut": {"args": [V(a) for a in actuals], "e": "app", "fun": fun}}
def DOC(binds):
    return {"format": "jstg", "version": "2.3-draft", "opt": "-O2", "opt_flags": [],
            "constructors": [], "tycons": [], "requires": [], "externals": [],
            "module": {"name": "Main", "unit": "main"}, "interface": {"hash": "0" * 32, "imports": []},
            "producer": {"frontend": "w273s2c", "ghc": "9.14"},
            "profile": {"jstg_abi": "jstg-2.3-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64},
            "bindings": [{"kind": "bind", "rec": False, "binds": [b]} for b in binds]}
F2 = BD("f", CL([X, Y], LIT), strict=["S", "S"])
GA = BD("g", CL([Vv, W], SITE(T("f"), [Vv, W])))
DOC_A = DOC([F2, GA])
H1 = BD("h", CL([X], LIT), strict=["S"])
GB = BD("g2", CL([Vv], SITE(T("h"), [Vv])))
DOC_B = DOC([H1, GB])
GHOST = S("ghost", o=99)
DOC_C = DOC([F2, BD("g", CL([Vv, W], SITE(T("f"), [Vv, GHOST])))])
PROBE = r"""
import ghcjvm.compiler.*;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.*;
import java.nio.file.*;
import java.util.*;
public final class W273Probe {
  static Closure closureOf(Doc d, String n) {
    for (Item it : d.bindings()) if (it instanceof BindGroup g) for (Bind b : g.binds())
      if (b.binder().id().name().equals(n) && b.rhs() instanceof Closure c) return c;
    return null;
  }
  static boolean wrapped(Closure c) {
    // Prefetch wrapper: outermost case scrutinee is a bare variable app.
    return c != null && c.body() instanceof CaseE ce && ce.scrut() instanceof App a
        && a.args().isEmpty();
  }
  static Jstg.Doc run(Jstg.Doc in) {
    return JstgOpt.runPasses(in, List.of(new DemandThunkElisionPass()), new OptCtx());
  }
  public static void main(String[] argv) throws Exception {
    Jstg.Doc a = run(Reader.read(Files.readAllBytes(Path.of(argv[0]))));
    JstgVerify.verify(a);
    System.out.println("a_wrapped=" + wrapped(closureOf(a, "g")));
    Jstg.Doc b = run(Reader.read(Files.readAllBytes(Path.of(argv[1]))));
    JstgVerify.verify(b);
    System.out.println("b_wrapped=" + wrapped(closureOf(b, "g2")));
    boolean refused = false;
    try { run(Reader.read(Files.readAllBytes(Path.of(argv[2])))); }
    catch (JstgVerifyException e) { refused = true; }
    System.out.println("ghost_refused=" + refused);
    boolean nullRefused = false;
    try { JstgOpt.runPasses(null, List.of(new DemandThunkElisionPass()), new OptCtx()); }
    catch (IllegalArgumentException e) { nullRefused = true; }
    System.out.println("null_refused=" + nullRefused);
  }
}
"""
class W273TriadTests(unittest.TestCase):
    def test_regression_positive_negative_prefetch_order(self):
        with tempfile.TemporaryDirectory() as td:
            t = Path(td)
            paths = []
            for tag, doc in (("a", DOC_A), ("b", DOC_B), ("c", DOC_C)):
                p = t / f"{tag}.jstg.json"
                p.write_text(json.dumps(doc, sort_keys=True, separators=(",", ":")), encoding="utf-8")
                paths.append(p)
            src = t / "W273Probe.java"; src.write_text(PROBE, encoding="utf-8")
            cls = cached_javac([src], [BUILD / "compiler", BUILD / "rts"])
            cp = f"{cls}:{BUILD / 'compiler'}:{BUILD / 'rts'}"
            r = subprocess.run(["java", "-cp", cp, "W273Probe"] + [str(p) for p in paths],
                               capture_output=True, text=True, timeout=120)
            self.assertEqual(r.returncode, 0, r.stderr)
            for want in ("a_wrapped=false", "b_wrapped=true",
                         "ghost_refused=true", "null_refused=true"):
                self.assertIn(want, r.stdout)
if __name__ == "__main__":
    unittest.main()
