# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: DemandThunkElisionPass head-order/shadow gates (w274-s1d).

Regression (``deSugar/should_run`` strict-let / ``deriving/should_run``
strict-instance shapes): (A) ``strict-actual-prefetch`` wrapped
``case (f v w)`` in ``case w of _ -> ...`` although ``f``'s body first
evaluates ``h z`` before demanding its sole strict argument ``w`` --
forcing ``w`` overtakes that evaluation (trace/divergence order).
(B) ``entryStrictPositions`` stepped through a lazy-let prefix that
rebinds a formal's key, then claimed the formal is demanded first when
the following ``case`` scrutinee is the let binder -- admitting
``strict-call-arg`` hoisting of a thunk RHS above the callee's own
let-RHS evaluation.

Positive: sole-strict callee whose body head evaluates nothing (literal)
still prefetches. Negative: a ghost actual refuses at verify; a null
document fails closed.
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
X, Z, W, Vv, DS = S("x", o=0), S("z", o=0), S("w", o=0), S("v", o=0), S("ds", o=0)
LIT = {"e": "lit", "lit": {"l": "number", "type": "int32", "value": "1"}}
def CL(args, body, upd="reentrant", free=()):
    return {"args": [B(a) for a in args], "body": body, "ccs": "dont-care", "free": list(free),
            "kind": "closure", "type_reps": ["lifted"], "update": upd}
def BD(n, rhs, strict=None):
    b = {"binder": {"exported": True, "id": T(n), "reps": ["lifted"]}, "rhs": rhs}
    if strict is not None: b["strictness"] = strict
    return b
def LB(s, rhs): return {"binder": B(s), "rhs": rhs}
def CASE(scrut):
    return {"alt_type": {"t": "poly"}, "binder": B(DS),
            "alts": [{"binders": [], "con": {"c": "default"}, "rhs": LIT}],
            "e": "case", "scrut": scrut}
def APP(fun, actuals): return {"args": [V(a) for a in actuals], "e": "app", "fun": fun}
def DOC(binds):
    return {"format": "jstg", "version": "2.3-draft", "opt": "-O2", "opt_flags": [],
            "constructors": [], "tycons": [], "requires": [], "externals": [],
            "module": {"name": "Main", "unit": "main"}, "interface": {"hash": "0" * 32, "imports": []},
            "producer": {"frontend": "w274s1d", "ghc": "9.14"},
            "profile": {"jstg_abi": "jstg-2.3-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64},
            "bindings": [{"kind": "bind", "rec": False, "binds": [b]} for b in binds]}
H = BD("h", CL([Z], LIT))
# A: f sole-strict in w, but body first cases (h z) before demanding w.
FA = BD("f", CL([Z, W], CASE(APP(T("h"), [Z]))), strict=["L", "S"])
GA = BD("g", CL([Vv, W], CASE(APP(T("f"), [Vv, W]))))
DOC_A = DOC([H, FA, GA])
# B (+): sole-strict callee, body head is a literal (nothing evaluates first).
HB = BD("h2", CL([X], LIT), strict=["S"])
GB = BD("g2", CL([Vv], CASE(APP(T("h2"), [Vv]))))
DOC_B = DOC([HB, GB])
# C: f3 body let-rebinds formal x then cases it; caller strict-call-arg bait.
LETX = {"binds": [LB(X, CL([], APP(T("h"), [X]), "reentrant", [X]))],
        "body": CASE(APP(X, [])), "e": "let", "rec": False}
F3 = BD("f3", CL([X], LETX))
CALLER = {"binds": [LB(S("t", o=0), CL([], APP(T("h"), [Vv]), "updatable", [Vv]))],
          "body": CASE(APP(T("f3"), [S("t", o=0)])), "e": "let", "rec": False}
GC = BD("g3", CL([Vv], CALLER))
DOC_C = DOC([H, F3, GC])
GHOST = S("ghost", o=99)
DOC_D = DOC([HB, BD("g2", CL([Vv], CASE(APP(T("h2"), [GHOST]))))])
PROBE = r"""
import ghcjvm.compiler.*;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.*;
import java.nio.file.*;
import java.util.*;
public final class W274Probe {
  static Closure closureOf(Doc d, String n) {
    for (Item it : d.bindings()) if (it instanceof BindGroup g) for (Bind b : g.binds())
      if (b.binder().id().name().equals(n) && b.rhs() instanceof Closure c) return c;
    return null;
  }
  static Jstg.Doc run(Jstg.Doc in) {
    return JstgOpt.runPasses(in, List.of(new DemandThunkElisionPass()), new OptCtx());
  }
  public static void main(String[] argv) throws Exception {
    Jstg.Doc a = run(Reader.read(Files.readAllBytes(Path.of(argv[0]))));
    JstgVerify.verify(a);
    Closure ga = closureOf(a, "g");
    System.out.println("a_prefetched=" + (ga != null && ga.body() instanceof CaseE ce
        && ce.scrut() instanceof App aa && aa.args().isEmpty()));
    Jstg.Doc b = run(Reader.read(Files.readAllBytes(Path.of(argv[1]))));
    JstgVerify.verify(b);
    Closure gb = closureOf(b, "g2");
    System.out.println("b_prefetched=" + (gb != null && gb.body() instanceof CaseE ce
        && ce.scrut() instanceof App aa && aa.args().isEmpty()));
    Jstg.Doc c = run(Reader.read(Files.readAllBytes(Path.of(argv[2]))));
    JstgVerify.verify(c);
    Closure gc = closureOf(c, "g3");
    System.out.println("c_let_kept=" + (gc != null && gc.body() instanceof LetE));
    boolean refused = false;
    try { run(Reader.read(Files.readAllBytes(Path.of(argv[3])))); }
    catch (JstgVerifyException e) { refused = true; }
    System.out.println("ghost_refused=" + refused);
    boolean nullRefused = false;
    try { JstgOpt.runPasses(null, List.of(new DemandThunkElisionPass()), new OptCtx()); }
    catch (IllegalArgumentException e) { nullRefused = true; }
    System.out.println("null_refused=" + nullRefused);
  }
}
"""
class W274TriadTests(unittest.TestCase):
    def test_regression_positive_negative_head_gates(self):
        with tempfile.TemporaryDirectory() as td:
            t = Path(td)
            paths = []
            for tag, doc in (("a", DOC_A), ("b", DOC_B), ("c", DOC_C), ("d", DOC_D)):
                p = t / f"{tag}.jstg.json"
                p.write_text(json.dumps(doc, sort_keys=True, separators=(",", ":")), encoding="utf-8")
                paths.append(p)
            src = t / "W274Probe.java"; src.write_text(PROBE, encoding="utf-8")
            cls = cached_javac([src], [BUILD / "compiler", BUILD / "rts"])
            cp = f"{cls}:{BUILD / 'compiler'}:{BUILD / 'rts'}"
            r = subprocess.run(["java", "-cp", cp, "W274Probe"] + [str(p) for p in paths],
                               capture_output=True, text=True, timeout=120)
            self.assertEqual(r.returncode, 0, r.stderr)
            for want in ("a_prefetched=false", "b_prefetched=true", "c_let_kept=true",
                         "ghost_refused=true", "null_refused=true"):
                self.assertIn(want, r.stdout)
if __name__ == "__main__":
    unittest.main()
