# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: let-freshening scope + wrapper-chain leak (w271).

Regression: wrapper/HOF alpha-renames minted a fresh identity for a
recursive let binder only when its key was absent from the enclosing
environment, so nested recursive lets shadowing a formal collapsed onto
the formal identity (duplicate binder keys, one Codegen slot).
Non-recursive right-hand sides renamed under progressive sibling
identities, capturing outer same-keyed references (shared flaw in
ConstructorSpecializePass freshening). A string-literal site keeping its
call also leaked its wrapper on the expansion chain, suppressing later
sites of that wrapper in the sweep.

Positive: variable-actual sites still inline; the string-literal site
still keeps its call; outputs verify and compile. Negative:
undersaturated sites stay calls; a ghost actual refuses at verify.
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
def BA(s): return {"id": s, "reps": ["addr"], "exported": False}
def V(s): return {"var": s}
def T(n): return S(n, "M", "main")
PTR = S("Ptr", "GHC.Internal.Ptr", "ghc-internal", e="constructor", ns="d")
X, U, A, Bv, K, S2 = S("x", o=0), S("u", o=0), S("a", o=0), S("b", o=0), S("k", o=0), S("s", o=1)
def CL(args, body):
    return {"args": [B(a) for a in args], "body": body, "ccs": "dont-care", "free": [],
            "kind": "closure", "type_reps": ["lifted"], "update": "reentrant"}
def BD(n, rhs): return {"binder": {"exported": True, "id": T(n), "reps": ["lifted"]}, "rhs": rhs}
def CONR(a): return {"args": [V(a)], "ccs": "current", "con": PTR, "kind": "con"}
def CONE(a): return {"arg_reps": [], "args": [V(a)], "con": PTR, "e": "con"}
def APP(f, args): return {"args": args, "e": "app", "fun": f}
def LREC(body): return {"e": "let", "rec": True, "binds": [{"binder": B(X), "rhs": CONR(X)}], "body": body}
STR = {"lit": {"l": "string", "bytes": "6869"}}
W2 = BD("w2", {"args": [BA(U), B(S("x", o=1))], "body": CONE(S("x", o=1)), "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": ["lifted"], "update": "reentrant"})
W3 = BD("w3", CL([X], LREC(LREC(CONE(X)))))
def DOC(binds):
    return {"format": "jstg", "version": "2.2-draft", "opt": "-O1", "opt_flags": [],
            "constructors": [], "tycons": [], "requires": [], "externals": [],
            "module": {"name": "M", "unit": "main"}, "interface": {"hash": "0" * 32, "imports": []},
            "producer": {"frontend": "w271", "ghc": "9.14"},
            "profile": {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64},
            "bindings": [{"kind": "bind", "rec": False, "binds": [b]} for b in binds]}
DOC_A = DOC([W2, BD("callerS", CL([A], APP(T("w2"), [STR, V(A)]))),
             BD("callerV", CL([Bv], APP(T("w2"), [V(Bv), V(Bv)]))), W3,
             BD("callerR", CL([A], APP(T("w3"), [V(A)]))),
             BD("callerNeg", CL([A], APP(T("w2"), [])))])
TF = BD("tf", CL([U], {"e": "lit", "lit": {"l": "number", "type": "int32", "value": "1"}})); HOF = BD("h", CL([K, S2], APP(T("w3"), [V(S2)])))
DOC_H = DOC([W3, TF, HOF, BD("callerH", CL([A], APP(T("h"), [V(T("tf")), V(A)])))])
DOC_G = DOC([W2, BD("callerG", CL([A], APP(T("w2"), [V(A), V(S("ghost", o=99))])))])
PROBE = r"""
import ghcjvm.compiler.*;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.*;
import java.nio.file.*;
import java.util.*;
public final class W271Probe {
  static Closure closureOf(Doc d, String n) {
    for (Item it : d.bindings()) if (it instanceof BindGroup g) for (Bind b : g.binds())
      if (b.binder().id().name().equals(n) && b.rhs() instanceof Closure c) return c;
    return null;
  }
  static void collect(Expr e, List<String> out) {
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) { out.add(b.binder().id().key()); if (b.rhs() instanceof Closure c) collect(c.body(), out); }
      collect(l.body(), out);
    } else if (e instanceof CaseE c) {
      collect(c.scrut(), out);
      for (Alt a : c.alts()) { for (Binder bd : a.binders()) out.add(bd.id().key()); collect(a.rhs(), out); }
    } else if (e instanceof TickE t) collect(t.body(), out);
  }
  static boolean dupBinders(Closure c) {
    List<String> ks = new ArrayList<>();
    for (Binder a : c.args()) ks.add(a.id().key());
    collect(c.body(), ks);
    return ks.size() != new HashSet<>(ks).size();
  }
  static boolean isAppTo(Expr e, String n) { return e instanceof App a && a.fun().name().equals(n); }
  public static void main(String[] argv) throws Exception {
    Doc in = Reader.read(Files.readAllBytes(Path.of(argv[0])));
    JstgVerify.verify(in);
    Doc out = new SmallWrapperInlinePass().apply(new OptCtx(), in);
    JstgVerify.verify(out);
    System.out.println("callerS_app=" + isAppTo(closureOf(out, "callerS").body(), "w2"));
    System.out.println("callerV_inlined=" + !isAppTo(closureOf(out, "callerV").body(), "w2"));
    System.out.println("callerR_dup=" + dupBinders(closureOf(out, "callerR")));
    System.out.println("callerNeg_app=" + isAppTo(closureOf(out, "callerNeg").body(), "w2"));
    Doc hin = Reader.read(Files.readAllBytes(Path.of(argv[1])));
    JstgVerify.verify(hin);
    Doc hout = new KnownHofSpecializePass().apply(new OptCtx(), hin);
    JstgVerify.verify(hout);
    boolean cloneDup = false, cloneFound = false;
    for (Item it : hout.bindings()) if (it instanceof BindGroup g) for (Bind b : g.binds())
      if (b.binder().id().name().contains("hofspec") && b.rhs() instanceof Closure c) {
        cloneFound = true; cloneDup |= dupBinders(c);
      }
    System.out.println("hof_clone_found=" + cloneFound);
    System.out.println("hof_clone_dup=" + cloneDup);
    Doc gin = Reader.read(Files.readAllBytes(Path.of(argv[2])));
    boolean refused = false;
    try {
      Doc gout = new SmallWrapperInlinePass().apply(new OptCtx(), gin);
      JstgVerify.verify(gout);
    } catch (JstgVerifyException e) { refused = true; }
    System.out.println("ghost_refused=" + refused);
  }
}
"""
class W271TriadTests(unittest.TestCase):
    def test_regression_positive_negative_let_freshening(self):
        with tempfile.TemporaryDirectory() as td:
            t = Path(td)
            paths = []
            for tag, doc in (("a", DOC_A), ("h", DOC_H), ("g", DOC_G)):
                p = t / f"{tag}.jstg.json"
                p.write_text(json.dumps(doc, sort_keys=True, separators=(",", ":")), encoding="utf-8")
                paths.append(p)
            src = t / "W271Probe.java"; src.write_text(PROBE, encoding="utf-8")
            cls = cached_javac([src], [BUILD / "compiler", BUILD / "rts"])
            cp = f"{cls}:{BUILD / 'compiler'}:{BUILD / 'rts'}"
            r = subprocess.run(["java", "-cp", cp, "W271Probe"] + [str(p) for p in paths],
                               capture_output=True, text=True, timeout=120)
            self.assertEqual(r.returncode, 0, r.stderr)
            for want in ("callerS_app=true", "callerV_inlined=true", "callerR_dup=false",
                         "callerNeg_app=true", "hof_clone_found=true", "hof_clone_dup=false",
                         "ghost_refused=true"):
                self.assertIn(want, r.stdout)
            c = subprocess.run(["java", "-cp", f"{BUILD / 'compiler'}:{BUILD / 'rts'}",
                                "ghcjvm.compiler.Main", "--opt-jstg=small-wrapper-inline",
                                "--jar", str(t / "o.jar"), str(paths[0])],
                               capture_output=True, text=True, timeout=120)
            self.assertEqual(c.returncode, 0, c.stderr)
if __name__ == "__main__":
    unittest.main()
