#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w273-s4c bounded compile-pass censuses.

Regression (fail pre-fix): JstgOpt.exceedsModuleSpecBudget re-walked the
whole module (up to 60k nodes) on EVERY call, and the three duplicating
passes each paid it per pipeline run, so near-limit modules (T13704b /
T15646 / TooManyDeltas shapes) repaid the census 3x+ per compile. Post-fix
an identity memo (pure function of an immutable Doc) collapses repeats.
Positive: 900 binds pass / 901 refuse, near-node-limit passes, over-node-
limit refuses, DocMemo parse hits return the identical instance, and two
default-pipeline runs stay equal (determinism preserved).
Negative: null Doc refuses IAE; junk bytes refuse in DocMemo twice and
never poison the memo (a later valid parse still hits).
"""
import json, subprocess, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
BUILD = REPO / ".build" / "jvm"
CP = ":".join(str(BUILD / m) for m in ("compiler", "rts", "validator"))
PROBE = r"""
import ghcjvm.compiler.*;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.*;
import java.lang.reflect.*;
import java.nio.file.*;
import java.util.*;
public final class W273OptSpeedProbe {
  static int fails = 0;
  static void check(String n, boolean c, String d) {
    System.out.println((c ? "PASS " : "FAIL ") + n + " " + d); if (!c) fails++; }
  static Doc memoParse(byte[] b) throws Exception {
    Method m = Class.forName("ghcjvm.compiler.DocMemo").getDeclaredMethod("parse", byte[].class);
    m.setAccessible(true);
    try { return (Doc) m.invoke(null, b); }
    catch (InvocationTargetException e) { throw (Exception) e.getCause(); } }
  static boolean junkRefused(byte[] b) {
    try { memoParse(b); return false; }
    catch (Exception e) { return e.getClass().getSimpleName().contains("Refused"); } }
  public static void main(String[] a) throws Exception {
    Doc small = Reader.read(Files.readAllBytes(Path.of(a[0])));
    Doc b900 = Reader.read(Files.readAllBytes(Path.of(a[1])));
    Doc b901 = Reader.read(Files.readAllBytes(Path.of(a[2])));
    Doc near = Reader.read(Files.readAllBytes(Path.of(a[3])));
    Doc heavy = Reader.read(Files.readAllBytes(Path.of(a[4])));
    check("small-under", !JstgOpt.exceedsModuleSpecBudget(small), "");
    check("binds-900-under", !JstgOpt.exceedsModuleSpecBudget(b900), "boundary");
    check("binds-901-over", JstgOpt.exceedsModuleSpecBudget(b901), "boundary");
    check("nodes-near-under", !JstgOpt.exceedsModuleSpecBudget(near), "boundary");
    check("nodes-heavy-over", JstgOpt.exceedsModuleSpecBudget(heavy), "boundary");
    // Regression: repeat sightings of one Doc identity cost one walk.
    JstgOpt.exceedsModuleSpecBudget(near);
    long t0 = System.nanoTime(); boolean stable = true;
    for (int i = 0; i < 5000; i++) { stable &= !JstgOpt.exceedsModuleSpecBudget(near); }
    long ms = (System.nanoTime() - t0) / 1_000_000;
    check("budget-memo-bounded", stable && ms < 2500, "5000 reps ms=" + ms);
    // Determinism: two default runs equal; memo parse hit is identical.
    Doc o1 = JstgOpt.run(small, "default", new OptCtx());
    Doc o2 = JstgOpt.run(small, "default", new OptCtx());
    check("default-deterministic", o1.equals(o2), "");
    byte[] smallBytes = Files.readAllBytes(Path.of(a[0]));
    check("docmemo-hit-identity", memoParse(smallBytes) == memoParse(smallBytes), "");
    // Negative: null budget doc; junk refuses twice, memo unpoisoned.
    try { JstgOpt.exceedsModuleSpecBudget(null); check("null-doc", false, "no-throw"); }
    catch (IllegalArgumentException e) { check("null-doc", true, "IAE"); }
    byte[] junk = "not-a-jstg-doc".getBytes();
    check("junk-refused-twice", junkRefused(junk) && junkRefused(junk), "");
    check("memo-unpoisoned", memoParse(smallBytes) == memoParse(smallBytes), "");
    System.out.println(fails == 0 ? "W273_OPT_SPEED_OK" : "FAILURES=" + fails);
    if (fails > 0) System.exit(1);
  }
}
"""
def _sym(name, mod=None, unit=None, ord_=None):
    d = {"entity": "binding", "name": name, "ns": "v"}
    if mod: d["module"] = mod
    if unit: d["unit"] = unit
    if ord_ is not None: d["ord"] = ord_
    return d
def _doc(mod, nbinds, depth):
    void = {"entity": "binding", "module": "GHC.Internal.Prim", "name": "void#", "ns": "v", "unit": "ghc-internal"}
    binds = []
    for i in range(nbinds):
        body = {"e": "lit", "lit": {"l": "number", "type": "int32", "value": str(i)}}
        for d in range(depth):
            body = {"binds": [{"binder": {"id": _sym(f"lam{i}_{d}", ord_=d), "reps": ["lifted"]},
                        "rhs": {"args": [{"id": _sym("v", ord_=1), "reps": []}],
                                "body": {"e": "lit", "lit": {"l": "number", "type": "int32", "value": "7"}},
                                "ccs": "current", "free": [], "kind": "closure", "type_reps": ["int32"], "update": "reentrant"}}],
                    "body": body, "e": "let", "rec": False}
        binds.append({"binder": {"exported": True, "id": _sym(f"k{i}", mod, "main"), "reps": ["lifted"]},
                      "rhs": {"args": [{"id": _sym("x", ord_=i + 2), "reps": ["int32"]}], "body": body,
                              "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": ["int32"], "update": "reentrant"}})
    return {"format": "jstg", "version": "2.2-draft", "opt": "-O1", "opt_flags": [], "constructors": [],
            "tycons": [], "requires": [], "externals": [{"arity": 0, "details": "other", "id": void, "lf": "absent", "reps": []}],
            "module": {"name": mod, "unit": "main"}, "interface": {"hash": "0" * 32, "imports": []},
            "producer": {"frontend": "w273", "ghc": "9.14"},
            "profile": {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14",
                        "source_profile": "stable-ghc-9.14", "word_bits": 64},
            "bindings": [{"kind": "bind", "rec": False, "binds": [b]} for b in binds]}
class RtsOptCompileSpeedTriadTests(unittest.TestCase):
    def test_opt_compile_speed(self):
        if not all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator")):
            self.skipTest("compiler/rts/validator not built (make *-build-fast)")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp); paths = []
            for name, spec in [("small", ("Small", 10, 2)), ("b900", ("B900", 900, 0)),
                               ("b901", ("B901", 901, 0)), ("near", ("Near", 800, 20)),
                               ("heavy", ("Heavy", 800, 45))]:
                p = td / f"{name}.json"; p.write_text(json.dumps(_doc(*spec), sort_keys=True, separators=(",", ":")), encoding="utf-8"); paths.append(str(p))
            src = td / "W273OptSpeedProbe.java"; src.write_text(PROBE, encoding="utf-8")
            cls = cached_javac([src], [BUILD / "compiler", BUILD / "rts", BUILD / "validator"])
            r = subprocess.run(["java", "-cp", f"{cls}:{CP}", "W273OptSpeedProbe", *paths],
                               capture_output=True, text=True, timeout=300)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("W273_OPT_SPEED_OK", r.stdout)
if __name__ == "__main__":
    unittest.main()
