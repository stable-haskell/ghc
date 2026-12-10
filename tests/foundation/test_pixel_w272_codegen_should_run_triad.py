# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w272-s2a): capi libm wrappers admitted (cgrun078).

Regression: ``codeGen/should_run/cgrun078`` compares ``log1p``/``expm1``
primops against ``foreign capi unsafe`` imports. GHC lowers capi imports
to generated wrapper symbols (``ghczuwrapperZC3ZCmainZCMainZClog1p``,
conv ``capi``), but ``Admission.libmForeign`` admitted only ``ccall``
with bare C labels (``log1p``), so every capi libm binding was refused
and the linker rejected the reachable ``Main.main``. Boot-library libm
rows ride bare ``ccall`` labels and already worked; user-module capi
rows did not. Full-lane probe at HEAD: 10queens/ArithInt8/16/32 and
cgrun071/072/074/075/076/077/079/080 pass Main+link+run; only cgrun078
refused (its MachDeps.h siblings are gated earlier by PureTh, out of
scope here).

Fix (general, no workload special-casing): resolve the frozen libm
stem from either carrier -- bare label, or the suffix after the last
``ZC`` of a ``ghczuwrapperZC...`` capi symbol -- and admit the capi
shape under the identical safety/target/function/arity/rep checks.
The Codegen emitter guard mirrors the same stem rule.

Positive (+): bare ccall stems keep their lane methods
(``exp->expDouble``, ``pow->powerDouble``, ``powf->powerFloat``,
``sinf->sinFloat``); capi wrappers for log1p/expm1/log1pf/expm1f/pow
resolve likewise, under any module prefix.
Negative (-): unknown stems, stem-prefix traps (``powx``, ``exp2``),
missing-``ZC`` spellings, bare unknown labels, empty/null all refuse.
"""
from __future__ import annotations
import json, os, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac

ROOT = Path(__file__).resolve().parents[2]
BUILD = Path(os.environ.get("BUILD_ROOT", str(ROOT / ".build"))) / "jvm"
CP = [BUILD / "compiler", BUILD / "rts"]
CG = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
AD = ROOT / "jvm/compiler/src/ghcjvm/compiler/Admission.java"
PROBE = r'''
package ghcjvm.compiler;
public class W272LibmProbe {
  static int fails;
  static void ck(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg);
    if (!ok) fails++;
  }
  static void yes(String label, String method) {
    ck("yes:" + label, Admission.isLibmLabel(label) && method.equals(Admission.libmMethod(label)));
  }
  static void no(String label) {
    ck("no:" + label, !Admission.isLibmLabel(label) && Admission.libmMethod(label) == null);
  }
  public static void main(String[] a) {
    // Regression: exact cgrun078 capi wrapper spellings.
    yes("ghczuwrapperZC3ZCmainZCMainZClog1p", "log1pDouble");
    yes("ghczuwrapperZC2ZCmainZCMainZCexpm1", "expm1Double");
    yes("ghczuwrapperZC1ZCmainZCMainZClog1pf", "log1pFloat");
    yes("ghczuwrapperZC0ZCmainZCMainZCexpm1f", "expm1Float");
    // Positive: bare ccall carriers unchanged; capi under any prefix.
    yes("exp", "expDouble");
    yes("pow", "powerDouble");
    yes("powf", "powerFloat");
    yes("sinf", "sinFloat");
    yes("log1p", "log1pDouble");
    yes("ghczuwrapperZC9ZCfooZCbarZCpow", "powerDouble");
    yes("ghczuwrapperZC4ZCmainZCMainZCsin", "sinDouble");
    // Negative: unknown/prefix-trap/malformed carriers refuse.
    no("ghczuwrapperZC3ZCmainZCMainZCfoobar");
    no("ghczuwrapperZC3ZCmainZCMainZCpowx");
    no("ghczuwrapperZC3ZCmainZCMainZCexp2");
    no("ghczuwrapperlog1p");
    no("logx");
    no("exp2");
    no("");
    no(null);
    System.out.println(fails == 0 ? "w272-libm PASS" : "w272-libm FAIL " + fails);
    if (fails != 0) System.exit(1);
  }
}
'''


class CapiLibmTriad(unittest.TestCase):
    def test_admission_libm_stems(self):
        with tempfile.TemporaryDirectory(prefix="w272-libm-") as td:
            src = Path(td) / "W272LibmProbe.java"
            src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=CP)
            cp = os.pathsep.join([str(classes), *(str(p) for p in CP)])
            p = subprocess.run(
                ["java", "-cp", cp, "ghcjvm.compiler.W272LibmProbe"],
                capture_output=True, text=True, timeout=120, check=False)
            self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
            self.assertIn("w272-libm PASS", p.stdout)

    def test_emitter_mirrors_stem_rule(self):
        cg = CG.read_text(encoding="utf-8")
        ad = AD.read_text(encoding="utf-8")
        emit = cg.split("void emitLibmForeign", 1)[1].split("emitStrlenCString", 1)[0]
        self.assertIn("Admission.libmStem", emit)
        self.assertIn('"capi".equals', emit)
        libm = ad.split("boolean libmForeign", 1)[1].split("boolean strlenCString", 1)[0]
        self.assertIn("libmStem", libm)
        self.assertIn('"capi".equals', libm)


    def test_unless_when_absent_module_triad(self):
        # Regression (cgrun079 O0): unless/when module absent from boot+extra closure; saturated shape admits, Codegen lowers Bool split with dict pure.
        def I(n, m=None, u=None, o=None, e="binding", ns="v"): return {k: v for k, v in {"entity": e, "name": n, "ns": ns, "module": m, "unit": u, "ord": o}.items() if v is not None}
        def B(i, r, exp=False): return {"id": i, "reps": r, **({"exported": True} if exp else {})}
        def doc(mod, binds, cons, unit="main"): return {"bindings": binds, "constructors": cons, "externals": [], "format": "jstg", "interface": {"hash": "a" * 32, "imports": []}, "module": {"name": mod, "unit": unit}, "opt": "-O0", "opt_flags": [], "producer": {"frontend": "w273", "ghc": "9.14"}, "profile": {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64}, "requires": [], "tycons": [], "version": "2.2-draft"}
        grp = lambda b: [{"binds": [b], "kind": "bind", "rec": False}]; clos = lambda a, bd, t, upd="reentrant": {"args": a, "body": bd, "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": t, "update": upd}; lit = lambda v: {"lit": {"l": "number", "type": "int", "value": str(v)}}
        var = lambda i: {"var": i}; conE = lambda c, a=(): {"args": list(a), "arg_reps": [], "con": c, "e": "con"}; thunk = lambda name, body, o: {"binder": B(I(name, "Main", "main", o=o), ["lifted"]), "rhs": clos([], body, ["lifted"], "updatable")}
        IB, IT = I("I#", "GHC.Internal.Types", "ghc-internal", e="constructor", ns="d"), I("Int#", "GHC.Internal.Types", "ghc-internal", e="tycon", ns="t"); TR, FA = I("True", "GHC.Internal.Types", "ghc-internal", e="constructor", ns="d"), I("False", "GHC.Internal.Types", "ghc-internal", e="constructor", ns="d"); BT = I("Bool", "GHC.Internal.Types", "ghc-internal", e="tycon", ns="t")
        CA, AT = I("C:Applicative", "GHC.Internal.Base", "ghc-internal", e="constructor", ns="d"), I("Applicative", "GHC.Internal.Base", "ghc-internal", e="tycon", ns="t"); BOX = {"field_reps": ["int"], "id": IB, "rep_arity": 1, "tag": 1, "tycon": IT}; CAP = {"field_reps": ["lifted"] * 6, "id": CA, "rep_arity": 6, "tag": 1, "tycon": AT}; UPCON = {"field_reps": [], "id": I("()", "GHC.Internal.Tuple", "ghc-internal", e="constructor", ns="d"), "rep_arity": 0, "tag": 1, "tycon": I("Unit", "GHC.Internal.Tuple", "ghc-internal", e="tycon", ns="t")}
        BCONS = [{"field_reps": [], "id": TR, "rep_arity": 0, "tag": 2, "tycon": BT}, {"field_reps": [], "id": FA, "rep_arity": 0, "tag": 1, "tycon": BT}]; PURE, DICT = I("$apureTest", "GHC.Internal.Base", "ghc-internal", o=0), I("$fApplicativeTest", "GHC.Internal.Base", "ghc-internal", o=1)
        UNLESS, WHEN = I("unless", "GHC.Internal.Control.Monad", "ghc-internal"), I("when", "GHC.Internal.Control.Monad", "ghc-internal"); pureb = {"binder": B(PURE, ["lifted"]), "rhs": clos([B(I("x", o=0), ["lifted"])], conE(IB, [lit(7)]), ["lifted"])}; dictb = {"binder": B(DICT, ["lifted"]), "rhs": {"args": [var(PURE)] * 6, "ccs": "current", "con": CA, "kind": "con"}}
        base = doc("GHC.Internal.Base", grp(pureb) + grp(dictb), [BOX, CAP], unit="ghc-internal")
        entry = lambda name, fn, cond, eo: {"binder": B(I(name, "Main", "main"), ["lifted"], True), "rhs": clos([B(I("s", o=0), [])], {"alt_type": {"t": "alg", "tycon": IT}, "alts": [{"binders": [B(I("f", o=0), ["int"])], "con": {"c": "data", "con": IB}, "rhs": {"args": [], "e": "app", "fun": I("f", o=0)}}], "binder": B(I("v", o=0), ["lifted"]), "e": "case", "scrut": {"binds": [{"binder": B(I("sat", o=0), ["lifted"]), "rhs": clos([], {"args": [var(DICT), var(I(cond, "Main", "main", o=(0 if cond == "condT" else 1))), var(I("act", "Main", "main", o=2))], "e": "app", "fun": fn}, ["lifted"], "updatable")}], "body": {"args": [], "e": "app", "fun": I("sat", o=0)}, "e": "let", "rec": False}}, ["int"])}
        binds = [thunk("condT", conE(TR), 0), thunk("condF", conE(FA), 1), thunk("act", conE(IB, [lit(41)]), 2)]; binds += [entry("entryU7", UNLESS, "condT", 3), entry("entryU41", UNLESS, "condF", 4), entry("entryW41", WHEN, "condT", 5), entry("entryW7", WHEN, "condF", 6)]
        maind = doc("Main", sum((grp(b) for b in binds), []), [BOX] + BCONS + [UPCON]); maind["externals"] = [{"arity": 3, "details": "other", "id": UNLESS, "lf": "absent", "reps": ["lifted"]}, {"arity": 3, "details": "other", "id": WHEN, "lf": "absent", "reps": ["lifted"]}, {"arity": 0, "details": "other", "id": DICT, "lf": "absent", "reps": ["lifted"]}]
        PROBE2 = r"""import ghcjvm.rts.*; import java.util.*;
public final class W273CondProbe { public static void main(String[] a) throws Exception { for (String spec : a) { String[] p = spec.split(":"); Map<String, byte[]> es = new HashMap<>(); try (var jf = new java.util.jar.JarFile(p[1])) { for (var e : java.util.Collections.list(jf.entries())) try (var in = jf.getInputStream(e)) { es.put(e.getName(), in.readAllBytes()); } } Info en = new Linker(es).link("Main", p[0], 1, List.of(), List.of("int")); Fiber f = new Fiber(1000, 1 << 20, true); f.pushInfo(Stop.frame(0, 1)); f.next = en; int st = Dispatcher.run(f); if (st != Abi.DONE || f.faultMessage() != null || f.w[0] != Long.parseLong(p[2])) throw new AssertionError(p[0] + " " + st + " " + f.faultMessage() + " " + f.w[0]); System.out.println("OK " + p[0] + " " + f.w[0]); } System.out.println("W273_COND_OK"); } }"""
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp); jar = td / "p.jar"
            for i, d in enumerate([base, maind]): (td / f"d{i}.json").write_text(json.dumps(d, sort_keys=True, separators=(",", ":")), encoding="utf-8")
            r = subprocess.run(["java", "-cp", os.pathsep.join(str(p) for p in CP), "ghcjvm.compiler.Main", "--jar", str(jar), str(td / "d0.json"), str(td / "d1.json")], capture_output=True, text=True, timeout=180)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr); self.assertNotIn("unless", r.stdout + r.stderr)
            specs = [f"{n}:{jar}:{v}" for n, v in [("entryU7", 7), ("entryU41", 41), ("entryW41", 41), ("entryW7", 7)]]; src = td / "W273CondProbe.java"; src.write_text(PROBE2, encoding="utf-8")
            cls = cached_javac([src], classpath=CP); r = subprocess.run(["java", "-Xverify:all", "-cp", f"{cls}:{os.pathsep.join(str(p) for p in CP)}", "W273CondProbe", *specs], capture_output=True, text=True, timeout=180)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr); self.assertIn("W273_COND_OK", r.stdout)
            bad = json.loads(json.dumps(maind)); bad["bindings"] = sum((grp(b) for b in binds[:3] + [entry("entryBad", UNLESS, "condT", 3)]), [])
            bad["bindings"][-1]["binds"][0]["rhs"]["body"]["scrut"]["binds"][0]["rhs"]["body"]["args"] = bad["bindings"][-1]["binds"][0]["rhs"]["body"]["scrut"]["binds"][0]["rhs"]["body"]["args"][:2]; (td / "bad.json").write_text(json.dumps(bad, sort_keys=True, separators=(",", ":")), encoding="utf-8")
            r = subprocess.run(["java", "-cp", os.pathsep.join(str(p) for p in CP), "ghcjvm.compiler.Main", "--jar", str(td / "bad.jar"), str(td / "d0.json"), str(td / "bad.json")], capture_output=True, text=True, timeout=180); self.assertIn("unless", r.stdout + r.stderr)

    def test_emitter_mirrors_conditional_rule(self):
        cg = CG.read_text(encoding="utf-8"); ad = AD.read_text(encoding="utf-8"); self.assertIn("synthConditional", cg); self.assertIn("isApplicativeConditional", cg)
        self.assertIn("applicativePure", cg); self.assertIn("isApplicativeConditional", ad)


if __name__ == "__main__":
    unittest.main()
