# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: Stage-1 module specialization budget in JstgOpt.

Regression: massive modules (>900 top-level binds, e.g. Data.Sequence.Internal)
blew past POOL_SAFE=60000 when duplicating passes (ConstructorSpecializePass,
KnownHofSpecializePass, SmallWrapperInlinePass) cloned and expanded bindings.
"""

import json, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402

BUILD = REPO / ".build" / "jvm"

PROBE_SRC = r"""
import ghcjvm.compiler.*;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.*;
import ghcjvm.rts.*;
import java.nio.file.*;
import java.util.*;

public final class OptModuleBudgetProbe {
  public static void main(String[] args) throws Exception {
    Doc small = Reader.read(Files.readAllBytes(Path.of(args[0])));
    Doc large = Reader.read(Files.readAllBytes(Path.of(args[1])));
    if (JstgOpt.exceedsModuleSpecBudget(small)) throw new AssertionError("small exceeded budget");
    if (!JstgOpt.exceedsModuleSpecBudget(large)) throw new AssertionError("large did not exceed budget");
    OptCtx ctx = new OptCtx();
    Doc smallSpec = new KnownHofSpecializePass().apply(ctx, small);
    if (smallSpec == small) throw new AssertionError("expected small HOF specialization to fire");
    if (new SmallWrapperInlinePass().apply(ctx, large) != large
        || new KnownHofSpecializePass().apply(ctx, large) != large
        || new ConstructorSpecializePass().apply(ctx, large) != large) {
      throw new AssertionError("expected large module duplicating passes to skip expansion");
    }
    Doc largeDefault = JstgOpt.run(large, "default", new OptCtx());
    JstgVerify.verify(largeDefault);
    byte[] cls;
    try (var jf = new java.util.jar.JarFile(args[2]);
         var in = jf.getInputStream(jf.getEntry("hs/main/LargeMod.class"))) {
      cls = in.readAllBytes();
    }
    Loader l = new Loader(Map.of("hs/main/LargeMod", cls));
    l.load("hs/main/LargeMod", "hs/main/LargeMod");
    try {
      JstgOpt.exceedsModuleSpecBudget(null);
      throw new AssertionError("expected null doc to fail closed");
    } catch (IllegalArgumentException expected) {}
    System.out.println("OPT_MODULE_BUDGET_OK");
  }
}
"""


def _sym(name, mod=None, unit=None, ord_=None):
    d = {"entity": "binding", "name": name, "ns": "v"}
    if mod: d["module"] = mod
    if unit: d["unit"] = unit
    if ord_ is not None: d["ord"] = ord_
    return d


def _doc(mod, extra_binds):
    void_id = {"entity": "binding", "module": "GHC.Internal.Prim", "name": "void#", "ns": "v", "unit": "ghc-internal"}
    hof = {
        "binder": {"exported": True, "id": _sym("hof", mod, "main"), "reps": ["lifted"]},
        "rhs": {"args": [{"id": _sym("act", ord_=0), "reps": ["lifted"]}, {"id": _sym("st", ord_=0), "reps": []}],
                "body": {"args": [{"var": void_id}], "e": "app", "fun": _sym("act", ord_=0)},
                "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": ["int32"], "update": "reentrant"},
    }
    callee = {
        "binder": {"exported": True, "id": _sym("idInt", mod, "main"), "reps": ["lifted"]},
        "rhs": {"args": [{"id": _sym("n", ord_=0), "reps": ["int32"]}],
                "body": {"args": [{"var": _sym("n", ord_=0)}, {"lit": {"l": "number", "type": "int32", "value": "1"}}],
                         "e": "op", "op": {"k": "primop", "name": "+#"}, "result_reps": ["int32"]},
                "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": ["int32"], "update": "reentrant"},
    }
    lam_v = _sym("lam", ord_=1)
    caller = {
        "binder": {"exported": True, "id": _sym("caller", mod, "main"), "reps": ["lifted"]},
        "rhs": {
            "args": [{"id": _sym("s0", ord_=0), "reps": []}],
            "body": {
                "binds": [{"binder": {"id": lam_v, "reps": ["lifted"]},
                           "rhs": {"args": [{"id": _sym("v", ord_=1), "reps": []}],
                                   "body": {"args": [{"lit": {"l": "number", "type": "int32", "value": "7"}}],
                                            "e": "app", "fun": _sym("idInt", mod, "main")},
                                   "ccs": "current", "free": [], "kind": "closure",
                                   "type_reps": ["int32"], "update": "reentrant"}}],
                "body": {"args": [{"var": lam_v}, {"var": void_id}], "e": "app", "fun": _sym("hof", mod, "main")},
                "e": "let", "rec": False,
            },
            "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": ["int32"], "update": "reentrant",
        },
    }
    binds = [hof, callee, caller] + [
        {"binder": {"exported": True, "id": _sym(f"k{i}", mod, "main"), "reps": ["lifted"]},
         "rhs": {"args": [{"id": _sym("x", ord_=i + 2), "reps": ["int32"]}],
                 "body": {"e": "lit", "lit": {"l": "number", "type": "int32", "value": str(i)}},
                 "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": ["int32"], "update": "reentrant"}}
        for i in range(extra_binds)
    ]
    return {
        "format": "jstg", "version": "2.2-draft", "opt": "-O1", "opt_flags": [], "constructors": [],
        "tycons": [], "requires": [], "externals": [{"arity": 0, "details": "other", "id": void_id, "lf": "absent", "reps": []}],
        "module": {"name": mod, "unit": "main"}, "interface": {"hash": "0" * 32, "imports": []},
        "producer": {"frontend": "w269", "ghc": "9.14"},
        "profile": {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64",
                    "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64},
        "bindings": [{"kind": "bind", "rec": False, "binds": [b]} for b in binds],
    }


class OptModuleBudgetTriadTests(unittest.TestCase):
    def test_regression_positive_and_negative_module_spec_budget(self):
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp)
            sm_p, lg_p, jar = td / "sm.jstg.json", td / "lg.jstg.json", td / "lg.jar"
            sm_p.write_text(json.dumps(_doc("SmallMod", 2), sort_keys=True, separators=(",", ":")))
            lg_p.write_text(json.dumps(_doc("LargeMod", 910), sort_keys=True, separators=(",", ":")))
            cp = f"{BUILD / 'compiler'}:{BUILD / 'rts'}"
            c = subprocess.run(["java", "-cp", cp, "ghcjvm.compiler.Main", "--jar", str(jar), str(lg_p)],
                               capture_output=True, text=True, timeout=60)
            self.assertEqual(c.returncode, 0, c.stderr)
            probe = td / "OptModuleBudgetProbe.java"
            probe.write_text(PROBE_SRC, encoding="utf-8")
            cls_dir = cached_javac([probe], [BUILD / "compiler", BUILD / "rts"])
            r = subprocess.run(["java", "-Xverify:all", "-cp", f"{cls_dir}:{cp}",
                                "OptModuleBudgetProbe", str(sm_p), str(lg_p), str(jar)],
                               capture_output=True, text=True, timeout=60)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertEqual(r.stdout.strip(), "OPT_MODULE_BUDGET_OK")


if __name__ == "__main__":
    unittest.main()
