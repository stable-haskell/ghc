# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: KnownHofSpecializePass never leaks locals via stale free lists.

Regression: when rewriteBind inlines a Box inside a non-rec let-bound Lam before
round-end repairLocalCapture runs, Lam.free() still names the Box while its body
uses the unboxed local; lamDefOf must inspect c.body() and makeClone must refuse
any top-level closure carrying unbound local variables.
"""

import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402

BUILD = REPO / ".build" / "jvm"

PROBE_SRC = r"""
import ghcjvm.compiler.*;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.*;
import java.nio.file.*;

public final class KnownHofCaptureProbe {
  public static void main(String[] args) throws Exception {
    Doc pos = Reader.read(Files.readAllBytes(Path.of(args[0])));
    Doc out = new KnownHofSpecializePass().apply(new OptCtx(), pos);
    JstgVerify.verify(out);
    for (Item it : out.bindings()) {
      if (it instanceof BindGroup bg) {
        for (Bind b : bg.binds()) {
          if (b.rhs() instanceof Closure c && !c.free().isEmpty()) {
            throw new AssertionError("top closure " + b.binder().id().name() + " has free=" + c.free());
          }
        }
      }
    }
    Doc bad = Reader.read(Files.readAllBytes(Path.of(args[1])));
    Doc badOut = new KnownHofSpecializePass().apply(new OptCtx(), bad);
    if (badOut.bindings().size() != bad.bindings().size()) {
      throw new AssertionError("expected unsound badLam specialization to fail closed");
    }
    System.out.println("HOF_CAPTURE_OK");
  }
}
"""


def _sym(name, mod=None, unit=None, ord_=None, entity="binding", ns="v"):
    d = {"entity": entity, "name": name, "ns": ns}
    if mod:
        d["module"] = mod
    if unit:
        d["unit"] = unit
    if ord_ is not None:
        d["ord"] = ord_
    return d


def _build_doc(ghost=False):
    ptr_con = _sym("Ptr", "GHC.Internal.Ptr", "ghc-internal", entity="constructor", ns="d")
    void_id = _sym("void#", "GHC.Internal.Prim", "ghc-internal")
    raw_addr = _sym("rawAddr", ord_=1)
    box_var = _sym("boxVar", ord_=2)
    lam_var = _sym("lamVar", ord_=3)
    ghost_var = _sym("ghostUnbound", ord_=99)
    c_helper = {
        "binder": {"exported": True, "id": _sym("cHelper", "M", "main"), "reps": ["lifted"]},
        "rhs": {
            "args": [{"id": _sym("hb", ord_=0), "reps": ["lifted"]}, {"id": _sym("hs", ord_=0), "reps": []}],
            "body": {
                "alt_type": {"t": "alg", "tycon": _sym("Ptr", "GHC.Internal.Ptr", "ghc-internal", entity="tycon", ns="t")},
                "alts": [{"binders": [{"id": _sym("hp", ord_=0), "reps": ["addr"]}],
                          "con": {"c": "data", "con": ptr_con},
                          "rhs": {"args": [{"var": _sym("hp", ord_=0)}, {"var": _sym("hp", ord_=0)}],
                                  "e": "op", "op": {"k": "primop", "name": "eqAddr#"}, "result_reps": ["int32"]}}],
                "binder": {"id": _sym("w", ord_=0), "reps": ["lifted"]},
                "e": "case", "scrut": {"args": [], "e": "app", "fun": _sym("hb", ord_=0)},
            },
            "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": ["int32"], "update": "reentrant",
        },
    }
    hof = {
        "binder": {"exported": True, "id": _sym("hof", "M", "main"), "reps": ["lifted"]},
        "rhs": {"args": [{"id": _sym("act", ord_=0), "reps": ["lifted"]}, {"id": _sym("st", ord_=0), "reps": []}],
                "body": {"args": [{"var": void_id}], "e": "app", "fun": _sym("act", ord_=0)},
                "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": ["int32"], "update": "reentrant"},
    }
    lam_arg = ghost_var if ghost else box_var
    lam_bind = {
        "binder": {"id": lam_var, "reps": ["lifted"]},
        "rhs": {"args": [{"id": _sym("v", ord_=1), "reps": []}],
                "body": {"args": [{"var": lam_arg}, {"var": void_id}], "e": "app", "fun": _sym("cHelper", "M", "main")},
                "ccs": "current", "free": [] if ghost else [box_var], "kind": "closure", "type_reps": ["int32"], "update": "reentrant"},
    }
    caller_body = {"binds": [lam_bind], "body": {"args": [{"var": lam_var}, {"var": void_id}], "e": "app", "fun": _sym("hof", "M", "main")}, "e": "let", "rec": False}
    if not ghost:
        box_bind = {"binder": {"id": box_var, "reps": ["lifted"]},
                    "rhs": {"args": [{"var": raw_addr}], "ccs": "current", "con": ptr_con, "kind": "con"}}
        caller_body = {"binds": [box_bind], "body": caller_body, "e": "let", "rec": False}
    caller = {
        "binder": {"exported": True, "id": _sym("caller", "M", "main"), "reps": ["lifted"]},
        "rhs": {"args": ([] if ghost else [{"id": raw_addr, "reps": ["addr"]}]) + [{"id": _sym("s0", ord_=0), "reps": []}],
                "body": caller_body, "ccs": "dont-care", "free": [], "kind": "closure", "type_reps": ["int32"], "update": "reentrant"},
    }
    return {
        "format": "jstg", "version": "2.2-draft", "opt": "-O1", "opt_flags": [], "constructors": [], "tycons": [],
        "requires": [], "externals": [{"arity": 0, "details": "other", "id": void_id, "lf": "absent", "reps": []}],
        "module": {"name": "M", "unit": "main"}, "interface": {"hash": "0" * 32, "imports": []},
        "producer": {"frontend": "w269", "ghc": "9.14"},
        "profile": {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64},
        "bindings": [{"kind": "bind", "rec": False, "binds": [b]} for b in (c_helper, hof, caller)],
    }


class KnownHofCaptureTriadTests(unittest.TestCase):
    def test_regression_positive_and_negative_known_hof_capture(self):
        with tempfile.TemporaryDirectory() as tmp:
            td = Path(tmp)
            pos_p, bad_p = td / "pos.jstg.json", td / "bad.jstg.json"
            pos_p.write_text(json.dumps(_build_doc(ghost=False), sort_keys=True, separators=(",", ":")), encoding="utf-8")
            bad_p.write_text(json.dumps(_build_doc(ghost=True), sort_keys=True, separators=(",", ":")), encoding="utf-8")
            src = td / "KnownHofCaptureProbe.java"
            src.write_text(PROBE_SRC, encoding="utf-8")
            cls_dir = cached_javac([src], [BUILD / "compiler", BUILD / "rts"])
            r = subprocess.run(["java", "-cp", f"{cls_dir}:{BUILD / 'compiler'}:{BUILD / 'rts'}", "KnownHofCaptureProbe", str(pos_p), str(bad_p)],
                               capture_output=True, text=True, timeout=60)
            self.assertEqual(r.returncode, 0, r.stderr)
            self.assertEqual(r.stdout.strip(), "HOF_CAPTURE_OK")
            c = subprocess.run(["java", "-cp", f"{BUILD / 'compiler'}:{BUILD / 'rts'}", "ghcjvm.compiler.Main", "--jar", str(td / "out.jar"), str(pos_p)],
                               capture_output=True, text=True, timeout=60)
            self.assertEqual(c.returncode, 0, c.stderr)


if __name__ == "__main__":
    unittest.main()
