#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w285: utf8 multi-case deopt fallback & NoFib -Xmx4g heap.

Regression: (1) JvmDirectWorkerLowering.multi() fell through into multiPair()
when a (#,#) multi case scrutinized a known same-module App whose callee was not
admitted as a JRecTarget (GHC.Internal.Encoding.UTF8.$wgo calling
utf8DecodeCharAddr#), throwing 'jvmDirect: bad multi pair scrutinee'. Fix: emit
deoptCall(app) for non-bignum known App scrutinees with no multi-lane JRecTarget.
(2) FullBackendDriver.start launched UpstreamTestsuiteBatchDriver with -Xmx2g,
OOMing under _sanitized_process_env(). Fix: raise driver default heap to -Xmx4g.
(+): UTF8-shaped multi-case over known unadmitted callee compiles clean with 0
refusals and passes LoaderCheck; FullBackendDriver uses -Xmx4g. (-): unknown-callee
multi app still refuses; validate_compiler_java_opts refuses unsafe JVM flags."""
from __future__ import annotations

import json, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "benchmarks/harness"))
import compile_adapters  # noqa: E402

COMP, VAL, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/validator", ROOT / ".build/jvm/rts"


def _I(n, mod=None, **kw):
    d = {"entity": "binding", "name": n, "ns": "v"}
    if mod:
        d.update(module=mod, unit="main")
    return {**d, **kw}


def _doc(known_helper: bool) -> dict:
    tc = {"entity": "tycon", "module": "M", "name": "P2", "ns": "t", "unit": "main"}
    tup = {"entity": "constructor", "module": "M", "name": "(#,#)", "ns": "d", "unit": "main"}
    lit_w = lambda v: {"l": "number", "type": "word", "value": str(v)}
    lit_i = lambda v: {"l": "number", "type": "int", "value": str(v)}
    clos = lambda args, body, treps=("word", "int"), upd="reentrant", free=(): {
        "args": args, "body": body, "ccs": "dont-care", "free": list(free), "kind": "closure",
        "type_reps": list(treps), "update": upd,
    }
    con_p = lambda a, b: {"arg_reps": [], "args": [a, b], "con": tup, "e": "con"}
    thk = {"binder": {"id": _I("thk", ord=1), "reps": ["lifted"]}, "rhs": clos([], con_p({"lit": lit_w(1)}, {"var": _I("x", ord=0)}), ("lifted",), "updatable", [_I("x", ord=0)])}
    unfit_body = {"binds": [thk], "body": con_p({"lit": lit_w(1)}, {"var": _I("x", ord=0)}), "e": "let", "rec": False}
    b_unfit = {"binder": {"exported": True, "id": _I("unfitHelper", "M"), "reps": ["lifted"]}, "rhs": clos([{"id": _I("x", ord=0), "reps": ["int"]}], unfit_body)}
    scrut = {"args": [{"var": _I("n", ord=0)}], "e": "app", "fun": _I("unfitHelper" if known_helper else "missingExtern", "M")}
    mcase = {
        "alt_type": {"arity": 2, "t": "multi"},
        "alts": [{"binders": [{"id": _I("w", ord=2), "reps": ["word"]}, {"id": _I("i", ord=3), "reps": ["int"]}], "con": {"c": "data", "con": tup}, "rhs": {"args": [{"lit": lit_i(0)}], "e": "app", "fun": _I("go", "M")}}],
        "binder": {"id": _I("ds", ord=4), "reps": ["word", "int"]},
        "e": "case", "scrut": scrut,
    }
    wgo_body = {
        "alt_type": {"rep": "int", "t": "prim"},
        "alts": [
            {"binders": [], "con": {"c": "lit", "lit": lit_i(0)}, "rhs": con_p({"lit": lit_w(0)}, {"lit": lit_i(0)})},
            {"binders": [], "con": {"c": "default"}, "rhs": mcase},
        ],
        "binder": {"id": _I("s", ord=5), "reps": ["int"]},
        "e": "case", "scrut": {"args": [], "e": "app", "fun": _I("n", ord=0)},
    }
    b_go = {"binder": {"exported": True, "id": _I("go", "M"), "reps": ["lifted"]}, "rhs": clos([{"id": _I("n", ord=0), "reps": ["int"]}], wgo_body)}
    binds = [{"binds": ([b_unfit] if known_helper else []) + [b_go], "kind": "bind", "rec": True}]
    return {
        "bindings": binds, "constructors": [{"field_reps": ["word", "int"], "id": tup, "rep_arity": 2, "tag": 1, "tycon": tc}],
        "externals": [], "format": "jstg", "interface": {"hash": "a" * 32, "imports": []}, "module": {"name": "M", "unit": "main"},
        "opt": "-O1", "opt_flags": [], "producer": {"frontend": "w285", "ghc": "9.14"},
        "profile": {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64},
        "requires": [], "tycons": [{"constructors": [{"id": tup, "tag": 1}], "id": tc}], "version": "2.2-draft",
    }


class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 130)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        src = (ROOT / "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java").read_text(encoding="utf-8")
        self.assertIn("if (ctx.isKnownFunction(callee)) {\n          deoptCall(app);", src)
        self.assertIn('self.java, "-Xmx4g"', (ROOT / "benchmarks/harness/compile_adapters.py").read_text(encoding="utf-8"))

    def test_reg_and_pos_utf8_multi_deopt(self) -> None:
        java = shutil.which("java")
        if not (java and COMP.is_dir() and VAL.is_dir() and RTS.is_dir()):
            self.skipTest("missing JDK or .build classes")
        cp = f"{COMP}:{VAL}:{RTS}"
        with tempfile.TemporaryDirectory(prefix="w285utf8-") as td:
            p = Path(td)
            doc_ok, jar_ok = p / "M_ok.jstg.json", p / "ok.jar"
            doc_ok.write_text(json.dumps(_doc(True), separators=(",", ":"), sort_keys=True), encoding="utf-8")
            c = subprocess.run([java, "-cp", cp, "ghcjvm.compiler.Main", "--jar", str(jar_ok), str(doc_ok)], capture_output=True, text=True, timeout=120)
            self.assertEqual(c.returncode, 0, c.stdout + c.stderr)
            self.assertNotIn("bad multi pair scrutinee", c.stdout + c.stderr)
            self.assertNotIn("refused", c.stdout + c.stderr)
            lc = subprocess.run([java, "-cp", cp, "ghcjvm.compiler.LoaderCheck", "--program", str(jar_ok)], capture_output=True, text=True, timeout=60)
            self.assertEqual(lc.returncode, 0, lc.stdout + lc.stderr)
            doc_bad, jar_bad = p / "M_bad.jstg.json", p / "bad.jar"
            doc_bad.write_text(json.dumps(_doc(False), separators=(",", ":"), sort_keys=True), encoding="utf-8")
            neg = subprocess.run([java, "-cp", cp, "ghcjvm.compiler.Main", "--jar", str(jar_bad), str(doc_bad)], capture_output=True, text=True, timeout=120)
            self.assertNotEqual(neg.returncode, 0, "expected unknown extern refusal")

    def test_reg_pos_neg_xmx4g_driver(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w285xmx-") as td:
            (Path(td) / "jvm/compiler").mkdir(parents=True)
            drv = compile_adapters.FullBackendDriver(java="java", source_repo=Path(td), build_root=Path(td), compiler_java_opts=())
            fake_proc = mock.MagicMock()
            fake_proc.stdout.readline.return_value = json.dumps({"ok": True}) + "\n"
            with mock.patch("subprocess.Popen", return_value=fake_proc) as popen:
                try:
                    drv.start(timeout=5.0)
                except compile_adapters.CompileFailed:
                    pass
                cmd = popen.call_args.args[0]
            self.assertIn("-Xmx4g", cmd)
            self.assertNotIn("-Xmx2g", cmd)
            with self.assertRaises(compile_adapters.CompileRefused):
                compile_adapters.validate_compiler_java_opts(["-agentlib:jdwp"])


if __name__ == "__main__":
    unittest.main()
