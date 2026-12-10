# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w271-s1c): th/ splice audit + stale-req_th XPASS.

Regression: ``ClosedFam1TH``, ``TH_overloaded_csp`` and
``Lift_ByteArray`` genuinely pass the PureThPhaseHook gate (focused
probe over the pinned sources: ``evaluateSource`` admits all three),
yet ingest as ``UNEXPECTED_PASS``. Cause (w254 model): upstream
file-scoped ``setTestOpts(req_th)`` in ``th/all.T`` /
``th/overloaded/all.T`` funnels to ``expect='fail'`` when the lane
honestly reports ``have_interp=False``; a real PureTH pass therefore
surfaces as XPASS while stock reports PASS. Same shape for inline
``req_th`` in ``annotations/should_fail`` (compile_fail runners).

Fix (matrix only, no oracle weakened): ``classify_ingested`` maps a
raw unexpected pass to PASS only when its sole expectation is that
stale req_th/req_interp gate (inline, or file-scoped th suites) and
the test carries no genuine ``expect_broken``/``expect_fail`` gate.
Genuine expect_broken XPASS stays ``UNEXPECTED_PASS``.

Positive (+): the three pinned th sources admit in the real Java
gate; inline-req_th compile_fail XPASS normalizes to PASS.
Negative (-): expect_broken/expect_fail XPASS preserved; gateless
XPASS preserved; raw FAIL spellings never become PASS/XPASS via the
stale gate; ``runIO`` splice still refused by the Java gate.
"""
from __future__ import annotations
import importlib.util
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
PIN = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"
           "/testsuite/tests/th")
THREE = {"ClosedFam1TH": PIN / "ClosedFam1TH.hs",
         "TH_overloaded_csp": PIN / "overloaded/TH_overloaded_csp.hs",
         "Lift_ByteArray": PIN / "Lift_ByteArray.hs"}


def _load(name):
    spec = importlib.util.spec_from_file_location(
        "w271_" + name, str(ROOT / "scripts" / (name + ".py")))
    mod = importlib.util.module_from_spec(spec)
    sys.modules["w271_" + name] = mod
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")
CI = tpm.classify_ingested


class Regression(unittest.TestCase):
    def test_th_xpass_is_stale_req_th_not_failure(self):
        for name, suite in (("ClosedFam1TH", "th"),
                            ("Lift_ByteArray", "th"),
                            ("TH_overloaded_csp", "th/overloaded")):
            t = {"id": f"{suite}:{name}", "s": suite, "r": "compile"}
            self.assertEqual(CI("unexpected_pass", t, "normal",
                                apply_gates=False), "PASS", name)
            self.assertEqual(CI("XPASS", t, "normal",
                                apply_gates=False), "PASS", name)


class Positive(unittest.TestCase):
    def test_annotations_should_fail_req_th_xpass_passes(self):
        t = {"id": "annotations/should_fail:annfail01",
             "s": "annotations/should_fail", "r": "compile_fail",
             "g": ["req_th"]}
        self.assertEqual(CI("unexpected_pass", t, "normal",
                            apply_gates=False), "PASS")

    def test_java_gate_admits_three_pinned_sources(self):
        if not all(p.is_file() for p in THREE.values()):
            self.skipTest("pinned GHC source unavailable")
        from _jvm_test_cache import cached_javac
        src = ("import ghcjvm.compiler.driver.*;\n"
               "import java.nio.file.*;\n"
               "public class Probe271 {\n"
               " public static void main(String[] a) throws Exception {\n"
               "  for (String p : a) {\n"
               "   String s = Files.readString(Path.of(p));\n"
               "   System.out.println(PureThPhaseHook.evaluateSource(p, s)"
               " + \"|\" + PureThPhaseHook.findImpurity(s));\n"
               "  }}}\n")
        with tempfile.TemporaryDirectory() as tmp:
            probe = Path(tmp) / "Probe271.java"
            probe.write_text(src)
            cls = cached_javac(
                [probe], [ROOT / ".build/jvm/compiler",
                          ROOT / ".build/jvm/rts",
                          ROOT / ".build/jvm/validator"])
            out = subprocess.run(
                ["java", "-cp", f"{tmp}:{cls}:" +
                 ":".join(str(ROOT / d) for d in
                          (".build/jvm/compiler", ".build/jvm/rts",
                           ".build/jvm/validator")),
                 "Probe271", *[str(p) for p in THREE.values()],
                 str(PIN / "T2700.hs")],
                capture_output=True, text=True, timeout=120)
        lines = out.stdout.strip().splitlines()
        self.assertEqual(out.returncode, 0, out.stderr)
        self.assertEqual(len(lines), 4, out.stdout)
        for line in lines[:3]:  # splice/reify/decl shapes admit
            self.assertTrue(line.startswith("Optional.empty|"), line)
        self.assertIn("CatRunIO", lines[3])  # runIO still refused
        self.assertIn("runIO", lines[3])


class Negative(unittest.TestCase):
    def test_genuine_expect_broken_xpass_preserved(self):
        t = {"id": "th:ClosedFam1TH", "s": "th", "r": "compile",
             "g": ["req_th", "expect_broken"], "xb": [[123, []]]}
        self.assertEqual(CI("unexpected_pass", t, "normal",
                            apply_gates=False), "UNEXPECTED_PASS")

    def test_expect_fail_and_gateless_xpass_preserved(self):
        ef = {"id": "x:T", "s": "th", "r": "compile", "g": ["expect_fail"]}
        bare = {"id": "codeGen/should_run:PopCnt",
                "s": "codeGen/should_run", "r": "compile"}
        for t in (ef, bare):
            self.assertEqual(CI("unexpected_pass", t, "normal",
                                apply_gates=False), "UNEXPECTED_PASS")

    def test_raw_fail_never_pass_via_stale_gate(self):
        t = {"id": "th:ClosedFam1TH", "s": "th", "r": "compile"}
        for raw in ("FAIL", "FAIL:COMPILE", "unexpected_failure"):
            self.assertEqual(CI(raw, t, "normal", apply_gates=False),
                             "FAIL", raw)


if __name__ == "__main__":
    unittest.main()
