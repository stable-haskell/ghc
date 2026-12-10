#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w276-s1a): text-2.1.3 foreign lowering.

Regression: ``Data.Text.Encoding`` refused ``foreign operation
_hs_text_is_ascii``; the closure also carries ``_hs_text_is_ascii_offset``,
``_hs_text_measure_off``, ``_hs_text_memchr``, ``_hs_text_reverse`` and
bytestring ``_hs_bytestring_int_dec_padded9``, all refused.
Positive: all six exact ccall-unsafe-static shapes compile clean.
Negative: unknown ``_hs_*`` names (incl. ``_hs_text_encode_utf8``),
safe/wrong-lane/wrong-result variants refuse deterministically.
"""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMP = ROOT / "jvm/compiler/src/ghcjvm/compiler"
BUILD = ROOT / ".build/jvm"
def _bin(n):
    h = os.environ.get("JAVA_HOME", "")
    c = Path(h) / "bin" / n if h else None
    return str(c) if c and c.is_file() else shutil.which(n)
def _built():
    return all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator"))
def I(name, mod=None, unit=None, o=None):
    d = {"entity": "binding", "name": name, "ns": "v"}
    d.update({k: v for k, v in (("module", mod), ("unit", unit), ("ord", o)) if v is not None})
    return d
def B(i, reps):
    return {"id": i, "reps": reps}
def _doc(mod, label, safety, specs, result):
    binders = [B(I(n, o=i), [r]) for i, (n, r) in enumerate(specs)]
    binders.append(B(I("s0", o=len(specs)), []))
    args = [{"var": I(n, o=i)} for i, (n, _r) in enumerate(specs)]
    args.append({"var": I("s0", o=len(specs))})
    op = {"args": args, "e": "op", "result_reps": result,
          "op": {"conv": "ccall", "is_function": True, "k": "foreign",
                 "label": label, "safety": safety, "target": "static"}}
    clos = {"args": binders, "body": op, "ccs": "dont-care", "free": [],
            "kind": "closure", "type_reps": result, "update": "reentrant"}
    entry = B(I("entry", mod, "main"), result)
    entry["exported"] = True
    return {"bindings": [{"binds": [{"binder": entry, "rhs": clos}],
             "kind": "bind", "rec": False}],
      "constructors": [], "externals": [], "format": "jstg",
      "interface": {"hash": "a" * 32, "imports": []},
      "module": {"name": mod, "unit": "main"}, "opt": "-O0", "opt_flags": [],
      "producer": {"frontend": "w276", "ghc": "9.14"},
      "profile": {"jstg_abi": "jstg-2.0-draft", "machine_model": "jvm64",
        "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14",
        "word_bits": 64}, "requires": [], "tycons": [], "version": "2.0-draft"}
U, W = "unlifted", "word64"
CASES = {
  "t_is_ascii": ("_hs_text_is_ascii", "unsafe", [("s", "addr"), ("e", "addr")], ["word64"]),
  "t_is_ascii_off": ("_hs_text_is_ascii_offset", "unsafe", [("a", U), ("o", W), ("l", W)], ["word64"]),
  "t_measure": ("_hs_text_measure_off", "unsafe", [("a", U), ("o", W), ("l", W), ("c", W)], ["int64"]),
  "t_memchr": ("_hs_text_memchr", "unsafe", [("a", U), ("o", W), ("l", W), ("n", "word8")], ["int64"]),
  "t_reverse": ("_hs_text_reverse", "unsafe", [("d", U), ("a", U), ("o", W), ("l", W)], []),
  "t_pad9": ("_hs_bytestring_int_dec_padded9", "unsafe", [("v", "int32"), ("b", "addr")], []),
  "neg_encode": ("_hs_text_encode_utf8", "unsafe", [("a", U), ("o", W), ("l", W)], ["int64"]),
  "neg_bogus": ("_hs_text_bogus", "unsafe", [("a", U)], ["int64"]),
  "neg_measure_safe": ("_hs_text_measure_off", "safe", [("a", U), ("o", W), ("l", W), ("c", W)], ["int64"]),
  "neg_measure_lane": ("_hs_text_measure_off", "unsafe", [("a", U), ("o", "int64"), ("l", W), ("c", W)], ["int64"]),
  "neg_reverse_res": ("_hs_text_reverse", "unsafe", [("d", U), ("a", U), ("o", W), ("l", W)], ["int64"]),
  "neg_is_ascii_lane": ("_hs_text_is_ascii", "unsafe", [("s", U), ("e", "addr")], ["word64"]),
  "neg_pad9_lane": ("_hs_bytestring_int_dec_padded9", "unsafe", [("v", W), ("b", "addr")], []),
}
POS = [n for n in CASES if not n.startswith("neg_")]
NEG = [n for n in CASES if n.startswith("neg_")]
def _docs(td):
    paths = {}
    for name, (label, safety, specs, result) in CASES.items():
        p = td / f"W276{name}.jstg.json"
        p.write_text(json.dumps(_doc("W276Mod", label, safety, specs, result),
                                    separators=(",", ":"), sort_keys=True), encoding="utf-8")
        paths[name] = p
    return paths
PROBE = r'''
package ghcjvm.compiler;
import java.nio.file.Path;
public final class W276Probe {
  public static void main(String[] a) throws Exception {
    try { Main.compile(java.util.Arrays.stream(a[0].split(",")).map(Path::of).toList());
      System.out.println("OK " + a[1]); }
    catch (Throwable t) { System.out.println("REFUSED " + a[1] + " " + t.getMessage()); }
  }
}
'''
class W276S1aTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _built() or not _bin("java") or not _bin("javac"):
            raise unittest.SkipTest("no built modules/JDK here")
        cls.td = tempfile.TemporaryDirectory()
        cls.docs = _docs(Path(cls.td.name))
        src = Path(cls.td.name) / "ghcjvm/compiler"; src.mkdir(parents=True)
        (src / "W276Probe.java").write_text(PROBE, encoding="utf-8")
        deps = [BUILD / m for m in ("compiler", "rts", "validator")]
        fresh = cached_javac([COMP / "Admission.java", COMP / "Codegen.java",
            src / "W276Probe.java"], classpath=deps, extra_flags=("-nowarn",), timeout_s=600)
        cls.cp = os.pathsep.join(str(p) for p in [fresh] + deps)
    @classmethod
    def tearDownClass(cls):
        cls.td.cleanup()
    def _run(self, name):
        p = subprocess.run([_bin("java"), "-Xverify:all", "-cp", self.cp,
            "ghcjvm.compiler.W276Probe", str(self.docs[name]), name],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        return p.stdout + p.stderr
    def test_regression_and_positive_compile_clean(self):
        for n in POS:
            out = self._run(n)
            self.assertIn(f"OK {n}", out, out)
            self.assertNotIn("refused", out)
    def test_negative_still_refused(self):
        for n in NEG:
            out = self._run(n)
            self.assertIn("refused", out, n)
    def test_source_pins(self):
        adm = (COMP / "Admission.java").read_text(); cg = (COMP / "Codegen.java").read_text()
        for s in ("textForeign", "TEXT_MEASURE_OFF_LABEL", "TEXT_REVERSE_LABEL",
                  "ASCII_INT_DEC_PADDED9_LABEL"):
            self.assertIn(s, adm)
        for s in ("emitTextForeign", "emitTextMeasureOff", "MT_BAOPS_INDEX_WORD8",
                  "emitTextWindow"):
            self.assertIn(s, cg)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
