#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w279-px-ioob): text bounds failure must pass Loader.

Regression: ``Codegen.emitTextFail`` emitted ``new
java/lang/IndexOutOfBoundsException`` directly in module classes;
``Loader.check`` refuses it (outside module/runtime/java.lang
allowlists), failing 925 Pixel ``ghcjvm-assemble`` tests.  The fix
routes the throw through allowlisted ``RtsExceptions.indexOutOfBounds``
(invokestatic + athrow, message preserved).  Its return type is the
allowlisted ``ArithmeticException`` carrier: an IOOB/RuntimeException
descriptor return is itself refused by Loader's descriptor scan
(verified empirically against ``Loader.check``), and Object fails
verification at ``athrow``.
Positive: text measure doc compiles, every entry passes Loader.check,
no direct IOOB reference remains, helper returns the pinned message.
Negative: unknown ``_hs_*`` label still refused; no direct-IOOB refs.
"""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMP = ROOT / "jvm/compiler/src/ghcjvm/compiler"
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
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
def _doc(mod, label, specs, result):
    binders = [B(I(n, o=i), [r]) for i, (n, r) in enumerate(specs)]
    binders.append(B(I("s0", o=len(specs)), []))
    args = [{"var": I(n, o=i)} for i, (n, _r) in enumerate(specs)]
    args.append({"var": I("s0", o=len(specs))})
    op = {"args": args, "e": "op", "result_reps": result,
          "op": {"conv": "ccall", "is_function": True, "k": "foreign",
                 "label": label, "safety": "unsafe", "target": "static"}}
    clos = {"args": binders, "body": op, "ccs": "dont-care", "free": [],
            "kind": "closure", "type_reps": result, "update": "reentrant"}
    entry = B(I("entry", mod, "main"), result)
    entry["exported"] = True
    return {"bindings": [{"binds": [{"binder": entry, "rhs": clos}],
             "kind": "bind", "rec": False}],
      "constructors": [], "externals": [], "format": "jstg",
      "interface": {"hash": "a" * 32, "imports": []},
      "module": {"name": mod, "unit": "main"}, "opt": "-O0", "opt_flags": [],
      "producer": {"frontend": "w279", "ghc": "9.14"},
      "profile": {"jstg_abi": "jstg-2.0-draft", "machine_model": "jvm64",
        "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14",
        "word_bits": 64}, "requires": [], "tycons": [], "version": "2.0-draft"}
U, W = "unlifted", "word64"
CASES = {
  "pos_measure": ("_hs_text_measure_off", [("a", U), ("o", W), ("l", W), ("c", W)], ["int64"]),
  "neg_bogus": ("_hs_text_bogus", [("a", U)], ["int64"]),
}
PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.rts.Loader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.Map;
public final class W279Probe {
  public static void main(String[] a) throws Exception {
    try {
      Map<String, byte[]> out = Main.compile(java.util.List.of(Path.of(a[0])));
      int checked = 0; boolean direct = false, helper = false;
      for (Map.Entry<String, byte[]> e : out.entrySet()) {
        if (!e.getKey().endsWith(".class")) continue;
        String in = e.getKey().substring(0, e.getKey().length() - 6);
        String px = in.indexOf('$') >= 0 ? in.substring(0, in.indexOf('$')) : in;
        String body = new String(e.getValue(), StandardCharsets.ISO_8859_1);
        direct |= body.contains("java/lang/IndexOutOfBoundsException");
        helper |= body.contains("indexOutOfBounds");
        try { Loader.check(in, px, e.getValue()); checked++; }
        catch (Loader.Rejected r) { System.out.println("LOADER-REJECT " + r.getMessage()); }
      }
      System.out.println("COMPILED checked=" + checked + " direct=" + direct + " helper=" + helper);
    } catch (Throwable t) { System.out.println("REFUSED " + t.getMessage()); }
    try {
      Object ex = Class.forName("ghcjvm.rts.RtsExceptions")
          .getMethod("indexOutOfBounds", String.class).invoke(null, "w279 bounds msg");
      System.out.println("HELPER " + ex.getClass().getName() + " " + ((Throwable) ex).getMessage());
      try { throw (Throwable) ex; } catch (Throwable t) { System.out.println("HELPER-THROW " + t.getMessage()); }
    } catch (NoSuchMethodException ns) { System.out.println("NO-HELPER"); }
  }
}
'''
class W279PxIoobTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _built() or not _bin("java") or not _bin("javac"):
            raise unittest.SkipTest("no built modules/JDK here")
        cls.td = tempfile.TemporaryDirectory()
        cls.docs = {}
        for name, (label, specs, result) in CASES.items():
            p = Path(cls.td.name) / f"W279{name}.jstg.json"
            p.write_text(json.dumps(_doc("W279Mod", label, specs, result),
                                    separators=(",", ":"), sort_keys=True), encoding="utf-8")
            cls.docs[name] = p
        src = Path(cls.td.name) / "ghcjvm/compiler"; src.mkdir(parents=True)
        (src / "W279Probe.java").write_text(PROBE, encoding="utf-8")
        deps = [BUILD / m for m in ("compiler", "rts", "validator")]
        fresh = cached_javac([COMP / "Admission.java", COMP / "Codegen.java",
            RTS / "RtsExceptions.java", src / "W279Probe.java"],
            classpath=deps, extra_flags=("-nowarn",), timeout_s=600)
        cls.cp = os.pathsep.join(str(p) for p in [fresh] + deps)
    @classmethod
    def tearDownClass(cls):
        cls.td.cleanup()
    def _run(self, name):
        p = subprocess.run([_bin("java"), "-Xverify:all", "-cp", self.cp,
            "ghcjvm.compiler.W279Probe", str(self.docs[name])],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        return p.stdout + p.stderr
    def test_regression_loader_clean_no_direct_ioob(self):
        out = self._run("pos_measure")
        self.assertIn("COMPILED", out, out)
        self.assertNotIn("LOADER-REJECT", out, out)
        self.assertNotIn("direct=true", out, out)
        self.assertIn("HELPER java.lang.ArithmeticException w279 bounds msg", out, out)
        self.assertIn("HELPER-THROW w279 bounds msg", out, out)
    def test_positive_helper_ref_and_loader_pass(self):
        out = self._run("pos_measure")
        self.assertIn("helper=true", out, out)
        self.assertRegex(out, r"checked=[1-9]")
    def test_negative_unknown_label_refused(self):
        self.assertIn("refused W279Mod.entry: foreign operation _hs_text_bogus", self._run("neg_bogus"))
    def test_source_pins(self):
        cg = (COMP / "Codegen.java").read_text(); rx = (RTS / "RtsExceptions.java").read_text()
        self.assertNotIn("CD_INDEX_OOB", cg)
        self.assertIn('"indexOutOfBounds"', cg)
        self.assertIn("public static ArithmeticException indexOutOfBounds(String message)", rx)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
