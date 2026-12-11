#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w280-s1b): closure residual dir-path foreign ops.

Regression: unix-2.8.8.0 / directory-1.3.10.0 closure docs carry
``rmdir``/``rename``/``symlink``/``getcwd``/``readlink`` ccall shapes that
Admission refused although ``DirectoryAndProcessOps`` already has exact
legs (``rmdir``/``renamePath``/``symlinkPath``/``getcwd``+buffer write/
``readlinkPath``+buffer write). Positive: the five exact unsafe shapes
compile clean. Negative: safe/interruptible twins, missing size lanes,
wrong results, and leg-less ``mkdir`` (mode-honoring leg absent) /
``chdir`` (no cwd leg) stay refused.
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
      "producer": {"frontend": "w280", "ghc": "9.14"},
      "profile": {"jstg_abi": "jstg-2.0-draft", "machine_model": "jvm64",
        "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14",
        "word_bits": 64}, "requires": [], "tycons": [], "version": "2.0-draft"}
A = ("p", "addr")
CASES = {
  "pos_rmdir": ("rmdir", "unsafe", [A], ["int32"]),
  "pos_rename": ("rename", "unsafe", [A, ("q", "addr")], ["int32"]),
  "pos_symlink": ("symlink", "unsafe", [A, ("q", "addr")], ["int32"]),
  "pos_getcwd": ("getcwd", "unsafe", [A, ("n", "word64")], ["addr"]),
  "pos_readlink": ("readlink", "unsafe", [A, ("buf", "addr"), ("n", "word64")], ["int32"]),
  "neg_rmdir_safe": ("rmdir", "safe", [A], ["int32"]),
  "neg_rename_intr": ("rename", "interruptible", [A, ("q", "addr")], ["int32"]),
  "neg_mkdir_mode": ("mkdir", "unsafe", [A, ("m", "word16")], ["int32"]),
  "neg_chdir": ("chdir", "unsafe", [A], ["int32"]),
  "neg_getcwd_nosize": ("getcwd", "unsafe", [A], ["addr"]),
  "neg_getcwd_result": ("getcwd", "unsafe", [A, ("n", "word64")], ["int32"]),
  "neg_readlink_nosize": ("readlink", "unsafe", [A, ("buf", "addr")], ["int32"]),
  "neg_readlink_lane": ("readlink", "unsafe", [A, ("buf", "addr"), ("n", "int32")], ["int32"]),
}
POS = [n for n in CASES if n.startswith("pos_")]
NEG = [n for n in CASES if n.startswith("neg_")]
def _docs(td):
    paths = {}
    for name, (label, safety, specs, result) in CASES.items():
        p = td / f"W280{name}.jstg.json"
        p.write_text(json.dumps(_doc("W280Mod", label, safety, specs, result),
                                    separators=(",", ":"), sort_keys=True), encoding="utf-8")
        paths[name] = p
    return paths
PROBE = r'''
package ghcjvm.compiler;
import java.nio.file.Path;
public final class W280Probe {
  public static void main(String[] a) throws Exception {
    try { Main.compile(java.util.Arrays.stream(a[0].split(",")).map(Path::of).toList());
      System.out.println("OK " + a[1]); }
    catch (Throwable t) { System.out.println("REFUSED " + a[1] + " " + t.getMessage()); }
  }
}
'''
class W280S1bTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _built() or not _bin("java") or not _bin("javac"):
            raise unittest.SkipTest("no built modules/JDK here")
        cls.td = tempfile.TemporaryDirectory()
        cls.docs = _docs(Path(cls.td.name))
        src = Path(cls.td.name) / "ghcjvm/compiler"; src.mkdir(parents=True)
        (src / "W280Probe.java").write_text(PROBE, encoding="utf-8")
        deps = [BUILD / m for m in ("compiler", "rts", "validator")]
        fresh = cached_javac([COMP / "Admission.java", COMP / "Codegen.java",
            src / "W280Probe.java"], classpath=deps, extra_flags=("-nowarn",), timeout_s=600)
        cls.cp = os.pathsep.join(str(p) for p in [fresh] + deps)
    @classmethod
    def tearDownClass(cls):
        cls.td.cleanup()
    def _run(self, name):
        p = subprocess.run([_bin("java"), "-Xverify:all", "-cp", self.cp,
            "ghcjvm.compiler.W280Probe", str(self.docs[name]), name],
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
        for s in ("DIR_RMDIR_LABEL", "DIR_RENAME_LABEL", "DIR_SYMLINK_LABEL",
                  "DIR_GETCWD_LABEL", "DIR_READLINK_LABEL", "dirPathForeign"):
            self.assertIn(s, adm)
        for s in ("emitDirPathForeign", "renamePath", "symlinkPath",
                  "readlinkPath", "writeRealpathBuffer"):
            self.assertIn(s, cg)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
