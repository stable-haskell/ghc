#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w281): pool-budget $direct/$sdirect gates.
Reg: oversized module compiles <= POOL_SAFE; Pos: normal keeps $sdirect; Neg: >cap refuses."""
from __future__ import annotations
import glob, json, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMP, BUILD = ROOT / "jvm/compiler/src/ghcjvm/compiler", ROOT / ".build/jvm"

def _bin(n):
    h = os.environ.get("JAVA_HOME", "")
    c = Path(h) / "bin" / n if h else None
    if c and c.is_file(): return str(c)
    return shutil.which(n) or (sorted(glob.glob(f"/nix/store/*temurin-bin-25.0.3/bin/{n}")) or [None])[0]

def _built(): return all((BUILD / m).is_dir() for m in ("compiler", "rts", "validator"))

def _ident(name, o=None, mod=None):
    d = {"entity": "binding", "name": name, "ns": "v"}
    if mod:
        d.update(module=mod, unit="main")
    if o is not None:
        d["ord"] = o
    return d

def _doc(mod, n, nargs):
    binds = []
    for i in range(n):
        args = [{"id": _ident(f"a{j}", o=j), "reps": ["int"]} for j in range(nargs)]
        clos = {"args": args, "body": {"e": "lit", "lit": {"l": "number",
                "type": "int", "value": "7"}}, "ccs": "dont-care", "free": [],
                "kind": "closure", "type_reps": ["int"], "update": "reentrant"}
        entry = {"id": _ident(f"f{i}", o=i, mod=mod), "reps": ["int"] * nargs,
                 "exported": True}
        binds.append({"binds": [{"binder": entry, "rhs": clos}],
                      "kind": "bind", "rec": False})
    return {"bindings": binds, "constructors": [], "externals": [],
            "format": "jstg", "interface": {"hash": "a" * 32, "imports": []},
            "module": {"name": mod, "unit": "main"}, "opt": "-O0",
            "opt_flags": [], "producer": {"frontend": "w281", "ghc": "9.14"},
            "profile": {"jstg_abi": "jstg-2.0-draft", "machine_model": "jvm64",
                        "profile_id": "stable-ghc-9.14",
                        "source_profile": "stable-ghc-9.14", "word_bits": 64},
            "requires": [], "tycons": [], "version": "2.0-draft"}

# (name, module, n_fns, nargs): 3400 1-arg fns project 8/5*floor > 60000
# with $sdirect (floor ~40867) but fit gated; 16000 5-arg fns are never
# $direct-capable and their floor alone is 4*16000+64 > 60000.
CASES = {"pos": ("W281Pos", 10, 1), "reg": ("W281Reg", 3400, 1),
         "neg": ("W281Neg", 16000, 5)}
PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.rts.Loader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.Map;
public final class W281Probe {
  public static void main(String[] a) throws Exception {
    try {
      Map<String, byte[]> out = Main.compile(java.util.List.of(Path.of(a[0])));
      int checked = 0, sdirect = 0, direct = 0, classSd = 0;
      for (Map.Entry<String, byte[]> e : out.entrySet()) {
        String body = new String(e.getValue(), StandardCharsets.ISO_8859_1);
        if (e.getKey().endsWith(".class")) {
          String in = e.getKey().substring(0, e.getKey().length() - 6);
          String px = in.indexOf('$') >= 0 ? in.substring(0, in.indexOf('$')) : in;
          classSd += body.split("\\$sdirect", -1).length - 1;
          try { Loader.check(in, px, e.getValue()); checked++; }
          catch (Throwable r) { System.out.println("LOADER-REJECT " + r); }
        } else {
          sdirect += body.split("\\$sdirect", -1).length - 1;
          direct += body.split("\"direct\"", -1).length - 1;
        }
      }
      System.out.println("COMPILED checked=" + checked + " manifestSdirect="
          + sdirect + " manifestDirect=" + direct + " classSdirect=" + classSd);
    } catch (Throwable t) { System.out.println("REFUSED " + t.getMessage()); }
  }
}
'''
class W281PoolBudgetTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _built() or not _bin("java") or not _bin("javac"):
            raise unittest.SkipTest("no built modules/JDK here")
        cls.td = tempfile.TemporaryDirectory()
        cls.docs = {}
        for name, (mod, n, nargs) in CASES.items():
            p = Path(cls.td.name) / f"{mod}.jstg.json"
            p.write_text(json.dumps(_doc(mod, n, nargs), separators=(",", ":"),
                                    sort_keys=True), encoding="utf-8")
            cls.docs[name] = p
        src = Path(cls.td.name) / "ghcjvm/compiler"; src.mkdir(parents=True)
        (src / "W281Probe.java").write_text(PROBE, encoding="utf-8")
        deps = [BUILD / m for m in ("compiler", "rts", "validator")]
        fresh = cached_javac([COMP / "Main.java", COMP / "Admission.java",
                              COMP / "Codegen.java", src / "W281Probe.java"],
                             classpath=deps, extra_flags=("-nowarn",),
                             timeout_s=600)
        cls.cp = os.pathsep.join(str(p) for p in [fresh] + deps)
    @classmethod
    def tearDownClass(cls): cls.td.cleanup()
    def _run(self, name):
        p = subprocess.run([_bin("java"), "-Xverify:all", "-cp", self.cp,
                            "ghcjvm.compiler.W281Probe", str(self.docs[name])],
                           cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        return p.stdout + p.stderr
    def test_regression_oversized_module_compiles_loader_clean(self):
        out = self._run("reg")
        self.assertIn("COMPILED", out, out)
        self.assertNotIn("REFUSED", out, out)
        self.assertNotIn("LOADER-REJECT", out, out)
        self.assertNotIn("ClassFormatError", out, out)
        self.assertRegex(out, r"checked=[1-9]")
        # $sdirect gate engaged: no forwarders survive in manifest/class.
        self.assertIn("manifestSdirect=0", out, out)
        self.assertIn("classSdirect=0", out, out)
    def test_positive_normal_module_keeps_direct_fast_paths(self):
        out = self._run("pos")
        self.assertIn("COMPILED", out, out)
        self.assertNotIn("LOADER-REJECT", out, out)
        self.assertRegex(out, r"manifestSdirect=[1-9]")
        self.assertRegex(out, r"manifestDirect=[1-9]")
        self.assertRegex(out, r"classSdirect=[1-9]")
    def test_negative_baseline_over_cap_still_refused_pool_safe(self):
        out = self._run("neg")
        self.assertIn("REFUSED", out, out)
        self.assertIn("POOL_SAFE=60000", out, out)
        self.assertNotIn("COMPILED", out, out)
    def test_source_pins_cap_untouched(self):
        cg = (COMP / "Codegen.java").read_text(encoding="utf-8")
        mn = (COMP / "Main.java").read_text(encoding="utf-8")
        cl = (COMP / "ClassLimits.java").read_text(encoding="utf-8")
        for s in ("sdirectGated", "directGated", "projectedPool",
                  "poolFloorEstimate(dispatchedWithSdirect"):
            self.assertIn(s, cg)
        for s in ("poolDirectGated", "POOL_SAFE", "METHODS_SAFE"):
            self.assertIn(s, mn)
        self.assertIn("POOL_SAFE = 60000", cl)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
