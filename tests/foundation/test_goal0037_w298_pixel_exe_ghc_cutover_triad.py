#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w298-g02 pixel/exe:ghc cutover triad (INV-QUAL-007).
Regression: pixel/closure builders hard-wired the legacy Java compiler
(ghcjvm.compiler.Main subprocess), so no lane could run stage1 exe:ghc.
Positive (+): --backend-driver/GHC_JVM_BACKEND_DRIVER=exe-ghc (and GHC_JVM_USE_EXE_GHC=1)
resolves exe:ghc; exe_closure_argv compiles real .jstg.json via --target=jvm --boot-archive
and real .hs via --make -c under poisoned shims; java25 -Xverify:all + Loader.check classify.
Negative (-): unknown driver/missing exe/stale JSTG version fail closed.
"""
from __future__ import annotations
import glob, json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
import build_testsuite_closure as closure_mod
import build_testsuite_closure_jar as jar_mod
ROOT = Path(__file__).resolve().parents[2]
EXE = ROOT / ".build/goal0037/stage1/ghc"
HDR = {"format": "jstg", "interface": {"hash": "0" * 32, "imports": []}, "opt": "-O0", "opt_flags": [],
       "producer": {"frontend": "ghc-jvm-frontend 0.1", "ghc": "9.14"},
       "profile": {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14",
                   "source_profile": "stable-ghc-9.14", "word_bits": 64}, "requires": [], "version": "2.2-draft"}
def ident(n, m=None, o=None):
    d = {"entity": "binding", "name": n, "ns": "v"}
    if m: d.update({"module": m, "unit": "probe"})
    if o is not None: d["ord"] = o
    return d
def binder(i, reps, exp=False):
    return {"exported": True, "id": i, "reps": reps} if exp else {"id": i, "reps": reps}
def doc(mod, binds):
    bs = [{"kind": "bind", "rec": False, "binds": [b]} for b in binds]
    return {**HDR, "module": {"name": mod, "unit": "probe"}, "bindings": bs, "constructors": [], "externals": [], "tycons": []}
def litbind(top, mod, val):
    return {"binder": binder(ident(top, mod), ["lifted"], True),
            "rhs": {"kind": "closure", "update": "updatable", "ccs": "dont-care", "free": [],
                    "args": [binder(ident("wild", None, 0), ["int"])],
                    "body": {"e": "lit", "lit": {"l": "number", "type": "int", "value": str(val)}}}}
PROBE = """import ghcjvm.rts.Loader;
import java.util.zip.ZipFile;
public class LoaderProbe {
  public static void main(String[] a) throws Exception {
    int ok = 0, rej = 0;
    try (ZipFile zf = new ZipFile(a[0])) {
      var es = zf.entries();
      while (es.hasMoreElements()) {
        var e = es.nextElement();
        if (!e.getName().endsWith(".class")) continue;
        String n = e.getName().substring(0, e.getName().length() - 6);
        try { Loader.check(n, n, zf.getInputStream(e).readAllBytes()); ok++; }
        catch (Loader.Rejected r) { rej++; System.out.println("LOADER-REJECT " + n); }
      }
    }
    System.out.println("LOADER-PROBE ok=" + ok + " rejected=" + rej);
  }
}
"""
def find_java():
    c = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    return next((x for x in c + sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""] if x and Path(x).is_file()), "")
def run(cmd, cwd, env=None, timeout=600):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
@unittest.skipUnless(EXE.is_file(), "stage1 exe:ghc absent")
class PixelExeGhcTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w298-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); cls.java = find_java(); assert cls.java, "java25 not found"
        shims = cls.work / "shims"; shims.mkdir(); cls.hits = cls.work / "hits.log"
        for t in ("java", "javac", "ghc"):
            s = shims / t; s.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n"); s.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{shims}:{os.environ['PATH']}")
        (cls.work / "Boot.jstg.json").write_text(json.dumps(doc("Probe.Boot", [litbind("boot", "Probe.Boot", 7)])))
        (cls.work / "LibDoc.jstg.json").write_text(json.dumps(doc("Probe.Lib", [litbind("answer", "Probe.Lib", 42)])))
        (cls.work / "Lib.hs").write_text("module Lib where\nanswer :: Int -> Int\nanswer x = x + 1\n")
        cls.poison = cls.work / "jvm-compiler-poison.jar"; cls.poison.write_bytes(b"POISON")
    def loader_classify(self, jar):
        n = sum(1 for x in zipfile.ZipFile(jar).namelist() if x.endswith(".class"))
        src = self.work / "LoaderProbe.java"
        if not src.exists(): src.write_text(PROBE)
        lp = ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java"
        lp = lp if lp.is_file() else Path("/Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Loader.java")
        cp = cached_javac([lp, src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(lp.parents[2])),
                          javac_bin=str(Path(self.java).parent / "javac"))
        p = run([self.java, "-Xverify:all", "-cp", str(cp), "LoaderProbe", str(jar)], self.work, timeout=300)
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-1500:])
        line = [x for x in p.stdout.splitlines() if x.startswith("LOADER-PROBE")][0]
        ok = int(line.split("ok=")[1].split()[0]); rej = int(line.split("rejected=")[1].split()[0])
        self.assertGreater(n, 0); self.assertEqual(ok + rej, n); return ok, rej
    def test_positive_exe_ghc_resolution_and_argv(self):
        self.assertEqual(closure_mod.resolve_backend_driver(env={"GHC_JVM_USE_EXE_GHC": "1"}, exe=EXE), "exe-ghc")
        self.assertEqual(closure_mod.resolve_backend_driver("java-compiler", env={"GHC_JVM_USE_EXE_GHC": "1"}, exe=EXE), "java-compiler")
        self.assertEqual(closure_mod.resolve_backend_driver(env={"GHC_JVM_BACKEND_DRIVER": "exe-ghc"}, exe=EXE), "exe-ghc")
        self.assertEqual(closure_mod.resolve_backend_driver(env={}, exe=EXE), "exe-ghc")
        self.assertEqual(closure_mod.resolve_backend_driver(env={}, exe=False), "java-compiler")
        self.assertEqual(closure_mod.require_exe_ghc("exe-ghc", env={"GHC_JVM_EXE": str(EXE)}), EXE)
        out = self.work / "closure.jar"
        argv = jar_mod.exe_closure_argv(EXE, out, [self.work / "Boot.jstg.json"], [self.work / "LibDoc.jstg.json"])
        joined = " ".join(argv)
        self.assertIn("--boot-archive", argv); self.assertNotIn("jvm" + "/compiler/", joined)
        self.assertNotIn("ghcjvm.compiler.Main", joined); self.assertNotIn(str(self.poison), joined)
    def test_positive_real_docs_and_hs_jars_execute_xverify(self):
        out = self.work / "closure.jar"
        argv = jar_mod.exe_closure_argv(EXE, out, [self.work / "Boot.jstg.json"], [self.work / "LibDoc.jstg.json"])
        p = run(argv, self.work, env=self.env); self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-1500:])
        self.assertFalse(self.hits.exists(), "poisoned java/javac/ghc shim invoked by exe lane")
        v = run([self.java, "-Xverify:all", "-jar", str(out), str(out)], self.work, timeout=300)
        self.assertEqual(v.returncode, 0, (v.stdout + v.stderr)[-1500:])
        self.loader_classify(out)
        hsjar = self.work / "libhs.jar"
        p2 = run([str(EXE), "--make", "-c", "--target=jvm", "-o", str(hsjar), "Lib.hs"], self.work, env=self.env)
        self.assertEqual(p2.returncode, 0, (p2.stdout + p2.stderr)[-1500:])
        self.assertFalse(self.hits.exists())
        self.assertTrue(any(n.endswith("Unit.class") for n in zipfile.ZipFile(hsjar).namelist()))
        self.loader_classify(hsjar)
    def test_negative_fail_closed(self):
        with self.assertRaises(ValueError): closure_mod.resolve_backend_driver("bogus", env={}, exe=EXE)
        with self.assertRaises(ValueError): closure_mod.resolve_backend_driver(env={"GHC_JVM_BACKEND_DRIVER": "bogus"}, exe=EXE)
        with self.assertRaises(ValueError): closure_mod.require_exe_ghc("exe-ghc", env={"GHC_JVM_EXE": "/nonexistent/ghc"})
        self.assertIsNone(closure_mod.resolve_exe_ghc(env={"GHC_JVM_EXE": "/nonexistent/ghc"}))
        argv = jar_mod.java_closure_argv("/jdk/bin/java", [self.poison], self.work / "x.jar", [], [self.work / "LibDoc.jstg.json"])
        self.assertIn("ghcjvm.compiler.Main", argv)
        self.assertEqual(jar_mod.exe_doc_version_refusals([self.work / "LibDoc.jstg.json"]), [])
        _panic = ROOT / "tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json"
        if _panic.is_file():
            # Regenerated at JSTG 2.3-draft from pinned source (see its
            # PROVENANCE.md + test_goal0037_panic_jstg_regen_triad.py):
            # the vendored document is accepted; synthetic stale
            # versions stay refused there.
            self.assertEqual(jar_mod.exe_doc_version_refusals([_panic]), [])
    def test_pixel_sh_wiring(self):
        sh = (ROOT / "scripts/pixel.sh").read_text()
        for needle in ("--backend-driver", "GHC_JVM_BACKEND_DRIVER", "GHC_JVM_USE_EXE_GHC", "GHC_JVM_EXE",
                       "build_testsuite_closure.py\" --backend-driver", "build_testsuite_closure_jar.py\" --backend-driver"):
            self.assertIn(needle, sh, needle)
        self.assertEqual(run(["bash", "-n", str(ROOT / "scripts/pixel.sh")], ROOT).returncode, 0)
        p = run(["bash", str(ROOT / "scripts/pixel.sh"), "temurin-jar@HEAD", "normal", "--backend-driver", "bogus"], ROOT, timeout=120)
        self.assertNotEqual(p.returncode, 0); self.assertIn("backend-driver", p.stderr + p.stdout)
        owned = [ROOT / n for n in ("scripts/pixel.sh", "scripts/build_testsuite_closure.py", "scripts/build_testsuite_closure_jar.py")]
        self.assertEqual(find_banned_git_log_s(owned + [Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
