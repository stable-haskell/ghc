#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w297-g02 exe:ghc --boot-archive triad (INV-QUAL-007).
Regression: 207 boot docs refused twice over -- .jstg.json decode linted locals before any rename (binder rep drift: v:wild:0) and the executable door pruned to a nonexistent Main.entry (prune: unknown entry).
Positive (+): --target=jvm --boot-archive compiles .jstg.json whole to an
executable BootVerifier jar in-process (poisoned PATH), java -Xverify:all
runs it, Loader.check classifies every class; --make -c library (no entry/main) compiles whole the same way.
Negative (-): no-boot-flag prune refusal, --boot-archive on llvm, = form, truncated and duplicate docs all fail closed with no jar.
"""
from __future__ import annotations
import glob, json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BIN = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc")).resolve()
OWNED = [ROOT / n for n in ("native-hs/ghcd/GhcdMain.hs", "native-hs/mstg/StgMultiTargetPipeline.hs")]
HDR = {"format": "jstg", "interface": {"hash": "0" * 32, "imports": []}, "opt": "-O0", "opt_flags": [],
       "producer": {"frontend": "ghc-jvm-frontend 0.1", "ghc": "9.14"},
       "profile": {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14",
                   "source_profile": "stable-ghc-9.14", "word_bits": 64}, "requires": [], "version": "2.2-draft"}
def ident(name, mod=None, ord_=None):
    d = {"entity": "binding", "name": name, "ns": "v"}
    if mod: d.update({"module": mod, "unit": "probe"})
    if ord_ is not None: d["ord"] = ord_
    return d
def binder(i, reps, exp=False):
    return {"exported": True, "id": i, "reps": reps} if exp else {"id": i, "reps": reps}
def closure(top, mod, arg_reps, lit):
    body = ({"e": "op", "op": {"k": "primop", "name": "writeWordArray#"}, "result_reps": [],
             "args": [{"lit": {"l": "number", "type": "int", "value": "0"}}, {"lit": {"l": "number", "type": "word", "value": "2"}}, {"var": ident("wild", None, 0)}, {"var": ident("wild", None, 0)}]}
            if lit == "prim" else {"e": "lit", "lit": {"l": "number", "type": "int", "value": str(lit)}})
    return {"binder": binder(ident(top, mod), ["lifted"], True),
            "rhs": {"kind": "closure", "update": "updatable", "ccs": "dont-care", "free": [],
                    "args": [binder(ident("wild", None, 0), arg_reps)], "body": body}}
def doc(mod, binds, big=False):
    bs = [{"kind": "bind", "rec": False, "binds": [b]} for b in binds]
    if big: bs.append({"kind": "string", "binder": binder(ident("bigtable", mod, 0), ["addr"], True), "bytes": "ab" * 9000})
    return {**HDR, "module": {"name": mod, "unit": "probe"}, "bindings": bs, "constructors": [], "externals": [], "tycons": []}
LIBHS = "module Lib where\nanswer :: Int -> Int\nanswer x = x + 1\n"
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
        catch (Loader.Rejected r) { rej++; System.out.println("LOADER-REJECT " + n + ": " + r.getMessage()); }
      }
    }
    System.out.println("LOADER-PROBE ok=" + ok + " rejected=" + rej);
  }
}
"""
def run(cmd, cwd, timeout=600, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def find_java():
    cands = ([os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else [])
    return next((c for c in cands + sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""] if c and Path(c).is_file()), "")
def build_unified():
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in OWNED): return
    env = dict(os.environ, PINNED_GHC=os.environ.get("PINNED_GHC", "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"))
    r = subprocess.run(["make", "-f", "mk/goal0037-stage12.mk", "stage1"], cwd=str(ROOT), capture_output=True, text=True, timeout=3600, env=env)
    assert r.returncode == 0 and BIN.is_file(), (r.stdout + r.stderr)[-3000:]
class BootArchiveTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build_unified()
        cls.tmp = tempfile.TemporaryDirectory(prefix="w297-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); cls.java = find_java(); assert cls.java, "java25 not found"
        cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for t in ("ghc", "javac", "java", "python3"):
            s = cls.shims / t; s.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n"); s.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
        (cls.work / "Lib.jstg.json").write_text(json.dumps(doc("Probe.Lib", [
            closure("answer", "Probe.Lib", ["int"], 42), closure("other", "Probe.Lib", ["lifted"], "prim")], True)))
        (cls.work / "Util.jstg.json").write_text(json.dumps(doc("Probe.Util", [
            closure("util", "Probe.Util", ["lifted"], 1)])))
        (cls.work / "Lib.hs").write_text(LIBHS)
    def exe(self, tag, args):
        out = self.work / f"{tag}.jar"
        fixed = [str(out) if a == "OUT" else a for a in args]
        return run([str(BIN), *fixed], self.work, timeout=600, env=self.env), out
    def assert_jar(self, jar):
        self.assertTrue(jar.is_file() and jar.stat().st_size > 4)
        with zipfile.ZipFile(jar) as zf:
            self.assertIn("Main-Class: bridge.rt.BootVerifier", zf.read("META-INF/MANIFEST.MF").decode())
            classes = [n for n in zf.namelist() if n.endswith(".class")]
            self.assertGreaterEqual(len(classes), 3)
            for n in classes:
                d = zf.read(n); self.assertEqual(d[:4], b"\xca\xfe\xba\xbe", n)
                self.assertEqual(int.from_bytes(d[6:8], "big"), 69, n)
        return len(classes)
    def test_positive_boot_archive_xverify_loader(self):
        p, jar = self.exe("boot", ["--target=jvm", "--boot-archive", "-o", "OUT", "Lib.jstg.json", "Util.jstg.json"])
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned toolchain invoked during boot compile")
        n = self.assert_jar(jar)
        v = run([self.java, "-Xverify:all", "-jar", str(jar), str(jar)], self.work, timeout=300)
        self.assertEqual(v.returncode, 0, (v.stdout + v.stderr)[-2000:])
        src = self.work / "LoaderProbe.java"; src.write_text(PROBE)
        lp = ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java"
        lp = lp if lp.is_file() else Path("/Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Loader.java")
        cp = cached_javac([lp, src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(lp.parents[2])),
                          javac_bin=str(Path(self.java).parent / "javac"))
        probe = run([self.java, "-cp", str(cp), "LoaderProbe", str(jar)], self.work, timeout=300)
        self.assertEqual(probe.returncode, 0, probe.stdout[-1000:])
        line = [x for x in probe.stdout.splitlines() if x.startswith("LOADER-PROBE")][0]
        ok = int(line.split("ok=")[1].split()[0]); rej = int(line.split("rejected=")[1].split()[0])
        self.assertEqual(ok + rej, n)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for f in OWNED: self.assertNotIn("jvm" + "/compiler/", f.read_text())
    def test_positive_make_c_library_no_entry(self):
        p, jar = self.exe("lib", ["--make", "-c", "--target=jvm", "-o", "OUT", "Lib.hs"])
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned toolchain invoked during -c library compile")
        self.assert_jar(jar)

    def test_regression_make_c_multitarget_library_allowed(self):
        # Regression (job1922): library -c fabricated first-binder entry
        # `answer`, refused by JVM arity + LLVM result-type inference.
        arts = {"jvm": (".jar", b"PK"), "llvm": (".bc", b"BC\xc0\xde"),
                "clr": (".dll", b"MZ"), "wasmgc": (".wasm", b"\x00asm")}
        od = self.work / "od-multi"
        p = run([str(BIN), "--make", "-c", "--target=jvm", "--target=llvm", "--target=clr", "--target=wasmgc", "-odir", str(od), "Lib.hs"], self.work, timeout=600, env=self.env)
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        for tgt, (suf, magic) in arts.items():
            f = od / f"Lib{suf}"
            self.assertTrue(f.is_file() and f.stat().st_size > 8, tgt)
            self.assertTrue(f.read_bytes().startswith(magic), tgt)
        self.assert_jar(od / "Lib.jar")
        # (+) whole-module wasm exports the top under its own name, no fabricated entry
        self.assertIn(b"answer", (od / "Lib.wasm").read_bytes())
        # (+) each non-JVM target alone is a whole-module library compile
        for tgt, (suf, magic) in arts.items():
            if tgt == "jvm": continue
            od1 = self.work / f"od-only-{tgt}"
            p = run([str(BIN), "--make", "-c", f"--target={tgt}", "-odir", str(od1), "Lib.hs"], self.work, timeout=600, env=self.env)
            self.assertEqual(p.returncode, 0, (tgt, p.stdout + p.stderr)[-1000:])
            f = od1 / f"Lib{suf}"; self.assertTrue(f.is_file() and f.read_bytes().startswith(magic), tgt)
        # (+) real chain shape: LibB library root importing LibA, multi-target
        (self.work / "LibA.hs").write_text("module LibA where\nbaseVal = 40 + 2\n")
        (self.work / "LibB.hs").write_text("module LibB where\nimport LibA\nmidVal = LibA.baseVal\n")
        od2 = self.work / "od-chain"
        p = run([str(BIN), "--make", "-c", "--target=jvm", "--target=llvm", "--target=clr", "--target=wasmgc", "-odir", str(od2), "LibB.hs"], self.work, timeout=600, env=self.env)
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        for tgt, (suf, magic) in arts.items():
            f = od2 / f"LibB{suf}"
            self.assertTrue(f.is_file() and f.read_bytes().startswith(magic), tgt)
    def test_negative_library_native_target_refuses_no_artifact(self):
        od = self.work / "od-native"
        p = run([str(BIN), "--make", "-c", "--target=arm64-elf", "-odir", str(od), "Lib.hs"], self.work, timeout=600, env=self.env)
        self.assertNotEqual(p.returncode, 0)
        self.assertFalse((od / "Lib.arm64.elf").exists())
        self.assertFalse((od / "Lib.jar").exists())
    def test_regression_no_boot_flag_refuses_prune(self):
        p, jar = self.exe("plain", ["--target=jvm", "-o", "OUT", "Lib.jstg.json", "Util.jstg.json"])
        self.assertNotEqual(p.returncode, 0); self.assertFalse(jar.exists())
        self.assertTrue("unknown entry" in p.stderr + p.stdout or "primop literal" in p.stderr + p.stdout)
    def test_negative_fail_closed(self):
        bad = self.work / "Bad.jstg.json"; bad.write_text('{"format": "jstg", "module":')
        cases = {"llvm": ["--target=llvm-bc", "--boot-archive", "-o", "OUT", "Lib.jstg.json"],
                 "eqform": ["--target=jvm", "--boot-archive=1", "-o", "OUT", "Lib.jstg.json"],
                 "truncated": ["--target=jvm", "--boot-archive", "-o", "OUT", "Bad.jstg.json"],
                 "duplicate": ["--target=jvm", "--boot-archive", "-o", "OUT", "Lib.jstg.json", "Lib.jstg.json"]}
        for tag, args in cases.items():
            with self.subTest(case=tag):
                p, jar = self.exe("neg-" + tag, args)
                self.assertNotEqual(p.returncode, 0, (tag, p.stdout[-300:], p.stderr[-300:])); self.assertFalse(jar.exists(), f"{tag}: jar written on refusal")
if __name__ == "__main__":
    unittest.main()
