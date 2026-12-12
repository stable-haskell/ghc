#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 P0-M2 (w298-g03): exe:ghc wiring triad (INV-QUAL-007/TEST-004).

Regression: Suite-37/NoFib compiled only via the Java batch driver.
Positive (+): ExeGhcDriver compiles fib/collatz kernels via stage1/ghc
--target=jvm in-process (poisoned PATH), -Xverify:all output matches
native ghc byte-for-byte, Loader check via cached_javac; wiring stubs.
Negative (-): missing/pinned-stale binary, bad suffix refuse; bad
source and real harness cells fail closed with no jar. Provenance kept.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "benchmarks/harness"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
import compile_adapters as ca
ROOT = Path(__file__).resolve().parents[2]
OWNED = [ROOT / n for n in ("benchmarks/harness/compile_adapters.py",
         "scripts/run_native_vs_jvm_bench.py", "scripts/run_nofib.py",
         "scripts/perf-wave.sh", "scripts/nofib.sh")]
FIB = ("module Main where\nfib :: Int -> Int\nfib 0 = 0\nfib 1 = 1\n"
       "fib n = fib (n - 1) + fib (n - 2)\nentry :: Int\nentry = fib 15\n")
COLLATZ = ("module Main where\nhalfGo :: Int -> Int\nhalfGo 0 = 0\nhalfGo 1 = 0\nhalfGo m = 1 + halfGo (m - 2)\n"
           "steps :: Int -> Int\nsteps 1 = 0\nsteps n = if n - 2 * halfGo n == 0 then steps (halfGo n) + 1 else steps (3 * n + 1) + 1\nentry :: Int\nentry = steps 27\n")
PROBE = ("import ghcjvm.rts.Loader;\nimport java.util.zip.ZipFile;\n"
         "public class LoaderProbe { public static void main(String[] a) throws Exception {\n"
         " int ok=0, rej=0; try (ZipFile zf=new ZipFile(a[0])) { var es=zf.entries();\n"
         "  while(es.hasMoreElements()){ var e=es.nextElement(); if(!e.getName().endsWith(\".class\")) continue;\n"
         "   String n=e.getName().substring(0,e.getName().length()-6);\n"
         "   try{Loader.check(n,n,zf.getInputStream(e).readAllBytes()); ok++;}catch(Loader.Rejected r){rej++;} } }\n"
         " System.out.println(\"LOADER-PROBE ok=\"+ok+\" rejected=\"+rej); } }\n")

def run(cmd, cwd, timeout=300, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)

def find_java():
    c = [os.path.join(os.environ["JAVA_HOME"], "bin/java")] if os.environ.get("JAVA_HOME") else []
    return next((x for x in c + sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""] if x and Path(x).is_file()), "")

def find_ghc():
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    return hits[-1] if hits else (shutil.which("ghc") or "")

class ExeGhcWiringTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w298-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); cls.java = find_java(); cls.ghc = find_ghc()
        cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for t in ("javac", "python3"):
            s = cls.shims / t; s.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n"); s.chmod(0o755)
        try:
            cls.exe = ca.resolve_exe_ghc()
        except ca.CompileRefused:
            raise unittest.SkipTest("stage1/ghc not built (make -f mk/goal0037-stage12.mk stage1)")
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")

    def compile_kernel(self, tag, src):
        d = self.work / tag; d.mkdir(parents=True, exist_ok=True)
        (d / "Main.hs").write_text(src)
        jar = d / "prog.jar"
        res = ca.ExeGhcDriver(exe_ghc=self.exe, entry="entry").compile([d / "Main.hs"], jar, opt="O0", cwd=d)
        return d, jar, res

    def test_regression_argv_provenance_wiring(self):
        self.assertIn("jvm-exe-ghc", ca.COMPILERS)
        argv = ca.build_command("jvm-exe-ghc", tool="/x/ghc", source=Path("Main.hs"), output=Path("p.jar"))
        self.assertEqual(argv[:2], ["/x/ghc", "--target=jvm"]); self.assertNotIn("jvm/compiler", " ".join(argv))
        self.assertTrue(ca.exe_ghc_enabled(True)); self.assertFalse(ca.exe_ghc_enabled(False))
        prov = ca.exe_ghc_provenance(self.exe)
        self.assertEqual((prov["compiler"], prov["runtime"], prov["target"]), ("jvm-exe-ghc", "jvm-exe-ghc", "jvm"))
        self.assertEqual(len(prov["exe_ghc_sha256"]), 64)
        for f, needles in ((OWNED[1], ("--use-exe-ghc", "jvm-exe-ghc", "input_manifest_sha256")),
                           (OWNED[2], ("--use-exe-ghc", "ExeGhcDriver", "jvm-exe-ghc")),
                           (OWNED[3], ("--use-exe-ghc", "GHC_JVM_USE_EXE_GHC", "stage1/ghc")),
                           (OWNED[4], ("--use-exe-ghc", "GHC_JVM_USE_EXE_GHC", "stage1/ghc"))):
            text = f.read_text()
            for n in needles: self.assertIn(n, text, f"{f.name}:{n}")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertNotIn("jvm" + "/compiler subprocess", (OWNED[0]).read_text().split("class ExeGhcDriver")[1].split("class FullBackendDriver")[0])

    def test_positive_fib_collatz_byte_identical(self):
        self.assertTrue(self.java, "java25 not found")
        for tag, src, expected in (("fib", FIB, "610"), ("collatz", COLLATZ, "111")):
            with self.subTest(case=tag):
                _, jar, res = self.compile_kernel(tag, src)
                self.assertEqual(res["status"], "ok"); self.assertEqual(res["provenance"]["compiler"], "jvm-exe-ghc")
                with zipfile.ZipFile(jar) as zf:
                    classes = [n for n in zf.namelist() if n.endswith(".class")]
                    self.assertGreaterEqual(len(classes), 1)
                    for n in classes: self.assertEqual(zf.read(n)[:4], b"\xca\xfe\xba\xbe", n)
                out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120, env=self.env)
                self.assertEqual(out.returncode, 0, out.stderr[-1000:]); self.assertEqual(out.stdout.strip(), expected)
        self.assertFalse(self.hits.exists(), "poisoned javac/python3 invoked during exe compile")
        if self.ghc:
            for tag, src, expected in (("nfib", FIB, "610"), ("ncollatz", COLLATZ, "111")):
                d = self.work / tag; d.mkdir(exist_ok=True); (d / "Main.hs").write_text(src + "main = print entry\n")
                nat = run([self.ghc, "-O1", "Main.hs", "-o", str(d / "nat")], d, timeout=300)
                self.assertEqual(nat.returncode, 0, nat.stderr[-1000:])
                nout = run([str(d / "nat")], d, timeout=60); self.assertEqual(nout.stdout.strip(), expected)

    def test_positive_loader_check_cached_javac(self):
        _, jar, _ = self.compile_kernel("loader", FIB)
        src = self.work / "LoaderProbe.java"; src.write_text(PROBE)
        lp = ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java"
        if not lp.is_file(): lp = Path("/Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Loader.java")
        cp = cached_javac([lp, src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(lp.parents[2])), javac_bin=str(Path(self.java).parent / "javac"))
        probe = run([self.java, "-cp", str(cp), "LoaderProbe", str(jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout[-1000:])
        with zipfile.ZipFile(jar) as zf: n = len([x for x in zf.namelist() if x.endswith(".class")])
        line = [x for x in probe.stdout.splitlines() if x.startswith("LOADER-PROBE")][0]
        self.assertEqual(int(line.split("ok=")[1].split()[0]) + int(line.split("rejected=")[1].split()[0]), n)

    def test_negative_fail_closed(self):
        with self.assertRaises(ca.CompileRefused): ca.resolve_exe_ghc("/nonexistent/stage1-ghc")
        drv = ca.ExeGhcDriver(exe_ghc=self.exe)
        bad = self.work / "Bad.txt"; bad.write_text("module Main where\n")
        with self.assertRaises(ca.CompileRefused): drv.compile([bad], self.work / "bad.jar")
        hs = self.work / "Main.hs"; hs.write_text("module Main where\nentry :: Int\nentry = \n")
        out = self.work / "trunc.jar"
        with self.assertRaises(ca.CompileFailed): drv.compile([hs], out, entry="entry")
        self.assertFalse(out.exists())
        # Real tier1 cells (Main + BenchmarkHarness as staged by runners):
        # compile, or refuse with exact stage1 cause in note and no jar.
        for cell in ("fib", "collatz"):
            cout = self.work / f"cell-{cell}.jar"
            try:
                drv.compile([ROOT / f"benchmarks/suite/tier1/{cell}/Main.hs",
                             ROOT / "benchmarks/harness/BenchmarkHarness.hs"],
                            cout, entry="main", include_dirs=[ROOT / "benchmarks/harness"])
                self.assertTrue(cout.is_file(), f"{cell}: ok claimed without jar")
            except ca.CompileFailed as exc:
                self.assertFalse(cout.exists(), f"{cell}: partial jar left on refusal")
                self.assertIn("jvm-exe-ghc failed", str(exc))
                self.assertTrue(any(m in str(exc) for m in ("refusing", "unknown identifier", "expected")), f"{cell}: {exc}")

if __name__ == "__main__":
    unittest.main()
