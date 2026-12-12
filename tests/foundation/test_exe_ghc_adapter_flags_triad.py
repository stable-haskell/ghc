#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""exe_ghc_argv suffix/mixed/flag-propagation triad (INV-QUAL-007).

Regression: Path.suffix never equals ".jstg.json", so frozen JSTG was
refused and --boot-archive never emitted; run_nofib's exe branch dropped
hc_opts/extra_flags/frontend_cotune silently.
Positive (+): real ExeGhcDriver compiles pure .jstg.json (boot-archive),
multi-module .hs via include_dirs, and -package propagation; NoFib exe
path forwards hc_opts.
Negative (-): plain .json, mixed .hs+.jstg.json, profile=pure, and
unsupported flags forwarded to the real binary fail closed (no jar
claimed ok); bad source CompileFailed with no jar.
"""
from __future__ import annotations
import glob, os, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "benchmarks/harness"))
sys.path.insert(0, str(ROOT / "scripts"))
import compile_adapters as ca  # noqa: E402
import run_nofib as rn  # noqa: E402

def find_java():
    c = [os.path.join(os.environ["JAVA_HOME"], "bin/java")] if os.environ.get("JAVA_HOME") else []
    return next((x for x in c + sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java"))
                 if x and Path(x).is_file()), "")

def find_jstg():
    hits = sorted((ca.BUILD_ROOT / "demo-bootlib/docs").glob("*.jstg.json"))
    small = [h for h in hits if Path(h).name == "GHC.Internal.Prim.jstg.json"]
    return small[0] if small else (hits[0] if hits else "")

class ExeArgvTest(unittest.TestCase):
    def test_regression_jstg_suffix_and_boot_archive(self):
        argv = ca.exe_ghc_argv("ghc", [Path("GHC.Internal.Prim.jstg.json")], Path("p.jar"))
        self.assertIn("--boot-archive", argv)
        self.assertEqual(argv[-1], "GHC.Internal.Prim.jstg.json")
        argv2 = ca.exe_ghc_argv("ghc", [Path("A.jstg.json"), Path("B.jstg.json")], Path("p.jar"))
        self.assertIn("--boot-archive", argv2)

    def test_negative_mixed_plain_json_and_profile(self):
        with self.assertRaisesRegex(ca.CompileRefused, "mixed"):
            ca.exe_ghc_argv("ghc", [Path("Main.hs"), Path("M.jstg.json")], Path("p.jar"))
        with self.assertRaisesRegex(ca.CompileRefused, "mixed"):
            ca.exe_ghc_argv("ghc", [Path("M.jstg.json"), Path("Main.hs")], Path("p.jar"))
        with self.assertRaises(ca.CompileRefused):
            ca.exe_ghc_argv("ghc", [Path("Plain.json")], Path("p.jar"))
        with self.assertRaises(ca.CompileRefused):
            ca.exe_ghc_argv("ghc", [Path("Main.hs")], Path("p.jar"), profile="pure")
        with self.assertRaises(ca.CompileRefused):
            ca.build_command("jvm-exe-ghc", tool="ghc", source=Path("M.jstg.json"),
                             output=Path("p.jar"), profile="pure")
        with self.assertRaises(ca.CompileRefused):
            ca.exe_ghc_argv("ghc", [Path("Main.hs")], Path("p.jar"), extra_flags=[""])

    def test_positive_argv_include_and_extra_flags(self):
        argv = ca.exe_ghc_argv("ghc", [Path("Main.hs")], Path("p.jar"), opt="O0",
                               entry="entry", include_dirs=[Path("lib")],
                               extra_flags=["-package", "base"])
        self.assertIn("-ilib", argv); self.assertIn("--make", argv)
        self.assertLess(argv.index("-package"), argv.index("-o"))
        self.assertLess(argv.index("-o"), argv.index("Main.hs"))
        # -i inside extra_flags must route to include-dirs channel too.
        argv2 = ca.exe_ghc_argv("ghc", [Path("Main.hs")], Path("p.jar"), extra_flags=["-ilib2"])
        self.assertIn("-ilib2", argv2); self.assertIn("--make", argv2)

class ExeRealTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="exeadapter-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); cls.java = find_java()
        try:
            cls.exe = ca.resolve_exe_ghc()
        except ca.CompileRefused:
            raise unittest.SkipTest("stage1/ghc not built")

    def test_positive_real_jstg_compile(self):
        src = find_jstg()
        if not src: raise unittest.SkipTest("no demo-bootlib .jstg.json available")
        jar = self.work / "jstg.jar"
        res = ca.ExeGhcDriver(exe_ghc=self.exe).compile([Path(src)], jar, opt="O0", timeout_s=240)
        self.assertEqual(res["status"], "ok"); self.assertTrue(jar.is_file())
        self.assertIn("--boot-archive", res["argv"])
        with zipfile.ZipFile(jar) as zf:
            self.assertTrue(any(n.endswith(".class") for n in zf.namelist()))

    def test_positive_real_multimodule_include_dirs_and_package(self):
        d = self.work / "multi"; (d / "lib").mkdir(parents=True)
        (d / "lib" / "Lib.hs").write_text("module Lib where\nval :: Int\nval = 7\n")
        (d / "Main.hs").write_text("module Main where\nimport Lib\nentry :: Int\nentry = Lib.val + 35\n")
        jar = d / "prog.jar"
        res = ca.ExeGhcDriver(exe_ghc=self.exe, entry="entry").compile(
            [d / "Main.hs"], jar, opt="O0", include_dirs=[d / "lib"],
            extra_flags=["-package", "base"], cwd=d, timeout_s=240)
        self.assertEqual(res["status"], "ok"); self.assertTrue(jar.is_file())
        self.assertIn("-package", res["argv"])
        self.assertTrue(self.java, "java25 not found")
        cmd = [self.java, "-Xmx128m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
               "-Xverify:all", "-jar", str(jar)]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{d.resolve()}") (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        out = subprocess.run(cmd, cwd=d, capture_output=True, text=True, timeout=30)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); self.assertEqual(out.stdout.strip(), "42")

    def test_negative_real_bad_source_no_jar(self):
        d = self.work / "bad"; d.mkdir()
        bad = d / "Main.hs"; bad.write_text("module Main where\nentry :: Int\nentry = \n")
        jar = d / "bad.jar"
        with self.assertRaises(ca.CompileFailed):
            ca.ExeGhcDriver(exe_ghc=self.exe, entry="entry").compile([bad], jar, opt="O0", cwd=d, timeout_s=240)
        self.assertFalse(jar.exists())

    def test_nofib_exe_path_propagates_hc_opts(self):
        d = self.work / "nofib"; d.mkdir()
        main = d / "Arithmetic.hs"
        main.write_text("module Arithmetic where\nmain :: Int\nmain = 42\n")
        plan = {"main": main, "hs_files": [main], "roots": [d]}
        ok = rn._compile_jvm_exe_ghc("imaginary/probe", plan, d, d / "nf.jar", 240,
                                     hc_opts=["-package", "base"], frontend_cotune=True)
        self.assertEqual(ok["status"], "ok", ok)
        # Unsupported flag must reach the compiler and fail closed, not be dropped.
        bad = rn._compile_jvm_exe_ghc("imaginary/probe", plan, d, d / "nf2.jar", 240,
                                      hc_opts=["-XNonexistentLanguageExtension"], frontend_cotune=False)
        self.assertEqual(bad["status"], "compile-failed", bad)
        self.assertFalse((d / "nf2.jar").exists())

if __name__ == "__main__":
    unittest.main()
