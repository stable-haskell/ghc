#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (routecheck39): production boot-jar route via exe:ghc adapters.
Regression: plain no-arg exe_ghc_argv unchanged. Positive (+):
--target=jvm --rts-abi=production --boot-jar PATH --entry main, direct
and --make, compiles real .hs IO running standalone via java -jar under
the packaged-test sandbox/bounds. Negative (-): non-main entry,
.jstg.json with boot, conflicting --boot-archive, missing boot refuse
before invocation, no jar. Real compile/run gated on supplied
GHC_JVM_EXE_GHC / GHC_JVM_PRODUCTION_BOOT_JAR + packaged assets."""
from __future__ import annotations
import json, os, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "benchmarks/harness"))
import compile_adapters as ca
try:
    from . import test_goal0037_production_packaged_triad as packaged
    from .test_goal0037_w300_linkabi_production_triad import find_jdk_bin
except ImportError:
    import test_goal0037_production_packaged_triad as packaged
    from test_goal0037_w300_linkabi_production_triad import find_jdk_bin
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ROOT / ".build/boot-archive/boot-archive.jar"))
ASSETS = {k: os.environ.get(k, "") for k in ("GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR",
          "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR")}
MAIN_HS = 'module Main where\nmain :: IO ()\nmain = putStrLn "route39-ok"\n'
OUT = b"route39-ok\n"; ENTRY = "META-INF/ghcjvm/entry.json"

class ProductionRouteArgvTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="g37-route39-"); self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name); self.boot = self.dir / "boot.jar"
        with zipfile.ZipFile(self.boot, "w") as jar: jar.writestr("x.txt", "fixture")
    def argv(self, srcs=("Main.hs",), **kw):
        return ca.exe_ghc_argv("/x/ghc", [Path(s) for s in srcs], Path("o.jar"), **kw)
    def test_regression_plain_noarg_unchanged(self):
        self.assertEqual(self.argv(), ["/x/ghc", "--target=jvm", "-O1", "-o", "o.jar", "Main.hs"])
        self.assertEqual(self.argv(("M.jstg.json",)),
                         ["/x/ghc", "--target=jvm", "--boot-archive", "-O1", "-o", "o.jar", "M.jstg.json"])
    def test_positive_direct_and_make_argv_sequence(self):
        for kw, make in (({}, False), ({"include_dirs": [self.dir]}, True)):
            with self.subTest(make=make):
                a = self.argv(entry="main", production_boot_jar=self.boot, **kw)
                seq = [a.index(x) for x in ("--target=jvm", "--rts-abi=production", "--boot-jar")]
                self.assertEqual((a[0], seq), ("/x/ghc", sorted(seq)))
                self.assertEqual(a[seq[-1] + 1], str(self.boot))
                self.assertEqual(a[a.index("--entry") + 1], "main")
                self.assertLess(seq[-1], a.index("--entry")); self.assertLess(a.index("--entry"), a.index("-o"))
                self.assertEqual((a[-1], "--make" in a), ("Main.hs", make))
    def test_negative_refusals_before_invocation(self):
        cases = [
            {"entry": "entry", "production_boot_jar": self.boot},
            {"entry": "nosuchmain", "production_boot_jar": self.boot},
            {"entry": "main", "production_boot_jar": self.boot, "extra_flags": ("--boot-archive",)},
            {"entry": "main", "production_boot_jar": self.dir / "missing.jar"}]
        for kw in cases:
            with self.subTest(kw=sorted(kw)):
                with self.assertRaises(ca.CompileRefused): self.argv(**kw)
        with self.assertRaises(ca.CompileRefused):
            self.argv(("M.jstg.json",), entry="main", production_boot_jar=self.boot)

class ProductionRouteRealTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        need = [(EXE, "GHC_JVM_EXE_GHC"), (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR"),
                (LIBDIR, "GHC_JVM_GHC_LIBDIR")] + [(Path(v), k) for k, v in ASSETS.items()]
        for path, tag in need:
            if (tag in ASSETS and not ASSETS[tag]) or not path.exists(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-route39-real-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve(); (cls.cwd / "Main.hs").write_text(MAIN_HS, encoding="utf-8")
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls._saved = dict(os.environ)
        os.environ.update(PATH=f"{cls.shims}:{os.environ['PATH']}", GHC_JVM_EXE_GHC=str(EXE),
                          GHC_JVM_GHC_LIBDIR=str(LIBDIR), GHC_JVM_PRODUCTION_BOOT_JAR=str(BOOT), **ASSETS)
        cls.addClassCleanup(cls._restore_env)
        cls.driver = ca.ExeGhcDriver(exe_ghc=EXE, production_boot_jar=BOOT)
        self = cls(); self.compile_driver("app.jar"); self.check_packaged(cls.cwd / "app.jar")
    @classmethod
    def _restore_env(cls): os.environ.clear(); os.environ.update(cls._saved)
    def compile_driver(self, out, **kw):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = self.driver.compile([self.cwd / "Main.hs"], target, entry="main", cwd=self.cwd, timeout_s=300, **kw)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked")
        self.assertEqual(res["status"], "ok")
        seq = [res["argv"].index(x) for x in ("--target=jvm", "--rts-abi=production", "--boot-jar")]
        self.assertEqual(seq, sorted(seq)); return res
    check_packaged = packaged.ProductionPackagedTriadTest.check_packaged
    run_jar = packaged.ProductionPackagedTriadTest.run_jar

    def assert_runs(self, jar):
        res = self.run_jar(jar); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000])
        self.assertEqual(res.stdout, OUT); self.assertLess(len(res.stdout), 4096)
    def test_regression_direct_standalone_putstrln(self): self.assert_runs("app.jar")
    def test_positive_make_standalone_putstrln(self):
        self.compile_driver("app-make.jar", include_dirs=[self.cwd])
        self.check_packaged(self.cwd / "app-make.jar"); self.assert_runs("app-make.jar")
    def test_negative_missing_boot_and_nonmain_no_invocation(self):
        target = self.cwd / "neg.jar"
        missing = ca.ExeGhcDriver(exe_ghc=EXE, production_boot_jar=self.cwd / "missing.jar")
        with self.assertRaises(ca.CompileRefused):
            missing.compile([self.cwd / "Main.hs"], target, entry="main", cwd=self.cwd, timeout_s=300)
        with self.assertRaises(ca.CompileRefused):
            self.driver.compile([self.cwd / "Main.hs"], target, entry="entry", cwd=self.cwd, timeout_s=300)
        self.assertFalse(target.exists(), "refused compile wrote a jar")
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked")

if __name__ == "__main__":
    unittest.main()
