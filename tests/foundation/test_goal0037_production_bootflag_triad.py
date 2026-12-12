#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (g37-bootcli34): --boot-jar triad. Regression: app needing
$fNumInt boot import compiles via --boot-jar (no env) and runs beside
boot.jar. Positive (+): pair/= forms, --make -c, extremes. Negative (-):
missing/empty/corrupt/duplicate --boot-jar and misplaced doors refuse
fail-closed with no jar."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR, PROBE, RTS, find_jdk_bin
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ""))
HS = """{-# LANGUAGE MagicHash #-}
module BootApp where
import GHC.Exts (Int(I#), Int#)
{-# NOINLINE bump #-}
bump :: Int -> Int
bump x = x + 1
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry x = case bump (I# x) of I# y -> y
"""
MAX, MIN = (1 << 63) - 1, -(1 << 63)
def wrap(n): return ((n - MIN) % (1 << 64)) + MIN

class ProductionBootFlagTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-bootcli34-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "BootApp.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = {k: v for k, v in os.environ.items() if k not in ("GHC_JVM_PRODUCTION_BOOT_JAR", "BOOT_ARCHIVE_JAR")}
        cls.env["PATH"] = f"{cls.shims}:{os.environ['PATH']}"
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); self.compile_bootjar("app.jar", ["--boot-jar", "boot.jar"])
        with zipfile.ZipFile(cls.cwd / "app.jar") as jar:
            names = jar.namelist()
            self.assertEqual(sorted(n for n in names if n.endswith(".class")), ["hs/main/BootApp.class"])
            self.assertFalse(any(n.startswith("bridge/") for n in names), names)
            manifest = json.loads(jar.read("hs/main/BootApp.link.json"))
        self.assertTrue(any(i["id"]["module"] == "GHC.Internal.Num" and i["id"]["name"].startswith("$fNumInt") for i in manifest["imports"] + manifest["statics"]), manifest)
        self.assertIn("LOADER-OK hs/main/BootApp", self.java("LoaderProbe", "app.jar", "hs/main/BootApp"))

    def run_exe(self, argv, out):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), *argv], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked")
        return res, target

    def check(self, res, target, out, ok):
        self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok:
            self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")

    def compile_bootjar(self, out, bootflag, ok=True):
        res, target = self.run_exe(["--target=jvm", "--rts-abi=production", "--boot-archive", *bootflag, "-o", out, "BootApp.hs"], out)
        self.check(res, target, out, ok); return res

    def compile_make_c(self, out, ok=True, extra=()):
        res, target = self.run_exe(["--make", "-c", "--target=jvm", "--rts-abi=production", "--boot-jar", "boot.jar", *extra, "-o", out, "BootApp.hs"], out)
        self.check(res, target, out, ok); return res

    def raw_java(self, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:.", *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)

    def java(self, *args):
        res = self.raw_java(*args)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()

    def run_entry(self, jar, x): return self.java("ghcjvm.rts.Main", "--boot-jar", "boot.jar", jar, "BootApp.entry", str(x)).strip()

    def test_regression_bootjar_pair_form_runs(self):
        self.assertEqual(self.run_entry("app.jar", 41), "42")

    def test_runtime_refuses_missing_or_ambiguous_boot(self):
        for extra in ([], ["--boot-jar", "missing.jar"],
                      ["--boot-jar", "boot.jar", "--boot-jar", "boot.jar"]):
            with self.subTest(extra=extra):
                result = self.raw_java("ghcjvm.rts.Main", *extra, "app.jar", "BootApp.entry", "41")
                self.assertNotEqual(result.returncode, 0)
                self.assertNotIn(b"42", result.stdout)

    def test_positive_eq_form_and_extremes(self):
        self.compile_bootjar("app2.jar", ["--boot-jar=boot.jar"])
        for x in (0, -1, 1, (1 << 32) - 1, 1 << 32, MAX, MIN, MIN + 1, -41):
            self.assertEqual(self.run_entry("app2.jar", x), str(wrap(x + 1)), f"x={x}")

    def test_positive_make_c_form(self):
        self.compile_make_c("appc.jar"); self.assertEqual(self.run_entry("appc.jar", 41), "42")

    def test_negative_bootjar_errors_refuse_no_jar(self):
        (self.cwd / "empty.jar").write_bytes(b""); (self.cwd / "junk.jar").write_bytes(b"not a jar" * 64)
        for flag in (["--boot-jar", "nope.jar"], ["--boot-jar", "empty.jar"], ["--boot-jar", "junk.jar"],
                     ["--boot-jar", "boot.jar", "--boot-jar", "boot.jar"], ["--boot-jar="], ["--boot-jar"]):
            with self.subTest(flag=flag): self.compile_bootjar("neg.jar", flag, ok=False)

    def test_negative_misplaced_bootjar_refuses_no_jar(self):
        cases = [
            (["--target=jvm", "--rts-abi=production", "--boot-jar", "boot.jar", "-o", "neg2.jar", "BootApp.hs"], "neg2.jar"),
            (["--target=jvm", "--boot-archive", "--boot-jar=boot.jar", "-o", "neg3.jar", "BootApp.hs"], "neg3.jar"),
            (["--target=llvm-bc", "--rts-abi=production", "--boot-archive", "--boot-jar", "boot.jar", "-o", "neg4.jar", "BootApp.hs"], "neg4.jar"),
            (["--make", "--target=jvm", "--rts-abi=production", "--boot-jar", "boot.jar", "-o", "neg5.jar", "BootApp.hs"], "neg5.jar"),
        ]
        for argv, out in cases:
            with self.subTest(argv=argv):
                res, target = self.run_exe(argv, out)
                self.assertNotEqual(res.returncode, 0, res.stderr[:500]); self.assertEqual(b"", res.stdout); self.assertFalse(target.exists())
        self.compile_make_c("neg6.jar", ok=False, extra=("--entry", "entry"))

if __name__ == "__main__":
    unittest.main()
