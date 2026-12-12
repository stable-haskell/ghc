#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (g37-flags43): upstream runner flag triad. Regression: the
exact DEFAULT_COMPILER_ALWAYS_FLAGS set (scripts/run_upstream_runtests.py
:835, upstream TEST_HC_OPTS) refused as unknown compile/make flags on the
direct and --make doors. Positive (+): the full set, and the lint subset
alone, compile through the real exe:ghc on both doors and the jar runs.
Negative (-): argument forms, bogus values, plugin and dump-to-file
spellings refuse fail-closed with no jar and no external tool invoked."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR, PROBE, RTS, find_jdk_bin
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ""))
UPSTREAM = ("-dcore-lint", "-dstg-lint", "-dcmm-lint", "-fno-dump-with-ways",
            "-no-user-package-db", "-rtsopts",
            "-fno-warn-missed-specialisations", "-fshow-warning-groups",
            "-fdiagnostics-color=never", "-fno-diagnostics-show-caret",
            "-fprint-error-index-links=never", "-Werror=compat",
            "-dno-debug-output")
LINTS = ("-dcore-lint", "-dstg-lint", "-dcmm-lint")
BAD = ("-dcore-lint=x", "-fdiagnostics-color=bogus", "-fdiagnostics-color",
       "-Werror=", "-Werror", "-rtsopts=all", "-no-user-package-db=x",
       "-fplugin=Foo", "-ddump-to-file", "--dcore-lint", "-dcmm-lint=x")
HS = """{-# LANGUAGE MagicHash #-}
module FlagsApp where
import GHC.Exts (Int(I#), Int#)
{-# NOINLINE bump #-}
bump :: Int -> Int
bump x = x + 1
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry x = case bump (I# x) of I# y -> y
"""

class ProductionFlagsTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-flags43-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "FlagsApp.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = {k: v for k, v in os.environ.items() if k not in ("GHC_JVM_PRODUCTION_BOOT_JAR",)}
        cls.env["PATH"] = f"{cls.shims}:{os.environ['PATH']}"
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)

    def run_exe(self, argv, out):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), *argv], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked")
        return res, target

    def check(self, res, target, ok):
        self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok:
            self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")

    def java(self, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:.", *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        res = subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()

    def run_entry(self, jar, x):
        return self.java("ghcjvm.rts.Main", "--boot-jar", "boot.jar", jar, "FlagsApp.entry", str(x)).strip()

    def direct(self, out, flags, ok=True):
        res, target = self.run_exe(["--target=jvm", "--rts-abi=production", "--boot-archive", *flags, "-o", out, "FlagsApp.hs"], out)
        self.check(res, target, ok); return res

    def make_c(self, out, flags, ok=True):
        res, target = self.run_exe(["--make", "-c", "--target=jvm", "--rts-abi=production", "--boot-jar", "boot.jar", *flags, "-o", out, "FlagsApp.hs"], out)
        self.check(res, target, ok); return res

    def test_regression_upstream_set_direct_runs(self):
        self.direct("up.jar", UPSTREAM); self.assertEqual(self.run_entry("up.jar", 41), "42")

    def test_positive_lint_subset_direct_runs(self):
        self.direct("lint.jar", LINTS); self.assertEqual(self.run_entry("lint.jar", -1), "0")

    def test_positive_upstream_set_make_runs(self):
        self.make_c("upm.jar", UPSTREAM); self.assertEqual(self.run_entry("upm.jar", 41), "42")

    def test_negative_bad_flags_direct_refuse_no_jar(self):
        for flag in BAD:
            with self.subTest(flag=flag): self.direct("neg.jar", (flag,), ok=False)

    def test_negative_bad_flags_make_refuse_no_jar(self):
        for flag in ("-dcore-lint=x", "-fplugin=Foo", "-Werror=", "-fdiagnostics-color=bogus"):
            with self.subTest(flag=flag): self.make_c("negm.jar", (flag,), ok=False)

if __name__ == "__main__":
    unittest.main()
