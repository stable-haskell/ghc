#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (bootapp32): real exe:ghc production compile of a pinned
.hs user module whose unboxed Int# -> Int# entry cross-calls a simple
NOINLINE boxed operation (x + 1 on Int). That operation needs the
concrete boot import $fNumInt (GHC.Internal.Num, ghc-internal unit)
from the production boot archive, supplied explicitly via
GHC_JVM_PRODUCTION_BOOT_JAR; the emitted manifest must name it, so the
import cannot be optimized away. The executable jar runs through
ghcjvm.rts.Main with the explicit boot companion (no bridge).
Regression: unboxed entry -> boxed boot operation end to end.
Positive (+): 64-bit extremes incl. wrap at maxInt.
Negative (-): with no production boot archive supplied (env unset and
boot.jar hidden) the same compile refuses, writes no jar; ill-typed
boxed operation also refuses.
"""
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
BAD = HS.replace("module BootApp", "module Bad").replace("x + 1", "x + True")
MAX, MIN = (1 << 63) - 1, -(1 << 63)


def wrap(n):
    return ((n - MIN) % (1 << 64)) + MIN


class ProductionBootAppTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR")):
            if not path.is_file():
                raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-bootapp32-")
        cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")):
            shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "BootApp.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java"],
                       cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"
        cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name
            stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8")
            stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}",
                       BOOT_ARCHIVE_JAR=str(BOOT), GHC_JVM_PRODUCTION_BOOT_JAR=str(BOOT))
        if LIBDIR.is_dir():
            cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls()
        self.compile("BootApp.hs")
        with zipfile.ZipFile(cls.cwd / "app.jar") as jar:
            names = jar.namelist()
            self.assertEqual(sorted(n for n in names if n.endswith(".class")),
                             ["hs/main/BootApp.class"])
            self.assertFalse(any(n.startswith("bridge/") for n in names), names)
            self.assertNotIn(b"bridge/rt/", jar.read("hs/main/BootApp.class"))
            manifest = json.loads(jar.read("hs/main/BootApp.link.json"))
        imports = manifest["imports"] + manifest["statics"]
        # The boxed bump must carry a concrete ghc-internal boot
        # import (the Num Int dictionary / its methods); without it
        # the no-archive negative below would be vacuous.
        self.assertTrue(any(
            i["id"]["module"] == "GHC.Internal.Num" and i["id"]["unit"] == "ghc-internal"
            and i["id"]["name"].startswith("$fNumInt") for i in imports), imports)
        self.assertIn("LOADER-OK hs/main/BootApp",
                      self.java("LoaderProbe", "app.jar", "hs/main/BootApp"))

    def compile(self, *inputs, ok=True, out="app.jar", env=None):
        target = self.cwd / out
        if target.exists():
            target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production",
                              "--boot-archive", "--boot-jar", "boot.jar", "-o", out, *inputs],
                             cwd=self.cwd, timeout=300, capture_output=True,
                             env=env or self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked")
        self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok:
            self.assertEqual(b"", res.stdout)
            self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res

    def java(self, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m",
               "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
               "-cp", "rts.jar:.", *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        res = subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000])
        return res.stdout.decode()

    def run_entry(self, x):
        return self.java("ghcjvm.rts.Main", "--boot-jar", "boot.jar", "app.jar", "BootApp.entry", str(x)).strip()

    def test_regression_unboxed_entry_calls_boxed_boot_operation(self):
        self.assertEqual(self.run_entry(41), "42")

    def test_positive_extremes_incl_64bit(self):
        for x in (0, -1, 1, (1 << 32) - 1, 1 << 32, MAX, MIN, MIN + 1, -41):
            self.assertEqual(self.run_entry(x), str(wrap(x + 1)), f"x={x}")

    def test_negative_no_production_boot_archive_refused(self):
        env = {k: v for k, v in self.env.items()
               if k not in ("GHC_JVM_PRODUCTION_BOOT_JAR", "BOOT_ARCHIVE_JAR")}
        hidden = self.cwd / "boot.jar.hidden"
        (self.cwd / "boot.jar").rename(hidden)
        try:
            self.compile("BootApp.hs", ok=False, out="noarchive.jar", env=env)
        finally:
            hidden.rename(self.cwd / "boot.jar")
        # The positive jar still runs: refusal above is about the
        # missing archive at compile time, not a broken artifact.
        self.assertEqual(self.run_entry(41), "42")
        (self.cwd / "Bad.hs").write_text(BAD, encoding="utf-8")
        self.compile("Bad.hs", ok=False, out="bad.jar")


if __name__ == "__main__":
    unittest.main()
