# SPDX-License-Identifier: Apache-2.0
"""Exercise actual source, the serialized pipe, the RTS Loader and HotSpot."""
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile

from .test_goal0037_w299_g37abi_production_loader_triad import PROBE, find_jdk, rts_jar

ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc")).resolve()
ABI = "--rts-abi=production"


class ProductionDriver(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        tmp = tempfile.TemporaryDirectory()
        cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        cls.jdk = find_jdk()
        shutil.copyfile(rts_jar(), cls.cwd / "rts.jar")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE)
        subprocess.run([cls.jdk / "javac", "-cp", "rts.jar", "LoaderProbe.java"],
                       cwd=cls.cwd, check=True, timeout=30)
        cls.shims = cls.cwd / "shims"
        cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name
            stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n")
            stub.chmod(0o700)

    def compile(self, *args, ok=True, stdin=b""):
        env = dict(os.environ, PATH=f"{self.shims}:{os.environ['PATH']}")
        res = subprocess.run([EXE, *args], input=stdin, capture_output=True,
                             cwd=self.cwd, timeout=45, env=env)
        self.assertFalse((self.cwd / "hits").exists(), "external compiler invoked")
        self.assertEqual(res.returncode == 0, ok, res.stderr[:900])
        return res

    def java(self, *args):
        cmd = [self.jdk / "java", "-Xverify:all", "-Xmx128m", "-XX:ActiveProcessorCount=2",
               "-XX:-UsePerfData", "-cp", "rts.jar:.:program.jar", *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        result = subprocess.run(cmd, cwd=self.cwd, timeout=30, capture_output=True)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr[:900])
        return result.stdout

    def check_jar(self, expected):
        with zipfile.ZipFile(self.cwd / "program.jar") as jar:
            classes = {p[:-6] for p in jar.namelist() if p.endswith(".class")}
            self.assertEqual(classes, {"mstg/prod/Value", "mstg/prod/Value$Host"})
            for key in classes:
                self.assertNotIn(b"bridge/rt", jar.read(key + ".class"))
        self.assertEqual(self.java("LoaderProbe", "program.jar", "mstg/prod/Value"),
                         b"LOADER-OK mstg/prod/Value\n")
        self.assertEqual(self.java("mstg.prod.Value$Host"), f"{expected}\n".encode())

    def source(self, expr):
        (self.cwd / "Value.hs").write_text(
            f"module Value where\nentry :: Int\nentry = {expr}\n")

    def test_regression_real_source_64bit(self):
        for expr, expected in (("2147483647", 2147483647), ("2147483647 + 1", 2147483648),
                               ("4294967295", 4294967295), ("65536 * 65536", 4294967296)):
            self.source(expr)
            for opt in ("-O0", "-O1"):
                with self.subTest(expr=expr, opt=opt):
                    self.compile("--target=jvm", ABI, opt, "-o", "program.jar", "Value.hs")
                    self.check_jar(expected)

    def test_negative_forged_dictionary_owner(self):
        self.source("2147483647 + 1")
        ir = self.compile("--dump-mstg", "-", "-O0", "Value.hs").stdout
        self.assertIn(b"GHC.Internal.Num", ir)
        forged = ir.replace(b"GHC.Internal.Num", b"Foo.Internal.Num")
        bad = self.compile("--from-mstg", "-", "--to-target=jvm", ABI, stdin=forged, ok=False)
        self.assertIn(b"unsupported application", bad.stderr)
        self.assertEqual(b"", bad.stdout)

    def test_positive_pipe_and_make(self):
        self.source("4294967295")
        ir = self.compile("--dump-bmstg", "-", "Value.hs").stdout
        result = self.compile("--from-bmstg", "-", "--to-target=jvm", ABI, stdin=ir)
        (self.cwd / "program.jar").write_bytes(result.stdout)
        self.check_jar(4294967295)
        self.compile("--make", "--target=jvm", ABI, "-o", "program.jar", "Value.hs")
        self.check_jar(4294967295)

    def test_refuse_unsupported_and_conflicting_requests(self):
        self.source("42")
        for flags in (["--target=jvm", ABI, "--boot-archive"], ["--target=llvm", ABI],
                      ["--target=jvm", ABI, "--rts-abi=bridge"],
                      ["--target=jvm", "--rts-abi=unexpected"],
                      ["--target=jvm", ABI, "--entry", "absent"]):
            result = self.compile(*flags, "-o", "bad.jar", "Value.hs", ok=False)
            self.assertEqual(result.stdout, b"")
            self.assertFalse((self.cwd / "bad.jar").exists())
