#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Check nested scalar calls and the default arm through the installed compiler.

The canonical tak worker returns z when x <= y. Each inlined base hit
branches around a nested call after the depth and fuel guards. The
emitter used to leave a long on the stack at that branch target.
Compare the installed result to native GHC and an independent evaluator
on both JVMs with full verification enabled.
"""
import os
import re
import subprocess
import unittest
import zipfile
from functools import lru_cache
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
PURE_RE = re.compile(r"\bb\d+\$pureRec\(")
TAK_DESC = "(Lghcjvm/rts/Fiber;JJJI[I)J"
CUSTOM_DESC = "(Lghcjvm/rts/Fiber;JI[I)J"
BASE = ("--warmup", "0", "--iterations", "1", "--seed", "0")


@lru_cache(maxsize=None)
def tak_ref(x, y, z):
    return z if x <= y else tak_ref(tak_ref(x - 1, y, z),
                                    tak_ref(y - 1, z, x),
                                    tak_ref(z - 1, x, y))


def go_ref(n):
    # The recursive 1 arm reaches the 0 arm first. The 2 arm's
    # nested call goes straight to the default. Both results have
    # low bits outside the three literal alternatives.
    return n + {0: 7, 1: 6, 2: 1}.get(n % 8, 0)


def tak_expected(x, y, z):  # seed-base 0, warmup 0, iter 1 => seed 1, off 1
    r = tak_ref(x + 1, y + 1, z + 1)
    return f"1 {r}\nchecksum {(1013904223 + r) & 0x7FFFFFFF}\n".encode()


# A case on n itself lets GHC float goD (goD 0#) into a CAF.
# Branch on its low bits so both nested calls depend on the argument.
CUSTOM = """{-# LANGUAGE MagicHash #-}
module Main where
import GHC.Exts
import System.Environment (getArgs)
{-# NOINLINE goD #-}
goD :: Int# -> Int#
goD n = case andI# n 7# of
  0# -> n +# 7#
  1# -> goD (goD (n -# 1#))
  2# -> goD (goD (n +# 1#))
  _ -> n
numD :: String -> Int
numD = foldl (\\a c -> a * 10 + (fromEnum c - 48)) 0
atD :: Int -> Int#
atD (I# i) = i
main :: IO ()
main = do
  args <- getArgs
  case args of
    [a] -> print (I# (goD (atD (numD a))))
    _ -> putStrLn "usage-purebase"
"""
TAK_SRCS = ["BenchmarkHarness.hs", "Main.hs"]


class PureBaseLiveTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms, cls._jars = (temurin, graal), {}

    def _jar(self, name, srcs):
        if name not in self._jars:
            land = self.workdir(name)
            for fn, text in srcs.items():
                (land / fn).write_text(text, encoding="utf-8")
            args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                    "--boot-jar", str(self.libexec / "boot.jar"),
                    "--entry", "main", "-o", "app.jar", *srcs]
            self.compile(self.ghc, args, "app.jar", land)
            self._jars[name] = (land / "app.jar", land)
        return self._jars[name]

    def _tak(self):
        def read(rel):
            return (ROOT / rel).read_text(encoding="utf-8")
        return self._jar("tak", {
            "BenchmarkHarness.hs": read("benchmarks/harness/BenchmarkHarness.hs"),
            "Main.hs": read("benchmarks/suite/tier1/tak/Main.hs")})

    def _custom(self):
        return self._jar("custom", {"Main.hs": CUSTOM})

    def _lines(self, jar, land):
        clsdir = land / "cls"
        (clsdir / "hs" / "main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs" / "main" / "Main.class").write_bytes(
                z.read("hs/main/Main.class"))
        res = self.run_program([str(self.jdk / "javap"), "-J-Xmx192m",
                                "-J-XX:ActiveProcessorCount=2",
                                "-J-XX:-UsePerfData", "-c", "-p", "-s",
                                "-cp", str(clsdir), "hs.main.Main"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        return [ln.strip() for ln in res.stdout.decode().splitlines()]

    def _assert_worker(self, jar, land, desc, slot, min_inv, min_goto):
        text_all = "\n".join(self._lines(jar, land))
        parts = re.split(r"(?m)^(?=(?:public|private|protected)\b.*\(.*\);\s*$)",
                         text_all)
        segs = [s for s in parts if PURE_RE.search(s) and desc in s]
        self.assertTrue(segs, f"no $pureRec worker with descriptor {desc}")
        for text in segs:
            seg = text.splitlines()
            self.assertIn("JvmDirectSupport.pureRecMustBail:", text)
            self.assertRegex(text, r"putfield[^\n]*Fiber\.fuel:J")
            self.assertRegex(text, r"putfield[^\n]*Fiber\.jvmDirectCooldown:I")
            self.assertRegex(text, rf"\biload\s+{slot}\b[^\n]*\n[^\n]*ifle")
            self.assertGreaterEqual(
                sum("$pureRec:" in ln and "invokevirtual" in ln for ln in seg),
                min_inv, "nested $pureRec invokes (miss paths)")
            # Each base hit gotos its join past the miss invoke; tail loops.
            self.assertGreaterEqual(text.count("goto"), min_goto)

    def _vm(self, java, jar, *args):
        return self.run_program([str(java), "-Xverify:all", "-Xmx256m",
                                 "--enable-native-access=ALL-UNNAMED",
                                 f"-Djava.io.tmpdir={self.cwd}",
                                 "-XX:ActiveProcessorCount=2",
                                 "-XX:-UsePerfData", "-jar", str(jar), *args])

    def _native(self, land, srcs, *args):
        exe = land / "native_app"
        if not exe.is_file():
            c = subprocess.run([str(self.native_ghc), "-O1", "-o", str(exe),
                                *srcs], cwd=land, timeout=300,
                               capture_output=True, env={k: os.environ[k] for k in ("HOME", "TMPDIR", "PATH", "LANG",
                                          "LIBRARY_PATH", "NIX_LDFLAGS") if k in os.environ})
            self.assertEqual(c.returncode, 0, c.stderr[-2000:])
        return self.run_program([str(exe), *args])

    def _check(self, jar, land, srcs, argv, want):
        for java in self.vms:
            r = self._vm(java, jar, *argv)
            self.assertEqual((r.returncode, r.stdout, r.stderr), want,
                             f"{argv}: {java}: {r.stderr[-1000:]!r}")
        r = self._native(land, srcs, *argv)
        self.assertEqual((r.returncode, r.stdout, r.stderr), want,
                         f"{argv}: native")

    def test_regression_tak_default_deep_pure_base(self):
        jar, land = self._tak()
        self.assertEqual(tak_ref(19, 13, 7), 8)
        self._check(jar, land, TAK_SRCS, BASE, (0, tak_expected(18, 12, 6), b""))
        self._assert_worker(jar, land, TAK_DESC, slot=8, min_inv=3, min_goto=4)

    def test_positive_equality_boundary_and_custom_default_hits(self):
        jar, land = self._tak()  # offset (5,5,10): x==y returns z
        self._check(jar, land, TAK_SRCS, BASE + ("--x", "4", "--y", "4", "--z", "9"),
                    (0, tak_expected(4, 4, 9), b""))
        jar, land = self._custom()
        for n in (1, 2, 5, 9, 10):
            self._check(jar, land, ["Main.hs"], (str(n),),
                        (0, f"{go_ref(n)}\n".encode(), b""))
        self._assert_worker(jar, land, CUSTOM_DESC, slot=4, min_inv=1, min_goto=2)

    def test_negative_custom_literal_miss_and_malformed_argv(self):
        jar, land = self._custom()
        self._check(jar, land, ["Main.hs"], ("0",), (0, b"7\n", b""))
        self._check(jar, land, ["Main.hs"], (), (0, b"usage-purebase\n", b""))
        jar, land = self._tak()
        argv = BASE + ("--iterations", "0")  # harness dies, stdout empty
        for java in self.vms:
            r = self._vm(java, jar, *argv)
            self.assertNotEqual(r.returncode, 0, f"{java}: {argv}")
            self.assertEqual(r.stdout, b"", f"{java}: {argv}")
        r = self._native(land, TAK_SRCS, *argv)
        self.assertNotEqual(r.returncode, 0, "native malformed tak argv")
        self.assertEqual(r.stdout, b"", "native malformed tak argv")


if __name__ == "__main__":
    unittest.main()
