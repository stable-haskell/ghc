#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Decimal-fold ``show`` fusion: live triad.

Regression: pinned ``case $w$cshowsPrec2 prec n [] of r -> fold r seed`` (the
``bignum-arith-show`` ``show`` kernel) must invoke both
``BigNatOps.tryDecimalFoldBytes`` and ``BigNatOps.commitDecimalFold``
in the real ``Main`` method. Pre-fix no such linkage exists, so the
linkage assertions fail. The dynamic fixture (``POS_SRC``, unchanged)
lowers instead to a direct unboxed ``Int#`` accumulator (the worker
carries ``reps "int"`` arguments), so it must invoke
``tryDecimalFoldBytes`` plus the unboxed
``BigNatOps.commitUnboxedDecimalFold`` -- and not the boxed commit.
The dynamic fixture is the corpus kernel
verbatim in shape -- ``foldl'`` + ``ord`` over ``show`` of an
``Integer`` -- with ``bits``/``seed`` from ``read`` argv and the fold
printed (never discarded). Checked against a Python digit-sum oracle
and native GHC on Temurin+GraalVM 25 under ``-Xverify:all``.
Positive: small/``IS``-``IP`` boundary/wide values incl. the 127-limb
(2450-byte) preview boundary at 8127 bits and one past it at 8128 bits
(128 limbs, eager fallback, same result), plus negative results from
``2^0`` plus a negative seed. Negative: a non-empty tail via
``showsPrec`` deliberately folds the tail characters (different
ordinary semantics) and must carry no fast link.
"""
import os, subprocess, unittest, zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

ROOT = Path(__file__).resolve().parents[2]
TRY_LINK = "BigNatOps.tryDecimalFoldBytes:(Lghcjvm/rts/Fiber;JLjava/lang/Object;Lghcjvm/rts/Info;Lghcjvm/rts/Info;Lghcjvm/rts/Info;)[B"
COMMIT_LINK = "BigNatOps.commitDecimalFold:(Lghcjvm/rts/Fiber;IILghcjvm/rts/Info;Lghcjvm/rts/Info;Lghcjvm/rts/Info;)Z"
# Unboxed-accumulator commit: two primitive int arguments (the ``Int#``
# accumulator and seed) instead of the boxed commit's lifted infos.
COMMIT_UNBOXED_LINK = "BigNatOps.commitUnboxedDecimalFold:(Lghcjvm/rts/Fiber;IILghcjvm/rts/Info;Lghcjvm/rts/Info;)Z"
ALL_LINKS = (TRY_LINK, COMMIT_LINK, COMMIT_UNBOXED_LINK)
SUITE = ROOT / "benchmarks/suite/tier2/bignum-arith-show/Main.hs"
HARNESS = ROOT / "benchmarks/harness/BenchmarkHarness.hs"

def digit_sum(n):
    return sum(ord(c) - ord("0") for c in str(n))

def pos_oracle(bits, seed):
    return f"{digit_sum(2**bits + seed)}\n".encode()

def neg_oracle(n):
    # Tail "7x" folds too: '7' -> 7, 'x' -> ord('x') - ord('0') = 72.
    return f"{digit_sum(n) + 7 + 72}\n".encode()

POS_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.Char (ord)
import qualified Data.List as List
import System.Environment (getArgs)
{-# NOINLINE showKernel #-}
showKernel :: Int -> Int -> Int
showKernel bits seed =
  List.foldl' (\\acc c -> acc + (ord c - ord '0')) 0 rendered
  where
    rendered = show ((2 :: Integer) ^ bits + fromIntegral seed)
main :: IO ()
main = do
  (bs : ss : _) <- getArgs
  print (showKernel (read bs) (read ss))
"""
NEG_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.Char (ord)
import qualified Data.List as List
import System.Environment (getArgs)
{-# NOINLINE negKernel #-}
negKernel :: Integer -> Int
negKernel n =
  List.foldl' (\\acc c -> acc + (ord c - ord '0')) 0 rendered
  where
    rendered = showsPrec 0 n "7x"
main :: IO ()
main = do
  (ns : _) <- getArgs
  print (negKernel (read ns))
"""

class DecimalFoldLiveTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal)
        cls._built = {}

    def _compile(self, name, files):
        if name in self._built:
            return self._built[name]
        land = self.workdir(name)
        for src, dst in files:
            data = Path(src).read_bytes() if isinstance(src, Path) else src.encode()
            (land / dst).write_bytes(data)
        names = [d for _, d in files]
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"),
                "--entry", "main", "-o", "app.jar", *names]
        self.compile(self.ghc, args, "app.jar", land)
        native = land / "native_app"
        c = subprocess.run([str(self.native_ghc), "-O1", "-o", str(native), *names],
                           cwd=land, timeout=300, capture_output=True, env=dict(os.environ))
        self.assertEqual(c.returncode, 0, c.stderr[-2000:])
        return self._built.setdefault(name, (land / "app.jar", land, native))

    def _run_vm(self, java, jar, *a):
        argv = [str(java), "-Xverify:all", "-Xmx256m", "--enable-native-access=ALL-UNNAMED",
                f"-Djava.io.tmpdir={self.cwd}", "-XX:ActiveProcessorCount=2",
                "-XX:-UsePerfData", "-jar", str(jar), *a]
        return self.run_program(argv)

    def _check(self, built, rows):  # rows: (argv, want_stdout_bytes)
        jar, _land, native = built
        for argv, wantb in rows:
            want = (0, wantb, b"")
            for java in self.vms:
                r = self._run_vm(java, jar, *argv)
                self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: {java}")
            r = self.run_program([str(native), *argv])
            self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: native")

    def _assert_links(self, built, present, where):
        # ``present`` names exactly the expected links; every link in
        # ``ALL_LINKS`` not named there must be absent from ``Main``.
        jar, land, _native = built
        clsdir = land / "cls"
        (clsdir / "hs/main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs/main/Main.class").write_bytes(z.read("hs/main/Main.class"))
        r = self.run_program([
            str(self.jdk / "javap"), "-J-Xmx192m", "-J-XX:ActiveProcessorCount=2",
            "-J-XX:-UsePerfData", "-c", "-p", "-s", "-cp", str(clsdir), "hs.main.Main"])
        self.assertEqual(r.returncode, 0, r.stderr[-1000:])
        for link in ALL_LINKS:
            linked = link.encode() in r.stdout
            want = link in present
            self.assertEqual(linked, want, f"{where}: {link} present={linked} want={want}")

    def test_regression_exact_corpus_and_dynamic_show_fold_link(self):
        # Exact unmodified suite: boxed accumulator, so the boxed commit.
        suite = self._compile("suite", [(HARNESS, "BenchmarkHarness.hs"), (SUITE, "Main.hs")])
        self._assert_links(suite, (TRY_LINK, COMMIT_LINK), "corpus bignum-arith-show")
        # POS_SRC (unchanged): GHC lowers the fold to an unboxed Int#
        # accumulator, so the unboxed commit -- and not the boxed one.
        pos = self._compile("pos", [(POS_SRC, "Main.hs")])
        self._assert_links(pos, (TRY_LINK, COMMIT_UNBOXED_LINK), "dynamic show fold")

    def test_positive_digit_fold_boundaries(self):
        # (bits, seed): 2^bits+seed crosses small-W1, 2^63 IS/IP, wide
        # multi-limb widths, and negative IS results (2^0 + negative
        # seed); 8127 bits is exactly 127 limbs (in preview), 8128 bits
        # is 128 limbs (past the cap), so the eager path must still
        # give the identical digit sum there.
        cases = [(0, 0), (0, 41), (0, -1), (0, -42), (10, 5), (62, 123),
                 (63, 0), (64, 7), (65, 0), (256, 12345), (1024, 999),
                 (4096, 1), (8127, 1), (8128, 1)]
        rows = [((str(b), str(s)), pos_oracle(b, s)) for b, s in cases]
        self._check(self._compile("pos", [(POS_SRC, "Main.hs")]), rows)

    def test_negative_nonempty_tail_declines_and_folds_tail(self):
        neg = self._compile("neg", [(NEG_SRC, "Main.hs")])
        self._assert_links(neg, (), "showsPrec non-empty tail")
        cases = [0, 1, 42, 10**30, 2**64 + 7, 2**256 + 12345]
        rows = [((str(n),), neg_oracle(n)) for n in cases]
        self._check(neg, rows)

if __name__ == "__main__": unittest.main()
