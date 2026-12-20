#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Strict list-fold accumulator loop: live triad.

Regression (base d571ae1a8): a strict ``foldl'`` worker over a list
-- ``[] -> exit(acc)``, ``y:ys ->`` case the boxed ``I#`` accumulator
and the boxed ``C#``/``I#`` element, pure ``Int`` primitives, rebox,
tail-jump on the unforced tail -- runs one dispatcher entry per
element, allocating a fresh ``Con`` box (and re-dispatching) every
step.  The production lowering runs an inline ``long`` accumulator
over the already-realized spine instead: before every iteration it
links ``Thunk.strictFoldReady(Fiber)Z`` (fuel/reserve/gate polls,
itself undebited), advances only over exact realized ``I#``/``C#``
constructors with no forcing and no calls, charges/debits per
committed iteration, and on any exit (empty, lazy, unsupported,
poll, fuel) resumes the exact original worker at the current list
and the reboxed current accumulator.  Pre-fix no emitter links
``strictFoldReady`` at all (zero hits tree-wide on the base), so
every positive linkage assertion below fails there while outputs
already match -- the linkage is the failing-first discriminator.
Every leg also runs the generated jar under ``-Xverify:all`` on
Temurin and GraalVM and checks byte-exact stdout/stderr against an
independent Python oracle and the native GHC oracle on the same
argv; a mismatch on any leg is never hidden.

Positive (+): ``foldl'`` digit/reversed/hash/subtract folds over
argv strings (empty, arbitrary ASCII below/above ``'0'``, signs
from those contributions, a 5000-digit long fold crossing poll/
fuel exits) and ``foldl'`` step/multiply folds over bracketed
``[Int]`` argv including ``minBound``/``maxBound`` negatives, a
5000-element range fold, and one shared spine folded twice.  The
real optimized suite client (``bignum-arith-show`` show fold plus
``BenchmarkHarness``) asserts the same live linkage.

Negative (-): a lazy poison tail/element raises only when the
resumed worker demands it (caught in-program, exact marker), a
poison thunk beyond a demanded ``take 2`` prefix is never demanded,
and shapes outside the ``I#``/``C#`` -> ``I#`` family -- ``Word``
elements, ``Integer`` elements, a non-strict ``foldl`` -- link no
``strictFoldReady`` yet stay byte-exact.  A spoofed-endpoint leg
rewrites the entry name in the compiled Main class (same-length
byte swap) and requires both JVMs to refuse the jar.
"""
import json
import os
import re
import subprocess
import unittest
import zipfile
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
FOLD_NAME = b"strictFoldReady"
FOLD_LINK = "Thunk.strictFoldReady:(Lghcjvm/rts/Fiber;)Z"
MIN_INT = -(2**63)
MAX_INT = 2**63 - 1


def wrap64(n):
    return ((n + 2**63) % 2**64) - 2**63


# A pure Int result lets -O1 turn the loop parameter into Int# before
# JVM lowering. Force the fold at the IO boundary, as in the Suite
# client. This leaves the boxed accumulator and the strict exit join
# that the optimization recognizes, without any extra compiler flags.
CHAR_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.Char (ord)
import Data.List (foldl')
import System.Environment (getArgs)
{-# NOINLINE digitFold #-}
digitFold :: String -> IO Int
digitFold xs = pure $! foldl' (\\acc c -> acc + (ord c - ord '0')) 0 xs
{-# NOINLINE revFold #-}
revFold :: String -> IO Int
revFold xs = pure $! foldl' (\\acc c -> (ord c - ord '0') + acc) 0 xs
{-# NOINLINE hashFold #-}
hashFold :: String -> IO Int
hashFold xs = pure $! foldl' (\\acc c -> acc * 31 + ord c) 0 xs
{-# NOINLINE subFold #-}
subFold :: String -> IO Int
subFold xs = pure $! foldl' (\\acc c -> acc - ord c + 65) 0 xs
main :: IO ()
main = do
  args <- getArgs
  case args of
    (mode : xs : _) -> case mode of
      "digit" -> digitFold xs >>= print
      "rev" -> revFold xs >>= print
      "hash" -> hashFold xs >>= print
      "sub" -> subFold xs >>= print
      _ -> putStrLn "usage-char"
    _ -> putStrLn "usage-char"
"""

INT_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.List (foldl')
import System.Environment (getArgs)
{-# NOINLINE stepFold #-}
stepFold :: [Int] -> IO Int
stepFold xs = pure $! foldl' (\\acc x -> acc + x * 3 - 7) 0 xs
{-# NOINLINE mulFold #-}
mulFold :: [Int] -> IO Int
mulFold xs = pure $! foldl' (\\acc x -> acc * 3 - x + 11) 0 xs
{-# NOINLINE shareFold #-}
shareFold :: [Int] -> IO Int
shareFold xs = (+) <$> stepFold xs <*> mulFold xs
main :: IO ()
main = do
  args <- getArgs
  case args of
    (mode : vs : _) -> case mode of
      "step" -> stepFold (read vs) >>= print
      "mul" -> mulFold (read vs) >>= print
      "range" -> stepFold [1 .. read vs :: Int] >>= print
      "shared" -> shareFold (read vs) >>= print
      _ -> putStrLn "usage-int"
    _ -> putStrLn "usage-int"
"""

POISON_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Control.Exception (SomeException, evaluate, try)
import Data.Char (ord)
import Data.List (foldl')
import System.Environment (getArgs)
{-# NOINLINE digitFold #-}
digitFold :: String -> Int
digitFold xs = foldl' (\\acc c -> acc + (ord c - ord '0')) 0 xs
run :: String -> String -> IO ()
run xs fallback = do
  r <- (try (evaluate (digitFold xs)) :: IO (Either SomeException Int))
  case r of
    Left _ -> putStrLn fallback
    Right v -> print v
main :: IO ()
main = do
  args <- getArgs
  case args of
    (mode : _) -> case mode of
      "tail" -> run ('1' : '2' : '3' : error "poison-tail") "caught-tail"
      "elem" ->
        run ('1' : error "poison-elem" : '3' : []) "caught-elem"
      "beyond" ->
        run (take 2 ('1' : '2' : error "poison-beyond")) "caught-beyond"
      _ -> putStrLn "usage-poison"
    _ -> putStrLn "usage-poison"
"""

NEG_SRC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.Char (ord)
import Data.List (foldl, foldl')
import Data.Word (Word)
import System.Environment (getArgs)
{-# NOINLINE wordFold #-}
wordFold :: [Word] -> Word
wordFold xs = foldl' (+) 0 xs
{-# NOINLINE intFold #-}
intFold :: [Integer] -> Int
intFold xs = foldl' (\\acc x -> acc + fromInteger x) 0 xs
{-# NOINLINE lazyFold #-}
lazyFold :: String -> Int
lazyFold xs = foldl (\\acc c -> acc + (ord c - ord '0')) 0 xs
main :: IO ()
main = do
  args <- getArgs
  case args of
    (mode : vs : _) -> case mode of
      "word" -> print (wordFold (read vs))
      "intg" -> print (intFold (read vs))
      "lazy" -> print (lazyFold vs)
      _ -> putStrLn "usage-neg"
    _ -> putStrLn "usage-neg"
"""

SRCS = {"char": CHAR_SRC, "int": INT_SRC, "poison": POISON_SRC,
        "neg": NEG_SRC}


def digit_oracle(xs):
    return sum(ord(c) - 48 for c in xs)


def hash_oracle(xs):
    acc = 0
    for c in xs:
        acc = wrap64(acc * 31 + ord(c))
    return acc


def sub_oracle(xs):
    acc = 0
    for c in xs:
        acc = wrap64(acc - ord(c) + 65)
    return acc


def step_oracle(xs):
    acc = 0
    for x in xs:
        acc = wrap64(acc + x * 3 - 7)
    return acc


def mul_oracle(xs):
    acc = 0
    for x in xs:
        acc = wrap64(acc * 3 - x + 11)
    return acc


CHAR_ROWS = (
    [((m, s), f(s)) for m, f in (("digit", digit_oracle),
                                 ("rev", digit_oracle),
                                 ("hash", hash_oracle),
                                 ("sub", sub_oracle))
     for s in ("", "0", "12345", "9876543210", "! ~Az", "////", "+-09az")]
    + [(("digit", "7" * 5000), digit_oracle("7" * 5000)),
       (("hash", "~! aZ09"), hash_oracle("~! aZ09"))]
)
INT_LISTS_STEP = [[], [0], [5], [-1, 2, -3], [MIN_INT], [MAX_INT],
                  [MIN_INT, MAX_INT, -7], [10, -20, 30, -40]]
INT_ROWS = (
    [(("step", str(xs)), step_oracle(xs)) for xs in INT_LISTS_STEP]
    + [(("mul", str(xs)), mul_oracle(xs))
       for xs in ([3, -4, 100], [MAX_INT, -2], [], [-9, MIN_INT, 9])]
    + [(("range", "0"), step_oracle(range(1, 1))),
       (("range", "1"), step_oracle(range(1, 2))),
       (("range", "5000"), step_oracle(range(1, 5001)))]
    + [(("shared", str(xs)), wrap64(step_oracle(xs) + mul_oracle(xs)))
       for xs in ([10, -20, 30], [MIN_INT, 7], [])]
)
POISON_ROWS = [(("tail",), "caught-tail"), (("elem",), "caught-elem"),
               (("beyond",), "3")]
NEG_ROWS = [
    (("word", "[1,2,3]"), "6"),
    (("word", "[18446744073709551615,2]"), "1"),
    (("intg", "[100000000000000000000,-5,7]"),
     str(wrap64(10**20 - 5 + 7))),
    (("intg", "[]"), "0"),
    (("lazy", "1234"), "10"),
    (("lazy", ""), "0"),
    (("lazy", "!a"), str(digit_oracle("!a"))),
]


class StrictFoldLiveTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal)
        cls._jars = {}

    # -- one compile per shape; cases ride argv (no per-case builds) --
    def _jar(self, name, src=None):
        if name in self._jars:
            return self._jars[name]
        land = self.workdir(name)
        (land / "Main.hs").write_text(
            SRCS[name] if src is None else src, encoding="utf-8")
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"),
                "--entry", "main", "-o", "app.jar", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        self._jars[name] = (land / "app.jar", land)
        return self._jars[name]

    def _main_lines(self, jar, land):
        clsdir = land / "cls"
        (clsdir / "hs" / "main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs" / "main" / "Main.class").write_bytes(
                z.read("hs/main/Main.class"))
        res = self.run_program([
            str(self.jdk / "javap"), "-J-Xmx192m",
            "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
            "-c", "-p", "-s", "-cp", str(clsdir), "hs.main.Main"])
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        return [ln.strip() for ln in res.stdout.decode().splitlines()]

    def _run_vm(self, java, jar, *args):
        cmd = [str(java), "-Xverify:all", "-Xmx256m",
               "--enable-native-access=ALL-UNNAMED",
               f"-Djava.io.tmpdir={self.cwd}",
               "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
               "-jar", str(jar), *args]
        return self.run_program(cmd)

    def _run_native(self, land, *args):
        native = land / "native_app"
        if not native.is_file():
            comp = subprocess.run(
                [str(self.native_ghc), "-O1", "-o", str(native), "Main.hs"],
                cwd=land, timeout=300, capture_output=True,
                env=dict(os.environ))
            self.assertEqual(comp.returncode, 0, comp.stderr[-2000:])
            self.assertTrue(native.is_file())
        return self.run_program([str(native), *args])

    def _check(self, name, rows):
        """rows: (argv tuple, independently computed expected output)."""
        jar, land = self._jar(name)
        for argv, expected in rows:
            want = (0, f"{expected}\n".encode(), b"")
            got = (argv, want)
            for java in self.vms:
                r = self._run_vm(java, jar, *argv)
                self.assertEqual((r.returncode, r.stdout, r.stderr), want,
                                 f"{got}: {java}: {r.stderr[-1000:]!r}")
            r = self._run_native(land, *argv)
            self.assertEqual((r.returncode, r.stdout, r.stderr), want,
                             f"{got}: native")
        return jar, land

    def _assert_fold_linkage(self, jar, land, present):
        lines = self._main_lines(jar, land)
        linked = any(FOLD_LINK in ln for ln in lines)
        self.assertEqual(linked, present,
                         f"strictFoldReady linkage present={linked}, "
                         f"want present={present}")

    def test_regression_suite_show_fold_linkage(self):
        # Failing-first on base d571ae1a8: no strictFoldReady linkage
        # exists there, so the real optimized suite client fails here.
        land = self.workdir("suite")
        for rel in ("benchmarks/harness/BenchmarkHarness.hs",
                    "benchmarks/suite/tier2/bignum-arith-show/Main.hs"):
            (land / Path(rel).name).write_bytes((ROOT / rel).read_bytes())
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"),
                "--entry", "main", "-o", "app.jar",
                "BenchmarkHarness.hs", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        jar = land / "app.jar"
        self._assert_fold_linkage(jar, land, present=True)
        # Identify the closed fold and its sibling with a captured value
        # from the real linker records. Generated labels vary by build.
        with zipfile.ZipFile(jar) as archive:
            bindings = json.loads(archive.read("hs/main/Main.link.json"))["bindings"]
        folds = {}
        for binding in bindings:
            refs = binding["refs"]
            constructors = {r["name"] for r in refs
                            if r["entity"] == "constructor"
                            and r["module"] == "GHC.Internal.Types"}
            if (binding["kind"] == "function" and binding["id"] in refs
                    and {"[]", ":", "I#", "C#"} <= constructors):
                folds[binding["label"]] = binding["arg_reps"]
        self.assertIn(["lifted", "lifted"], folds.values())
        self.assertIn(["lifted"] * 3, folds.values())
        linked = {}
        current = None
        for line in self._main_lines(jar, land):
            if line.endswith(");"):
                match = re.search(r"\bb(\d+)\$direct\(", line)
                current = int(match.group(1)) if match else None
                if current in folds:
                    linked[current] = False
            if FOLD_LINK in line and current in folds:
                linked[current] = True
        self.assertEqual(linked, {k: reps == ["lifted", "lifted"]
                                  for k, reps in folds.items()})

    def test_positive_char_folds_arbitrary_ascii_and_long(self):
        jar, land = self._check("char", CHAR_ROWS)
        self._assert_fold_linkage(jar, land, present=True)

    def test_positive_int_folds_bounds_signs_range_and_shared(self):
        jar, land = self._check("int", INT_ROWS)
        self._assert_fold_linkage(jar, land, present=True)

    def test_negative_lazy_poison_tail_elem_and_beyond_prefix(self):
        # Reached only via the resumed original worker (or never, for
        # the undemanded beyond-prefix thunk): exact in-program
        # markers, never a silently terminated/short fold.
        self._check("poison", POISON_ROWS)

    def test_negative_unsupported_families_decline(self):
        jar, land = self._check("neg", NEG_ROWS)
        self._assert_fold_linkage(jar, land, present=False)

    def test_negative_spoofed_endpoint_refused(self):
        jar, land = self._jar("char")
        self._assert_fold_linkage(jar, land, present=True)
        bad = land / "spoofed.jar"
        with zipfile.ZipFile(jar) as zin, \
                zipfile.ZipFile(bad, "w") as zout:
            for item in zin.infolist():
                data = zin.read(item.filename)
                if item.filename == "hs/main/Main.class":
                    self.assertIn(FOLD_NAME, data)
                    data = data.replace(
                        FOLD_NAME, b"strictFoldReadX", 1)
                zout.writestr(item, data)
        for java in self.vms:
            r = self._run_vm(java, bad, "digit", "12345")
            self.assertNotEqual(r.returncode, 0,
                                f"{java}: spoofed jar ran: {r.stdout!r}")
            self.assertEqual(r.stdout, b"",
                             f"{java}: spoofed jar printed output")


if __name__ == "__main__":
    unittest.main()
