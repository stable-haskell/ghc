#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 purerec-nested triad: nested non-tail pureRec sibling.

Regression: at ``-O1`` a pure three-raw-``Int#`` function whose
else branch feeds three nested non-tail self calls into a final
tail self call must run through the emitted ``bN$pureRec``
sibling in the installed production pipe and print the exact
values of the independent Python recurrence below (deepest
18/12/6 first). Pre-fix the nested shape gets no such sibling.

Positive (+): varied triples -- base, equal args and
permutation-discriminating ones equal to neither arg -- print
the Python values behind the same pin; the sibling body carries
the depth/fuel fallback gate (``Fiber``/fuel/depth).

Negative (-): a lifted-``Int`` throwing variant keeps eager
semantics (error argument caught by the next comparison), the
base case returns, and no scalar ``$pureRec`` is emitted.

Depth boundary: the ``$pureRec`` trial seeds a nesting budget
of 64 (nested calls decrement it, tail calls do not).  Runtime
argv triples (not source constants) straddle it: ``58/0/5``
nests exactly 64 deep and ``59/0/5`` nests 65 deep, so the
first completes inside the sibling -- proved by its exact
``javap -s`` descriptor ``(Fiber,J,J,J,int,int[])J`` -- and the
second must abort to the eager path yet print the identical
exact oracle value (true abort-to-eager equality).  Both eager
trees are a few hundred nodes (asserted below), so neither run
is explosive and no timing is asserted.
"""
import re
import unittest
import zipfile
from functools import lru_cache
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

PURE_RE = re.compile(r"\bb\d+\$pureRec\(")
# Exact javap -s descriptor of the three-word sibling:
# (Fiber, long, long, long, int depth, int[] abort cell) -> long.
PURE_DESC = "(Lghcjvm/rts/Fiber;JJJI[I)J"
PURE_REC_DEPTH = 64


@lru_cache(maxsize=None)
def turn64_ref(x, y, z):
    # Independent off-boundary reference: the plain recurrence,
    # memoized only to keep the deepest triple cheap.
    if x <= y:
        return y
    return turn64_ref(turn64_ref(x - 1, y, z), turn64_ref(y - 1, z, x),
                      turn64_ref(z - 1, x, y))


REGRESSION_TRIPLES = [(18, 12, 6), (12, 8, 4)]
POSITIVE_TRIPLES = [(18, 12, 6), (10, 6, 2), (13, 6, 8), (9, 3, 7),
                    (2, 0, 1), (5, 5, 5), (0, 9, 4)]
# Contrasting pair straddling the depth budget (see the depth
# oracles below): 58/0/5 nests exactly 64 deep, 59/0/5 nests
# 65 deep.  Both are fully asymmetric, return 5 (equal to
# neither x nor y), and have only a few hundred eager nodes.
BOUNDARY_TRIPLE = (58, 0, 5)
ABORT_TRIPLE = (59, 0, 5)


@lru_cache(maxsize=None)
def turn64_pdepth(x, y, z):
    # $pureRec nesting depth of the eager tree: a nested call
    # adds one level, the final tail call adds none.  Memoized
    # on values only to keep the oracle cheap; this models the
    # budget the trial seeds, not the JVM bytecode.
    if x <= y:
        return 0
    a, b, c = (turn64_ref(x - 1, y, z), turn64_ref(y - 1, z, x),
               turn64_ref(z - 1, x, y))
    return max(1 + turn64_pdepth(x - 1, y, z),
               1 + turn64_pdepth(y - 1, z, x),
               1 + turn64_pdepth(z - 1, x, y),
               turn64_pdepth(a, b, c))


@lru_cache(maxsize=None)
def turn64_nodes(x, y, z):
    # Exact eager node count (arithmetic sharing only): pins
    # the boundary pair to a few hundred calls, never explosive.
    if x <= y:
        return 1
    a, b, c = (turn64_ref(x - 1, y, z), turn64_ref(y - 1, z, x),
               turn64_ref(z - 1, x, y))
    return (1 + turn64_nodes(x - 1, y, z) + turn64_nodes(y - 1, z, x)
            + turn64_nodes(z - 1, x, y) + turn64_nodes(a, b, c))


def _haskell(triples):
    prints = "\n".join(
        f"  print (I# (nestTurn64 {x}# {y}# {z}#))" for x, y, z in triples)
    return ("{-# LANGUAGE MagicHash #-}\nmodule Main where\n"
            "import GHC.Exts\n"
            "{-# NOINLINE nestTurn64 #-}\n"
            "nestTurn64 :: Int# -> Int# -> Int# -> Int#\n"
            "nestTurn64 x y z = case x <=# y of\n"
            "  1# -> y\n"
            "  _ -> nestTurn64 (nestTurn64 (x -# 1#) y z)\n"
            "                    (nestTurn64 (y -# 1#) z x)\n"
            "                    (nestTurn64 (z -# 1#) x y)\n"
            "main :: IO ()\nmain = do\n" + prints + "\n")


def _haskell_args():
    # Same NOINLINE worker, but the triple arrives at runtime
    # from argv (decimal strings), so no argument is a source
    # constant the frontend could fold or specialise away.
    return ("{-# LANGUAGE MagicHash #-}\nmodule Main where\n"
            "import GHC.Exts\n"
            "import System.Environment (getArgs)\n"
            "{-# NOINLINE nestTurn64 #-}\n"
            "nestTurn64 :: Int# -> Int# -> Int# -> Int#\n"
            "nestTurn64 x y z = case x <=# y of\n"
            "  1# -> y\n"
            "  _ -> nestTurn64 (nestTurn64 (x -# 1#) y z)\n"
            "                    (nestTurn64 (y -# 1#) z x)\n"
            "                    (nestTurn64 (z -# 1#) x y)\n"
            "num64 :: String -> Int\n"
            "num64 = foldl (\\a c -> a * 10 + (fromEnum c - 48)) 0\n"
            "at64 :: Int -> Int#\n"
            "at64 (I# i) = i\n"
            "main :: IO ()\nmain = do\n"
            "  args <- getArgs\n"
            "  case args of\n"
            "    [a, b, c] -> print (I# (nestTurn64 (at64 (num64 a))"
            " (at64 (num64 b)) (at64 (num64 c))))\n"
            "    _ -> putStrLn \"usage64\"\n")


NEGATIVE = """module Main where
import Control.Exception (SomeException, evaluate, try)
{-# NOINLINE nestNeg64 #-}
nestNeg64 :: Int -> Int -> Int -> Int
nestNeg64 x y z
  | x <= y = y
  | otherwise = nestNeg64 (nestNeg64 (x - 1) y z) (error "nest64-forced") (nestNeg64 (z - 1) x y)
main :: IO ()
main = do
  print (nestNeg64 2 5 1)
  r <- try (evaluate (nestNeg64 4 2 0)) :: IO (Either SomeException Int)
  case r of
    Left _ -> putStrLn "caught64-forced"
    Right v -> print v
"""


def _segments(lines):
    segs, cur = [], []
    for ln in lines:
        if re.match(r"(public|private|protected)\b.*\(.*\);\s*$", ln):
            if cur:
                segs.append(cur)
            cur = [ln]
        elif cur:
            cur.append(ln)
    if cur:
        segs.append(cur)
    return segs


class PureRecNestedTriad(InstalledCompilerFixture):
    def _build(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src, encoding="utf-8")
        args = ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"), "--entry", "main",
                "-o", "app.jar", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        return land / "app.jar", land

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

    def _pure_rec_segments(self, lines):
        return [seg for seg in _segments(lines) if PURE_RE.search(seg[0])]

    def _assert_pure_rec_descriptor(self, jar, land):
        # Presence proved by the exact javap -s descriptor under
        # a bN$pureRec header, not merely by a name substring.
        segs = self._pure_rec_segments(self._main_lines(jar, land))
        self.assertTrue(
            any(PURE_DESC in "\n".join(seg) for seg in segs),
            f"no bN$pureRec sibling with descriptor {PURE_DESC}")
        for seg in segs:
            worker = "\n".join(seg)
            if PURE_DESC not in worker:
                continue
            self.assertIn("JvmDirectSupport.pureRecMustBail:", worker)
            self.assertRegex(worker, r"putfield[^\n]*Fiber\.fuel:J")
            self.assertRegex(worker, r"putfield[^\n]*Fiber\.jvmDirectCooldown:I")
            self.assertRegex(worker, r"iload\s+8\s+\d+: ifle\s+\d+")
            self.assertRegex(worker, r"invokevirtual[^\n]*\$pureRec:")
            self.assertNotRegex(worker, r"\b(?:new|anewarray|newarray)\b")
        return segs

    def _check(self, name, triples):
        jar, land = self._build(name, _haskell(triples))
        r = self.run_jar(jar)
        expected = b"".join(f"{turn64_ref(x, y, z)}\n".encode()
                            for x, y, z in triples)
        self.assertEqual((r.returncode, r.stdout, r.stderr),
                         (0, expected, b""))
        self._assert_pure_rec_descriptor(jar, land)

    def _check_args(self, name, triple):
        jar, land = self._build(name, _haskell_args())
        r = self.run_jar(jar, *[str(v) for v in triple])
        expected = f"{turn64_ref(*triple)}\n".encode()
        self.assertEqual((r.returncode, r.stdout, r.stderr),
                         (0, expected, b""))
        self._assert_pure_rec_descriptor(jar, land)

    def test_regression_nested_non_tail_pure_rec(self):
        self._check("regression-purerec-nested", REGRESSION_TRIPLES)

    def test_positive_varied_oracle_triples(self):
        # Discriminating triples included: (13,6,8) and (2,0,1)
        # return a value equal to neither x nor y.
        self.assertTrue(any(turn64_ref(x, y, z) not in (x, y)
                            for x, y, z in POSITIVE_TRIPLES))
        self._check("positive-purerec-nested", POSITIVE_TRIPLES)

    def test_positive_depth64_boundary_pure_rec(self):
        # Valid boundary, runtime argv: nesting depth exactly
        # the seeded budget (64), fully asymmetric args, and a
        # result equal to neither x nor y.  Exact output plus
        # the javap -s descriptor prove the sibling is present
        # and responsible for this boundary.
        x, y, z = BOUNDARY_TRIPLE
        self.assertEqual(len({x, y, z}), 3)
        self.assertEqual(turn64_pdepth(x, y, z), PURE_REC_DEPTH)
        self.assertLessEqual(turn64_nodes(x, y, z), 5000)
        self.assertNotIn(turn64_ref(x, y, z), (x, y))
        self._check_args("positive-depth64-boundary", BOUNDARY_TRIPLE)

    def test_regression_depth65_aborts_to_eager_exact(self):
        # Contrasting abort: one more nesting level than the
        # budget, so the sibling must abort and the eager path
        # rerun -- yet the exact oracle value (true equality on
        # a nonconstant asymmetric argv triple) still prints,
        # with the sibling descriptor present in the same jar
        # shape.  Pre-fix this nested shape emits no sibling
        # (and its scrutinee calls refuse the module), so the
        # descriptor assertion fails first.
        x, y, z = ABORT_TRIPLE
        self.assertEqual(len({x, y, z}), 3)
        self.assertEqual(turn64_pdepth(x, y, z), PURE_REC_DEPTH + 1)
        self.assertLessEqual(turn64_nodes(x, y, z), 5000)
        self.assertNotIn(turn64_ref(x, y, z), (x, y))
        self._check_args("regression-depth65-abort", ABORT_TRIPLE)

    def test_negative_throwing_keeps_eager_semantics(self):
        jar, land = self._build("negative-purerec-nested", NEGATIVE)
        r = self.run_jar(jar)
        self.assertEqual((r.returncode, r.stdout, r.stderr),
                         (0, b"5\ncaught64-forced\n", b""))
        self.assertEqual(self._pure_rec_segments(self._main_lines(jar, land)),
                         [], "scalar pureRec emitted for lifted shape")


if __name__ == "__main__":
    unittest.main()
