#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Captured-prefix $pureRec triad: unboxed capture direct path.

Regression: a local recursive Int# worker capturing one invariant
unboxed word (``lim``, where-bound inside the enclosing
NOINLINE top, never a formal of it) must admit the $pureRec sibling
through the capture-prefix gate (0086d479c): captures ride as
leading lanes ahead of the formal suffix, self-calls stay
saturated over the suffix, and every nested call reloads the
invariant capture lane.  Pre-fix the gate refused any declared
free variable, so no sibling exists.

Forced-local shape: the worker is passed as an argument to a
NOINLINE applier.  GHC's late STG lambda lifter
(``GHC.Stg.Lift.Analysis#goodToLift``) never lifts a binder that
occurs as an argument, so the worker cannot be lambda-lifted to
a plain four-formal top-level function (which the pre-fix gate
admits capture-free), and ``lim`` is a let-bound word inside the
enclosing top, so worker/wrapper cannot formalize it either.
The sibling is therefore reachable only through the genuine
capture-prefix path: ``hs/main/Main.link.json`` carries no
top-level function row at the sibling's label with arity four
(a lifted worker would stamp arity 4 there; a local worker's
logical arity is the three-formal suffix).

Audit note: over the 207 boot-archive JSTG modules (33,698
closures) the full gate fires zero times and every int/word
pre-body candidate is capture-free, so this installed-compiler
.hs witness is the only corpus-level activation evidence for
the prefix admission (the synthetic PureRecCheck proves the
planned-bind shape; this proves the frontend preserves it).

Positive (+): runtime-argv ``lim``/triples print the independent
Python tak values plus the effective ``lim+1`` on native,
Temurin and Graal alike (the offset comparison
``a+lim <= b+lim`` is tak-equivalent inside the worker; the
enclosing top adds the effective lim once, so different argv
lim values are observable in the output), behind a bN$pureRec
sibling whose exact javap -s descriptor carries four word lanes
(lim capture + 3 formals) and whose nested calls reload the
leading capture lane (slot 2).  No three-lane sibling may
appear, and no arity-four top-level row may carry the sibling's
label.

Negative (-): the same forced-local worker additionally
capturing a boxed String through a NOINLINE local function
(``f``, a non-self reference lane captured by the worker; the
argv tag keeps the capture runtime-real) refuses the gate and
keeps the exact generic eager rail: exact oracle outputs on all
three runtimes, $direct present, no $pureRec anywhere in the
class.
"""
import json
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

PURE_RE = re.compile(r"\bb\d+\$pureRec\(")
# Exact javap -s descriptors: (Fiber, word lanes..., int, int[]) -> long.
CAPTURED_DESC = "(Lghcjvm/rts/Fiber;JJJJI[I)J"   # lim capture + x/y/z formals
PLAIN_DESC = "(Lghcjvm/rts/Fiber;JJJI[I)J"       # no-capture tak sibling


@lru_cache(maxsize=None)
def tak_ref(x, y, z):
    # Independent oracle: the plain tak recurrence.  The Haskell
    # worker's base test (a+lim <= b+lim) is equivalent for the
    # small non-negative argv values used here, at every lim, so
    # the worker returns tak_ref; the enclosing top adds the
    # effective lim (argv lim + 1) once, which _check_argv adds.
    if x <= y:
        return y
    return tak_ref(tak_ref(x - 1, y, z), tak_ref(y - 1, z, x),
                   tak_ref(z - 1, x, y))


# The worker occurs as an argument to the NOINLINE applier, which
# the late STG lambda lifter never lifts (argument-occurrence
# decider); lim is where-bound inside capOuter, not a formal, so
# neither lifting nor worker/wrapper can formalize the capture.
POSITIVE = """{-# LANGUAGE MagicHash #-}
module Main where
import GHC.Exts
import System.Environment (getArgs)
{-# NOINLINE applyGo #-}
applyGo :: (Int# -> Int# -> Int# -> Int#) -> Int# -> Int# -> Int# -> Int#
applyGo f a b c = f a b c
{-# NOINLINE capOuter #-}
capOuter :: Int# -> Int# -> Int# -> Int# -> Int#
capOuter lim0 x y z = applyGo go x y z +# lim
  where
    lim = lim0 +# 1#
    {-# NOINLINE go #-}
    go :: Int# -> Int# -> Int# -> Int#
    go a b c = case (a +# lim) <=# (b +# lim) of
      1# -> b
      _ -> go (go (a -# 1#) b c) (go (b -# 1#) c a) (go (c -# 1#) a b)
numCap :: String -> Int
numCap = foldl (\\acc ch -> acc * 10 + (fromEnum ch - 48)) 0
atCap :: Int -> Int#
atCap (I# i) = i
main :: IO ()
main = do
  args <- getArgs
  case args of
    [l, a, b, c] -> print (I# (capOuter (atCap (numCap l)) (atCap (numCap a))
                                     (atCap (numCap b)) (atCap (numCap c))))
    _ -> putStrLn "usage-cap"
"""

# Same forced-local worker, additionally capturing the boxed argv
# String through the NOINLINE local f (a non-self reference lane
# the worker captures; f is the identity on every tag, so the
# oracle stays plain tak).  The gate must refuse on the prefix.
NEGATIVE = """{-# LANGUAGE MagicHash #-}
module Main where
import GHC.Exts
import System.Environment (getArgs)
{-# NOINLINE applyGo #-}
applyGo :: (Int# -> Int# -> Int# -> Int#) -> Int# -> Int# -> Int# -> Int#
applyGo f a b c = f a b c
{-# NOINLINE negOuter #-}
negOuter :: Int# -> String -> Int# -> Int# -> Int# -> Int#
negOuter lim tag x y z = applyGo go x y z
  where
    {-# NOINLINE f #-}
    f :: Int# -> Int#
    f v = case tag of
      [] -> v
      _ : _ -> v
    {-# NOINLINE go #-}
    go :: Int# -> Int# -> Int# -> Int#
    go a b c = case (a +# lim) <=# (b +# lim) of
      1# -> f b
      _ -> go (go (a -# 1#) b c) (go (b -# 1#) c a) (go (c -# 1#) a b)
main :: IO ()
main = do
  args <- getArgs
  case args of
    [t] -> do
      print (I# (negOuter 5# t 18# 12# 6#))
      print (I# (negOuter 5# t 13# 6# 8#))
    _ -> putStrLn "usage-neg"
"""

REGRESSION_TRIPLES = [(18, 12, 6), (12, 8, 4)]
POSITIVE_CASES = [(0, 10, 6, 2), (2, 18, 12, 6), (1, 13, 6, 8),
                  (0, 5, 3, 1), (2, 5, 3, 1), (1, 2, 0, 1),
                  (2, 5, 5, 5), (0, 0, 9, 4)]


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


class PureRecCaptureTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal)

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

    def _assert_captured_sibling(self, jar, land):
        # Presence proved by the exact four-word-lane javap -s
        # descriptor under a bN$pureRec header; the three-lane
        # no-capture sibling must not appear.  Prefix proof: a
        # nested sibling invoke reloads the leading capture lane
        # (wParamSlot 0 == JVM slot 2, lload_2) among its four
        # word loads, ahead of the formal actuals.
        segs = self._pure_rec_segments(self._main_lines(jar, land))
        joined = ["\n".join(seg) for seg in segs]
        self.assertTrue(any(CAPTURED_DESC in j for j in joined),
                        f"no captured-prefix $pureRec {CAPTURED_DESC}")
        self.assertFalse(any(PLAIN_DESC in j for j in joined),
                         "plain three-lane $pureRec emitted instead")
        reloaded = False
        for seg in segs:
            if CAPTURED_DESC not in "\n".join(seg):
                continue
            for i, ln in enumerate(seg):
                if "invokevirtual" not in ln or "$pureRec:" not in ln:
                    continue
                window = seg[max(0, i - 14):i]
                loads = [w for w in window if re.search(r"\blload", w)]
                if len(loads) >= 4 and any("lload_2" in w for w in loads):
                    reloaded = True
            self.assertIn("JvmDirectSupport.pureRecMustBail:", "\n".join(seg))
        self.assertTrue(reloaded,
                        "nested $pureRec call does not reload capture lane")
        # Forced-local proof: no top-level function row in the
        # jar's hs/main/Main.link.json may carry the sibling's
        # label at arity four.  A lambda-lifted worker (the
        # pre-fix path, admitted capture-free as a plain top
        # function) stamps exactly that row; the genuine local
        # worker keeps logical arity three over its formal
        # suffix, so any row at this label has arity three.
        labels = set()
        for seg in segs:
            if CAPTURED_DESC in "\n".join(seg):
                m = re.search(r"\bb(\d+)\$pureRec\(", seg[0])
                if m:
                    labels.add(int(m.group(1)))
        self.assertTrue(labels, "captured $pureRec label not found")
        with zipfile.ZipFile(jar) as z:
            manifest = json.loads(z.read("hs/main/Main.link.json"))
        for row in manifest.get("bindings", []):
            if row.get("label") in labels:
                self.assertEqual(
                    row.get("arity"), 3,
                    f"plain top-level arity-4 row at $pureRec label "
                    f"{row.get('label')}: {row.get('id')}")
        return segs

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
                cwd=land, timeout=300, capture_output=True, env=dict(os.environ))
            self.assertEqual(comp.returncode, 0, comp.stderr[-2000:])
            self.assertTrue(native.is_file())
        return self.run_program([str(native), *args])

    def _check_argv(self, name, cases):
        jar, land = self._build(name, POSITIVE)
        for lim, x, y, z in cases:
            argv = [str(lim), str(x), str(y), str(z)]
            # Worker returns plain tak; capOuter adds lim+1 once.
            expected = f"{tak_ref(x, y, z) + lim + 1}\n".encode()
            for java in self.vms:
                r = self._run_vm(java, jar, *argv)
                self.assertEqual((r.returncode, r.stdout, r.stderr),
                                 (0, expected, b""), f"{java}: {r.stderr[-1000:]!r}")
            r = self._run_native(land, *argv)
            self.assertEqual((r.returncode, r.stdout, r.stderr),
                             (0, expected, b""))
        self._assert_captured_sibling(jar, land)

    def test_regression_captured_prefix_pure_rec(self):
        self._check_argv("regression-purerec-capture",
                         [(2, x, y, z) for x, y, z in REGRESSION_TRIPLES])

    def test_positive_varied_lim_invariant_oracle(self):
        # Same tak oracle at lim 0/1/2: results equal tak_ref plus
        # the effective lim+1 (observable: (5,3,1) at lim 0 and
        # lim 2 differ), values include permutation cases equal
        # to neither x nor y.  One captured-prefix sibling (four
        # word lanes) serves every run.
        self.assertTrue(any(tak_ref(x, y, z) not in (x, y)
                            for _, x, y, z in POSITIVE_CASES))
        self.assertNotEqual(tak_ref(5, 3, 1) + 0 + 1,
                            tak_ref(5, 3, 1) + 2 + 1)
        self._check_argv("positive-purerec-capture", POSITIVE_CASES)

    def test_capture_affects_recursive_results(self):
        # A common offset on both sides of a comparison cannot detect a
        # wrong capture. Here each recursive return uses the actual value.
        @lru_cache(maxsize=None)
        def expected(x, y, z, limit):
            if x <= y:
                return y - limit
            return expected(expected(x - 1, y, z, limit),
                            expected(y - 1, z, x, limit),
                            expected(z - 1, x, y, limit), limit)

        source = POSITIVE.replace("1# -> b\n", "1# -> b -# lim\n")
        self.assertNotEqual(source, POSITIVE)
        jar, land = self._build("observable-purerec-capture", source)
        for n in (0, 1, 2):
            limit = n + 1
            value = expected(12, 8, 4, limit) + limit
            self.assertNotEqual(value, expected(12, 8, 4, 0) + limit)
            argv = [str(n), "12", "8", "4"]
            oracle = (0, f"{value}\n".encode(), b"")
            native = self._run_native(land, *argv)
            self.assertEqual((native.returncode, native.stdout, native.stderr), oracle)
            for java in self.vms:
                got = self._run_vm(java, jar, *argv)
                self.assertEqual((got.returncode, got.stdout, got.stderr), oracle)
        self._assert_captured_sibling(jar, land)

    def test_negative_boxed_capture_keeps_generic_rail(self):
        jar, land = self._build("negative-purerec-capture", NEGATIVE)
        expected = b"18\n8\n"
        self.assertEqual(tak_ref(18, 12, 6), 18)
        self.assertEqual(tak_ref(13, 6, 8), 8)
        for java in self.vms:
            r = self._run_vm(java, jar, "neg")
            self.assertEqual((r.returncode, r.stdout, r.stderr),
                             (0, expected, b""), f"{java}: {r.stderr[-1000:]!r}")
            r = self._run_vm(java, jar, "")
            self.assertEqual((r.returncode, r.stdout, r.stderr),
                             (0, expected, b""), f"{java}: {r.stderr[-1000:]!r}")
        r = self._run_native(land, "neg")
        self.assertEqual((r.returncode, r.stdout, r.stderr), (0, expected, b""))
        lines = self._main_lines(jar, land)
        self.assertEqual(self._pure_rec_segments(lines), [],
                         "scalar $pureRec emitted for boxed-capture shape")
        self.assertTrue(any("$direct" in ln for ln in lines),
                        "generic $direct rail missing in Main class")


if __name__ == "__main__":
    unittest.main()
