# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for pixel ``backpack``
and ``driver/multiunit`` unit-symbol resolution and closure packaging
(w186-01).

Defect -- the pixel ``backpack`` and ``driver/multiunit`` lanes had no
sealed notion of an indefinite-unit signature instantiation key, and
the package closure had no unit-level reexport discipline: a hole
assignment could name an unknown hole, skip a hole, or double-assign
one and still seal; a reexport map could double-list a target,
reexport a unit from itself, or cycle two units against each other
and still seal. ``UnitSymbolResolver`` now seals canonical
instantiation keys (``mkIndefUnit`` / ``instKeyOf`` /
``parseInstKey`` / ``verifyInstKey`` / ``verifyInstKeys``) and
``DeclSccPkgClosure`` now refuses duplicate/cyclic unit reexports
(``verifyUnitReexports``).

Regression leg: duplicate hole assignments, duplicate unit names,
cyclic unit reexports, and duplicate reexport entries fail closed,
while canonical keys stay insertion-order invariant. Positive (``+``)
leg: sound multi-hole sessions seal exact canonical keys, hole-free
units seal the empty-body key, rendered keys re-verify
byte-identically, and acyclic/empty reexport maps verify clean.
Negative (``-``) leg: unknown holes, missing assignments, unknown
units, self-reexports, unknown reexport targets, truncated/corrupt/
reordered keys, and empty implementations all fail closed loudly,
never sealing a suspect key or closure.

The Haskell slice is compiled live with the pinned GHC 9.14 under the
strict ``-Wall -Werror`` suite (a temporary probe ``Main`` in a scratch
directory, never committed) whenever the toolchain is present;
otherwise that leg skips loudly instead of faking green.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
RESOLVER = ROOT / "native-hs" / "declscc" / "UnitSymbolResolver.hs"
CLOSURE = ROOT / "native-hs" / "declscc" / "DeclSccPkgClosure.hs"
MAKEFILE = ROOT / "Makefile"

PROBE_CHECKS = [
    # regression
    "regression: duplicate hole assignment refused",
    "regression: cyclic unit reexport refused",
    "regression: duplicate unit reexport entry refused",
    "regression: canonical key is insertion-order invariant",
    # positive (+)
    "positive: sound two-hole session seals canonical keys",
    "positive: hole-free unit seals empty-body key",
    "positive: acyclic reexport chain verifies",
    "positive: rendered key re-verifies byte-identically",
    "positive: empty reexport map verifies",
    # negative (-)
    "negative: unknown hole assignment refused",
    "negative: missing hole assignment refused",
    "negative: unknown unit refused",
    "negative: self-reexport refused",
    "negative: reexport of unknown unit refused",
    "negative: truncated key refused",
    "negative: reordered key is not canonical",
    "negative: empty implementation refused",
    "negative: duplicate unit name refused",
    "negative: corrupt key segment refused",
]


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")

NEW_HS_FILES = [RESOLVER, CLOSURE]

PROBE_MAIN = r"""module Main (main) where

import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import DeclSccPkgClosure
import UnitSymbolResolver

check :: String -> Bool -> IO Bool
check name ok = do
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)
  return ok

resLeftHas :: String -> Either [ResError] b -> Bool
resLeftHas needle result = case result of
  Left errs -> needle `isInfixOf` show errs
  Right _ -> False

strLeftHas :: String -> Either String b -> Bool
strLeftHas needle result = case result of
  Left msg -> needle `isInfixOf` msg
  Right _ -> False

hexA :: String
hexA = replicate 64 'a'

mkU :: Either [ResError] IndefUnitDesc
mkU = mkIndefUnit "U" [("H1", "Sig1"), ("H2", "Sig2")]

withU :: (IndefUnitDesc -> Bool) -> Bool
withU f = case mkU of
  Left _ -> False
  Right desc -> f desc

pkgUnit :: String -> Either String PkgExportUnit
pkgUnit name =
  mkPkgExportUnit name hexA ["Priv." ++ name]
    (Map.fromList [("e", ("M", "x"))]) Set.empty Map.empty

closureAB :: Either String PkgClosure
closureAB = do
  a <- pkgUnit "ReA"
  b <- pkgUnit "ReB"
  mkPkgClosure [a, b]

withClosureAB :: (PkgClosure -> Bool) -> Bool
withClosureAB f = case closureAB of
  Left _ -> False
  Right closure -> f closure

regression :: [IO Bool]
regression =
  [ check "regression: duplicate hole assignment refused" (withU (\desc ->
      resLeftHas "duplicate assignment"
        (verifyInstKeys [desc]
          [("U", "H1", "I1"), ("U", "H1", "I2")])))
  , check "regression: cyclic unit reexport refused" (withClosureAB (\closure ->
      strLeftHas "cyclic unit reexport"
        (verifyUnitReexports closure
          (Map.fromList [("ReA", ["ReB"]), ("ReB", ["ReA"])]))))
  , check "regression: duplicate unit reexport entry refused" (withClosureAB (\closure ->
      strLeftHas "duplicate unit reexport"
        (verifyUnitReexports closure (Map.fromList [("ReA", ["ReB", "ReB"])]))))
  , check "regression: canonical key is insertion-order invariant" (withU (\desc ->
      case ( verifyInstKeys [desc] [("U", "H1", "I1"), ("U", "H2", "I2")]
           , verifyInstKeys [desc] [("U", "H2", "I2"), ("U", "H1", "I1")]) of
        (Right sealedA, Right sealedB) -> sealedA == sealedB
        _otherwise -> False))
  ]

positive :: [IO Bool]
positive =
  [ check "positive: sound two-hole session seals canonical keys" (withU (\desc ->
      case verifyInstKeys [desc] [("U", "H1", "I1"), ("U", "H2", "I2")] of
        Right sealed -> sealed == Map.fromList [("U", "U[H1:=I1,H2:=I2]")]
        Left _ -> False))
  , check "positive: hole-free unit seals empty-body key" (
      case mkIndefUnit "Plain" [] of
        Left _ -> False
        Right plain -> case instKeyOf plain Map.empty of
          Right key -> key == "Plain[]" && verifyInstKey plain key == Right ()
          Left _ -> False)
  , check "positive: acyclic reexport chain verifies" (withClosureAB (\closure ->
      verifyUnitReexports closure (Map.fromList [("ReA", ["ReB"])]) == Right ()))
  , check "positive: rendered key re-verifies byte-identically" (withU (\desc ->
      case instKeyOf desc (Map.fromList [("H1", "I1"), ("H2", "I2")]) of
        Right key -> verifyInstKey desc key == Right ()
        Left _ -> False))
  , check "positive: empty reexport map verifies" (withClosureAB (\closure ->
      verifyUnitReexports closure Map.empty == Right ()))
  ]

negative :: [IO Bool]
negative =
  [ check "negative: unknown hole assignment refused" (withU (\desc ->
      resLeftHas "unknown hole"
        (verifyInstKeys [desc] [("U", "Nope", "I1")])))
  , check "negative: missing hole assignment refused" (withU (\desc ->
      resLeftHas "misses a hole assignment"
        (verifyInstKeys [desc] [("U", "H1", "I1")])))
  , check "negative: unknown unit refused" (withU (\desc ->
      resLeftHas "unknown unit"
        (verifyInstKeys [desc] [("Ghost", "H1", "I1")])))
  , check "negative: self-reexport refused" (withClosureAB (\closure ->
      strLeftHas "reexports itself"
        (verifyUnitReexports closure (Map.fromList [("ReA", ["ReA"])]))))
  , check "negative: reexport of unknown unit refused" (withClosureAB (\closure ->
      strLeftHas "reexport of unknown unit"
        (verifyUnitReexports closure (Map.fromList [("ReA", ["Ghost"])]))))
  , check "negative: truncated key refused" (withU (\desc ->
      resLeftHas "truncated" (parseInstKey "U[H1:=I1" >>= \_parsed -> Right desc)))
  , check "negative: reordered key is not canonical" (withU (\desc ->
      resLeftHas "not canonical" (verifyInstKey desc "U[H2:=I2,H1:=I1]")))
  , check "negative: empty implementation refused" (withU (\desc ->
      resLeftHas "empty implementation"
        (verifyInstKeys [desc] [("U", "H1", ""), ("U", "H2", "I2")])))
  , check "negative: duplicate unit name refused" (withU (\desc ->
      resLeftHas "duplicate unit name" (verifyInstKeys [desc, desc] [])))
  , check "negative: corrupt key segment refused" (
      resLeftHas "corrupt segment" (parseInstKey "U[zzz]" >>= \_parsed -> Right ()))
  ]

countTrue :: [Bool] -> Int
countTrue values = case values of
  [] -> 0
  (ok : rest) -> (if ok then 1 else 0) + countTrue rest

main :: IO ()
main = do
  results <- sequence (regression ++ positive ++ negative)
  let passed = countTrue results
      total = length results
  putStrLn ("passed " ++ show passed ++ "/" ++ show total ++ " checks")
  if passed == total then exitSuccess else exitFailure
"""


class BackpackUnitFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """Both hardened libraries exist at their owned paths."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer pins duplicate/cyclic shapes on both layers."""
        resolver = RESOLVER.read_text(encoding="utf-8")
        for token in ("holds a duplicate assignment",
                      "holds a duplicate hole",
                      "holds a duplicate unit name",
                      "insertion-order invariant"):
            self.assertIn(token, resolver, "regression leg missing: " + token)
        closure = CLOSURE.read_text(encoding="utf-8")
        for token in ("duplicate unit reexport",
                      "cyclic unit reexport",
                      "verifyUnitReexports"):
            self.assertIn(token, closure, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) legs: canonical keys, sound sessions, clean reexports."""
        resolver = RESOLVER.read_text(encoding="utf-8")
        for token in ("mkIndefUnit",
                      "instKeyOf",
                      "parseInstKey",
                      "verifyInstKey",
                      "verifyInstKeys",
                      "IndefUnitDesc"):
            self.assertIn(token, resolver, "positive (+) leg missing: " + token)
        closure = CLOSURE.read_text(encoding="utf-8")
        self.assertIn("verifyUnitReexports", closure)

    def test_negative_legs_present(self) -> None:
        """Negative (-) legs: every suspect key and reexport fails closed."""
        resolver = RESOLVER.read_text(encoding="utf-8")
        for token in ("unknown hole",
                      "misses a hole assignment",
                      "unknown unit",
                      "empty implementation",
                      "truncated",
                      "not canonical",
                      "corrupt segment",
                      "fail closed"):
            self.assertIn(token, resolver, "negative (-) leg missing: " + token)
        closure = CLOSURE.read_text(encoding="utf-8")
        for token in ("unit reexports itself",
                      "reexport of unknown unit",
                      "reexport names an unknown unit",
                      "fail closed"):
            self.assertIn(token, closure, "negative (-) leg missing: " + token)

    def test_exports_wired(self) -> None:
        """The new entry points are exported, not shadow helpers."""
        resolver = RESOLVER.read_text(encoding="utf-8")
        for token in ("  , IndefUnitDesc (..)",
                      "  , mkIndefUnit",
                      "  , instKeyOf",
                      "  , parseInstKey",
                      "  , verifyInstKey",
                      "  , verifyInstKeys"):
            self.assertIn(token, resolver, "export missing: " + token)
        closure = CLOSURE.read_text(encoding="utf-8")
        self.assertIn("  , verifyUnitReexports", closure)

    def test_notes_cross_referenced(self) -> None:
        """The closure Note stays defined once; the slice only See-references it."""
        closure = CLOSURE.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", closure)
        self.assertEqual(
            len(re.findall(r"Note \[Package Closure Fingerprint\]", bare)), 1,
            "closure Note must be defined exactly once")
        self.assertIn("See Note [Package Closure Fingerprint]", closure)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags: no CLI-looking string literals."""
        for path in NEW_HS_FILES:
            flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                                   path.read_text(encoding="utf-8")))
            self.assertEqual(flags, set(), "new flag literal in " + path.name
                             + ": " + repr(flags))

    def test_new_files_introduce_no_new_lint_classes(self) -> None:
        """No partial-prelude or note-linkage findings on slice files."""
        findings, _ = lint.lint_roots(NEW_HS_FILES)
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-dangling", "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"^PINNED_GHC\s*\?*=\s*(\S+)", text, re.M)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class BackpackUnitLive(unittest.TestCase):
    def _compile_probe(self, tmp: Path) -> Path:
        ghc = _pinned_ghc()
        assert ghc is not None
        main_hs = tmp / "W186ProbeMain.hs"
        main_hs.write_text(PROBE_MAIN, encoding="utf-8")
        objdir = tmp / "obj"
        objdir.mkdir()
        binary = tmp / "w186-backpack-unit-probe"
        proc = subprocess.run(
            [ghc, "--make", "-O1", "-Wall", "-Werror", "-Wcompat",
             "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
             "-Widentities", "-Wredundant-constraints",
             "-Wmissing-export-lists",
             "-hide-all-packages",
             "-package", "base", "-package", "bytestring",
             "-package", "containers",
             "-inative-hs/declscc", "-inative-hs/mstg", "-inative-hs/jstg",
             *(["-optl-lcrypto"] if sys.platform.startswith("linux") else []),
             "-main-is", "Main", str(main_hs),
             "-outputdir", str(objdir), "-o", str(binary)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "strict probe build failed:\n" + proc.stderr[-4000:])
        return binary

    def test_live_triad_green(self) -> None:
        """The full + / - / regression probe seals green under -Wall -Werror."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: probe run deferred")
        with tempfile.TemporaryDirectory(prefix="w186probe-") as raw:
            tmp = Path(raw)
            binary = self._compile_probe(tmp)
            proc = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
            output = proc.stdout + proc.stderr
            self.assertEqual(proc.returncode, 0,
                             "probe failed:\n" + output[-4000:])
            for marker in PROBE_CHECKS:
                self.assertIn(marker, output,
                              "triad marker missing: " + marker)
            match = re.search(r"passed (\d+)/(\d+) checks", output)
            self.assertIsNotNone(match, "missing tally in output")
            assert match is not None
            self.assertEqual(match.group(1), match.group(2),
                             "tally not clean")
            self.assertEqual(int(match.group(1)), len(PROBE_CHECKS),
                             "leg count regressed")


if __name__ == "__main__":
    unittest.main()
