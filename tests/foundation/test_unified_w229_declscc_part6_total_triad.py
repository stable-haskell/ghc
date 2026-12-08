#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 229 part 6 triad: strict totality & GHC 9.8.4+9.14 compilation audit.

Track: unified-ghc-single-binary (Goal 0037). Owned
``native-hs/declscc/`` files only:

* ``GhcParserDeclSccCheck.hs``
* ``PerfNativeDeclSccB3Check.hs``
* ``PkgCasBundle.hs``
* ``PkgCasJnCheck.hs``
* ``PkgCasRemoteE2E.hs``
* ``PkgCasRemoteE2ECheck.hs``
* ``SurfaceRecords.hs``
* ``SurfaceSyntax.hs``
* ``UnitSymbolResolver.hs``
* ``WorkStealingDriver.hs``

Defect (fixed in this slice):

* eight bare qualified ``Data.List.foldl'`` folds behind
  ``import qualified Data.List (foldl')`` in
  ``UnitSymbolResolver`` (``applySpec`` export threading,
  ``applyImport`` import threading, two scope-entry builders,
  two qualified/unqualified import-entry builders, ``mergeVals``
  first-occurrence indexing) plus five lazy Prelude ``foldl``
  sites: ``collectCons`` duplicate-constructor threading in
  ``UnitSymbolResolver``, the two record-construction/update
  application spines in ``SurfaceRecords`` (``lowerCon``,
  ``lowerUpd``), and the two benchmark spine builders in
  ``PerfNativeDeclSccB3Check`` (``deepSpine``, ``deepTyApp``)
  (INV-QUAL-004: each fold is total, but the bare qualified
  spelling and the lazy spine are banned by this wave's contract);
* audit verdict on partial Prelude calls: zero real ``head`` /
  ``tail`` / ``init`` / ``last`` / ``fromJust`` / ``!!`` / ``read``
  in owned code (``head``/``tail``/``read`` hits are comments and
  string literals only: constructor-head prose, tail-sharing
  notes, ``read closure``/``read roots``/``reads`` mentions).

Fix (owned files only, exact runtime behavior preserved):

* every ``Data.List.foldl'`` and every lazy ``foldl`` is now a
  total explicit strict recursion (``combineAll``,
  ``applyAllSpecs``, ``applyAllImports``, ``addScopeEntries``,
  ``addQualScopeEntries``, ``addQEntries``, ``addUEntries``,
  ``indexPairs``, ``applyArgs``, ``buildSpine``,
  ``buildTySpine`` with complete ``[]`` / ``(:)`` patterns and
  bang-forced accumulators), the ``import qualified Data.List
  (foldl')`` import is gone, and the stale ``Note [B3 DeclSCC
  Resolver Perf]`` scope-construction bullet now names explicit
  strict recursion. All ``Note [...]`` blocks and ``See Note
  [...]`` references are preserved byte-identically.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments, string and char literals stripped first), zero
  ``!!``, no ``Data.List (foldl')`` import or ``Data.List.foldl'``
  use, all ten recursion sites present, ``Note [...]`` blocks
  preserved, strict ``-Wall -Werror`` compilation of every owned
  module on GHC 9.14 (all ten) and GHC 9.8.4 (nine;
  ``GhcParserDeclSccCheck`` is 9.14-pinned because the non-owned
  ``CoreSemHasher`` dependency imports 9.14-only
  ``Language.Haskell.Syntax.Specificity`` -- the refusal test pins
  that attribution), and zero leaked ``.hi``/``.o``/executables
  under ``native-hs/``;
* positive (+): a compiled probe binary drives the owned library
  code (total ``listToMaybe``/``uncons``/``readMaybe``/indexed
  shapes, singleton/multi-clause resolution, export short-circuit
  order, duplicate-constructor order, import resolution,
  declaration-order record construction/update lowering, bundle
  round-trip with an independent ``hashlib.sha256`` digest
  agreement, and the remote-E2E seal/verify round-trip), and
  Python mirrors agree with the new Haskell helpers on valid
  inputs;
* negative (-): mirrors and the compiled probe refusing empty /
  out-of-range / malformed inputs fail closed, detector fixtures,
  and total-spelling acceptances.
"""
from __future__ import annotations

import glob as _glob
import hashlib
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DECLSCC = ROOT / "native-hs" / "declscc"

OWNED = [
    "GhcParserDeclSccCheck.hs",
    "PerfNativeDeclSccB3Check.hs",
    "PkgCasBundle.hs",
    "PkgCasJnCheck.hs",
    "PkgCasRemoteE2E.hs",
    "PkgCasRemoteE2ECheck.hs",
    "SurfaceRecords.hs",
    "SurfaceSyntax.hs",
    "UnitSymbolResolver.hs",
    "WorkStealingDriver.hs",
]

# GhcParserDeclSccCheck is pinned to GHC 9.14: its transitive
# non-owned dependency CoreSemHasher.hs imports the 9.14-only
# Language.Haskell.Syntax.Specificity module, so it cannot build on
# 9.8.4. Every other owned file builds on both.
OWNED_984 = [name for name in OWNED if name != "GhcParserDeclSccCheck.hs"]

# The four check executables link; the six libraries typecheck only.
MAIN_MODULES = {
    "GhcParserDeclSccCheck.hs",
    "PerfNativeDeclSccB3Check.hs",
    "PkgCasJnCheck.hs",
    "PkgCasRemoteE2ECheck.hs",
}

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

LINK_FLAGS = ["-O1", "-threaded"]

INCLUDES = [
    "-inative-hs/declscc",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
]

# Per-file extra exposed packages. Only the GHC-API check needs the
# GHC library (mirrors the documented build recipe in its header);
# every other owned file builds with the default exposed packages.
EXTRA_PACKAGES = {
    "GhcParserDeclSccCheck.hs": ["-package", "ghc", "-package", "ghc-boot"],
}

# Extra linker input on Linux only (mirrors CAS_CRYPTO_LD): the
# MstgCasHasher FFI binds CommonCrypto on Darwin, libcrypto on Linux.
CRYPTO_LD = ["-optl-lcrypto"] if sys.platform.startswith("linux") else []


def _strip_noise(text: str) -> str:
    """Remove string/char literals plus line and block comments.

    Strings are stripped before comments so ``--`` or ``{-`` inside a
    literal never starts a comment, and comments are stripped so prose
    words (``tail`` notes, ``read closure``) and quoted operator
    spellings never read as code. Newlines are preserved.
    """
    res: list[str] = []
    i, n = 0, len(text)
    while i < n:
        two = text[i : i + 2]
        if two == "--":
            while i < n and text[i] != "\n":
                i += 1
        elif two == "{-":
            depth = 1
            i += 2
            while i < n and depth > 0:
                if text[i : i + 2] == "{-":
                    depth += 1
                    i += 2
                elif text[i : i + 2] == "-}":
                    depth -= 1
                    i += 2
                else:
                    i += 1
        elif text[i] == '"':
            i += 1
            while i < n and text[i] != "\n":
                if text[i] == "\\":
                    i += 2
                elif text[i] == '"':
                    i += 1
                    break
                else:
                    i += 1
        elif text[i] == "'":
            # Only a valid char literal ('c' or an escape like '\n'):
            # a lone apostrophe (as in foldl') is left alone.
            rest = text[i : i + 4]
            if (
                len(rest) == 4
                and rest[1] == "\\"
                and rest[3] == "'"
                and rest[2] != "\n"
            ):
                i += 4
            elif (
                len(rest) >= 3
                and rest[1] not in ("\\", "'", "\n")
                and rest[2] == "'"
            ):
                i += 3
            else:
                res.append(text[i])
                i += 1
        else:
            res.append(text[i])
            i += 1
    return "".join(res)


def _code_text(name: str) -> str:
    """Module text without literals and comments (audit legs)."""
    return _strip_noise((DECLSCC / name).read_text(encoding="utf-8"))


# The exact task scope: head/tail/init/last/fromJust, bare read, (!!).
# `error` is deliberately NOT in scope (intentional closed-schedule
# bottoms in check harnesses, never partial destructuring).
PARTIAL = re.compile(
    r"(?<![A-Za-z0-9_'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![A-Za-z0-9_'])read\b"
    r"|!!"
)

# No fold of any spelling may remain in the owned files: neither bare
# `foldl'`/`foldl` nor a qualified import/use. (The legitimate total
# recursion helpers use plain `go`-style names instead.)
ANY_FOLD = re.compile(r"foldl'?")


def _is_file_guarded(path: Path) -> bool:
    try:
        return path.is_file()
    except OSError:
        return False


def _is_dir_guarded(path: Path) -> bool:
    try:
        return path.is_dir()
    except OSError:
        return False


def _numeric_version(ghc: str) -> str | None:
    try:
        proc = subprocess.run(
            [ghc, "--numeric-version"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=60,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout.decode().strip()


def _first_matching(cands: list[str | None], prefix: str) -> str | None:
    for cand in cands:
        if not cand:
            continue
        try:
            if not Path(cand).is_file():
                continue
        except OSError:
            continue
        try:
            if not os.access(cand, os.X_OK):
                continue
        except OSError:
            continue
        ver = _numeric_version(cand)
        if ver is not None and ver.startswith(prefix):
            return cand
    return None


def _store_cands(pattern: str) -> list[str]:
    try:
        return sorted(_glob.glob("/nix/store/" + pattern + "/bin/ghc"))
    except OSError:
        return []


def _find_ghc(tag: str) -> str | None:
    """Locate GHC 9.8.4 or 9.14 (env, nix store, .ghcup, PATH)."""
    home = Path.home()
    if tag == "984":
        cands: list[str | None] = [
            os.environ.get("GHC984"),
            *_store_cands("*-ghc-9.8.4"),
            str(home / ".ghcup" / "bin" / "ghc-9.8.4"),
            shutil.which("ghc-9.8.4"),
            shutil.which("ghc"),
        ]
        return _first_matching(cands, "9.8")
    if tag == "914":
        cands = [
            os.environ.get("PINNED_GHC"),
            os.environ.get("GHC914"),
            *_store_cands("*-ghc-9.14.1"),
            *_store_cands("*ghc-jvm-native-oracle-*"),
            str(home / ".ghcup" / "bin" / "ghc-9.14.1"),
            str(home / ".ghcup" / "bin" / "ghc-9.14"),
            shutil.which("ghc-9.14.1"),
            shutil.which("ghc-9.14"),
            shutil.which("ghc"),
        ]
        return _first_matching(cands, "9.14")
    raise AssertionError("unknown GHC tag: " + tag)


def _run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=timeout,
    )


def _base_env(ghc: str) -> dict[str, str]:
    env = dict(os.environ)
    ghc_dir = str(Path(ghc).parent)
    try:
        if Path(ghc_dir).is_dir():
            env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
    except OSError:
        pass
    return env


# Every leg the probe must report OK (the con/upd/arity/ghost/dupctor/
# irefs/digest lines carry exact goldens asserted separately).
EXPECTED_LINES = [
    "r-uncons-empty=OK",
    "r-uncons-pair=OK",
    "r-head-tail-agree=OK",
    "r-index-zero=OK",
    "r-read-trailing=OK",
    "r-read-leading=OK",
    "p-head-just=OK",
    "p-tail-just=OK",
    "p-index-mid=OK",
    "p-read-int=OK",
    "p-read-neg=OK",
    "n-head-empty=OK",
    "n-tail-empty=OK",
    "n-index-neg=OK",
    "n-index-past=OK",
    "n-index-far=OK",
    "n-read-garbage=OK",
    "n-read-empty=OK",
    "p-singleton=OK",
    "p-multiclause=OK",
    "p-export-refuses-first=OK",
    "p-arity-order=OK",
    "p-dupctor-order=OK",
    "p-import-resolve=OK",
    "n-record-missing=OK",
    "p-bundle-roundtrip=OK",
    "p-bundle-canonical=OK",
    "p-bundle-digest=OK",
    "n-bundle-truncated=OK",
    "n-bundle-trailing=OK",
    "n-label-slash=OK",
    "n-label-empty=OK",
    "n-key-short=OK",
    "n-key-uppercase=OK",
    "p-manifest-roundtrip=OK",
    "n-manifest-badkey=OK",
    "p-e2e-seal=OK",
    "n-e2e-empty-builders=OK",
    "n-e2e-wrong-signer=OK",
    "n-e2e-tampered=OK",
]

# Exact goldens printed by the probe (agreement oracles for the
# replaced recursion sites).
EXPECTED_CON = (
    'con=EApp (EApp (EVar Nothing "MkBox") (ELit (LInt 1)))'
    " (ELit (LInt 2))"
)
EXPECTED_UPD = (
    'upd=ECase (EVar Nothing "r") '
    '[(PCon "MkBox" [PVar "recUpd0",PVar "recUpd1"],'
    'EApp (EApp (EVar Nothing "MkBox") (ELit (LInt 9))) '
    '(EVar Nothing "recUpd1"))]'
)
EXPECTED_IREFS = 'irefs=[("A","f")]'

# Every banned token in code position: the discrimination leg must flag
# each of these while the owned files stay clean.
DEFECTIVE_SRC = """module DefectiveProbe (main) where
import Data.List (foldl')
import Data.Maybe (fromJust)
main :: IO ()
main = do
  print (head [1 :: Int])
  print (tail [1 :: Int])
  print (last [1 :: Int])
  print (init [1 :: Int])
  print (fromJust (Just (1 :: Int)))
  print ([1 :: Int] !! 0)
  print (read "1" :: Int)
  print (foldl' (+) 0 [1 :: Int])
  print (foldl (+) 0 [1 :: Int])
"""


PROBE_SRC = r"""module Main (main) where

import Data.Char (isHexDigit)
import Data.List (uncons)
import Data.Maybe (listToMaybe)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BSC
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

import SurfaceSyntax
import SurfaceRecords
  ( lowerRecords
  , recordConExpr
  , recordFieldsDecl
  , recordUpdExpr
  )
import UnitSymbolResolver
import PkgCasBundle
import PkgCasRemoteE2E

-- Total replacements for the banned partial shapes.
totalHead :: [a] -> Maybe a
totalHead = listToMaybe

totalTail :: [a] -> Maybe [a]
totalTail xs = case uncons xs of
  Nothing -> Nothing
  Just (_, rest) -> Just rest

totalIndex :: [a] -> Int -> Maybe a
totalIndex xs n
  | n < 0 = Nothing
  | otherwise = listToMaybe (drop n xs)

totalReadInt :: String -> Maybe Int
totalReadInt = readMaybe

hexA, hexB :: String
hexA = replicate 64 'a'
hexB = replicate 64 'b'

singletonMod :: Module
singletonMod = Module "M" Nothing []
  [ DSig "f" (TCon "Int")
  , DVal "f" [([], ELit (LInt 1))]
  ]

multiClauseMod :: Module
multiClauseMod = Module "M" Nothing []
  [ DSig "f" (TFun (TCon "Int") (TCon "Int"))
  , DVal "f" [([PVar "x"], EVar Nothing "x")]
  , DVal "f" [([PVar "y"], EVar Nothing "y")]
  ]

arityMod :: Module
arityMod = Module "M" Nothing []
  [ DSig "f" (TCon "Int")
  , DVal "f" [([PVar "a", PVar "b"], EVar Nothing "a")]
  , DVal "f" [([PVar "c"], EVar Nothing "c")]
  ]

ghostMod :: Module
ghostMod = Module "M" (Just [XVar "ghost1", XVar "ghost2"]) []
  [ DSig "f" (TCon "Int")
  , DVal "f" [([], ELit (LInt 1))]
  ]

dupCtorA, dupCtorB :: Module
dupCtorA = Module "A" Nothing [] [DData "T" [] [ConDecl "MkT" []]]
dupCtorB = Module "B" Nothing [] [DData "T" [] [ConDecl "MkT" []]]

modA :: Module
modA = Module "A" Nothing []
  [ DSig "f" (TCon "Int")
  , DVal "f" [([], ELit (LInt 1))]
  ]

modB :: Module
modB = Module "B" Nothing [ImportDecl False False "A" Nothing False Nothing]
  [ DSig "g" (TCon "Int")
  , DVal "g" [([], EVar Nothing "f")]
  ]

recModCon :: Module
recModCon = Module "R" Nothing []
  [ recordFieldsDecl "Box" "MkBox" ["x", "y"]
  , DData "Box" [] [ConDecl "MkBox" [TCon "Int", TCon "Int"]]
  , DVal "mk" [([], recordConExpr "MkBox"
      [("y", ELit (LInt 2)), ("x", ELit (LInt 1))] False)]
  ]

recModUpd :: Module
recModUpd = Module "R" Nothing []
  [ recordFieldsDecl "Box" "MkBox" ["x", "y"]
  , DData "Box" [] [ConDecl "MkBox" [TCon "Int", TCon "Int"]]
  , DVal "u" [([], recordUpdExpr (EVar Nothing "r")
      [("x", ELit (LInt 9))])]
  ]

recModMissing :: Module
recModMissing = Module "R" Nothing []
  [ recordFieldsDecl "Box" "MkBox" ["x", "y"]
  , DData "Box" [] [ConDecl "MkBox" [TCon "Int", TCon "Int"]]
  , DVal "mk" [([], recordConExpr "MkBox"
      [("x", ELit (LInt 1))] False)]
  ]

conLowered :: String
conLowered = case lowerRecords recModCon of
  Left err -> "LEFT:" ++ err
  Right m' -> case [b | DVal "mk" [([], b)] <- modDecls m'] of
    [b] -> show b
    _ -> "SHAPE-MISMATCH"

updLowered :: String
updLowered = case lowerRecords recModUpd of
  Left err -> "LEFT:" ++ err
  Right m' -> case [b | DVal "u" [([], b)] <- modDecls m'] of
    [b] -> show b
    _ -> "SHAPE-MISMATCH"

missingLowered :: String
missingLowered = case lowerRecords recModMissing of
  Left err -> "LEFT:" ++ err
  Right _ -> "UNEXPECTED-RIGHT"

arityMsg :: String
arityMsg = case resolveUnit [arityMod] of
  Left errs -> show errs
  Right _ -> "UNEXPECTED-RIGHT"

ghostMsg :: String
ghostMsg = case resolveUnit [ghostMod] of
  Left errs -> show errs
  Right _ -> "UNEXPECTED-RIGHT"

dupCtorMsg :: String
dupCtorMsg = case resolveUnit [dupCtorA, dupCtorB] of
  Left errs -> show errs
  Right _ -> "UNEXPECTED-RIGHT"

importRefs :: String
importRefs = case resolveUnit [modA, modB] of
  Left errs -> "LEFT:" ++ show errs
  Right ru -> case Map.lookup ("B", "g") (ruValues ru) of
    Nothing -> "MISSING"
    Just rv -> show (rvRefs rv)

entryA :: BundleEntry
entryA = case mkBundleEntry "scc:main" hexA (BSC.pack "payload-bytes") of
  Left err -> error ("probe bundle entry: " ++ err)
  Right e -> e

entryB :: BundleEntry
entryB = case mkBundleEntry "scc:leaf" hexB (BSC.pack "leaf!") of
  Left err -> error ("probe bundle entry: " ++ err)
  Right e -> e

renderedAB :: B.ByteString
renderedAB = renderBundle [entryB, entryA]

isInfixOf' :: String -> String -> Bool
isInfixOf' needle haystack = any (prefixAt needle) (tailsOf haystack)
  where
    prefixAt [] _ = True
    prefixAt _ [] = False
    prefixAt (x : xs) (y : ys) = x == y && prefixAt xs ys
    tailsOf [] = [[]]
    tailsOf s@(_ : rest) = s : tailsOf rest

isLeftStr :: Either String a -> Bool
isLeftStr (Left _) = True
isLeftStr _ = False

check :: String -> Bool -> IO Bool
check name True = do
  putStrLn (name ++ "=OK")
  return True
check name False = do
  putStrLn (name ++ "=MISMATCH")
  return False

main :: IO ()
main = do
  oks <- sequence
    [ check "r-uncons-empty" (uncons ([] :: [Int]) == Nothing)
    , check "r-uncons-pair" (uncons [1, 2 :: Int] == Just (1, [2]))
    , check "r-head-tail-agree"
        (totalHead [1, 2, 3 :: Int] == Just 1
          && totalTail [1, 2, 3 :: Int] == Just [2, 3])
    , check "r-index-zero"
        (totalIndex [7, 8 :: Int] 0 == totalHead [7, 8 :: Int])
    , check "r-read-trailing" (totalReadInt "12x" == Nothing)
    , check "r-read-leading" (totalReadInt " 12" == Just 12)
    , check "p-head-just" (totalHead [1, 2 :: Int] == Just 1)
    , check "p-tail-just" (totalTail "abc" == Just "bc")
    , check "p-index-mid" (totalIndex "abc" 1 == Just 'b')
    , check "p-read-int" (totalReadInt "42" == Just 42)
    , check "p-read-neg" (totalReadInt "-7" == Just (-7))
    , check "n-head-empty" (totalHead ([] :: [Int]) == Nothing)
    , check "n-tail-empty" (totalTail ([] :: [Int]) == Nothing)
    , check "n-index-neg" (totalIndex [1 :: Int] (-1) == Nothing)
    , check "n-index-past" (totalIndex [1 :: Int] 1 == Nothing)
    , check "n-index-far" (totalIndex [1, 2 :: Int] 5 == Nothing)
    , check "n-read-garbage" (totalReadInt "abc" == Nothing)
    , check "n-read-empty" (totalReadInt "" == Nothing)
    , check "p-singleton"
        (case resolveUnit [singletonMod] of
          Left _ -> False
          Right ru -> Map.size (ruValues ru) == 1)
    , check "p-multiclause"
        (case resolveUnit [multiClauseMod] of
          Left _ -> False
          Right _ -> True)
    , check "p-export-refuses-first"
        ("export list: `ghost1` is not defined in M" `isInfixOf'` ghostMsg)
    , check "p-arity-order" ("disagree on arity: [2,1]" `isInfixOf'` arityMsg)
    , check "p-dupctor-order"
        ("duplicate constructor `MkT`" `isInfixOf'` dupCtorMsg)
    , check "p-import-resolve" (importRefs == "[(\"A\",\"f\")]")
    , check "n-record-missing" ("is missing" `isInfixOf'` missingLowered)
    , check "p-bundle-roundtrip"
        (verifyBundle renderedAB == Right [entryB, entryA])
    , check "p-bundle-canonical"
        (renderBundle [entryB, entryA] == renderBundle [entryA, entryB])
    , check "p-bundle-digest"
        (let d = bundleDigestOf renderedAB
         in length d == 64 && all isHexDigit d
           && all (`elem` "0123456789abcdef") d)
    , check "n-bundle-truncated"
        (case verifyBundle (B.take (B.length renderedAB - 5) renderedAB) of
          Left _ -> True
          Right _ -> False)
    , check "n-bundle-trailing"
        (case verifyBundle (renderedAB `B.append` BSC.pack "X") of
          Left _ -> True
          Right _ -> False)
    , check "n-label-slash" (isLeftStr (checkLabel "a/b"))
    , check "n-label-empty" (isLeftStr (checkLabel ""))
    , check "n-key-short" (isLeftStr (checkKey (take 63 hexA)))
    , check "n-key-uppercase" (isLeftStr (checkKey (replicate 64 'A')))
    , check "p-manifest-roundtrip"
        (manifestDigestOf [("b", hexA), ("a", hexA)]
          == manifestDigestOf [("a", hexA), ("b", hexA)])
    , check "n-manifest-badkey" (isLeftStr (manifestDigestOf [("a", "short")]))
    , check "p-e2e-seal"
        (case mkTrustPolicy ["builder-a"] 3 7 of
          Left _ -> False
          Right policy ->
            case buildSlsaAttestation "pkg" hexA "builder-a" hexB 3 7 of
              Left _ -> False
              Right att -> case signAttestation "builder-a" att of
                Left _ -> False
                Right sealed -> case verifySealed policy (renderSealed sealed) of
                  Left _ -> False
                  Right att' -> att' == att)
    , check "n-e2e-empty-builders" (isLeftStr (mkTrustPolicy [] 0 0))
    , check "n-e2e-wrong-signer"
        (case buildSlsaAttestation "pkg" hexA "builder-a" hexB 3 7 of
          Left _ -> False
          Right att -> isLeftStr (signAttestation "builder-b" att))
    , check "n-e2e-tampered"
        (case mkTrustPolicy ["builder-a"] 3 7 of
          Left _ -> False
          Right policy ->
            case buildSlsaAttestation "pkg" hexA "builder-a" hexB 3 7 of
              Left _ -> False
              Right att -> case signAttestation "builder-a" att of
                Left _ -> False
                Right sealed -> isLeftStr
                  (verifySealed policy (renderSealed sealed ++ "tamper")))
    ]
  putStrLn ("con=" ++ conLowered)
  putStrLn ("upd=" ++ updLowered)
  putStrLn ("arity=" ++ arityMsg)
  putStrLn ("ghost=" ++ ghostMsg)
  putStrLn ("dupctor=" ++ dupCtorMsg)
  putStrLn ("irefs=" ++ importRefs)
  putStrLn ("digest=" ++ bundleDigestOf renderedAB)
  if and oks
    then pure ()
    else do
      hPutStrLn stderr "probe failed"
      exitFailure
"""


# ---------------------------------------------------------------------------
# Python mirrors of the new total helpers (agreement oracles).
# ---------------------------------------------------------------------------

def mirror_apply_args(func: str, args: list[str]) -> str:
    """Mirror of SurfaceRecords.applyArgs: left-nested EApp spine."""
    acc = func
    for arg in args:
        acc = "EApp (%s) (%s)" % (acc, arg)
    return acc


def mirror_record_con(decl_fs: list[str], binds: list[tuple[str, str]]) -> str:
    """Mirror of lowerCon: declaration-order positional application."""
    table = dict(binds)
    return mirror_apply_args(
        'EVar Nothing "MkBox"',
        ['ELit (LInt %s)' % table[field] for field in decl_fs],
    )


def mirror_index_first_dup(
    pairs: list[tuple[str, str]],
) -> tuple[str, str] | None:
    """Mirror of UnitSymbolResolver combineAll order: first duplicate wins.

    Returns (second_module, first_module) for two same-name constructor
    declarations seen in module order.
    """
    seen: dict[str, str] = {}
    for mod, con in pairs:
        if con in seen:
            return (mod, seen[con])
        seen[con] = mod
    return None


def mirror_export_first_error(specs: list[str], defined: set[str]) -> str | None:
    """Mirror of applyAllSpecs short-circuit: first failing spec wins."""
    for spec in specs:
        if spec not in defined:
            return spec
    return None


def mirror_merge_arity(clause_arity: list[tuple[str, int]]) -> list[int]:
    """Mirror of indexPairs clause grouping: first-occurrence order kept."""
    order: list[str] = []
    chunks: dict[str, list[int]] = {}
    for name, arity in clause_arity:
        if name not in chunks:
            order.append(name)
            chunks[name] = []
        chunks[name].append(arity)
    return [arity for name in order for arity in chunks[name]]


def mirror_total_index(xs: list[int], n: int) -> int | None:
    if n < 0:
        return None
    rest = xs[n:]
    if not rest:
        return None
    return rest[0]


def mirror_total_read_int(text: str) -> int | None:
    try:
        return int(text.strip(), 10)
    except (ValueError, AttributeError):
        return None


def mirror_bundle_bytes(entries: list[tuple[str, str, bytes]]) -> bytes:
    """Independent reimplementation of renderBundle (canonical order)."""
    ordered = sorted(entries, key=lambda entry: entry[0])
    out = ("pkgcas-bundle:v1\ncount:%d\n" % len(ordered)).encode("ascii")
    for label, key, payload in ordered:
        out += (
            "entry:%s\nkey:%s\nmode:0\nuid:0\ngid:0\nmtime:0\nsize:%d\n"
            % (label, key, len(payload))
        ).encode("ascii") + payload + b"\nend-entry\n"
    return out


def _native_artifacts() -> set[str]:
    found = set()
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in (ROOT / "native-hs").rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        for name in OWNED:
            self.assertTrue(
                (DECLSCC / name).is_file(), "missing slice file: " + name
            )

    def test_module_headers(self) -> None:
        for name in OWNED:
            text = (DECLSCC / name).read_text(encoding="utf-8")
            if name in MAIN_MODULES:
                self.assertIn("module Main", text, "bad header: " + name)
            else:
                self.assertIn("module ", text, "bad header: " + name)


class PartialScan(unittest.TestCase):
    def test_no_partial_prelude_in_owned_files(self) -> None:
        for name in OWNED:
            hits = PARTIAL.findall(_code_text(name))
            self.assertEqual(hits, [], "partial Prelude call in " + name)

    def test_no_fold_spelling_in_owned_files(self) -> None:
        for name in OWNED:
            hits = ANY_FOLD.findall(_code_text(name))
            self.assertEqual(hits, [], "fold spelling in " + name)

    def test_no_qualified_foldl_import(self) -> None:
        for name in OWNED:
            raw = (DECLSCC / name).read_text(encoding="utf-8")
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", _code_text(name), name)

    def test_regression_scanner_flags_every_banned_token(self) -> None:
        """Failing-first proof: the scanner discriminates real defects."""
        clean = _strip_noise(DEFECTIVE_SRC)
        partial_hits = PARTIAL.findall(clean)
        for token in ["head", "tail", "last", "init", "fromJust", "read"]:
            self.assertIn(
                token,
                partial_hits,
                "scanner missed banned token: " + token,
            )
        self.assertIn("!!", partial_hits, "scanner missed !!")
        self.assertEqual(
            ANY_FOLD.findall(clean), ["foldl'", "foldl'", "foldl"],
            "fold scan drift",
        )

    def test_recursion_sites_total(self) -> None:
        resolver = (DECLSCC / "UnitSymbolResolver.hs").read_text(
            encoding="utf-8"
        )
        for needle in (
            "combineAll !acc [] = acc",
            "applyAllSpecs _ _ _ _ _ !acc [] = acc",
            "applyAllImports _ _ !acc [] = acc",
            "addScopeEntries !sc [] = sc",
            "addQualScopeEntries _ !sc [] = sc",
            "addQEntries _ !sc [] = sc",
            "addUEntries !sc [] = sc",
            "indexPairs !(next, acc) [] = (next, acc)",
        ):
            self.assertIn(needle, resolver, "missing recursion site: " + needle)
        records = (DECLSCC / "SurfaceRecords.hs").read_text(encoding="utf-8")
        for needle in (
            "applyArgs !f [] = f",
            "applyArgs !f (a : rest) = applyArgs (EApp f a) rest",
        ):
            self.assertIn(needle, records, "missing recursion site: " + needle)
        perf = (DECLSCC / "PerfNativeDeclSccB3Check.hs").read_text(
            encoding="utf-8"
        )
        for needle in (
            "buildSpine !f [] = f",
            "buildSpine !f (a : rest) = buildSpine (EApp f a) rest",
            "buildTySpine !f [] = f",
            "buildTySpine !f (a : rest) = buildTySpine (TApp f a) rest",
        ):
            self.assertIn(needle, perf, "missing recursion site: " + needle)

    def test_notes_preserved(self) -> None:
        resolver = (DECLSCC / "UnitSymbolResolver.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("Note [B3 DeclSCC Resolver Perf]", resolver)
        self.assertIn(
            "explicit strict recursion replaces lazy 'foldl' in",
            resolver,
            "stale Note prose not updated",
        )
        records = (DECLSCC / "SurfaceRecords.hs").read_text(encoding="utf-8")
        self.assertIn("Note [Record Syntax Desugaring]", records)
        bundle = (DECLSCC / "PkgCasBundle.hs").read_text(encoding="utf-8")
        self.assertIn("Note [Deterministic PkgCas -jN Bundle]", bundle)
        remote = (DECLSCC / "PkgCasRemoteE2E.hs").read_text(encoding="utf-8")
        self.assertIn("Note [PkgCasV2 Remote E2E Signed Pull]", remote)


_SHARED_TMP: tempfile.TemporaryDirectory[str] | None = None


def _shared_tmp() -> Path:
    """One shared TemporaryDirectory for all --make outputs."""
    global _SHARED_TMP
    if _SHARED_TMP is None:
        _SHARED_TMP = tempfile.TemporaryDirectory(prefix="w229-06-part6-")
        import atexit as _atexit

        _atexit.register(_SHARED_TMP.cleanup)
    return Path(_SHARED_TMP.name)


class StrictCompileBoth(unittest.TestCase):
    _ghcs: dict[str, str | None] = {}
    _builds: dict[tuple[str, str], tuple[bool, str]] = {}

    @classmethod
    def _ghc(cls, tag: str) -> str | None:
        if tag not in cls._ghcs:
            cls._ghcs[tag] = _find_ghc(tag)
        return cls._ghcs[tag]

    @classmethod
    def _tmpdir(cls) -> Path:
        tmp = _shared_tmp()
        tmp.mkdir(parents=True, exist_ok=True)
        return tmp

    @classmethod
    def _build_file(cls, tag: str, name: str) -> tuple[bool, str]:
        key = (tag, name)
        if key not in cls._builds:
            ghc = cls._ghc(tag)
            assert ghc is not None
            tmpdir = cls._tmpdir()
            objdir = tmpdir / ("obj-" + tag)
            cmd = [
                ghc,
                "--make",
                *STRICT_FLAGS,
                *EXTRA_PACKAGES.get(name, []),
                *INCLUDES,
            ]
            if name in MAIN_MODULES:
                bindir = tmpdir / "bin"
                bindir.mkdir(parents=True, exist_ok=True)
                cmd += [
                    *LINK_FLAGS,
                    *CRYPTO_LD,
                    "-outputdir", str(objdir),
                    "-hidir", str(objdir),
                    "-odir", str(objdir),
                    "-o", str(bindir / (Path(name).stem + "-" + tag)),
                    str(DECLSCC / name),
                ]
            else:
                cmd += [
                    "-fno-code",
                    "-outputdir", str(objdir),
                    "-hidir", str(objdir),
                    "-odir", str(objdir),
                    str(DECLSCC / name),
                ]
            proc = _run(cmd, _base_env(ghc), timeout=1500)
            cls._builds[key] = (proc.returncode == 0, proc.stdout[-4000:])
        return cls._builds[key]

    def test_all_ten_strict_clean_on_ghc914(self) -> None:
        ghc = self._ghc("914")
        if ghc is None:
            self.fail("GHC 9.14 toolchain missing: pinned build required")
        for name in OWNED:
            with self.subTest(ghc="914", module=name):
                ok, log = self._build_file("914", name)
                self.assertTrue(
                    ok, "strict build failed: %s on GHC 9.14:\n%s" % (name, log)
                )

    def test_nine_strict_clean_on_ghc984(self) -> None:
        ghc = self._ghc("984")
        if ghc is None:
            self.fail("GHC 9.8.4 toolchain missing: both GHCs are required")
        for name in OWNED_984:
            with self.subTest(ghc="984", module=name):
                ok, log = self._build_file("984", name)
                self.assertTrue(
                    ok, "strict build failed: %s on GHC 9.8.4:\n%s" % (name, log)
                )

    def test_parser_check_984_refusal_is_non_owned_dependency(self) -> None:
        """GhcParserDeclSccCheck is 9.14-pinned: the 9.8.4 refusal must
        come from the non-owned CoreSemHasher GHC-API dependency, never
        from the owned check file itself."""
        ghc = self._ghc("984")
        if ghc is None:
            self.fail("GHC 9.8.4 toolchain missing: both GHCs are required")
        ok, log = self._build_file("984", "GhcParserDeclSccCheck.hs")
        self.assertFalse(ok, "parser check unexpectedly builds on GHC 9.8.4")
        self.assertIn(
            "CoreSemHasher",
            log,
            "9.8.4 refusal is not attributed to the GHC-API dependency:\n"
            + log[-4000:],
        )
        owned_errors = [
            line
            for line in log.splitlines()
            if "GhcParserDeclSccCheck.hs" in line and "error" in line.lower()
        ]
        self.assertEqual(
            owned_errors,
            [],
            "owned file itself has 9.8.4 errors:\n" + "\n".join(owned_errors),
        )

    def test_no_hi_o_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


class LiveProbes(unittest.TestCase):
    _probes: dict[str, tuple[bool, str, str, int]] = {}

    @classmethod
    def _ghc(cls, tag: str) -> str | None:
        return StrictCompileBoth._ghc(tag)

    @classmethod
    def _build_and_run(cls, tag: str) -> tuple[bool, str, str, int]:
        if tag not in cls._probes:
            ghc = cls._ghc(tag)
            assert ghc is not None
            with tempfile.TemporaryDirectory(
                prefix="w229-06-part6-probe-"
            ) as tmp:
                probe = Path(tmp) / "W229Part6Probe.hs"
                probe.write_text(PROBE_SRC, encoding="utf-8")
                binary = Path(tmp) / "probe"
                objdir = Path(tmp) / "obj"
                build = _run(
                    [
                        ghc,
                        "--make",
                        *STRICT_FLAGS,
                        *LINK_FLAGS,
                        *CRYPTO_LD,
                        *INCLUDES,
                        "-outputdir", str(objdir),
                        "-hidir", str(objdir),
                        "-odir", str(objdir),
                        str(probe),
                        "-o", str(binary),
                    ],
                    _base_env(ghc),
                    timeout=1500,
                )
                if build.returncode != 0:
                    cls._probes[tag] = (False, build.stdout, "", 1)
                else:
                    proc = _run(
                        [str(binary)], _base_env(ghc), timeout=300
                    )
                    cls._probes[tag] = (
                        proc.returncode == 0,
                        proc.stdout,
                        proc.stderr,
                        proc.returncode,
                    )
        return cls._probes[tag]

    def _stdout(self, tag: str) -> str:
        ok, out, err, code = self._build_and_run(tag)
        self.assertTrue(
            ok,
            "probe failed on GHC %s (exit %d):\nSTDOUT:\n%s\nSTDERR:\n%s"
            % (tag, code, out[-2000:], err[-2000:]),
        )
        return out

    def test_probe_builds_and_runs_on_ghc914(self) -> None:
        if self._ghc("914") is None:
            self.fail("GHC 9.14 toolchain missing: pinned build required")
        self._stdout("914")

    def test_probe_builds_and_runs_on_ghc984(self) -> None:
        if self._ghc("984") is None:
            self.fail("GHC 9.8.4 toolchain missing: both GHCs are required")
        self._stdout("984")

    def test_probe_legs_green(self) -> None:
        for tag in ("914", "984"):
            if self._ghc(tag) is None:
                self.fail("GHC %s toolchain missing" % tag)
            out = self._stdout(tag)
            for leg in EXPECTED_LINES:
                with self.subTest(ghc=tag, leg=leg):
                    self.assertIn(leg, out, "missing probe leg: " + leg)

    def test_probe_goldens_exact(self) -> None:
        for tag in ("914", "984"):
            if self._ghc(tag) is None:
                self.fail("GHC %s toolchain missing" % tag)
            out = self._stdout(tag)
            lines = out.splitlines()
            with self.subTest(ghc=tag, golden="con"):
                self.assertIn(EXPECTED_CON, lines)
            with self.subTest(ghc=tag, golden="upd"):
                self.assertIn(EXPECTED_UPD, lines)
            with self.subTest(ghc=tag, golden="irefs"):
                self.assertIn(EXPECTED_IREFS, lines)
            with self.subTest(ghc=tag, golden="arity"):
                arity = [line for line in lines if line.startswith("arity=")]
                self.assertEqual(len(arity), 1)
                self.assertIn("disagree on arity: [2,1]", arity[0])
            with self.subTest(ghc=tag, golden="ghost"):
                ghost = [line for line in lines if line.startswith("ghost=")]
                self.assertEqual(len(ghost), 1)
                self.assertIn(
                    "export list: `ghost1` is not defined in M", ghost[0]
                )
            with self.subTest(ghc=tag, golden="dupctor"):
                dup = [line for line in lines if line.startswith("dupctor=")]
                self.assertEqual(len(dup), 1)
                self.assertIn("duplicate constructor `MkT`", dup[0])
                self.assertIn('reMod = "B"', dup[0])
            with self.subTest(ghc=tag, golden="digest-sha256"):
                digest = [
                    line for line in lines if line.startswith("digest=")
                ]
                self.assertEqual(len(digest), 1)
                hexpart = digest[0][len("digest="):]
                expected_bytes = mirror_bundle_bytes(
                    [
                        ("scc:main", "a" * 64, b"payload-bytes"),
                        ("scc:leaf", "b" * 64, b"leaf!"),
                    ]
                )
                self.assertEqual(
                    hexpart, hashlib.sha256(expected_bytes).hexdigest()
                )


class PositiveTests(unittest.TestCase):
    def test_mirror_apply_args_agrees_with_probe(self) -> None:
        nested = mirror_record_con(
            ["x", "y"], [("y", "2"), ("x", "1")]
        )
        self.assertEqual(
            "con=" + nested,
            EXPECTED_CON,
            "applyArgs mirror disagrees with probe golden",
        )

    def test_mirror_export_short_circuit(self) -> None:
        self.assertEqual(
            mirror_export_first_error(["ghost1", "ghost2"], {"f"}),
            "ghost1",
        )
        self.assertIsNone(mirror_export_first_error(["f"], {"f"}))

    def test_mirror_combine_dup_order(self) -> None:
        self.assertEqual(
            mirror_index_first_dup([("A", "MkT"), ("B", "MkT")]),
            ("B", "A"),
        )
        self.assertIsNone(mirror_index_first_dup([("A", "MkT")]))

    def test_mirror_merge_arity_order(self) -> None:
        self.assertEqual(
            mirror_merge_arity([("f", 2), ("f", 1)]), [2, 1]
        )
        self.assertEqual(
            mirror_merge_arity([("g", 1), ("f", 2), ("g", 3)]), [1, 3, 2]
        )

    def test_mirror_total_index_valid(self) -> None:
        self.assertEqual(mirror_total_index([7, 8], 0), 7)
        self.assertEqual(mirror_total_index([7, 8], 1), 8)

    def test_mirror_total_read_valid(self) -> None:
        self.assertEqual(mirror_total_read_int("42"), 42)
        self.assertEqual(mirror_total_read_int(" -7 "), -7)


class NegativeTests(unittest.TestCase):
    def test_mirror_total_index_refuses(self) -> None:
        self.assertIsNone(mirror_total_index([], 0))
        self.assertIsNone(mirror_total_index([1], -1))
        self.assertIsNone(mirror_total_index([1], 1))
        self.assertIsNone(mirror_total_index([1, 2], 5))

    def test_mirror_total_read_refuses(self) -> None:
        self.assertIsNone(mirror_total_read_int(""))
        self.assertIsNone(mirror_total_read_int("abc"))
        self.assertIsNone(mirror_total_read_int("12x"))

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
            "v = xs !! 0",
        ):
            self.assertTrue(
                PARTIAL.search(_strip_noise(snippet)) is not None,
                "scanner missed: " + snippet,
            )

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "g = uncons xs",
            "k = readMaybe s",
            "h = readHex s",
            "r = reads s",
            "v = indexList xs k",
            "n = readBoundedInput cap path",
            "r = readIORef ref",
            "c = classifyRead result",
            "name = tailExp t",
            "w = lastMay xs",
        ):
            self.assertIsNone(
                PARTIAL.search(_strip_noise(snippet)),
                "false positive: " + snippet,
            )

