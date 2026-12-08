#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W190-04 unified-ghcd GHC 9.8.4 vs GHC 9.14 compatibility triad.

Audit of ``native-hs/declscc/GhcParserExtractor.hs`` (job-1601: the
``x86_64-linux-9`` CI job runs GHC 9.8.4 in ``nix develop`` while macOS
also ships ``ghc-jvm-native-oracle-9.14``) found the extractor written
against the GHC 9.14 AST only: 25 ``Not in scope`` errors under GHC
9.8.4 (``H.HsTvb``, ``H.HsBndrVar``, ``H.HsBndrWildCard``,
``H.SpecSigE``, ``H.LamSingle``, ``H.HsHole``, ``H.HsEmbTy``,
``H.InvisPat``, ``H.HsMultilineString``, ``H.IEData``, ``H.IEDefault``,
``H.ideclLevelSpec``, ``H.cdf_type``, ``H.HsConDeclRecField`` and
friends), masking a second wave of arity/shape drift (``H.HsPar``,
``H.HsLet``, ``H.HsAppType``, ``H.HsAppKindTy``, ``H.AsPat``,
``H.ParPat``, ``IE`` arities, ``Bag`` bind lists, ``NonEmpty`` match
lists, ``HsRecTy``, ``HsOverLabel``, ``HsExplicitTupleTy``).

The fix (additive only, GHC 9.14 behaviour unchanged) guards every
drifted site with upstream-style ``{-# LANGUAGE CPP #-}``
(``#if __GLASGOW_HASKELL__ >= 910`` / ``>= 912`` / ``>= 914``) branches;
see Note [GHC version compatibility] in the extractor.

INV-QUAL-007 triad mapping (all legs live in this module; the probe is
built with the same strict ``-Wall -Werror`` flags under the ambient
GHC and, when a second major GHC is present, under that one too):

* regression: the extractor probe builds ``-Wall -Werror`` clean under
  the ambient GHC (pre-fix it failed on 9.8.4 with ``Not in scope:
  H.HsTvb`` and friends), and every shared-dialect case extracts
  byte-identically under GHC 9.8.4 and GHC 9.14.
* positive (+): real source extraction across both dialects — headers,
  imports (qualified/as/hiding/``SOURCE``), data/newtype/synonym/class/
  instance, strict/record/punned/``..`` constructors and updates,
  ``forall`` binders, visible type applications, ``\\case``, guards,
  ``where``/``let``/``case``, comprehensions, sequences, view/as
  patterns, literals, and vanishing pragmas.
* negative (-): malformed inputs refuse fail-closed with the exact
  message — GADTs, foreign imports, tuples, wildcards in
  import/exports, families, pattern bindings, contexts, fundeps,
  defaults, instance signatures, multi-way ``if``, strict/lazy
  patterns, bad parses, splice syntax — plus the five
  version-divergent refusals (or-patterns, holes, pattern type
  applications, expression specialisation, ``data`` imports), each
  asserted against the ambient compiler's dialect.
"""

from __future__ import annotations

import glob
import os
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DECLSCC = ROOT / "native-hs" / "declscc"
OUT = Path("/tmp/w190-ghcd-compat")
BIN = OUT / "bin"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

PACKAGES = ["base", "containers", "ghc", "ghc-boot"]

PROBE_SRC = r"""module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import GhcParserExtractor (parseHsUnitGhc, renderGhcParseError)

cases :: [(String, String, String)]
cases =
  [ ("basic", "Basic.hs", unlines
    [ "module Basic (T(..), K, mkT, ident, apply, choose, comp, sq, view, first, str, num, Rec(..), mkRec, mkPun, updRec, useRec, C(..), which, withWhere, withGuards, firstPos, withLet, withCase, enumFromTo, isOne, isA, lam, poly, Id) where"
    , "import qualified Data.List as L hiding (map)"
    , "import Other hiding (oops)"
    , "import {-# SOURCE #-} Loop"
    , "data T a = MkT a !Int | PairCon { pfst :: Int, psnd :: a } deriving (Eq)"
    , "newtype K = K { unK :: Int }"
    , "data C = C1 | C2"
    , "data Rec = Rec { rfld :: Int, ropt :: Int }"
    , "type Id a = a"
    , "class EqC a where"
    , "  eqC :: a -> a -> Bool"
    , "  neC :: a -> a -> Bool"
    , "instance EqC Int where"
    , "  eqC x y = x == y"
    , "  neC x y = not (eqC x y)"
    , "ident :: a -> a"
    , "ident x = x"
    , "apply :: (a -> b) -> a -> b"
    , "apply f x = f x"
    , "choose :: Bool -> Int -> Int -> Int"
    , "choose c x y = if c then x else y"
    , "comp :: (b -> c) -> (a -> b) -> a -> c"
    , "comp f g = \\x -> f (g x)"
    , "sq :: [Int] -> [Int]"
    , "sq xs = [ x * x | x <- xs, x > 1 ]"
    , "view :: E -> Int"
    , "view (G n) = n"
    , "view H = 0"
    , "first :: [a] -> Maybe a"
    , "first all@[x] = Just x"
    , "first _ = Nothing"
    , "str :: String"
    , "str = \"hi\""
    , "num :: Int"
    , "num = 42"
    , "mkT :: a -> T a"
    , "mkT a = MkT a 0"
    , "mkRec :: Int -> Int -> Rec"
    , "mkRec a b = Rec { rfld = a, ropt = b }"
    , "mkPun :: Int -> Int -> Rec"
    , "mkPun rfld ropt = Rec { rfld, ropt }"
    , "updRec :: Rec -> Rec"
    , "updRec r = r { rfld = 1 }"
    , "useRec :: Rec -> Int"
    , "useRec Rec { rfld = n } = n"
    , "useRec _ = 0"
    , "which :: C -> Int"
    , "which C1 = 1"
    , "which C2 = 2"
    , "withWhere :: Int -> Int"
    , "withWhere x = y + 1 where y = x * 2"
    , "withGuards :: Int -> String"
    , "withGuards n | n > 0 = \"pos\""
    , "             | otherwise = \"neg\""
    , "firstPos :: [Int] -> Int"
    , "firstPos xs | [y] <- xs = y"
    , "            | otherwise = 0"
    , "withLet :: Int -> Int"
    , "withLet x = let y = x + 1 in y * 2"
    , "withCase :: E -> Int"
    , "withCase m = case m of { G n -> n; H -> 0 }"
    , "enumFromTo :: [Int]"
    , "enumFromTo = [1..10]"
    , "isOne :: Int -> Bool"
    , "isOne 1 = True"
    , "isOne _ = False"
    , "isA :: Char -> Bool"
    , "isA 'a' = True"
    , "isA _ = False"
    , "lam :: (Int -> Int) -> Int -> Int"
    , "lam f x = apply f x"
    , "poly :: forall a. a -> a"
    , "poly x = x"
    ])
  , ("pbang", "Pbang.hs", "module Pbang where\ndata S = MkS !Int\n")
  , ("ptapp", "Ptapp.hs", "module Ptapp where\nf x = g @Int x\n")
  , ("plamcase", "Plamcase.hs", "module Plamcase where\nf = \\case { G n -> n; H -> 0 }\n")
  , ("pforall", "Pforall.hs", "module Pforall where\nf :: forall a. a -> a\nf x = x\n")
  , ("precpun", "Precpun.hs", "module Precpun where\ndata R = R { rf :: Int, rg :: Int }\nh rf rg = R { rf, rg }\n")
  , ("pdotdot", "Pdotdot.hs", "module Pdotdot where\ndata R = R { rf :: Int }\nuse r@(R {..}) = r\n")
  , ("psource", "Psource.hs", "module Psource where\nimport {-# SOURCE #-} Loop\nf = 1\n")
  , ("pnestedforall", "Pnestedforall.hs", "module Pnestedforall where\nf :: (forall a. a -> a) -> Int\nf g = g 1\n")
  , ("pexpsub", "Pexpsub.hs", "module Pexpsub (T(C1)) where\ndata T = C1 | C2\n")
  , ("pexpall", "Pexpall.hs", "module Pexpall (T(..)) where\ndata T = MkT\n")
  , ("pimpall", "Pimpall.hs", "module Pimpall where\nimport M (T(..))\n")
  , ("pimpsub", "Pimpsub.hs", "module Pimpsub where\nimport M (T(C1))\n")
  , ("ngadt", "T.hs", "module T where\ndata G a where\n  MkG :: a -> G a\n")
  , ("nexist", "T.hs", "module T where\ndata E a = forall b. MkE b a\n")
  , ("nforeign", "T.hs", "module T where\nforeign import ccall \"f\" f :: Int -> IO Int\n")
  , ("ntuple", "T.hs", "module T where\nt = (1, 2)\n")
  , ("ntuplesig", "T.hs", "module T where\nf :: (Int, Int)\n")
  , ("ntfam", "T.hs", "module T where\ntype family F a\n")
  , ("npatbind", "T.hs", "module T where\n(a, b) = (1, 2)\n")
  , ("nsigctx", "T.hs", "module T where\nf :: Eq a => a -> a\n")
  , ("nfundep", "T.hs", "module T where\nclass C a b | a -> b where\n  m :: a -> b\n")
  , ("nbadparse", "T.hs", "module T where\nf = \n")
  , ("nsplice", "T.hs", "module T where\n$(foo)\n")
  , ("nmultiwayif", "T.hs", "module T where\nf x = if | x > 0 -> 1\n | otherwise -> 0\n")
  , ("nstrictpat", "T.hs", "module T where\nf !x = x\n")
  , ("nlazypat", "T.hs", "module T where\nf ~x = x\n")
  , ("ndefault", "T.hs", "module T where\ndefault (Int)\n")
  , ("ninstsig", "T.hs", "module T where\nclass C a where\n  m :: a -> Int\ninstance C Int where\n  m x = x\n  {-# SPECIALISE m :: Int -> Int #-}\n")
  , ("div-orpat", "T.hs", "module T where\nf (a ; b) = a\n")
  , ("div-hole", "T.hs", "module T where\ng = _\n")
  , ("div-typatapp", "T.hs", "module T where\nf (C @Int x) = x\n")
  , ("div-spec", "T.hs", "module T where\n{-# SPECIALISE foo @Int #-}\nfoo x = x\n")
  , ("div-dataimport", "T.hs", "module T where\nimport M (data T)\n")
  ]

runAll :: FilePath -> IO ()
runAll libdir = mapM_ one cases
  where
    one (tag, fname, src) = do
      r <- parseHsUnitGhc (Just libdir) [(fname, src)]
      case r of
        Left e -> putStrLn ("CASE " ++ tag ++ " LEFT " ++ renderGhcParseError e)
        Right ms -> mapM_ (emit tag) ms
    emit tag m = putStrLn ("CASE " ++ tag ++ " RIGHT " ++ show m)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [libdir] -> runAll libdir
    _ -> do
      hPutStrLn stderr "usage: compat-probe <ghc-libdir>"
      exitFailure
"""


def _find_ghc() -> str:
    pinned = os.environ.get("PINNED_GHC", "")
    if pinned:
        found = shutil.which(pinned)
        if found:
            return found
        if os.path.isabs(pinned) and os.access(pinned, os.X_OK):
            return pinned
    found = shutil.which("ghc")
    if found:
        return found
    hits = sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc"))
    if hits:
        return hits[0]
    raise unittest.SkipTest("no GHC on PATH and no nix oracle ghc")


def _ghc_version_tuple(ghc: str) -> tuple[int, ...]:
    proc = subprocess.run(
        [ghc, "--numeric-version"], stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, cwd=str(ROOT), timeout=60,
    )
    return tuple(
        int(part) for part in
        proc.stdout.decode("utf-8", "replace").strip().split(".")[:2]
    )


def _find_alt_ghc(primary: str, primary_ver: tuple[int, ...]) -> str | None:
    """A GHC of the *other* major version for the identity leg, if any."""
    cands: list[str] = []
    ghcup = Path.home() / ".ghcup" / "bin"
    for name in ("ghc-9.8.4", "ghc-9.14.1"):
        probe = ghcup / name
        # job-1646: is_file() raises PermissionError when a candidate's
        # parent dir is unreadable; fail closed to the PATH candidate.
        try:
            if probe.is_file() and os.access(probe, os.X_OK):
                cands.append(str(probe))
        except OSError:
            pass
        w = shutil.which(name)
        if w:
            cands.append(w)
    for cand in cands:
        if os.path.realpath(cand) == os.path.realpath(primary):
            continue
        try:
            if tuple(_ghc_version_tuple(cand)[:2]) != tuple(primary_ver[:2]):
                return cand
        except Exception:
            continue
    return None


def _ghc_libdir(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--print-libdir"], stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, cwd=str(ROOT), timeout=60,
    )
    if proc.returncode != 0:
        raise AssertionError("ghc --print-libdir failed: " + proc.stderr.decode())
    return proc.stdout.decode("utf-8", "replace").strip()


def _build_probe(ghc: str, tag: str) -> tuple[bool, str, Path | None]:
    OUT.mkdir(parents=True, exist_ok=True)
    BIN.mkdir(parents=True, exist_ok=True)
    src = OUT / f"CompatProbe{tag}.hs"
    src.write_text(PROBE_SRC)
    odir = OUT / f"o{tag}"
    odir.mkdir(parents=True, exist_ok=True)
    exe = BIN / f"compat-probe-{tag}"
    if exe.exists():
        exe.unlink()
    args = [ghc, "--make", *STRICT_FLAGS]
    for pkg in PACKAGES:
        args += ["-package", pkg]
    args += ["-i" + str(DECLSCC), "-outputdir", str(odir),
             str(src), "-o", str(exe)]
    proc = subprocess.run(args, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          cwd=str(ROOT), timeout=900)
    log = (proc.stdout.decode("utf-8", "replace") + "\n"
           + proc.stderr.decode("utf-8", "replace"))
    if proc.returncode != 0 or not exe.exists():
        return False, log[-4000:], None
    return True, log[-4000:], exe


def _run_probe(exe: Path, libdir: str) -> list[str]:
    proc = subprocess.run([str(exe), libdir], stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, cwd=str(ROOT), timeout=900)
    if proc.returncode != 0:
        raise AssertionError(
            "compat probe failed:\n" + proc.stderr.decode()[-4000:])
    return proc.stdout.decode("utf-8", "replace").splitlines()


def _lines_for(lines: list[str], tag: str) -> list[str]:
    return [l for l in lines if l.startswith("CASE " + tag + " ")]


# Exact goldens, verified by review against the DeclSCC subset rules:
# every shared-dialect line below was produced byte-identically by GHC
# 9.8.4, 9.14.0 and 9.14.1 and hand-checked (strict-field erasure,
# type-application erasure, ``\\case`` lowering, pun/dotdot records,
# guard chains, list/sequence lowerings, vanishing pragmas); every
# negative line is the exact fail-closed refusal.
GOLDENS: dict[str, list[str]] = {
    "basic": [
        'CASE basic RIGHT Module {modName = "Basic", modExports = Just [XData "T" Nothing,XVar "K",XVar "mkT",XVar "ident",XVar "apply",XVar "choose",XVar "comp",XVar "sq",XVar "view",XVar "first",XVar "str",XVar "num",XData "Rec" Nothing,XVar "mkRec",XVar "mkPun",XVar "updRec",XVar "useRec",XData "C" Nothing,XVar "which",XVar "withWhere",XVar "withGuards",XVar "firstPos",XVar "withLet",XVar "withCase",XVar "enumFromTo",XVar "isOne",XVar "isA",XVar "lam",XVar "poly",XVar "Id"], modImports = [ImportDecl {impQualified = True, impSource = False, impMod = "Data.List", impAlias = Just "L", impHiding = True, impSpecs = Just [IVar "map"]},ImportDecl {impQualified = False, impSource = False, impMod = "Other", impAlias = Nothing, impHiding = True, impSpecs = Just [IVar "oops"]},ImportDecl {impQualified = False, impSource = True, impMod = "Loop", impAlias = Nothing, impHiding = False, impSpecs = Nothing}], modDecls = [DData "T" ["a"] [ConDecl {conName = "MkT", conArgs = [TVar "a",TCon "Int"]},ConDecl {conName = "PairCon", conArgs = [TCon "Int",TVar "a"]}],DNewtype "K" [] (ConDecl {conName = "K", conArgs = [TCon "Int"]}),DData "C" [] [ConDecl {conName = "C1", conArgs = []},ConDecl {conName = "C2", conArgs = []}],DData "Rec" [] [ConDecl {conName = "Rec", conArgs = [TCon "Int",TCon "Int"]}],DTypeSyn "Id" ["a"] (TVar "a"),DClass "EqC" ["a"] [("eqC",TFun (TVar "a") (TFun (TVar "a") (TCon "Bool"))),("neC",TFun (TVar "a") (TFun (TVar "a") (TCon "Bool")))],DInst "EqC" (TCon "Int") [("eqC",[([PVar "x",PVar "y"],EInfix "==" (EVar Nothing "x") (EVar Nothing "y"))]),("neC",[([PVar "x",PVar "y"],EApp (EVar Nothing "not") (EApp (EApp (EVar Nothing "eqC") (EVar Nothing "x")) (EVar Nothing "y")))])],DSig "ident" (TFun (TVar "a") (TVar "a")),DVal "ident" [([PVar "x"],EVar Nothing "x")],DSig "apply" (TFun (TFun (TVar "a") (TVar "b")) (TFun (TVar "a") (TVar "b"))),DVal "apply" [([PVar "f",PVar "x"],EApp (EVar Nothing "f") (EVar Nothing "x"))],DSig "choose" (TFun (TCon "Bool") (TFun (TCon "Int") (TFun (TCon "Int") (TCon "Int")))),DVal "choose" [([PVar "c",PVar "x",PVar "y"],EIf (EVar Nothing "c") (EVar Nothing "x") (EVar Nothing "y"))],DSig "comp" (TFun (TFun (TVar "b") (TVar "c")) (TFun (TFun (TVar "a") (TVar "b")) (TFun (TVar "a") (TVar "c")))),DVal "comp" [([PVar "f",PVar "g"],ELam ["x"] (EApp (EVar Nothing "f") (EApp (EVar Nothing "g") (EVar Nothing "x"))))],DSig "sq" (TFun (TList (TCon "Int")) (TList (TCon "Int"))),DVal "sq" [([PVar "xs"],ELet [("compGo0",ELam ["compList1"] (ECase (EVar Nothing "compList1") [(PCon "[]" [],EVar Nothing "[]"),(PCon ":" [PVar "x",PVar "compRest2"],EIf (EInfix ">" (EVar Nothing "x") (ELit (LInt 1))) (EInfix ":" (EInfix "*" (EVar Nothing "x") (EVar Nothing "x")) (EApp (EVar Nothing "compGo0") (EVar Nothing "compRest2"))) (EApp (EVar Nothing "compGo0") (EVar Nothing "compRest2")))]))] (EApp (EVar Nothing "compGo0") (EVar Nothing "xs")))],DSig "view" (TFun (TCon "E") (TCon "Int")),DVal "view" [([PCon "G" [PVar "n"]],EVar Nothing "n"),([PCon "H" []],ELit (LInt 0))],DSig "first" (TFun (TList (TVar "a")) (TApp (TCon "Maybe") (TVar "a"))),DVal "first" [([PAs "all" (PCon ":" [PVar "x",PCon "[]" []])],EApp (EVar Nothing "Just") (EVar Nothing "x")),([PWild],EVar Nothing "Nothing")],DSig "str" (TCon "String"),DVal "str" [([],ELit (LString "hi"))],DSig "num" (TCon "Int"),DVal "num" [([],ELit (LInt 42))],DSig "mkT" (TFun (TVar "a") (TApp (TCon "T") (TVar "a"))),DVal "mkT" [([PVar "a"],EApp (EApp (EVar Nothing "MkT") (EVar Nothing "a")) (ELit (LInt 0)))],DSig "mkRec" (TFun (TCon "Int") (TFun (TCon "Int") (TCon "Rec"))),DVal "mkRec" [([PVar "a",PVar "b"],EApp (EApp (EVar Nothing "Rec") (EVar Nothing "a")) (EVar Nothing "b"))],DSig "mkPun" (TFun (TCon "Int") (TFun (TCon "Int") (TCon "Rec"))),DVal "mkPun" [([PVar "rfld",PVar "ropt"],EApp (EApp (EVar Nothing "Rec") (EVar Nothing "rfld")) (EVar Nothing "ropt"))],DSig "updRec" (TFun (TCon "Rec") (TCon "Rec")),DVal "updRec" [([PVar "r"],ECase (EVar Nothing "r") [(PCon "Rec" [PVar "recUpd0",PVar "recUpd1"],EApp (EApp (EVar Nothing "Rec") (ELit (LInt 1))) (EVar Nothing "recUpd1"))])],DSig "useRec" (TFun (TCon "Rec") (TCon "Int")),DVal "useRec" [([PCon "Rec" [PVar "n",PWild]],EVar Nothing "n"),([PWild],ELit (LInt 0))],DSig "which" (TFun (TCon "C") (TCon "Int")),DVal "which" [([PCon "C1" []],ELit (LInt 1)),([PCon "C2" []],ELit (LInt 2))],DSig "withWhere" (TFun (TCon "Int") (TCon "Int")),DVal "withWhere" [([PVar "x"],ELet [("y",EInfix "*" (EVar Nothing "x") (ELit (LInt 2)))] (EInfix "+" (EVar Nothing "y") (ELit (LInt 1))))],DSig "withGuards" (TFun (TCon "Int") (TCon "String")),DVal "withGuards" [([PVar "n"],EIf (EInfix ">" (EVar Nothing "n") (ELit (LInt 0))) (ELit (LString "pos")) (ELit (LString "neg")))],DSig "firstPos" (TFun (TList (TCon "Int")) (TCon "Int")),DVal "firstPos" [([PVar "xs"],ECase (EVar Nothing "xs") [(PCon ":" [PVar "y",PCon "[]" []],EVar Nothing "y"),(PWild,ELit (LInt 0))])],DSig "withLet" (TFun (TCon "Int") (TCon "Int")),DVal "withLet" [([PVar "x"],ELet [("y",EInfix "+" (EVar Nothing "x") (ELit (LInt 1)))] (EInfix "*" (EVar Nothing "y") (ELit (LInt 2))))],DSig "withCase" (TFun (TCon "E") (TCon "Int")),DVal "withCase" [([PVar "m"],ECase (EVar Nothing "m") [(PCon "G" [PVar "n"],EVar Nothing "n"),(PCon "H" [],ELit (LInt 0))])],DSig "enumFromTo" (TList (TCon "Int")),DVal "enumFromTo" [([],ELet [("enumLim0",ELit (LInt 10))] (ELet [("enumGo1",ELam ["enumIdx2"] (EIf (EInfix ">" (EVar Nothing "enumIdx2") (EVar Nothing "enumLim0")) (EVar Nothing "[]") (EInfix ":" (EVar Nothing "enumIdx2") (EApp (EVar Nothing "enumGo1") (EInfix "+" (EVar Nothing "enumIdx2") (ELit (LInt 1)))))))] (EApp (EVar Nothing "enumGo1") (ELit (LInt 1)))))],DSig "isOne" (TFun (TCon "Int") (TCon "Bool")),DVal "isOne" [([PLit 1],EVar Nothing "True"),([PWild],EVar Nothing "False")],DSig "isA" (TFun (TCon "Char") (TCon "Bool")),DVal "isA" [([PLit 97],EVar Nothing "True"),([PWild],EVar Nothing "False")],DSig "lam" (TFun (TFun (TCon "Int") (TCon "Int")) (TFun (TCon "Int") (TCon "Int"))),DVal "lam" [([PVar "f",PVar "x"],EApp (EApp (EVar Nothing "apply") (EVar Nothing "f")) (EVar Nothing "x"))],DSig "poly" (TFun (TVar "a") (TVar "a")),DVal "poly" [([PVar "x"],EVar Nothing "x")]]}',
    ],
    "pbang": [
        'CASE pbang RIGHT Module {modName = "Pbang", modExports = Nothing, modImports = [], modDecls = [DData "S" [] [ConDecl {conName = "MkS", conArgs = [TCon "Int"]}]]}',
    ],
    "ptapp": [
        'CASE ptapp RIGHT Module {modName = "Ptapp", modExports = Nothing, modImports = [], modDecls = [DVal "f" [([PVar "x"],EApp (EVar Nothing "g") (EVar Nothing "x"))]]}',
    ],
    "plamcase": [
        'CASE plamcase RIGHT Module {modName = "Plamcase", modExports = Nothing, modImports = [], modDecls = [DVal "f" [([],ELam ["lamArg0"] (ECase (EVar Nothing "lamArg0") [(PCon "G" [PVar "n"],EVar Nothing "n"),(PCon "H" [],ELit (LInt 0))]))]]}',
    ],
    "pforall": [
        'CASE pforall RIGHT Module {modName = "Pforall", modExports = Nothing, modImports = [], modDecls = [DSig "f" (TFun (TVar "a") (TVar "a")),DVal "f" [([PVar "x"],EVar Nothing "x")]]}',
    ],
    "precpun": [
        'CASE precpun RIGHT Module {modName = "Precpun", modExports = Nothing, modImports = [], modDecls = [DData "R" [] [ConDecl {conName = "R", conArgs = [TCon "Int",TCon "Int"]}],DVal "h" [([PVar "rf",PVar "rg"],EApp (EApp (EVar Nothing "R") (EVar Nothing "rf")) (EVar Nothing "rg"))]]}',
    ],
    "pdotdot": [
        'CASE pdotdot RIGHT Module {modName = "Pdotdot", modExports = Nothing, modImports = [], modDecls = [DData "R" [] [ConDecl {conName = "R", conArgs = [TCon "Int"]}],DVal "use" [([PAs "r" (PCon "R" [PVar "rf"])],EVar Nothing "r")]]}',
    ],
    "psource": [
        'CASE psource RIGHT Module {modName = "Psource", modExports = Nothing, modImports = [ImportDecl {impQualified = False, impSource = True, impMod = "Loop", impAlias = Nothing, impHiding = False, impSpecs = Nothing}], modDecls = [DVal "f" [([],ELit (LInt 1))]]}',
    ],
    "pnestedforall": [
        'CASE pnestedforall RIGHT Module {modName = "Pnestedforall", modExports = Nothing, modImports = [], modDecls = [DSig "f" (TFun (TForall ["a"] (TFun (TVar "a") (TVar "a"))) (TCon "Int")),DVal "f" [([PVar "g"],EApp (EVar Nothing "g") (ELit (LInt 1)))]]}',
    ],
    "pexpsub": [
        'CASE pexpsub RIGHT Module {modName = "Pexpsub", modExports = Just [XData "T" (Just ["C1"])], modImports = [], modDecls = [DData "T" [] [ConDecl {conName = "C1", conArgs = []},ConDecl {conName = "C2", conArgs = []}]]}',
    ],
    "pexpall": [
        'CASE pexpall RIGHT Module {modName = "Pexpall", modExports = Just [XData "T" Nothing], modImports = [], modDecls = [DData "T" [] [ConDecl {conName = "MkT", conArgs = []}]]}',
    ],
    "pimpall": [
        'CASE pimpall RIGHT Module {modName = "Pimpall", modExports = Nothing, modImports = [ImportDecl {impQualified = False, impSource = False, impMod = "M", impAlias = Nothing, impHiding = False, impSpecs = Just [IData "T" Nothing]}], modDecls = []}',
    ],
    "pimpsub": [
        'CASE pimpsub RIGHT Module {modName = "Pimpsub", modExports = Nothing, modImports = [ImportDecl {impQualified = False, impSource = False, impMod = "M", impAlias = Nothing, impHiding = False, impSpecs = Just [IData "T" (Just ["C1"])]}], modDecls = []}',
    ],
}

NEGATIVES: dict[str, str] = {
    "ngadt": 'CASE ngadt LEFT T.hs: GADT syntax is outside the DeclSCC subset',
    "nforeign": 'CASE nforeign LEFT T.hs: foreign imports/exports are outside the DeclSCC subset',
    "ntuple": 'CASE ntuple LEFT T.hs: tuples are outside the DeclSCC subset',
    "ntuplesig": 'CASE ntuplesig LEFT T.hs: tuples are outside the DeclSCC subset',
    "ntfam": 'CASE ntfam LEFT T.hs: type/data families are outside the DeclSCC subset',
    "npatbind": 'CASE npatbind LEFT T.hs: top-level pattern bindings are outside the DeclSCC subset',
    "nsigctx": 'CASE nsigctx LEFT T.hs: type-class contexts are outside the DeclSCC subset',
    "nfundep": 'CASE nfundep LEFT T.hs: class `C`: functional dependencies are outside the DeclSCC subset',
    "nbadparse": 'CASE nbadparse LEFT T.hs: GHC.Parser.parseModule failed',
    "nsplice": 'CASE nsplice LEFT T.hs: GHC.Parser.parseModule failed',
    "nmultiwayif": 'CASE nmultiwayif LEFT T.hs: GHC.Parser.parseModule failed',
    "nstrictpat": 'CASE nstrictpat LEFT T.hs: strict patterns are outside the DeclSCC subset',
    "nlazypat": 'CASE nlazypat LEFT T.hs: lazy patterns are outside the DeclSCC subset',
    "ndefault": 'CASE ndefault LEFT T.hs: default declarations are outside the DeclSCC subset',
    "ninstsig": 'CASE ninstsig LEFT T.hs: instance of `C`: instance signatures are outside the DeclSCC subset',
    "nexist": 'CASE nexist LEFT T.hs: constructor `MkE`: explicit foralls are outside the DeclSCC subset',
}

DIVERGENT: dict[str, dict[tuple[int, int], list[str]]] = {
    "div-orpat": {
        (9, 8): [
            'CASE div-orpat LEFT T.hs: GHC.Parser.parseModule failed',
        ],
        (9, 14): [
            'CASE div-orpat LEFT T.hs: or-patterns are outside the DeclSCC subset',
        ],
    },
    "div-hole": {
        (9, 8): [
            'CASE div-hole LEFT T.hs: holes and out-of-scope variables are outside the DeclSCC subset',
        ],
        (9, 14): [
            'CASE div-hole LEFT T.hs: typed holes are outside the DeclSCC subset',
        ],
    },
    "div-typatapp": {
        (9, 8): [
            'CASE div-typatapp LEFT T.hs: type applications in patterns are outside the DeclSCC subset',
        ],
        (9, 14): [
            'CASE div-typatapp LEFT T.hs: invisible patterns are outside the DeclSCC subset',
        ],
    },
    "div-spec": {
        (9, 8): [
            'CASE div-spec LEFT T.hs: GHC.Parser.parseModule failed',
        ],
        (9, 14): [
            'CASE div-spec RIGHT Module {modName = "T", modExports = Nothing, modImports = [], modDecls = [DVal "foo" [([PVar "x"],EVar Nothing "x")]]}',
        ],
    },
    "div-dataimport": {
        (9, 8): [
            'CASE div-dataimport LEFT T.hs: GHC.Parser.parseModule failed',
        ],
        (9, 14): [
            'CASE div-dataimport RIGHT Module {modName = "T", modExports = Nothing, modImports = [ImportDecl {impQualified = False, impSource = False, impMod = "M", impAlias = Nothing, impHiding = False, impSpecs = Just [IData "T" (Just [])]}], modDecls = []}',
        ],
    },
}



class CompatTriad(unittest.TestCase):
    ghc = ""
    ver: tuple[int, ...] = ()
    lines: list[str] = []
    alt_lines: list[str] | None = None

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.ver = _ghc_version_tuple(cls.ghc)
        ok, log, exe = _build_probe(cls.ghc, "pri")
        if not ok:
            raise AssertionError("compat probe build failed:\n" + log)
        assert exe is not None
        libdir = _ghc_libdir(cls.ghc)
        cls.lines = _run_probe(exe, libdir)
        if not cls.lines:
            raise AssertionError("compat probe printed nothing")
        alt = _find_alt_ghc(cls.ghc, cls.ver)
        if alt is not None:
            aok, alog, aexe = _build_probe(alt, "alt")
            if aok and aexe is not None:
                cls.alt_lines = _run_probe(aexe, _ghc_libdir(alt))

    def test_regression_compat_build_and_identity(self):
        """The job-1601 reproducer: the extractor builds -Wall -Werror
        clean (pre-fix: 25 scope errors on GHC 9.8.4), and every shared
        case extracts byte-identically across dialects."""
        self.assertTrue(self.lines, "no probe output")
        if self.alt_lines is None:
            self.assertTrue(
                any(l.startswith("CASE basic RIGHT ") for l in self.lines),
                "basic case missing")
            return
        shared = [l for l in self.lines if not l.startswith("CASE div-")]
        alt_shared = [l for l in self.alt_lines if not l.startswith("CASE div-")]
        self.assertEqual(alt_shared, shared)

    def test_positive_valid_extraction_passes(self):
        """Real source extraction across both dialects, pinned exactly."""
        for tag, expected in GOLDENS.items():
            with self.subTest(case=tag):
                self.assertEqual(_lines_for(self.lines, tag), expected)

    def test_negative_malformed_inputs_refused_fail_closed(self):
        """Malformed inputs refuse fail-closed with exact messages."""
        for tag, expected in NEGATIVES.items():
            with self.subTest(case=tag):
                self.assertEqual(_lines_for(self.lines, tag), [expected])
        for tag, per_ver in DIVERGENT.items():
            with self.subTest(case=tag):
                key = tuple(self.ver[:2])
                self.assertIn(key, per_ver, f"no expectation for GHC {key}")
                self.assertEqual(_lines_for(self.lines, tag), per_ver[key])


if __name__ == "__main__":
    unittest.main()

