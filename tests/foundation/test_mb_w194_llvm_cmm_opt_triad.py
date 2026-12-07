# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM opt/Cmm fail-closed boundaries (w194-08).

Subject (owned paths only): ``native-hs/llvm/BitcodeOpt.hs``,
``native-hs/llvm/CmmLlvmToBitcode.hs`` and this triad file.

Defects (regression legs R1-R4, failing-first):

* R1: ``lowerCallConv`` mapped ``G.CC_Ncc n`` for ANY numeric ``n`` to
  ``CCOther n`` with no support check. The ``lowerCallConvChecked``
  helper already refused exotic ids, but the three real lowering call
  sites (``lowerFwdType``, ``lowerProc``, ``lowerCall``) all funneled
  through the unchecked mapping, so an exotic convention (``CC_Ncc
  999``) reached the writer -- which emits numeric conventions
  verbatim -- producing bitcode ``opt -passes=verify`` rejects. The
  pre-fix tree returns ``CCOther 999`` silently; the fixed tree raises.
* R2: ``resolveGotSlot`` converted the unbounded ``Integer`` GOT index
  with ``fromIntegral`` to ``Int`` before ``indexList``. A gigantic
  index (``2^64+5``) wraps to a small one (``5``) and -- when the
  wrapped slot holds a prototype-matching entry -- ``bcGotDevirt``
  retargets the call to the WRONG function silently. The pre-fix tree
  rewrites (count 1, wrong target); the fixed tree refuses (count 0,
  indirect call intact).
* R3: ``lowerLit`` narrowed ``Double`` to ``Float`` with a bare
  ``realToFrac``: a finite literal overflowing the ``Float`` range
  (``1e300``) silently became ``Infinity`` -- a finite-to-infinite
  IEEE-754 class change with no diagnostic. The pre-fix tree has no
  checked entry point (``lowerLit`` is unexported and silent); the
  fixed tree exports ``lowerLit``/``lowerLitChecked`` and the latter
  returns ``Left`` on class-changing narrowings.
* R4: the constant folder computed ``2 ^ w`` denominators for
  unbounded ``TyInt`` widths. Absurd widths (``2^40``) force
  hundred-gigabyte bignums (memory exhaustion on malformed input).
  The pre-fix tree attempts the fold; the fixed tree leaves absurd
  widths unfolded (count 0, module identical) past ``maxFoldWidth``.

Fix: fail-closed guards at both boundaries -- ``lowerCallConv``
refuses unsupported numeric conventions (all lowering call sites
inherit it), ``lowerLitChecked`` refuses class-changing narrowings
(``lowerLit`` routes through it), ``lowerType``/``maskTo`` refuse
non-positive/absurd widths, ``foldBinop``/``foldIcmp``/``foldIntCast``
refuse widths past ``maxFoldWidth``, ``resolveGotSlot`` bounds-checks
in the ``Integer`` domain before any conversion -- plus new
``Either``-valued validators (``optSupportedCallConv``,
``checkCallConvs``, ``checkSsaOperands``, ``checkPipelinePasses``)
and ``runBitcodePipelineChecked``, which runs the frozen pipeline and
refuses malformed input or corrupted output instead of emitting it.
``runBitcodePipeline`` is reimplemented over ``checkPipelinePasses``
with identical semantics. ``foldl'`` uses are qualified
(``Data.List.foldl'``) so both GHC 9.8.4 and 9.14 compile
``-Werror``-clean.

Triad (INV-QUAL-007), self-contained Haskell probe over hand-built
modules only (no benchmark emitters, INV-TEST-004 scope discipline):

* regression: R1-R4 above;
* positive (+): valid float/int literals lower exactly (NaN and
  infinities preserved, in-range values round to nearest), named GHC
  conventions lower into the supported set, in-range GOT slots still
  devirtualize, the ``all`` pipeline preserves a valid module with
  zero counters, the checked pipeline agrees and is a fixpoint, both
  convention predicates agree, valid modules pass every validator;
* negative (-): unknown passes refused everywhere, dangling
  SSA/argument indices, dangling labels, dangling globals, dangling
  alias targets, undeclared callees, convention drift and unsupported
  conventions refused, narrowing/mismatched literals refused, and a
  truncated ``.bc`` rejected by ``opt``.

Failing-first evidence: the pre-fix strict gate is red (bare
``foldl'`` has no binding under the nix GHC); R2/R4 fail pre-fix
through pre-existing exports (wrong-target rewrite; attempted giant
fold); R1/R3 exercise boundary functions that were unexported (hence
untestable and silent) pre-fix and refused post-fix.
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
OWNED = ["BitcodeOpt.hs", "CmmLlvmToBitcode.hs"]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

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

# Extra link flags by platform. The probe links the GHC API (plus the
# lane); on Linux the link needs libcrypto for the CAS/OpenSSL edge,
# while macOS frameworks need no such flag.
LINK_EXTRA = ["-optl-lcrypto"] if sys.platform.startswith("linux") else []

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 exotic numeric convention refused at lowering",
    "R2 gigantic GOT index refuses rewrite",
    "R3 overflowing float literal refused",
    "R4 absurd widths never fold",
    "P1 named GHC conventions lower to supported set",
    "P2 valid literals lower exactly",
    "P3 in-range GOT slot still devirtualizes",
    "P4 all-pipeline preserves valid module",
    "P5 convention allowlists agree",
    "P6 valid modules pass validators",
    "N1 unknown pass refused",
    "N2 dangling refs refused",
    "N3 narrowing and mismatched literals refused",
]

PROBE_BCS = [
    "good.bc",
]

PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W194-08 probe: LLVM opt/Cmm fail-closed boundary triad.
--
-- Every fixture is self-authored (never a canonical kernel): small
-- 'LlvmModule' values exercising one refusal or one acceptance each.
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (lintModule)
import BitcodeOpt
  ( OptStats (..)
  , bcConstProp, bcGotDevirt, runBitcodePipeline
  , optSupportedCallConv, checkCallConvs, checkSsaOperands
  , checkPipelinePasses, runBitcodePipelineChecked )
import CmmLlvmToBitcode
  ( supportedCallConv, requireSupportedCallConv
  , lowerCallConv, lowerCallConvChecked
  , lowerLitChecked )
import qualified GHC.Llvm as G

import Control.Exception (SomeException, evaluate, try)
import Data.Either (isLeft, isRight)
import Data.Maybe (mapMaybe)
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

i64 :: LlvmType
i64 = TyInt 64

ptr :: LlvmType
ptr = TyPtr

c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)

mkModule :: String -> [LlvmGlobal] -> [LlvmAlias] -> [LlvmFunc] -> LlvmModule
mkModule name globs aliases funcs = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0"
  , modDataLayout = ""
  , modSourceFile = name
  , modGlobals = globs
  , modAliases = aliases
  , modFuncs = funcs
  , modThinLtoSummary = False
  }

mkFunc :: String -> CallConv -> LlvmType -> [(LlvmType, [LlvmAttr])]
       -> [LlvmBlock] -> LlvmFunc
mkFunc name cc ret params blocks = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = cc
  , funRetType = ret
  , funParams = params
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just blocks
  }

mkDecl :: String -> CallConv -> [(LlvmType, [LlvmAttr])] -> LlvmFunc
mkDecl name cc params = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = cc
  , funRetType = i64
  , funParams = params
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Nothing
  }

mkGlob :: String -> LlvmType -> Maybe LlvmConst -> Maybe Int -> LlvmGlobal
mkGlob name ty ini al = LlvmGlobal
  { globName = name
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = True
  , globType = ty
  , globInit = ini
  , globSection = Nothing
  , globAlign = al
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

trivial :: String -> LlvmFunc
trivial name =
  mkFunc name CCC TyVoid [] [LlvmBlock "entry" [IRet Nothing]]

-- | Whether lowering dies on this GHC convention (fail-closed).
diesCC :: G.LlvmCallConvention -> IO Bool
diesCC gcc = do
  r <- try (evaluate (lowerCallConv gcc)) :: IO (Either SomeException CallConv)
  pure (isLeft r)

-- | Every direct-call callee in a module, in emission order.
callCallee :: LlvmInst -> Maybe LlvmValue
callCallee (ICall _ _ _ c _ _) = Just c
callCallee _ = Nothing

calleesOf :: LlvmModule -> [LlvmValue]
calleesOf m =
  [ c
  | f <- modFuncs m
  , b <- maybe [] id (funBody f)
  , c <- mapMaybe callCallee (blockInsts b)
  ]

-- | The good module: one external @fastcc@ callee plus a @ccc@
-- caller that invokes it through a matching-site direct call, with an
-- indirect call through an argument alongside.
goodExt :: LlvmFunc
goodExt = mkDecl "ext" CCFast [(ptr, [])]

goodCaller :: LlvmFunc
goodCaller = mkFunc "good" CCC i64 [(ptr, [])]
  [ LlvmBlock "entry"
    [ ICall TailNone CCFast (TyFun i64 [ptr] False) (ValGlobal "ext") [ValArg 0] []
    , ICall TailNone CCC (TyFun i64 [ptr] False) (ValArg 0) [ValArg 0] []
    , IRet (Just (i64, ValTmp 1))
    ]
  ]

good :: LlvmModule
good = mkModule "good" [] [] [goodExt, goodCaller]

-- | One declaration per supported convention.
goodDecls :: LlvmModule
goodDecls = mkModule "good-decls" [] []
  [ mkDecl "d_ccc" CCC []
  , mkDecl "d_fast" CCFast []
  , mkDecl "d_ghc" CCGhc []
  , mkDecl "d_tail" CCTail []
  , mkDecl "d_cold" (CCOther 9) []
  , mkDecl "d_std" (CCOther 64) []
  ]

-- | Eight same-prototype void functions backing the GOT fixtures.
gotFns :: [LlvmFunc]
gotFns =
  [ mkFunc ("f" ++ show (i :: Int)) CCC TyVoid []
    [LlvmBlock "entry" [IRet Nothing]]
  | i <- [0 .. 7]
  ]

gotGlob :: LlvmGlobal
gotGlob = mkGlob "got" (TyArray 8 TyPtr)
  (Just (ConstArray [ConstGlobalAddr ("f" ++ show (i :: Int)) | i <- [0 .. 7]]))
  (Just 8)

-- | Caller shape shared by the wrap/in-range fixtures: @gep@ into the
-- GOT at @[0, idx]@, a pointer load, an indirect void call, return.
gotCaller :: LlvmValue -> LlvmFunc
gotCaller idx = mkFunc "wrap" CCC TyVoid []
  [ LlvmBlock "entry"
    [ IGetElementPtr True (TyArray 8 TyPtr) (ValGlobal "got") [c64 0, idx]
    , ILoad TyPtr (ValTmp 0) Nothing False
    , ICall TailNone CCC (TyFun TyVoid [] False) (ValTmp 1) [] []
    , IRet Nothing
    ]
  ]

-- | Gigantic index: @2^64+5@ wraps to @5@ through 'Int', which holds
-- a prototype-matching entry. Pre-fix this retargets to @f5@.
badWrap :: LlvmModule
badWrap = mkModule "bad-wrap" [gotGlob] []
  (gotFns ++ [gotCaller (ValConst (ConstInt i64 ((2 :: Integer) ^ (64 :: Int) + 5)))])

-- | In-range index: the same shape with index @5@, which must still
-- devirtualize to @f5@.
goodWrap :: LlvmModule
goodWrap = mkModule "good-wrap" [gotGlob] []
  (gotFns ++ [gotCaller (c64 5)])

-- | Absurd integer width: folding @2 ^ w@ denominators at @w = 2^40@
-- would exhaust memory. The folder must leave these unfolded.
hugeW :: Int
hugeW = 1099511627776

huge :: LlvmModule
huge = mkModule "huge" [] []
  [ mkFunc "huge" CCC i64 []
    [ LlvmBlock "entry"
      [ IBinop BAdd [] (TyInt hugeW)
          (ValConst (ConstInt (TyInt hugeW) 1))
          (ValConst (ConstInt (TyInt hugeW) 2))
      , ICmp ICmpEq (TyInt hugeW)
          (ValConst (ConstInt (TyInt hugeW) 1))
          (ValConst (ConstInt (TyInt hugeW) 2))
      , ICast CTrunc (ValConst (ConstInt (TyInt hugeW) 3)) i64
      , IRet (Just (i64, ValTmp 2))
      ]
    ]
  ]

-- | Dangling 'ValTmp' reference (no producer at all).
dangTmp :: LlvmModule
dangTmp = mkModule "dang-tmp" [] []
  [ mkFunc "dt" CCC i64 [] [LlvmBlock "entry" [IRet (Just (i64, ValTmp 99))]] ]

-- | Out-of-range 'ValArg' reference (no params).
dangArg :: LlvmModule
dangArg = mkModule "dang-arg" [] []
  [ mkFunc "da" CCC i64 [] [LlvmBlock "entry" [IRet (Just (i64, ValArg 7))]] ]

-- | Branch to an unknown block.
dangBlock :: LlvmModule
dangBlock = mkModule "dang-block" [] []
  [ mkFunc "db" CCC TyVoid [] [LlvmBlock "entry" [IBr "nowhere"]]]

-- | Direct call to an undeclared function.
ghostCall :: LlvmModule
ghostCall = mkModule "ghost-call" [] []
  [ mkFunc "gc" CCC TyVoid []
    [ LlvmBlock "entry"
      [ ICall TailNone CCC (TyFun TyVoid [] False) (ValGlobal "ghost") [] []
      , IRet Nothing
      ]
    ]
  ]

-- | Call-site convention drift: @ccc@ site against a @fastcc@ target.
driftCall :: LlvmModule
driftCall = mkModule "drift-call" [] [] [mkDecl "t" CCFast [], mkFunc "dc" CCC TyVoid []
  [ LlvmBlock "entry"
    [ ICall TailNone CCC (TyFun TyVoid [] False) (ValGlobal "t") [] []
    , IRet Nothing
    ]
  ]]

-- | Function carrying an unsupported convention.
badCCDecl :: LlvmModule
badCCDecl = mkModule "bad-cc" [] [] [mkDecl "bad" (CCOther 999) [], trivial "t"]

-- | Global initializer referencing an undeclared symbol.
dangGlobInit :: LlvmModule
dangGlobInit = mkModule "dang-glob"
  [mkGlob "g" i64 (Just (ConstGlobalAddr "ghost")) (Just 8)] [] [trivial "t"]

-- | Alias pointing at an undeclared symbol.
dangAlias :: LlvmModule
dangAlias = mkModule "dang-alias" [] [dangAl] [trivial "t"]
  where
    dangAl = LlvmAlias
      { aliasName = "a"
      , aliasLinkage = LExternal
      , aliasVisibility = VDefault
      , aliasType = TyInt 8
      , aliasTarget = "ghost"
      , aliasUnnamedAddr = UANone
      }

supported :: [CallConv]
supported = [CCC, CCFast, CCGhc, CCTail, CCOther 9, CCOther 64]

exotic :: [CallConv]
exotic = [CCOther 0, CCOther 999, CCOther 255, CCOther (-1)]

runLeg :: (String, IO Bool) -> IO Bool
runLeg (name, act) = do
  ok <- act
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, IO Bool)]
legs =
  [ ("R1 exotic numeric convention refused at lowering", do
      a <- diesCC (G.CC_Ncc 999)
      b <- diesCC (G.CC_Ncc (-7))
      pure (a && b
        && lowerCallConv (G.CC_Ncc 9) == CCOther 9
        && lowerCallConv (G.CC_Ncc 64) == CCOther 64))
  , ("R2 gigantic GOT index refuses rewrite", pure
      (let (mNext, n) = bcGotDevirt badWrap
       in n == 0 && calleesOf mNext == [ValTmp 1]))
  , ("R3 overflowing float literal refused", pure
      (isLeft (lowerLitChecked False (G.LMFloatLit (1e300 :: Double) G.LMFloat))
        && isLeft (lowerLitChecked False (G.LMFloatLit ((-1e300) :: Double) G.LMFloat))))
  , ("R4 absurd widths never fold", pure
      (bcConstProp huge == (huge, 0)))
  , ("P1 named GHC conventions lower to supported set", pure
      (lowerCallConv G.CC_Ccc == CCC
        && lowerCallConv G.CC_Fastcc == CCFast
        && lowerCallConv G.CC_Coldcc == CCOther 9
        && lowerCallConv G.CC_Ghc == CCGhc
        && lowerCallConv G.CC_X86_Stdcc == CCOther 64
        && all supportedCallConv
              (map lowerCallConv
                [G.CC_Ccc, G.CC_Fastcc, G.CC_Coldcc, G.CC_Ghc, G.CC_X86_Stdcc])
        && isLeft (lowerCallConvChecked (G.CC_Ncc 999))
        && lowerCallConvChecked G.CC_Fastcc == Right CCFast))
  , ("P2 valid literals lower exactly", pure
      (lowerLitChecked False (G.LMIntLit 42 (G.LMInt 32))
        == Right (ConstInt (TyInt 32) 42)
        && lowerLitChecked False (G.LMFloatLit 0.5 G.LMFloat)
        == Right (ConstFloat 0.5)
        && isRight (lowerLitChecked False (G.LMFloatLit ((0/0) :: Double) G.LMFloat))
        && isRight (lowerLitChecked False (G.LMFloatLit ((1/0) :: Double) G.LMFloat))
        && isRight (lowerLitChecked False (G.LMFloatLit (1e300 :: Double) G.LMDouble))
        && isRight (lowerLitChecked False (G.LMVectorLit [G.LMIntLit 1 (G.LMInt 8)]))
        && lowerLitChecked False (G.LMUndefLit (G.LMInt 8)) == Right ConstUndef
        && isRight (lowerLitChecked True (G.LMUndefLit (G.LMInt 8)))))
  , ("P3 in-range GOT slot still devirtualizes", pure
      (let (mNext, n) = bcGotDevirt goodWrap
       in n == 1 && calleesOf mNext == [ValGlobal "f5"]))
  , ("P4 all-pipeline preserves valid module", pure
      (case (runBitcodePipeline ["all"] good
            , runBitcodePipelineChecked ["all"] good) of
          (Right (m1, s1), Right (m2, s2)) ->
            m1 == good && s1 == OptStats 0 0 0 0 && m2 == good && s2 == s1
              && runBitcodePipeline ["all"] m1 == Right (m1, s1)
          _ -> False))
  , ("P5 convention allowlists agree", pure
      (all (\cc -> optSupportedCallConv cc == supportedCallConv cc)
        (supported ++ exotic)
        && all optSupportedCallConv supported
        && not (optSupportedCallConv (CCOther 999))
        && requireSupportedCallConvAlias))
  , ("P6 valid modules pass validators", pure
      (checkSsaOperands good == Right ()
        && checkCallConvs good == Right ()
        && checkSsaOperands goodDecls == Right ()
        && checkCallConvs goodDecls == Right ()
        && checkSsaOperands (fst (bcGotDevirt goodWrap)) == Right ()
        && checkPipelinePasses ["all"] == Right ["const", "dce", "got-devirt", "global-dce"]
        && checkPipelinePasses [] == Right []
        && null (lintModule good)))
  , ("N1 unknown pass refused", pure
      (isLeft (runBitcodePipeline ["bogus"] good)
        && isLeft (runBitcodePipeline ["const", "bogus"] good)
        && isLeft (checkPipelinePasses ["bogus"])
        && isLeft (runBitcodePipelineChecked ["bogus"] good)))
  , ("N2 dangling refs refused", pure
      (isLeft (checkSsaOperands dangTmp)
        && isLeft (checkSsaOperands dangArg)
        && isLeft (checkSsaOperands dangBlock)
        && isLeft (checkSsaOperands dangGlobInit)
        && isLeft (checkSsaOperands dangAlias)
        && isLeft (checkCallConvs ghostCall)
        && isLeft (checkCallConvs driftCall)
        && isLeft (checkCallConvs badCCDecl)
        && checkSsaOperands driftCall == Right ()
        && isLeft (runBitcodePipelineChecked ["all"] dangTmp)))
  , ("N3 narrowing and mismatched literals refused", pure
      (isLeft (lowerLitChecked False (G.LMFloatLit 1.5 (G.LMInt 32)))
        && isLeft (lowerLitChecked False (G.LMFloatLit 1.5 G.LMFloat80))
        && isLeft (lowerLitChecked False
              (G.LMVectorLit [G.LMFloatLit (1e300 :: Double) G.LMFloat]))))
  ]

-- | The checked smart constructor agrees with the predicate (kept as
-- a named pin so the allowlist leg stays a single boolean).
requireSupportedCallConvAlias :: Bool
requireSupportedCallConvAlias =
  isLeft (requireSupportedCallConv (CCOther 999))
    && requireSupportedCallConv CCC == Right ()

main :: IO ()
main = do
  args <- getArgs
  outdir <- case args of
    [d] -> pure d
    _ -> do
      hPutStrLn stderr "usage: w194-08-probe OUTDIR"
      exitFailure
  results <- mapM runLeg legs
  BS.writeFile (outdir </> "good.bc") (encodeModule good)
  if and results then exitSuccess else exitFailure
"""


def _find_ghc() -> str:
    cands: list[str] = []
    env = os.environ.get("PINNED_GHC")
    if env:
        cands.append(env)
    cands.extend(
        sorted(_glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")))
    which = shutil.which("ghc")
    if which:
        cands.append(which)
    if not cands:
        raise unittest.SkipTest("no pinned GHC 9.14 oracle on PATH")
    return cands[0]


def _llvm_bin() -> Path | None:
    env = os.environ.get("LLVM_BIN")
    if env and Path(env).is_dir():
        return Path(env)
    cands = sorted(_glob.glob("/nix/store/*-llvm-21.1.8/bin"))
    for cand in cands:
        if all((Path(cand) / t).is_file()
               for t in ("llvm-bcanalyzer", "opt", "llvm-dis")):
            return Path(cand)
    return None


def _tool(name: str, llvm_bin: Path | None) -> str | None:
    if llvm_bin is not None:
        cand = llvm_bin / name
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    found = shutil.which(name)
    return found


def _run(argv: list[str], cwd: Path, timeout_s: int,
         extra_env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    env = dict(os.environ)
    if extra_env:
        env.update(extra_env)
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT, timeout=timeout_s,
                              cwd=str(cwd), env=env)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])) from exc


def _ghc_build(ghc: str, srcs: list[str], objdir: Path,
               binary: Path | None, work: Path,
               extra: list[str] | None = None) -> subprocess.CompletedProcess:
    argv = ([ghc] + STRICT_FLAGS + (extra or []) + ["-outputdir", str(objdir),
                                                   "-inative-hs/llvm",
                                                   "--make"] + srcs)
    if binary is not None:
        argv += ["-o", str(binary)]
        # The probe links the GHC API (plus the lane's CAS/OpenSSL
        # edge); on Linux that link needs libcrypto explicitly,
        # while macOS frameworks need no such flag.
        argv += LINK_EXTRA
    return _run(argv, ROOT, BUILD_TIMEOUT)


class MbW194LlvmCmmOptTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert LLVM.is_dir(), "llvm lane missing: %s" % LLVM
        for name in OWNED:
            assert (LLVM / name).is_file(), "missing lane file: %s" % name
        cls.ghc = _find_ghc()
        proc = _run([cls.ghc, "--version"], ROOT, 60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if "9.14" not in out:
            raise unittest.SkipTest("oracle is not the pinned GHC 9.14")
        cls.llvm_bin = _llvm_bin()
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-mb-w194-llvm-cmm-opt-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        probe_dir = cls.work / "probe"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
        cls.probe_bin = cls.work / "bin" / "w194-08-probe"
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        env: dict[str, str] = {}
        if cls.llvm_bin is not None:
            env["LLVM_BIN"] = str(cls.llvm_bin)
            env["LLVM21_BIN"] = str(cls.llvm_bin)
        # Compile the probe strict-clean. It needs -package ghc: it
        # exercises the Cmm lowering boundary (checked convention and
        # literal lowering) directly.
        objdir = cls.work / "obj-probe"
        objdir.mkdir(parents=True, exist_ok=True)
        proc = _ghc_build(cls.ghc, [str(probe_dir / "Main.hs")],
                          objdir, cls.probe_bin, cls.work,
                          ["-package", "ghc"])
        assert proc.returncode == 0, (
            "probe build failed strict-clean:\n%s"
            % (proc.stdout or b"").decode("utf-8",
                                          "replace")[-4000:])
        cls.bc_dir = cls.work / "bc"
        cls.bc_dir.mkdir(parents=True, exist_ok=True)
        cls.probe_proc = _run([str(cls.probe_bin), str(cls.bc_dir)],
                              ROOT, RUN_TIMEOUT, env)
        cls.probe_out = (cls.probe_proc.stdout or b"").decode("utf-8",
                                                              "replace")
        for name in PROBE_BCS:
            assert (cls.bc_dir / name).is_file(), (
                "probe did not emit %s:\n%s" % (name, cls.probe_out[-2000:]))
        cls.check_env = env

    def test_01_owned_modules_strict_clean(self) -> None:
        """Both owned modules compile -Wall -Werror clean standalone."""
        objdir = self.work / "obj-owned"
        objdir.mkdir(parents=True, exist_ok=True)
        for name in OWNED:
            extra = ["-package", "ghc"] if name == "CmmLlvmToBitcode.hs" else []
            with self.subTest(module=name):
                proc = _ghc_build(self.ghc, ["native-hs/llvm/" + name],
                                  objdir, None, self.work, extra)
                self.assertEqual(
                    proc.returncode, 0,
                    "%s is not strict-clean:\n%s" % (
                        name, (proc.stdout or b"").decode("utf-8",
                                                          "replace")[-4000:]))

    def test_02_probe_legs_green(self) -> None:
        """The self-authored probe runs green: every R/P/N leg passes."""
        self.assertEqual(
            self.probe_proc.returncode, 0,
            "probe failed:\n%s" % self.probe_out[-4000:])
        for leg in PROBE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.probe_out)
        self.assertNotIn("FAIL ", self.probe_out)

    def test_03_oracles_verify_bitcode(self) -> None:
        """Emitted .bc verifies externally (offline magic check fallback)."""
        bcanalyzer = _tool("llvm-bcanalyzer", self.llvm_bin)
        opt = _tool("opt", self.llvm_bin)
        dis = _tool("llvm-dis", self.llvm_bin)
        for name in PROBE_BCS:
            with self.subTest(bc=name):
                data = (self.bc_dir / name).read_bytes()
                self.assertTrue(data.startswith(b"BC\xc0\xde"),
                                "%s has a bad bitcode signature" % name)
                self.assertGreater(len(data), 32,
                                   "%s is suspiciously small" % name)
                if bcanalyzer is None or opt is None or dis is None:
                    self.skipTest(
                        "documented offline check for %s: no LLVM 21 "
                        "oracle tools on PATH (magic + size asserted, "
                        "lint-clean asserted by probe leg P6)" % name)
                proc = _run([bcanalyzer, str(self.bc_dir / name)],
                            ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "bcanalyzer refused %s" % name)
                proc = _run([opt, "-passes=verify", "-o", os.devnull,
                             str(self.bc_dir / name)], ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "opt verify refused %s" % name)
                ll = self.bc_dir / (name + ".ll")
                proc = _run([dis, str(self.bc_dir / name), "-o", str(ll)],
                            ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "llvm-dis refused %s" % name)
                text = ll.read_text(encoding="utf-8", errors="replace")
                self.assertIn("define ", text)
                proc = _run([opt, "-passes=verify", "-o", os.devnull,
                             str(ll)], ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "opt verify refused round-tripped %s" % name)

    def test_04_negative_truncated_refused(self) -> None:
        """A truncated .bc is rejected by opt (no silent acceptance)."""
        opt = _tool("opt", self.llvm_bin)
        if opt is None:
            self.skipTest("no opt oracle on PATH for the refusal leg")
        full = (self.bc_dir / "good.bc").read_bytes()
        cut = self.work / "cut.bc"
        cut.write_bytes(full[:max(1, len(full) // 4)])
        proc = _run([opt, "-passes=verify", "-o", os.devnull, str(cut)],
                    ROOT, RUN_TIMEOUT)
        self.assertNotEqual(proc.returncode, 0,
                            "opt accepted truncated bitcode")

    def test_05_regression_markers_present(self) -> None:
        """The w194-08 refusal guards are present in the owned sources."""
        opt = (LLVM / "BitcodeOpt.hs").read_text(encoding="utf-8")
        for marker in (
                "W194-08",
                "optSupportedCallConv",
                "checkCallConvs",
                "checkSsaOperands",
                "checkPipelinePasses",
                "runBitcodePipelineChecked",
                "maxFoldWidth",
                "Data.List.foldl'"):
            with self.subTest(marker=marker):
                self.assertIn(marker, opt)
        cmm = (LLVM / "CmmLlvmToBitcode.hs").read_text(encoding="utf-8")
        for marker in (
                "W194-08",
                "maxLowerWidth",
                "lowerLitChecked",
                "classChanged",
                "unsupported calling convention",
                "float literal out of Float range",
                "Data.List.foldl'"):
            with self.subTest(marker=marker):
                self.assertIn(marker, cmm)
        for name, src in (("BitcodeOpt.hs", opt),
                          ("CmmLlvmToBitcode.hs", cmm)):
            with self.subTest(module=name):
                self.assertNotIn("error (", src)
                # Every foldl' use is the qualified spelling that
                # compiles -Werror-clean on both GHC 9.8.4 and 9.14.
                # The required 'import qualified Data.List (foldl')'
                # line itself names the import and is not a use.
                for num, line in enumerate(src.splitlines(), 1):
                    if "foldl'" in line and not line.strip().startswith(
                            "import "):
                        self.assertIn(
                            "Data.List.foldl'", line,
                            "%s:%d bare foldl': %s" % (name, num, line))

    def test_06_no_partial_prelude(self) -> None:
        """No partial Prelude remains in the owned files (INV-QUAL-004)."""
        banned = re.compile(
            r"\b(head|tail|init|last|fromJust|fromLeft|fromRight|read|error"
            r"|undefined)\b")
        for name in OWNED:
            with self.subTest(module=name):
                hits = []
                for num, line in enumerate(
                        (LLVM / name).read_text(
                            encoding="utf-8").splitlines(), 1):
                    code = line.split("--", 1)[0]
                    for found in banned.finditer(code):
                        hits.append("%d: %s" % (num, found.group(0)))
                self.assertEqual(hits, [])

    def test_07_linux_link_flags(self) -> None:
        """The harness links libcrypto on Linux (macOS needs no flag)."""
        src = Path(__file__).read_text(encoding="utf-8")
        self.assertIn("-optl-lcrypto", src)
        self.assertIn('sys.platform.startswith("linux")', src)
        if sys.platform.startswith("linux"):
            self.assertEqual(
                LINK_EXTRA, ["-optl-lcrypto"],
                "LINK_EXTRA must carry -optl-lcrypto on Linux")
        else:
            self.assertEqual(LINK_EXTRA, [],
                             "LINK_EXTRA must stay empty off Linux")


if __name__ == "__main__":
    unittest.main()


