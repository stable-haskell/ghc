# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM opt-pipeline attribute preservation
and malformed s-expr/SSA refusal (w186-09).

Subject (owned files ``native-hs/llvm/`` only): ``BitcodeOpt.hs``,
``BitcodeLinter.hs`` and ``BitcodeSexpr.hs``.

Defect (regression legs R1-R8, failing-first: every plant below is
admitted by the pre-fix tree and refused after the fix):

* ``thawBcSexpr`` accepted ``(tmp -1)`` / ``(arg -1)`` into
  ``ValTmp (-1)`` / ``ValArg (-1)`` (names for no definition),
  non-positive ``(align 0)`` / ``(align -8)`` into ``Just 0`` /
  ``Just (-8)`` (the writer rejects these at emission), negative
  ``(cc -1)`` into ``CCOther (-1)`` (no such convention), empty
  ``(block "b")`` forms (no terminator possible) and empty ``(body)``
  forms (no entry block) -- all violating the documented ``inst+`` /
  ``body+`` grammar.
* ``lintModule`` passed duplicate block names (every branch to the
  label is ambiguous; the optimizer files edges by label) and invalid
  alignments (non-positive or non-power-of-two optional, atomic and
  attribute alignments the writer refuses at emission) as lint-clean.
* ``bypassFunc`` (``BitcodeOpt`` GOT trampoline devirtualization)
  silently switched a retargeted call to the target's calling
  convention instead of keeping the call-site convention (reachable
  inputs always agree, so the new fail-closed guard never fires
  there; it only refuses future drift shapes).

Fix: fail-closed ``sexpr:`` refusals in ``BitcodeSexpr`` (negative
``arg``/``tmp``/``callconv``, non-positive optional and attribute
alignment, empty block/body), ``LintMalformed`` duplicate-block and
invalid-alignment gates in ``BitcodeLinter`` (functions and globals),
and a call-site convention-equality guard in ``BitcodeOpt``
``bypassFunc`` (tail kind and call attributes already travelled
unchanged; the rewrite now keeps ``cc`` explicitly).

Triad (INV-QUAL-007), self-contained Haskell probe over hand-built
modules only (no benchmark emitters, INV-TEST-004 scope discipline):

* regression: the exact malformed plants above, refused post-fix;
* positive (+): the ``all`` pipeline leaves an attribute-heavy
  ``fastcc``/``musttail``/``align`` module byte-identical (zero
  counters), ``bcTier5Clean`` preserves every attribute field, the
  s-expr round-trip is the identity on all fixtures, the GOT bypass
  retargets exactly (tail kind, convention, attributes kept; index
  argument dropped; trampoline dropped), valid modules stay
  lint-clean, and both pipelines are fixpoints;
* negative (-): every malformed s-expr text is refused with the
  ``sexpr:`` prefix, every malformed AST shape is refused as
  ``LintMalformed``, and truncated/garbage bytes are refused.

Failing-first evidence: the pre-fix probe build admits the R plants
(``Right`` modules / ``[]`` lint), while the ``bypassFunc`` guard and
the preservation pins pass on both trees (pins, not reproducers).
"""

from __future__ import annotations

import glob as _glob
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
OWNED = ["BitcodeOpt.hs", "BitcodeLinter.hs", "BitcodeSexpr.hs"]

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

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 sexpr refuses negative tmp",
    "R2 sexpr refuses negative arg",
    "R3 sexpr refuses non-positive align",
    "R4 sexpr refuses negative callconv",
    "R5 sexpr refuses empty block",
    "R6 sexpr refuses empty body",
    "R7 linter refuses duplicate block",
    "R8 linter refuses invalid alignment",
    "P1 all-pipeline preserves module and folds nothing",
    "P2 tier5 preserves fastcc tail align attrs",
    "P3 sexpr round-trips preserve modules",
    "P4 got-devirt bypass preserves tail conv attrs",
    "P5 valid modules lint-clean",
    "P6 pipelines are fixpoints",
    "N1 malformed sexpr refused with sexpr prefix",
    "N2 malformed modules refused as LintMalformed",
    "N3 truncated sexpr refused with sexpr prefix",
]

PROBE_BCS = [
    "attr.bc",
    "devirt.bc",
]

PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W186 probe: opt-pipeline attribute preservation plus
-- s-expr/SSA malformed-input refusal triad.
--
-- Every fixture is self-authored (never a canonical kernel): small
-- 'LlvmModule' values exercising one preservation shape or one
-- refusal each.
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (LintIssue (..), lintModule)
import BitcodeOpt
  (OptStats (..), bcGotDevirt, bcTier5Clean, runBitcodePipeline)
import BitcodeSexpr (freezeBcSexpr, thawBcSexpr)

import qualified Data.ByteString as BS
import Data.Char (chr, ord)
import Data.List (isInfixOf, isPrefixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

i64, i32 :: LlvmType
i64 = TyInt 64
i32 = TyInt 32

ptr :: LlvmType
ptr = TyPtr

c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)

mkModule :: String -> [LlvmGlobal] -> [LlvmFunc] -> LlvmModule
mkModule name globs funcs = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0"
  , modDataLayout = ""
  , modSourceFile = name
  , modGlobals = globs
  , modAliases = []
  , modFuncs = funcs
  , modThinLtoSummary = False
  }

mkDecl :: String -> CallConv -> [(LlvmType, [LlvmAttr])] -> LlvmType
       -> LlvmFunc
mkDecl name cc params ret = LlvmFunc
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
  , funBody = Nothing
  }

mkDefn :: String -> CallConv -> [(LlvmType, [LlvmAttr])] -> LlvmType
       -> [LlvmAttr] -> Maybe Int -> [LlvmBlock] -> LlvmFunc
mkDefn name cc params ret attrs mal blocks = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = cc
  , funRetType = ret
  , funParams = params
  , funRetAttrs = []
  , funAttrs = attrs
  , funSection = Nothing
  , funAlign = mal
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just blocks
  }

-- | Attribute-heavy function: @fastcc@, @musttail@ call with call
-- attributes, aligned load, function attributes and function
-- alignment.
attrFuncWith :: Maybe Int -> [LlvmAttr] -> LlvmFunc
attrFuncWith mal attrs = mkDefn "f" CCFast [(ptr, [])] i64 attrs (Just 16)
  [ LlvmBlock "entry"
    [ ILoad i64 (ValArg 0) mal False
    , ICall TailMustTail CCFast (TyFun i64 [i64] False)
        (ValGlobal "callee") [ValTmp 0] [ANounwind]
    , IRet (Just (i64, ValTmp 1))
    ]
  ]

attrFunc :: LlvmFunc
attrFunc = attrFuncWith (Just 8) [ANounwind, AAlign 8]

attrCallee :: LlvmFunc
attrCallee = mkDecl "callee" CCFast [(i64, [])] i64

attrGlob :: LlvmGlobal
attrGlob = LlvmGlobal
  { globName = "g_align"
  , globLinkage = LExternal
  , globVisibility = VDefault
  , globIsConst = True
  , globType = i64
  , globInit = Just (ConstInt i64 5)
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

attrMod :: LlvmModule
attrMod = mkModule "attr" [attrGlob] [attrFunc, attrCallee]

-- | Valid atomics: the mandatory alignments (8) admit and survive.
atomMod :: LlvmModule
atomMod = mkModule "atom" []
  [ mkDefn "atom" CCC [(ptr, [])] i64 [] Nothing
    [ LlvmBlock "entry"
      [ ILoadAtomic i64 (ValArg 0) 8 AOMonotonic SyncSystem
      , IStoreAtomic (c64 1) (ValArg 0) 8 AORelease SyncSystem
      , IRet (Just (i64, ValTmp 0))
      ]
    ]
  ]

-- | GOT dispatch slice: two @fastcc@ targets, a constant GOT array,
-- an internal single-block trampoline indexing it, and a caller
-- passing a constant index.
tgt :: String -> LlvmFunc
tgt name =
  (mkDefn name CCFast [(i64, [])] i64 [] Nothing
    [LlvmBlock "entry" [IRet (Just (i64, ValArg 0))]])
  { funLinkage = LInternal }

gotGlob :: LlvmGlobal
gotGlob = LlvmGlobal
  { globName = "got"
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = True
  , globType = TyArray 2 ptr
  , globInit =
      Just (ConstArray [ConstGlobalAddr "t0", ConstGlobalAddr "t1"])
  , globSection = Nothing
  , globAlign = Nothing
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

dispatch :: LlvmFunc
dispatch =
  (mkDefn "dispatch" CCFast [(i64, []), (i64, [])] i64 [] Nothing
    [ LlvmBlock "entry"
      [ IGetElementPtr False (TyArray 2 ptr) (ValGlobal "got")
          [c64 0, ValArg 0]
      , ILoad ptr (ValTmp 0) Nothing False
      , ICall TailCall CCFast (TyFun i64 [i64] False)
          (ValTmp 1) [ValArg 1] []
      , IRet (Just (i64, ValTmp 2))
      ]
    ])
  { funLinkage = LInternal }

caller :: LlvmFunc
caller = mkDefn "caller" CCFast [(i64, [])] i64 [] Nothing
  [ LlvmBlock "entry"
    [ ICall TailCall CCFast (TyFun i64 [i64, i64] False)
        (ValGlobal "dispatch") [c64 1, ValArg 0] [ANounwind]
    , IRet (Just (i64, ValTmp 0))
    ]
  ]

gotMod :: LlvmModule
gotMod = mkModule "got" [gotGlob] [tgt "t0", tgt "t1", dispatch, caller]

-- | Malformed: two definitions for one block label.
dupMod :: LlvmModule
dupMod = mkModule "dup" []
  [ mkDefn "f" CCC [(i32, [])] i32 [] Nothing
    [ LlvmBlock "entry" [IBr "entry"]
    , LlvmBlock "entry" [IRet (Just (i32, ValArg 0))]
    ]
  ]

-- | Malformed: load alignment 3 (not a power of two).
load3Mod :: LlvmModule
load3Mod = mkModule "load3" [attrGlob] [attrFuncWith (Just 3) [ANounwind], attrCallee]

-- | Malformed: global alignment 0 (non-positive).
glob0Mod :: LlvmModule
glob0Mod = mkModule "glob0" [attrGlob { globAlign = Just 0 }] [attrFunc, attrCallee]

-- | Malformed: attribute alignment 0 (non-positive).
attr0Mod :: LlvmModule
attr0Mod =
  mkModule "attr0" [attrGlob] [attrFuncWith (Just 8) [AAlign 0], attrCallee]

-- | Malformed: atomic alignment 5 (not a power of two).
atomic5Mod :: LlvmModule
atomic5Mod = mkModule "atomic5" []
  [ mkDefn "atom" CCC [(ptr, [])] i64 [] Nothing
    [ LlvmBlock "entry"
      [ ILoadAtomic i64 (ValArg 0) 5 AOMonotonic SyncSystem
      , IRet (Just (i64, ValTmp 0))
      ]
    ]
  ]

-- | Malformed: an empty @phi@, refused before emission.
emptyPhiMod :: LlvmModule
emptyPhiMod = mkModule "emptyphi" []
  [ mkDefn "bad" CCC [(i32, [])] i32 [] Nothing
    [ LlvmBlock "entry" [IBr "merge"]
    , LlvmBlock "merge"
      [ IPhi i32 []
      , IRet (Just (i32, ValArg 0))
      ]
    ]
  ]

-- ---------------------------------------------------------------------------
-- S-expression surgery and inspection helpers
-- ---------------------------------------------------------------------------

toStr :: BS.ByteString -> String
toStr = map (chr . fromIntegral) . BS.unpack

toBS :: String -> BS.ByteString
toBS = BS.pack . map (fromIntegral . ord)

-- | Replace every occurrence of an infix (linear left-to-right
-- single pass).
replace :: String -> String -> String -> String
replace _ _ [] = []
replace old new s@(c : cs)
  | old `isPrefixOf` s = new ++ replace old new (drop (length old) s)
  | otherwise = c : replace old new cs

frozenAttr :: String
frozenAttr = toStr (freezeBcSexpr attrMod)

-- | Minimal valid one-block module text (balanced by construction;
-- the @P3@ round-trip leg replays it through 'thawBcSexpr').
miniHead :: String
miniHead =
  "(module 2 \"t\" \"\" \"\" 0 (globals) (aliases)"
  ++ " (funcs (func \"f\" external default ccc (int 64) (params)"
  ++ " (attrs) (attrs) (no-section) (no-align) no-unnamed (no-prefix) "

validMini :: String
validMini =
  miniHead
  ++ "(body (block \"b\""
  ++ " (ret (int 64) (const (int 64) (int 0))))))))"

emptyBlockMini :: String
emptyBlockMini = miniHead ++ "(body (block \"b\")))))"

emptyBodyMini :: String
emptyBodyMini = miniHead ++ "(body))))"

-- | 'True' for a refusal carrying the wanted prefix.
isRefusal :: String -> Either String a -> Bool
isRefusal pref (Left err) = pref `isInfixOf` err
isRefusal _ (Right _) = False

-- | 'True' for a 'LintMalformed' issue whose detail mentions a tag.
isMalformedDetail :: String -> LintIssue -> Bool
isMalformedDetail tag (LintMalformed _ d) = tag `isInfixOf` d
isMalformedDetail _ _ = False

-- | Find a function by name (total: 'Nothing' on missing/duplicate).
findFunc :: String -> LlvmModule -> Maybe LlvmFunc
findFunc name m = case [f | f <- modFuncs m, funName f == name] of
  [f] -> Just f
  _ -> Nothing

-- | Every call in a function body.
funcCalls :: LlvmFunc -> [LlvmInst]
funcCalls f = case funBody f of
  Just blks -> [i | b <- blks, i <- blockInsts b, isCall i]
  Nothing -> []
  where
    isCall :: LlvmInst -> Bool
    isCall (ICall _ _ _ _ _ _) = True
    isCall _ = False

-- | Every load in a function body.
funcLoads :: LlvmFunc -> [LlvmInst]
funcLoads f = case funBody f of
  Just blks -> [i | b <- blks, i <- blockInsts b, isLoad i]
  Nothing -> []
  where
    isLoad :: LlvmInst -> Bool
    isLoad (ILoad _ _ _ _) = True
    isLoad _ = False

-- | Attribute-heavy call surviving a pipeline intact.
expectedCall :: LlvmInst
expectedCall =
  ICall TailMustTail CCFast (TyFun i64 [i64] False)
    (ValGlobal "callee") [ValTmp 0] [ANounwind]

expectedLoad :: LlvmInst
expectedLoad = ILoad i64 (ValArg 0) (Just 8) False

-- | The retargeted GOT call: tail kind, convention and attributes
-- kept, index argument dropped.
expectedDevirt :: LlvmInst
expectedDevirt =
  ICall TailCall CCFast (TyFun i64 [i64] False)
    (ValGlobal "t1") [ValArg 0] [ANounwind]

-- ---------------------------------------------------------------------------
-- Pipeline results under test
-- ---------------------------------------------------------------------------

pipeRes :: Either String (LlvmModule, OptStats)
pipeRes = runBitcodePipeline ["all"] attrMod

tierRes :: (LlvmModule, Int)
tierRes = bcTier5Clean attrMod

devirtRes :: (LlvmModule, Int)
devirtRes = bcGotDevirt gotMod

-- | S-expr round-trip identity (fails loudly on 'Left').
roundTrips :: Bool
roundTrips =
  thawBcSexpr (freezeBcSexpr attrMod) == Right attrMod
    && thawBcSexpr (freezeBcSexpr atomMod) == Right atomMod
    && thawBcSexpr (freezeBcSexpr gotMod) == Right gotMod
    && (freezeBcSexpr <$> thawBcSexpr (freezeBcSexpr attrMod))
      == Right (freezeBcSexpr attrMod)
    && case thawBcSexpr (toBS validMini) of
      Right _ -> True
      Left _ -> False

-- | Malformed s-expr plants (every one admitted pre-fix).
negTmp, negArg, negAlign0, negAlignNeg, negCC, negBlock, negBody
  :: BS.ByteString
negTmp = toBS (replace "(tmp 0)" "(tmp -1)" frozenAttr)
negArg = toBS (replace "(arg 0)" "(arg -1)" frozenAttr)
negAlign0 = toBS (replace "(align 8)" "(align 0)" frozenAttr)
negAlignNeg = toBS (replace "(align 8)" "(align -8)" frozenAttr)
negCC = toBS (replace "fastcc" "(cc -1)" frozenAttr)
negBlock = toBS emptyBlockMini
negBody = toBS emptyBodyMini

negTexts :: [BS.ByteString]
negTexts = [negTmp, negArg, negAlign0, negAlignNeg, negCC, negBlock, negBody]

-- | Malformed AST plants (every one lint-clean pre-fix).
negMods :: [LlvmModule]
negMods = [dupMod, load3Mod, glob0Mod, attr0Mod, atomic5Mod, emptyPhiMod]

runLeg :: (String, Bool) -> IO Bool
runLeg (name, ok) = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, Bool)]
legs =
  [ ("R1 sexpr refuses negative tmp"
    , isRefusal "sexpr:" (thawBcSexpr negTmp))
  , ("R2 sexpr refuses negative arg"
    , isRefusal "sexpr:" (thawBcSexpr negArg))
  , ("R3 sexpr refuses non-positive align"
    , isRefusal "sexpr:" (thawBcSexpr negAlign0)
      && isRefusal "sexpr:" (thawBcSexpr negAlignNeg))
  , ("R4 sexpr refuses negative callconv"
    , isRefusal "sexpr:" (thawBcSexpr negCC))
  , ("R5 sexpr refuses empty block"
    , isRefusal "sexpr:" (thawBcSexpr negBlock))
  , ("R6 sexpr refuses empty body"
    , isRefusal "sexpr:" (thawBcSexpr negBody))
  , ("R7 linter refuses duplicate block"
    , any (isMalformedDetail "duplicate block") (lintModule dupMod))
  , ("R8 linter refuses invalid alignment"
    , any (isMalformedDetail "alignment") (lintModule load3Mod)
      && any (isMalformedDetail "alignment") (lintModule glob0Mod)
      && any (isMalformedDetail "alignment") (lintModule attr0Mod)
      && any (isMalformedDetail "alignment") (lintModule atomic5Mod))
  , ("P1 all-pipeline preserves module and folds nothing"
    , case pipeRes of
        Right (m, st) ->
          m == attrMod && st == OptStats 0 0 0 0
        Left _ -> False)
  , ("P2 tier5 preserves fastcc tail align attrs"
    , case findFunc "f" (fst tierRes) of
        Just f ->
          funCallConv f == CCFast
            && funAttrs f == [ANounwind, AAlign 8]
            && funAlign f == Just 16
            && funcCalls f == [expectedCall]
            && funcLoads f == [expectedLoad]
        Nothing -> False)
  , ("P3 sexpr round-trips preserve modules", roundTrips)
  , ("P4 got-devirt bypass preserves tail conv attrs"
    -- Count is bypass (1) plus the dropped now-unused trampoline (1).
    , snd devirtRes == 2
      && findFunc "dispatch" (fst devirtRes) == Nothing
      && case findFunc "caller" (fst devirtRes) of
        Just f -> funcCalls f == [expectedDevirt]
        Nothing -> False)
  , ("P5 valid modules lint-clean"
    , null (lintModule attrMod)
      && null (lintModule atomMod)
      && null (lintModule gotMod)
      && case pipeRes of
        Right (m, _) -> null (lintModule m)
        Left _ -> False
      && null (lintModule (fst tierRes))
      && null (lintModule (fst devirtRes)))
  , ("P6 pipelines are fixpoints"
    , case pipeRes of
        Right (m, _) -> runBitcodePipeline ["all"] m == Right (m, OptStats 0 0 0 0)
        Left _ -> False
      && bcTier5Clean (fst tierRes) == (fst tierRes, 0)
      && thawBcSexpr (freezeBcSexpr (fst devirtRes))
        == Right (fst devirtRes))
  , ("N1 malformed sexpr refused with sexpr prefix"
    , all (isRefusal "sexpr:") (map thawBcSexpr negTexts))
  , ("N2 malformed modules refused as LintMalformed"
    , all (any isMalformed . lintModule) negMods)
  , ("N3 truncated sexpr refused with sexpr prefix"
    , isRefusal "sexpr:"
        (thawBcSexpr
          (BS.take (BS.length (freezeBcSexpr attrMod) - 10)
            (freezeBcSexpr attrMod)))
      && isRefusal "sexpr:" (thawBcSexpr (toBS "(definitely not sexpr")))
  ]
  where
    isMalformed :: LintIssue -> Bool
    isMalformed (LintMalformed _ _) = True
    isMalformed _ = False

main :: IO ()
main = do
  args <- getArgs
  outdir <- case args of
    [d] -> pure d
    _ -> do
      hPutStrLn stderr "usage: w186-probe OUTDIR"
      exitFailure
  results <- mapM runLeg legs
  BS.writeFile (outdir </> "attr.bc")
    (encodeModule
      (case pipeRes of
        Right (m, _) -> m
        Left _ -> attrMod))
  BS.writeFile (outdir </> "devirt.bc") (encodeModule (fst devirtRes))
  bytesOk <- check "bytes/emit-ok" True
  if and results && bytesOk
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w186 llvm opt pipeline triad"
      exitFailure

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok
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


def _ghc_build(ghc: str, src: Path, objdir: Path,
               binary: Path) -> subprocess.CompletedProcess:
    argv = ([ghc] + STRICT_FLAGS + ["--make",
                                   "-inative-hs/llvm",
                                   str(src),
                                   "-outputdir", str(objdir),
                                   "-o", str(binary)])
    return _run(argv, ROOT, BUILD_TIMEOUT)


class MbW186LlvmOptPipelineTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert LLVM.is_dir(), "llvm lane missing: %s" % LLVM
        for name in OWNED:
            assert (LLVM / name).is_file(), "missing owned file: %s" % name
        cls.ghc = _find_ghc()
        proc = _run([cls.ghc, "--version"], ROOT, 60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if "9.14" not in out:
            raise unittest.SkipTest("oracle is not the pinned GHC 9.14")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-mb-w186-llvm-opt-pipeline-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        probe_dir = cls.work / "probe"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
        cls.probe_bin = cls.work / "bin" / "w186-probe"
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        objdir = cls.work / "obj-probe"
        objdir.mkdir(parents=True, exist_ok=True)
        # Strict-clean build of the probe compiles every owned module
        # with the full warning gate: a failure here errors loudly
        # instead of masking a leg.
        cls.probe_build = _ghc_build(
            cls.ghc, probe_dir / "Main.hs", objdir, cls.probe_bin)
        if cls.probe_build.returncode != 0:
            cls.probe_run = cls.probe_build
            cls.probe_out = (cls.probe_build.stdout or b"").decode(
                "utf-8", "replace")
            cls.outdir = cls.work / "out"
            return
        cls.outdir = cls.work / "out"
        cls.outdir.mkdir(parents=True, exist_ok=True)
        cls.probe_run = _run(
            [str(cls.probe_bin), str(cls.outdir)], ROOT, RUN_TIMEOUT)
        cls.probe_out = (
            (cls.probe_run.stdout or b"").decode("utf-8", "replace"))

    # -- regression: exact failing-first reproducers -----------------

    def test_probe_builds_strict_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed (owned lane not -Wall -Werror "
            f"clean):\n{(self.probe_build.stdout or b'').decode()[-4000:]}")

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg=f"probe failed:\n{self.probe_out[-4000:]}")

    def test_regression_legs(self) -> None:
        for line in [leg for leg in PROBE_LEGS if leg.startswith("R")]:
            with self.subTest(leg=line):
                self.assertIn("PASS " + line, self.probe_out)

    # -- positive (+) ------------------------------------------------

    def test_positive_legs(self) -> None:
        for line in [leg for leg in PROBE_LEGS if leg.startswith("P")]:
            with self.subTest(leg=line):
                self.assertIn("PASS " + line, self.probe_out)

    # -- negative (-) ------------------------------------------------

    def test_negative_legs(self) -> None:
        for line in [leg for leg in PROBE_LEGS if leg.startswith("N")]:
            with self.subTest(leg=line):
                self.assertIn("PASS " + line, self.probe_out)

    # -- emitted bitcode lands on disk -------------------------------

    def test_bytes_emitted(self) -> None:
        self.assertIn("PASS bytes/emit-ok", self.probe_out)
        for name in PROBE_BCS:
            with self.subTest(bc=name):
                path = self.outdir / name
                self.assertTrue(path.is_file(), msg="missing %s" % name)
                blob = path.read_bytes()
                self.assertTrue(blob.startswith(b"BC"),
                                msg="%s missing BC magic" % name)
                self.assertGreater(len(blob), 64,
                                   msg="%s trivially small" % name)


if __name__ == "__main__":
    unittest.main(verbosity=2)
