# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""P0 mstg-multibackend triad: LLVM opt-verify end-to-end (w259).

Real LLVM IR -> third-party LLVM verifier end-to-end hardening
(INV-QUAL-002): every LLVM module emitted on the Tier-3 lane --
closures, constructors, thunks (real ``MstgToLlvmBitcode`` lowering),
plus the safe-point / tail-call / FFI policy fixtures of w258-17
(hand-built ``LlvmModule`` values through ``MstgToLlvm``) -- parses
and passes ``llvm-as`` + ``opt -passes=verify`` cleanly (exact LLVM
21 tools, via ``LLVM_BIN`` / store / ``PATH`` -- which inside
``nix develop --offline`` is the pinned toolchain; this test never
spawns ``nix`` itself so an active Nix shell never nests).

The execution differential compiles real MSTG programs
(``MstgToLlvmBitcode.lowerDocWith`` -> ``encodeModule`` ->
``llvm-as`` -> ``llc`` -> ``clang`` -> run binary) and compares
stdout byte-for-byte against the pinned native GHC oracle; ill-typed
MSTG refuses fail-closed with a named cause.

Triad layout (INV-QUAL-007), never the canonical kernels
(INV-TEST-004), no gate weakened (INV-TEST-003):

* regression: the w258-17 Tier-3 decision legs re-pinned (unsafe FFI
  stays plain, spilling tails demote, stackmap/statepoint resolve
  refuses, unbalanced unmask flagged); the parent of ``8691b7ce9``
  has no ``MstgToLlvm.hs`` (the policy had no home); the sm2-shaped
  ``badintrin.bc`` is still rejected by ``opt`` 21.1.8 with
  ``variable arguments`` -- the external proof ``resolveRoots`` must
  keep refusing;
* positive (+): all eight fixtures (``tailrec``, ``run``, ``ffi``,
  ``safepoint`` + real-lowered ``arith``/``ctor``/``thunk`` + one
  genuine frontend document) pass ``llvm-bcanalyzer`` and
  ``opt -passes=verify``, survive the ``llvm-dis``/``llvm-as``
  roundtrip with re-verification, lower deterministically
  (byte-identical re-emission), carry their exact pins
  (``musttail``, ``target datalayout``, ``mstg.forceThunk``), and
  the three exec programs print exactly what native GHC prints
  (``42`` / ``20`` / ``42``);
* negative (-): unsupported primop, primop arity, and unknown-callee
  MSTG refuse deterministically with named causes; a truncated
  ``.bc`` is refused by ``opt``; an unknown probe scenario exits 2;
  a bogus tool lookup fails closed (``None``, never a crash).

No ``benchmarks/suite`` source is read, no kernel is hand-emitted,
and no test, oracle, threshold or gate is weakened.
"""

from __future__ import annotations

import glob as _glob
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
OWNED = ["MstgToLlvm.hs"]

BC_MAGIC = b"BC\xc0\xde"
BUILD_TIMEOUT = 1200
RUN_TIMEOUT = 300

DEFAULT_LLVM_BIN = "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin"

# (leg name, must appear as "PASS <name>" in probe stdout)
T3_LEGS = [
    "R1 unsafe ffi stays plain in tail position",
    "R2 spilling tail demotes to plain",
    "R3 stackmap resolve refuses emission",
    "R4 statepoint resolve refuses emission",
    "R5 unbalanced unmask flagged",
    "P1 exact fastcc proto upgrades to musttail",
    "P2 cc mismatch keeps tail hint",
    "P3 proto mismatch keeps tail hint",
    "P4 spill slot selected and encodable",
    "P5 mask region balances",
    "P6 mask steps pin transitions",
    "P7 foreign agreement silent drift refused",
    "P8 async delivery only when unmasked",
    "P9 fixtures lint-clean",
    "P10 fixtures audit-clean",
    "N1 audit flags musttail vararg",
    "N2 audit flags musttail cc mismatch",
    "N3 audit flags musttail ret mismatch",
    "N4 audit flags unsafe ffi musttail",
    "N5 audit flags direct-class foreign call",
]

# Every hand-built Tier-3 fixture verifies cleanly; badintrin is the
# sm2-shaped negative control (rejected by opt, see N-legs).
T3_FIXTURES = ["tailrec", "run", "ffi", "safepoint"]
# Real-lowered MSTG programs (closures, constructors, memoized
# thunks) -- the execution differential set.
EXEC_SCENARIOS = ["arith", "ctor", "thunk"]
# Ill-typed MSTG: exact refusal needles, deterministic.
NEG_SCENARIOS = {
    "bad_primop": "MstgToLlvmBitcode: unsupported primop: noSuchPrimop#",
    "bad_arity": "MstgToLlvmBitcode: *# needs 2 args",
    "bad_ident": "MstgToLlvmBitcode: unknown callee",
}

# Native-oracle stdout per exec scenario (the binaries also exit
# with the printed value via the truncated C-main code).
WANT_STDOUT = {"arith": "42\n", "ctor": "20\n", "thunk": "42\n"}
WANT_EXIT = {"arith": 42, "ctor": 20, "thunk": 42}

ORACLE_SRC = {
    "arith": "module Main where\nmain :: IO ()\nmain = print (6 * 7 :: Int)\n",
    "ctor": ("module Main where\nmain :: IO ()\n"
             "main = print (case True of True -> 20; False -> 22 :: Int)\n"),
    "thunk": ("module Main where\nmain :: IO ()\n"
              "main = print (let x = 6 * 7 :: Int in x)\n"),
}

# Genuine ``.hs -> JSTG`` input: one primop-only function, no class
# machinery (a full ``print`` program needs unsupported ``Num``/``Show``
# dictionary calls and refuses fail-closed at the catch-all, which is
# covered by the negative legs, not here).
REAL_LIB_SRC = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibArith (sixSeven) where
import GHC.Exts
sixSeven :: Int# -> Int#
sixSeven x# = x# *# 7#
"""

# Self-authored probe: Part A re-pins the w258-17 Tier-3 decision
# tables over hand-built modules (never canonical kernels); Part B
# lowers real MSTG documents (closures, constructors, memoized
# thunks) through ``MstgToLlvmBitcode.lowerDocWith``. ``argv`` is
# ``t3 OUTDIR`` (legs + five Tier-3 fixtures), ``SCENARIO OUTDIR``
# (real lowering -> ``main.bc``), or ``lowerfile IN OUTDIR`` (genuine
# frontend document -> ``main.bc``).
PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W259 probe: Tier-3 policy fixtures plus real MSTG lowering.
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (lintModule)
import MstgToLlvm
import Jstg.Ast
import Jstg.Json (parseJson)
import MstgToLlvmBitcode (lowerDocWith, normalizeDocVersion,
  stripDeadMetadataBinds)

import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith, exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

i64, i32 :: LlvmType
i64 = TyInt 64
i32 = TyInt 32

intRep :: AstRep
intRep = AstRep "int"

c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)

c32 :: Integer -> LlvmValue
c32 n = ValConst (ConstInt i32 n)

litInt :: Integer -> AstArg
litInt n = AstLitArg (NumberLiteral "int" (show n))

litExpr :: Integer -> AstExpr
litExpr n = AstLit (NumberLiteral "int" (show n))

localIdent :: Integer -> String -> AstIdent
localIdent ord name =
  AstIdent BindingEntity Nothing Nothing "" name Nothing (Just ord)

topBinder :: String -> String -> AstBinder
topBinder modul name =
  AstBinder (AstIdent BindingEntity (Just "Test") (Just modul) "" name
    Nothing Nothing) [] Nothing

mkFunc :: String -> [(LlvmType, [LlvmAttr])] -> LlvmType -> Maybe [LlvmBlock]
       -> LlvmFunc
mkFunc name params ret body = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = ret
  , funParams = params
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = body
  }

mkFastFunc :: String -> [(LlvmType, [LlvmAttr])] -> LlvmType
           -> Maybe [LlvmBlock] -> LlvmFunc
mkFastFunc name params ret body =
  (mkFunc name params ret body) { funCallConv = CCFast }

mkModule :: String -> [LlvmFunc] -> LlvmModule
mkModule name funcs = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0"
  , modDataLayout = ""
  , modSourceFile = name
  , modGlobals = []
  , modAliases = []
  , modFuncs = funcs
  , modThinLtoSummary = False
  }

unsafePut :: ForeignCall
unsafePut = ForeignCall "hs_ffi_unsafe_put" FfiUnsafe i32 [i32]

safeLen :: ForeignCall
safeLen = ForeignCall "hs_ffi_safe_len" FfiSafe i64 [TyPtr]

registry :: [ForeignCall]
registry = [unsafePut, safeLen]

fastSite :: TailSite
fastSite = TailSite True False CCFast CCFast True False i64

cccSite :: TailSite
cccSite = TailSite True False CCC CCC True False i32

tailrecCall :: LlvmInst
tailrecCall = ICall TailMustTail CCFast (TyFun i64 [i64] False)
  (ValGlobal "loop") [ValArg 0] []

tailrecMod :: LlvmModule
tailrecMod = mkModule "tailrec"
  [ mkFastFunc "loop" [(i64, [])] i64 (Just
    [ LlvmBlock "entry"
      [ tailrecCall
      , IRet (Just (i64, ValTmp 0))
      ]])
  ]

mainCall :: LlvmInst
mainCall = ICall TailMustTail CCC (TyFun i32 [] False)
  (ValGlobal "helper") [] []

runMod :: LlvmModule
runMod = mkModule "run"
  [ mkFunc "helper" [] i32 (Just
    [ LlvmBlock "entry" [IRet (Just (i32, c32 42))] ])
  , mkFunc "main" [] i32 (Just
    [ LlvmBlock "entry"
      [ mainCall
      , IRet (Just (i32, ValTmp 0))
      ]])
  ]

putCall :: LlvmInst
putCall = foreignCall unsafePut [c32 1]

lenCall :: LlvmInst
lenCall = foreignCall safeLen [ValArg 0]

ffiMod :: LlvmModule
ffiMod = mkModule "ffi"
  [ foreignDecl unsafePut
  , foreignDecl safeLen
  , mkFunc "user" [(TyPtr, [])] i64 (Just
    [ LlvmBlock "entry"
      [ putCall
      , lenCall
      , IRet (Just (i64, ValTmp 1))
      ]])
  ]

spCall :: LlvmInst
spCall = ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr] False)
  (ValGlobal "hs_gc_safepoint") [ValArg 0, ValArg 1] []

safepointMod :: LlvmModule
safepointMod = mkModule "safepoint"
  [ mkFastFunc "hs_gc_safepoint" [(TyPtr, []), (TyPtr, [])] TyPtr Nothing
  , mkFastFunc "sp_user" [(TyPtr, []), (TyPtr, [])] TyPtr (Just
    [ LlvmBlock "entry"
      [ spCall
      , IRet (Just (TyPtr, ValTmp 0))
      ]])
  ]

badCall :: LlvmInst
badCall = ICall TailNone CCC (TyFun TyVoid [i64, i32] False)
  (ValGlobal "llvm.experimental.stackmap") [c64 7, c32 0] []

badintrinMod :: LlvmModule
badintrinMod = mkModule "badintrin"
  [ mkFunc "llvm.experimental.stackmap" [(i64, []), (i32, [])] TyVoid Nothing
  , mkFunc "sm_user" [] TyVoid (Just
    [ LlvmBlock "entry"
      [ badCall
      , IRet Nothing
      ]])
  ]

isRefused :: Maybe String -> Bool
isRefused (Just _) = True
isRefused Nothing = False

isLeft' :: Either String RootStrategy -> Bool
isLeft' (Left _) = True
isLeft' (Right _) = False

callMarker :: LlvmInst -> TailKind
callMarker (ICall tk _ _ _ _ _) = tk
callMarker _ = TailNone

runLeg :: (String, Bool) -> IO Bool
runLeg (name, ok) = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, Bool)]
legs =
  [ ("R1 unsafe ffi stays plain in tail position"
    , callMarker (foreignCall unsafePut [c32 1]) == TailNone)
  , ("R2 spilling tail demotes to plain"
    , classifyTail (TailSite True True CCFast CCFast True False i64)
        == TailNone)
  , ("R3 stackmap resolve refuses emission"
    , isLeft' (resolveRoots (RootSite True RootsPrecise True) CcAlloc))
  , ("R4 statepoint resolve refuses emission"
    , isLeft' (resolveRoots (RootSite True RootsPrecise False) CcAlloc))
  , ("R5 unbalanced unmask flagged"
    , isRefused (auditMaskBalance
        ["maskAsyncExceptions#", "unmaskAsyncExceptions#"
        , "unmaskAsyncExceptions#"]))
  , ("P1 exact fastcc proto upgrades to musttail"
    , classifyTail fastSite == TailMustTail)
  , ("P2 cc mismatch keeps tail hint"
    , classifyTail (fastSite { tsCalleeCc = CCC }) == TailCall)
  , ("P3 proto mismatch keeps tail hint"
    , classifyTail (fastSite { tsProtoMatch = False }) == TailCall)
  , ("P4 spill slot selected and encodable"
    , selectRoots (RootSite True RootsConservative False) CcAlloc
        == RootsSpillSlot
      && strategyEncodable RootsSpillSlot
      && resolveRoots (RootSite True RootsConservative False) CcAlloc
        == Right RootsSpillSlot
      && resolveRoots (RootSite False RootsPrecise True) CcAlloc
        == Right RootsNone
      && resolveRoots (RootSite True RootsPrecise True) CcRuntimeTrap
        == Right RootsNone)
  , ("P5 mask region balances"
    , auditMaskBalance ["maskAsyncExceptions#", "yield#"
        , "maskAsyncExceptions#", "unmaskAsyncExceptions#"
        , "unmaskAsyncExceptions#"] == Nothing
      && isRefused (auditMaskBalance ["maskAsyncExceptions#"]))
  , ("P6 mask steps pin transitions"
    , maskStep Unmasked "maskAsyncExceptions#" == Masked
      && maskStep Masked "yield#" == Masked
      && maskStep Masked "unmaskAsyncExceptions#" == Unmasked
      && maskStep Unmasked "yield#" == Unmasked)
  , ("P7 foreign agreement silent drift refused"
    , checkForeignDrift unsafePut unsafePut == Nothing
      && isRefused (checkForeignDrift unsafePut
          (ForeignCall "hs_ffi_unsafe_put" FfiUnsafe i32 [i64]))
      && isRefused (checkForeignDrift unsafePut safeLen))
  , ("P8 async delivery only when unmasked"
    , asyncDeliverable Unmasked CcYield
      && not (asyncDeliverable Masked CcYield)
      && not (asyncDeliverable Unmasked CcDirect)
      && not (asyncDeliverable Unmasked CcRuntimeTrap)
      && not (asyncDeliverable Masked CcForeignUnsafe))
  , ("P9 fixtures lint-clean"
    , null (lintModule tailrecMod)
      && null (lintModule runMod)
      && null (lintModule ffiMod)
      && null (lintModule safepointMod)
      && null (lintModule badintrinMod))
  , ("P10 fixtures audit-clean"
    , auditTier3 fastSite CcDirect registry tailrecCall == Nothing
      && auditTier3 cccSite CcDirect registry mainCall == Nothing
      && auditTier3 (TailSite True False CCC CCC True False i64)
           CcForeignUnsafe registry putCall == Nothing
      && auditTier3 (TailSite True False CCC CCC True False i64)
           CcForeignSafe registry lenCall == Nothing
      && auditTier3 (TailSite True False CCFast CCFast True False TyPtr)
           CcAlloc registry spCall == Nothing
      && auditTier3 (TailSite False False CCC CCC True False TyVoid)
           CcDirect registry badCall == Nothing)
  , ("N1 audit flags musttail vararg"
    , isRefused (auditTier3 fastSite CcDirect registry
        (ICall TailMustTail CCFast (TyFun i64 [i64] True)
          (ValGlobal "loop") [ValArg 0] [])))
  , ("N2 audit flags musttail cc mismatch"
    , isRefused (auditTier3 fastSite CcDirect registry
        (ICall TailMustTail CCC (TyFun i64 [i64] False)
          (ValGlobal "loop") [ValArg 0] [])))
  , ("N3 audit flags musttail ret mismatch"
    , isRefused (auditTier3 fastSite CcDirect registry
        (ICall TailMustTail CCFast (TyFun i32 [i64] False)
          (ValGlobal "loop") [ValArg 0] [])))
  , ("N4 audit flags unsafe ffi musttail"
    , isRefused (auditTier3 cccSite CcForeignUnsafe registry
        (ICall TailMustTail CCC (TyFun i32 [i32] False)
          (ValGlobal "hs_ffi_unsafe_put") [c32 1] [])))
  , ("N5 audit flags direct-class foreign call"
    , isRefused (auditTier3
        (TailSite True False CCC CCC True False i64)
        CcDirect registry putCall))
  ]

-- -- Part B: real MSTG documents (closures, constructors, thunks). --

mkDoc :: String -> [AstBind] -> AstDoc
mkDoc modul binds = AstDoc
  { astVersion = "2.2-draft"
  , astUnit = "Test"
  , astModule = modul
  , astHeader = []
  , astItems = [AstBindGroup False [bind] | bind <- binds]
  , astConstructors = []
  , astTycons = []
  , astExternals = []
  }

mkMainDoc :: [AstRep] -> AstExpr -> AstDoc
mkMainDoc reps body = mkDoc "Main"
  [ AstBind (topBinder "Main" "main")
    (AstClosure "static" "" []
      [AstBinder (localIdent 50 "s") [] Nothing]
      body (Just reps) Nothing)
  ]

conI :: String -> String -> AstIdent
conI m n = AstIdent ConstructorEntity (Just "ghc-internal")
  (Just m) "d" n Nothing Nothing

tyBool :: AstIdent
tyBool = AstIdent TyconEntity (Just "ghc-internal")
  (Just "GHC.Internal.Types") "t" "Bool" Nothing Nothing

-- case True of { True -> 20; False -> 22 }  =>  20.
ctorBody :: AstExpr
ctorBody = AstCase (AstCon (conI "GHC.Internal.Types" "True") [] [])
  (AstBinder (localIdent 60 "d") [] Nothing)
  (AlgAlt tyBool)
  [ AstAlt (DataAlt (conI "GHC.Internal.Types" "True")) [] (litExpr 20)
  , AstAlt (DataAlt (conI "GHC.Internal.Types" "False")) [] (litExpr 22)
  ]

thunkIdent :: AstIdent
thunkIdent = AstIdent BindingEntity (Just "Test") (Just "Main") "" "thunkN"
  Nothing Nothing

-- Top-level nullary closure forced by a PrimAlt case: the memoized
-- thunk path (``mstg.forceThunk`` + indirection update) => 42.
thunkDoc :: AstDoc
thunkDoc = mkDoc "Main"
  [ AstBind (topBinder "Main" "thunkN")
    (AstClosure "static" "" [] []
      (AstOp (PrimOp "*#") [litInt 6, litInt 7] [intRep] Nothing)
      (Just [intRep]) Nothing)
  , AstBind (topBinder "Main" "main")
    (AstClosure "static" "" []
      [AstBinder (localIdent 50 "s") [] Nothing]
      (AstCase (AstApp thunkIdent [])
        (AstBinder (localIdent 61 "v") [intRep] Nothing)
        (PrimAlt intRep)
        [AstAlt DefaultAlt [] (AstApp (localIdent 61 "v") [])])
      (Just [intRep]) Nothing)
  ]

badPrimop, badArity, badIdent :: AstExpr
badPrimop = AstOp (PrimOp "noSuchPrimop#") [litInt 1] [intRep] Nothing
badArity = AstOp (PrimOp "*#") [litInt 1] [intRep] Nothing
badIdent = AstApp (localIdent 999 "missingThing") [litInt 1]

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc "arith" = Just (mkMainDoc [intRep]
  (AstOp (PrimOp "*#") [litInt 6, litInt 7] [intRep] Nothing))
scenarioDoc "ctor" = Just (mkMainDoc [intRep] ctorBody)
scenarioDoc "thunk" = Just thunkDoc
scenarioDoc "bad_primop" = Just (mkMainDoc [intRep] badPrimop)
scenarioDoc "bad_arity" = Just (mkMainDoc [intRep] badArity)
scenarioDoc "bad_ident" = Just (mkMainDoc [intRep] badIdent)
scenarioDoc _ = Nothing

lowerAndWrite :: AstDoc -> FilePath -> IO ()
lowerAndWrite doc out = case lowerDocWith Nothing doc of
  Left err -> do
    hPutStrLn stderr ("LOWER-LEFT: " ++ err)
    exitWith (ExitFailure 1)
  Right modul -> do
    putStrLn "LOWER-RIGHT"
    putStrLn ("funcs: " ++ show [funName f | f <- modFuncs modul])
    BS.writeFile (out </> "main.bc") (encodeModule modul)
    putStrLn "BC-WROTE"

emitT3 :: FilePath -> IO ()
emitT3 outdir = do
  results <- mapM runLeg legs
  BS.writeFile (outdir </> "tailrec.bc") (encodeModule tailrecMod)
  BS.writeFile (outdir </> "run.bc") (encodeModule runMod)
  BS.writeFile (outdir </> "ffi.bc") (encodeModule ffiMod)
  BS.writeFile (outdir </> "safepoint.bc") (encodeModule safepointMod)
  BS.writeFile (outdir </> "badintrin.bc") (encodeModule badintrinMod)
  if and results then exitSuccess else exitFailure

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["t3", out] -> emitT3 out
    ["lowerfile", inp, out] -> do
      txt <- readFile inp
      case parseJson txt of
        Left e -> do
          hPutStrLn stderr ("JSON-LEFT: " ++ e)
          exitWith (ExitFailure 2)
        Right v -> case normalizeDocVersion v of
          Left e -> do
            hPutStrLn stderr ("VERSION-LEFT: " ++ e)
            exitWith (ExitFailure 2)
          Right nv -> case readAstDoc nv of
            Left e -> do
              hPutStrLn stderr ("AST-LEFT: " ++ e)
              exitWith (ExitFailure 2)
            Right doc -> case stripDeadMetadataBinds [doc] of
              [doc'] -> lowerAndWrite doc' out
              _ -> do
                hPutStrLn stderr "STRIP-LEFT: metadata strip changed count"
                exitWith (ExitFailure 2)
    [want, out] -> case scenarioDoc want of
      Nothing -> do
        hPutStrLn stderr ("unknown scenario: " ++ want)
        exitWith (ExitFailure 2)
      Just doc -> lowerAndWrite doc out
    _ -> do
      hPutStrLn stderr "usage: probe t3 OUTDIR | probe SCENARIO OUTDIR"
      hPutStrLn stderr "       | probe lowerfile IN OUTDIR"
      exitWith (ExitFailure 2)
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


def _llvm_search_dirs() -> list[Path]:
    dirs: list[Path] = []
    env = os.environ.get("LLVM_BIN")
    if env and Path(env).is_dir():
        dirs.append(Path(env))
    dirs.extend(
        Path(p) for p in sorted(_glob.glob("/nix/store/*-llvm-21.1.8/bin")))
    if Path(DEFAULT_LLVM_BIN).is_dir():
        dirs.append(Path(DEFAULT_LLVM_BIN))
    return dirs


def llvm_tool(name: str, path_override: str | None = None) -> str | None:
    """Fail-closed tool lookup: explicit store dirs, then PATH, else None.

    Never invokes ``nix``: when this test runs inside
    ``nix develop --offline`` the pinned tools are already on PATH and
    ``shutil.which`` finds them; otherwise the ``LLVM_BIN`` / store
    fallbacks apply. ``path_override`` is honored for the fail-closed
    unit leg (a bogus dir yields ``None`` without touching PATH).
    """
    if path_override is not None:
        found = shutil.which(name, path=path_override)
        return found
    for bindir in _llvm_search_dirs():
        cand = bindir / name
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which(name)


def _tool_or_skip(test: unittest.TestCase, name: str) -> str:
    found = llvm_tool(name)
    if found is None:
        test.skipTest("no %s oracle tool available" % name)
    assert found is not None
    return found


def _run(argv: list[str], cwd: Path, timeout_s: int) -> subprocess.CompletedProcess:
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT, timeout=timeout_s,
                              cwd=str(cwd))
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])) from exc


def _frontend_bin() -> str | None:
    env = os.environ.get("GHC_JVM_FRONTEND")
    if env and Path(env).is_file():
        return env
    for cand in sorted(_glob.glob(
            "/nix/store/*-ghc-jvm-frontend-0.1/bin/ghc-jvm-frontend")):
        if os.access(cand, os.X_OK):
            return cand
    return shutil.which("ghc-jvm-frontend")


_PROBE_BIN: str | None = None
_PROBE_WORK: str | None = None


def ensure_probe(test: unittest.TestCase) -> tuple[str, str]:
    """Build the self-authored probe once (``-Wall -Werror`` is a gate)."""
    global _PROBE_BIN, _PROBE_WORK
    if _PROBE_BIN is not None:
        return _PROBE_BIN, _PROBE_WORK  # type: ignore[return-value]
    ghc = _find_ghc()
    proc = _run([ghc, "--version"], ROOT, 60)
    if "9.14" not in (proc.stdout or b"").decode("utf-8", "replace"):
        raise unittest.SkipTest("oracle is not the pinned GHC 9.14")
    test.assertTrue(LLVM.is_dir(), "llvm lane missing: %s" % LLVM)
    for name in OWNED:
        test.assertTrue((LLVM / name).is_file(), "missing lane file: %s" % name)
    work = tempfile.mkdtemp(prefix="test-mb-w259-llvm-e2e-")
    (Path(work) / "W259Probe.hs").write_text(PROBE_SRC, encoding="utf-8")
    objdir = Path(work) / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary = Path(work) / "w259-probe"
    proc = _run([ghc, "-Wall", "-Werror", "-O1",
                 "-inative-hs/llvm", "-inative-hs/jstg",
                 "--make", str(Path(work) / "W259Probe.hs"),
                 "-outputdir", str(objdir), "-o", str(binary)],
                ROOT, BUILD_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "probe must be -Wall -Werror clean:\n%s"
        % (proc.stdout or b"").decode("utf-8", "replace")[-4000:])
    _PROBE_BIN, _PROBE_WORK = str(binary), work
    return str(binary), work


def run_probe(test: unittest.TestCase, *args: str) -> tuple[subprocess.CompletedProcess, Path]:
    binary, work = ensure_probe(test)
    del test
    out = Path(work) / ("out-%s" % "-".join(args).replace("/", "_"))
    out.mkdir(parents=True, exist_ok=True)
    proc = _run([binary, *args, str(out)], ROOT, RUN_TIMEOUT)
    return proc, out


def run_native_oracle(test: unittest.TestCase, scenario: str,
                      work: Path) -> str:
    """Compile the scenario oracle with pinned GHC; return its stdout."""
    ghc = _find_ghc()
    src = work / ("Oracle_%s.hs" % scenario)
    src.write_text(ORACLE_SRC[scenario], encoding="utf-8")
    objdir = work / ("oracle_%s_obj" % scenario)
    objdir.mkdir(parents=True, exist_ok=True)
    binary = work / ("oracle_%s" % scenario)
    proc = _run([ghc, "-O2", "--make", str(src),
                 "-outputdir", str(objdir), "-o", str(binary)],
                ROOT, BUILD_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "native oracle must build:\n%s"
        % (proc.stdout or b"").decode("utf-8", "replace")[-2000:])
    proc = _run([str(binary)], ROOT, RUN_TIMEOUT)
    test.assertEqual(proc.returncode, 0,
                     "native oracle must exit 0 for %s" % scenario)
    return (proc.stdout or b"").decode("utf-8", "replace")


def link_and_run_stdout(test: unittest.TestCase, bc: Path, work: Path,
                        tag: str) -> tuple[str, int]:
    """``llc`` + ``clang`` link the bitcode, run it, return (stdout, exit)."""
    llc = _tool_or_skip(test, "llc")
    clang = shutil.which("clang")
    if clang is None:
        test.skipTest("no clang on PATH for the link leg")
    assert clang is not None
    obj = work / ("%s.o" % tag)
    exe = work / ("%s.exe" % tag)
    proc = _run([llc, "-filetype=obj", str(bc), "-o", str(obj)],
                ROOT, RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "llc refused %s:\n%s" % (tag, (proc.stdout or b"").decode(
            "utf-8", "replace")[-2000:]))
    proc = _run([clang, str(obj), "-o", str(exe)], ROOT, RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "clang link failed for %s:\n%s" % (tag, (proc.stdout or b"").decode(
            "utf-8", "replace")[-2000:]))
    proc = _run([str(exe)], ROOT, RUN_TIMEOUT)
    return (proc.stdout or b"").decode("utf-8", "replace"), proc.returncode


def disassemble(test: unittest.TestCase, bc: Path) -> str:
    dis = _tool_or_skip(test, "llvm-dis")
    proc = _run([dis, str(bc), "-o", "-"], ROOT, RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "llvm-dis refused %s:\n%s" % (bc.name, (proc.stdout or b"").decode(
            "utf-8", "replace")[-2000:]))
    return (proc.stdout or b"").decode("utf-8", "replace")


def verify_module(test: unittest.TestCase, bc: Path, tag: str) -> None:
    """Third-party verifier gate: bcanalyzer + ``opt -passes=verify``."""
    bcanalyzer = _tool_or_skip(test, "llvm-bcanalyzer")
    opt = _tool_or_skip(test, "opt")
    data = bc.read_bytes()
    test.assertTrue(data.startswith(BC_MAGIC),
                    "%s lacks the LLVM bitcode signature" % tag)
    test.assertGreater(len(data), 32, "%s is suspiciously small" % tag)
    proc = _run([bcanalyzer, str(bc)], ROOT, RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "bcanalyzer refused %s:\n%s" % (tag, (proc.stdout or b"").decode(
            "utf-8", "replace")[-2000:]))
    proc = _run([opt, "-passes=verify", "-o", os.devnull, str(bc)],
                ROOT, RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "opt verify refused %s:\n%s" % (tag, (proc.stdout or b"").decode(
            "utf-8", "replace")[-2000:]))


def as_roundtrip(test: unittest.TestCase, bc: Path, work: Path,
                 tag: str) -> Path:
    """``llvm-dis`` -> ``llvm-as`` reassembly, re-verified. Returns re.bc."""
    llvmas = _tool_or_skip(test, "llvm-as")
    opt = _tool_or_skip(test, "opt")
    text = disassemble(test, bc)
    ll = work / ("%s.ll" % tag)
    ll.write_text(text, encoding="utf-8")
    rebc = work / ("%s.re.bc" % tag)
    proc = _run([llvmas, str(ll), "-o", str(rebc)], ROOT, RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "llvm-as rejected %s:\n%s" % (tag, (proc.stdout or b"").decode(
            "utf-8", "replace")[-2000:]))
    test.assertTrue(rebc.is_file(), "llvm-as emitted no output for %s" % tag)
    proc = _run([opt, "-passes=verify", "-o", os.devnull, str(rebc)],
                ROOT, RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "opt verify refused reassembled %s:\n%s"
        % (tag, (proc.stdout or b"").decode("utf-8", "replace")[-2000:]))
    return rebc


def git_available() -> bool:
    return shutil.which("git") is not None


class W259RegressionTest(unittest.TestCase):
    """The exact failing-first reproducers stay fixed (Tier-3 policy)."""

    def test_t3_legs_green(self) -> None:
        proc, _ = run_probe(self, "t3")
        out = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0, "t3 probe failed:\n%s" % out[-4000:])
        for leg in T3_LEGS:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, out)
        self.assertNotIn("FAIL ", out)

    def test_policy_had_no_home_pre_fix(self) -> None:
        if not git_available():
            self.skipTest("git unavailable on this builder")
        proc = _run(["git", "rev-parse", "--is-inside-work-tree"], ROOT, 60)
        if (proc.stdout or b"").decode("utf-8", "replace").strip() != "true":
            self.skipTest("not inside a git work tree")
        proc = _run(["git", "log", "--format=%H", "-S", "classifyTail", "--",
                     "native-hs/llvm/MstgToLlvm.hs"], ROOT, 120)
        self.assertEqual(proc.returncode, 0, "git log -S failed")
        lines = [ln for ln in (proc.stdout or b"").decode(
            "utf-8", "replace").splitlines() if ln.strip()]
        self.assertTrue(lines, "no commit introduces the Tier-3 policy")
        intro = lines[-1].split()[0]
        proc = _run(["git", "show", "--stat", "--format=%s", "-s", intro],
                    ROOT, 60)
        self.assertIn("w258-17", (proc.stdout or b"").decode(
            "utf-8", "replace"))
        proc = _run(["git", "show",
                     "%s^:native-hs/llvm/MstgToLlvm.hs" % intro], ROOT, 60)
        self.assertNotEqual(
            proc.returncode, 0,
            "policy module predates its introducing commit")
        own = Path(__file__).read_text(encoding="utf-8")
        self.assertIn("8691b7ce9", own)

    def test_badintrin_still_rejected_by_opt(self) -> None:
        _, out = run_probe(self, "t3")
        opt = _tool_or_skip(self, "opt")
        bad = out / "badintrin.bc"
        self.assertTrue(bad.is_file())
        proc = _run([opt, "-passes=verify", "-o", os.devnull, str(bad)],
                    ROOT, RUN_TIMEOUT)
        self.assertNotEqual(
            proc.returncode, 0,
            "opt unexpectedly accepted the non-variadic stackmap spell")
        combined = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertIn("variable arguments", combined)


class W259PositiveTest(unittest.TestCase):
    """Every emitted module verifies, roundtrips, and runs differentially."""

    @classmethod
    def setUpClass(cls) -> None:
        proc, out = run_probe(cls, "t3")  # type: ignore[arg-type]
        out_text = (proc.stdout or b"").decode("utf-8", "replace")
        assert proc.returncode == 0, out_text[-2000:]
        cls.t3_dir = out
        cls.exec_bcs: dict[str, Path] = {}
        for scenario in EXEC_SCENARIOS:
            proc, sout = run_probe(cls, scenario)  # type: ignore[arg-type]
            text = (proc.stdout or b"").decode("utf-8", "replace")
            assert proc.returncode == 0, "%s: %s" % (scenario, text[-2000:])
            assert "LOWER-RIGHT" in text and "BC-WROTE" in text, text[-2000:]
            cls.exec_bcs[scenario] = sout / "main.bc"

    def test_owned_module_strict_clean(self) -> None:
        ghc = _find_ghc()
        work = Path(tempfile.mkdtemp(prefix="w259-owned-"))
        self.addCleanup(shutil.rmtree, work, True)
        objdir = work / "obj"
        objdir.mkdir(parents=True, exist_ok=True)
        for name in OWNED:
            proc = _run([ghc, "-Wall", "-Werror", "-O1",
                         "-inative-hs/llvm", "--make",
                         "native-hs/llvm/" + name,
                         "-outputdir", str(objdir)], ROOT, BUILD_TIMEOUT)
            self.assertEqual(
                proc.returncode, 0,
                "%s is not strict-clean:\n%s" % (
                    name, (proc.stdout or b"").decode("utf-8",
                                                      "replace")[-4000:]))

    def test_all_fixtures_verify(self) -> None:
        bcs = ([(name, self.t3_dir / (name + ".bc")) for name in T3_FIXTURES]
               + [(name, self.exec_bcs[name]) for name in EXEC_SCENARIOS])
        for name, bc in bcs:
            with self.subTest(bc=name):
                self.assertTrue(bc.is_file(), "probe did not emit %s" % name)
                verify_module(self, bc, name)

    def test_all_fixtures_survive_llvm_as_roundtrip(self) -> None:
        work = Path(tempfile.mkdtemp(prefix="w259-roundtrip-"))
        self.addCleanup(shutil.rmtree, work, True)
        bcs = ([(name, self.t3_dir / (name + ".bc")) for name in T3_FIXTURES]
               + [(name, self.exec_bcs[name]) for name in EXEC_SCENARIOS])
        for name, bc in bcs:
            with self.subTest(bc=name):
                rebc = as_roundtrip(self, bc, work, name)
                self.assertTrue(rebc.stat().st_size > 32)

    def test_disassembly_carries_exact_pins(self) -> None:
        tailrec = disassemble(self, self.t3_dir / "tailrec.bc")
        self.assertIn("musttail call fastcc i64 @loop", tailrec)
        run = disassemble(self, self.t3_dir / "run.bc")
        self.assertIn("musttail call i32 @helper", run)
        ffi = disassemble(self, self.t3_dir / "ffi.bc")
        self.assertIn("declare i32 @hs_ffi_unsafe_put(i32)", ffi)
        self.assertIn("declare i64 @hs_ffi_safe_len(ptr)", ffi)
        safepoint = disassemble(self, self.t3_dir / "safepoint.bc")
        self.assertIn("declare fastcc ptr @hs_gc_safepoint(ptr, ptr)",
                      safepoint)
        real = disassemble(self, self.exec_bcs["arith"])
        self.assertIn("target datalayout", real)
        self.assertIn("target triple", real)
        thunk = disassemble(self, self.exec_bcs["thunk"])
        self.assertIn("@mstg.forceThunk", thunk)
        ctor = disassemble(self, self.exec_bcs["ctor"])
        self.assertIn("switch i64", ctor)

    def test_emission_deterministic(self) -> None:
        _, out2 = run_probe(self, "t3")
        for name in T3_FIXTURES + ["badintrin"]:
            with self.subTest(bc=name):
                first = (self.t3_dir / (name + ".bc")).read_bytes()
                second = (out2 / (name + ".bc")).read_bytes()
                self.assertEqual(first, second,
                                 "%s emission not deterministic" % name)
        for scenario in EXEC_SCENARIOS:
            with self.subTest(bc=scenario):
                _, sout2 = run_probe(self, scenario)
                self.assertEqual(
                    self.exec_bcs[scenario].read_bytes(),
                    (sout2 / "main.bc").read_bytes(),
                    "%s emission not deterministic" % scenario)

    def test_exec_stdout_matches_native(self) -> None:
        if sys.platform != "darwin":
            self.skipTest("exec legs need the arm64-apple-macosx host")
        import platform as _plat
        if _plat.machine() not in ("arm64", "aarch64"):
            self.skipTest("exec legs need the arm64 host triple")
        work = Path(tempfile.mkdtemp(prefix="w259-exec-"))
        self.addCleanup(shutil.rmtree, work, True)
        for scenario in EXEC_SCENARIOS:
            with self.subTest(scenario=scenario):
                stdout, exitcode = link_and_run_stdout(
                    self, self.exec_bcs[scenario], work, scenario)
                oracle = run_native_oracle(self, scenario, work)
                self.assertEqual(stdout, WANT_STDOUT[scenario],
                                 "%s stdout %r differs" % (scenario, stdout))
                self.assertEqual(stdout, oracle,
                                 "%s target stdout %r != native %r"
                                 % (scenario, stdout, oracle))
                self.assertEqual(exitcode, WANT_EXIT[scenario])

    def test_genuine_frontend_doc_lowers_and_verifies(self) -> None:
        fe = _frontend_bin()
        if fe is None:
            self.skipTest("ghc-jvm-frontend missing for the genuine leg")
        work = Path(tempfile.mkdtemp(prefix="w259-genuine-"))
        self.addCleanup(shutil.rmtree, work, True)
        srcdir = work / "src"
        srcdir.mkdir()
        (srcdir / "LibArith.hs").write_text(REAL_LIB_SRC, encoding="utf-8")
        jsdir = work / "jstg"
        jsdir.mkdir()
        proc = _run([fe, "--jstg-out", str(jsdir),
                     str(srcdir / "LibArith.hs")], srcdir, BUILD_TIMEOUT)
        combined = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "frontend refused genuine source:\n%s" % combined[-3000:])
        docs = sorted(jsdir.glob("*.jstg.json"))
        self.assertTrue(docs, "frontend emitted no document")
        proc, out = run_probe(self, "lowerfile", str(docs[0]))
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "genuine doc must lower:\n%s" % text[-2000:])
        self.assertIn("LOWER-RIGHT", text)
        bc = out / "main.bc"
        self.assertTrue(bc.is_file())
        verify_module(self, bc, "genuine")
        as_roundtrip(self, bc, work, "genuine")


class W259NegativeTest(unittest.TestCase):
    """Ill-typed MSTG and corrupt inputs fail closed, deterministically."""

    def test_ill_typed_mstg_refuses(self) -> None:
        for scenario, needle in NEG_SCENARIOS.items():
            with self.subTest(scenario=scenario):
                proc, _ = run_probe(self, scenario)
                err = (proc.stdout or b"").decode("utf-8", "replace")
                self.assertEqual(proc.returncode, 1,
                                 "%s must refuse, got rc=%d:\n%s"
                                 % (scenario, proc.returncode, err[-2000:]))
                self.assertIn("LOWER-LEFT", err)
                self.assertIn(needle, err,
                              "%s refusal must name the cause:\n%s"
                              % (scenario, err))
                proc2, _ = run_probe(self, scenario)
                err2 = (proc2.stdout or b"").decode("utf-8", "replace")
                self.assertEqual(proc2.returncode, 1)
                self.assertEqual(err, err2,
                                 "%s refusal not deterministic" % scenario)

    def test_unknown_scenario_refuses(self) -> None:
        proc, _ = run_probe(self, "no_such_scenario_w259")
        self.assertEqual(proc.returncode, 2)
        err = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertIn("unknown scenario", err)

    def test_truncated_bitcode_refused(self) -> None:
        _, out = run_probe(self, "t3")
        opt = _tool_or_skip(self, "opt")
        data = (out / "run.bc").read_bytes()
        trunc = out / "truncated.bc"
        trunc.write_bytes(data[: len(data) // 2])
        proc = _run([opt, "-passes=verify", "-o", os.devnull, str(trunc)],
                    ROOT, RUN_TIMEOUT)
        self.assertNotEqual(proc.returncode, 0,
                            "opt unexpectedly accepted truncated.bc")

    def test_bogus_tool_lookup_fails_closed(self) -> None:
        self.assertIsNone(llvm_tool("opt", "/nonexistent-w259-llvm-dir"))
        self.assertIsNone(
            llvm_tool("definitely-not-a-llvm-tool-w259", "/nonexistent-dir"))


if __name__ == "__main__":
    unittest.main()


