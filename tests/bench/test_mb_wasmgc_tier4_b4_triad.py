#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane mb-wasmgc-tier4-b4 triad (INV-QUAL-007): known-literal folding.

Defect (one constant, one local plus one branch per discarded arm on
real modules): ``MstgToWasmGc`` compiled every primitive case
faithfully even when the scrutinee was a statically known unboxed
literal -- a direct ``MLit`` or a variable bound by an enclosing
single nonrecursive let to an integer literal. The stock lowering
materializes one ``i64.const`` for the scrutinee, one ``local.set``
for the case binder, then one ``if`` per literal arm, so Tier-4 /
NoFib ``.hs`` modules paid the constant, the local, and the whole
dispatch chain for every strictness-renamed constant scrutiny.
``optKnownLit`` (a total MSTG-to-MSTG rewrite hooked into
``compileWith`` between copy propagation and the known-constructor
fold, covered by ``Note [Known-literal folding in WasmGC]``)
replaces the case with the first matching ``MLitAlt`` arm (or the
default when no arm matches), substituting the literal for the case
binder and the default binder. Only integers fold (integer
``NumberLit`` spellings and ``CharLit``); float literals never fold
because IEEE ``f64.eq`` can dispatch a NaN to the default where a
syntactic match would pick the wrong arm. Matching compares
machine-word values, never source spellings. Every mismatch bails
to the input shape and the stock lowering still compiles it, so the
pass only removes constants, locals, and branches, never
capability. Substitution reuses the capture-avoiding
``substKnownCon`` worker, so closure capture lists stay exact and
shadowed binders stay put.

Triad layout (INV-QUAL-007):

* regression: the pre-change tree (parent of the commit that
  introduces ``optKnownLit``, resolved dynamically via
  ``git log --reverse --format=%P -S optKnownLit``; ``HEAD`` while
  uncommitted) has no ``optKnownLit`` marker and no new ``Note``; the
  fixed tree folds the cases. The runtime reproducers are the
  prim-case censuses: pre-fix the direct-hit case compiles to two
  ``if`` chains plus one ``local.set`` (``direct-hit-if=2``,
  ``direct-hit-set=1``) while post-fix only the chosen arm remains
  (``direct-hit-if=0``, ``direct-hit-set=0``); the default,
  let-bound, spelling-mismatched, and default-binder shapes drop
  the same way. Pre-fix censuses follow by code inspection of the
  stock lowering (``cmpPrimCase`` over an unfolded literal
  scrutinee emits one ``local.set`` for the binder plus one ``if``
  per arm), since no literal folding exists pre-fix.
* positive (+): a probe through the REAL pipeline
  (``compileModule`` + ``verifyWasmGcBytes`` + ``layoutClosureModule``
  + ``emitAndVerify``) compiles the direct-hit, direct-default,
  let-bound, spelling-mismatch, default-binder, float-kept, and
  no-default-trap shapes, keeps them deterministic, and pins the
  branch/local census; MSTG-level checks pin the drop/keep boundary
  (foldable shapes lose every ``MPrimAlt`` case while float,
  closure-captured, void, and trap shapes keep theirs, and the
  spelling-mismatch and default-binder folds substitute the exact
  expected literal); both touched-module typechecks are
  ``-Wall -Werror`` clean; the new ``Note`` cross-reference
  resolves; the pass ordering (dead-let, then copy-prop, then
  known-lit, then known-con, preserving the tier-4-b3 chain) is
  pinned in source; and the new code names no benchmark kernel
  (INV-QUAL-006).
* negative (-): recursive, multi-binding, unknown-constructor,
  multi-default, and data-alternative shapes (which the pass must
  leave alone) all fail closed with ``refuse-wasmgc:`` (never a
  crash, never a success).

External validation: the probe's ``dump`` mode writes one ``.wasm``
per compiled shape through the real binary writer; when
``wasm-tools`` or ``wasmtime`` is on ``PATH`` (and GHC is available
to build the probe) every dumped module must validate
(``wasm-tools validate``) and precompile (``wasmtime compile``).

INV-TEST-004: the fixtures are minimal compiler-behavior probes
mirroring ``StgToMstg`` output shapes (a literal scrutinee feeding
a primitive case, a let-bound constant feeding a primitive case),
not benchmark kernels; no benchmark, workload, or library symbol
is matched.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WASMGHC = ROOT / "native-hs" / "wasmgc"
LOWER_SRC = WASMGHC / "MstgToWasmGc.hs"

MARKER = "optKnownLit"
NOTE_TITLE = "Known-literal folding in WasmGC"

PACKAGES = [
    "base", "bytestring", "containers", "directory", "filepath",
    "process", "array", "time",
]

# Benchmark/workload spellings that must never appear in the new
# lowering (INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_NAMES = (
    "fib", "tak", "collatz", "nqueens", "queens", "sieve", "bernoulli",
    "primes", "digits", "integrate", "rbTree", "thunkSieve", "wheeldiff",
)


def _ghc() -> str | None:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    return shutil.which("ghc")


def _sdk_env() -> dict:
    env = dict(os.environ)
    for cand in (
        "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
        "/Applications/Xcode.app/Contents/Developer/Platforms/"
        "MacOSX.platform/Developer/SDKs/MacOSX.sdk",
    ):
        if Path(cand).exists():
            env["LIBRARY_PATH"] = f"{cand}/usr/lib"
            break
    return env


def _pre_change_source(rel: str, marker: str) -> str:
    """Pre-change bytes of a tracked file.

    Resolves the parent of the oldest commit that changed the count
    of MARKER under REL (the fix commit that introduced the marker),
    so the comparison never pins bare ``HEAD`` once committed. Falls
    back to ``HEAD`` while the fix is still uncommitted.
    """
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%P",
         "-S", marker, "--", rel],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    parents = (log.stdout or "").strip().split()
    rev = parents[0] if parents else "HEAD"
    show = subprocess.run(
        ["git", "show", f"{rev}:{rel}"],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    if show.returncode != 0:
        raise unittest.SkipTest(f"cannot materialize {rev}:{rel}")
    return show.stdout


def _typecheck(ghc: str, targets: list[Path], objdir: Path) -> subprocess.CompletedProcess[str]:
    cmd = [ghc, "--make", "-j2", "-fno-code", "-Wall", "-Werror"]
    for pkg in PACKAGES:
        cmd += ["-hide-all-packages", "-package", pkg] \
            if pkg == PACKAGES[0] else ["-package", pkg]
    for inc in (WASMGHC, ROOT / "native-hs" / "mstg",
                ROOT / "native-hs" / "jstg"):
        cmd.append(f"-i{inc}")
    cmd += [str(t) for t in targets] + ["-outputdir", str(objdir)]
    return subprocess.run(
        cmd, capture_output=True, text=True, timeout=280, cwd=str(ROOT),
        env=_sdk_env(),
    )


PROBE = """\
module Main (main) where

import qualified Data.ByteString as B
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

import MstgAst
import MstgToWasmGc (compileModule, optKnownLit)
import WasmGcAst (Instr (..), WasmFunc (..), WasmModule (..))
import WasmGcClosureLayout (emitAndVerify, layoutClosureModule)

liftedR :: MstgRep
liftedR = MstgRep "lifted"

intR :: MstgRep
intR = MstgRep "int"

doubleR :: MstgRep
doubleR = MstgRep "double"

gCon :: String -> MstgIdent
gCon name = MstgIdent (Just "test") (Just "T") "d" name Nothing Nothing

justC :: MstgIdent
justC = gCon "Just"

unknownC :: MstgIdent
unknownC = gCon "Unknown"

mainIdent :: MstgIdent
mainIdent = MstgIdent (Just "test") (Just "T") "v" "main" Nothing Nothing

b :: String -> Integer -> [MstgRep] -> MstgBinder
b name ord reps = MstgBinder (localIdent name ord) reps Nothing

dataCons :: [MstgDataCon]
dataCons =
  [ MstgDataCon justC (MstgIdent (Just "test") (Just "T") "t" "Maybe" Nothing Nothing)
      1 1 (FieldReps [liftedR])
  ]

tyCons :: [MstgTyCon]
tyCons =
  [ MstgTyCon (MstgIdent (Just "test") (Just "T") "t" "Maybe" Nothing Nothing)
      [(gCon "Nothing", 0), (justC, 1)]
  ]

mkModule :: String -> [MstgBinder] -> MstgExpr -> MstgModule
mkModule name params body =
  MstgModule "test" name "wasmgc" "3.0" [] [] dataCons tyCons []
    [MBindGroup False [entry]]
  where
    entry = MstgBind
      (MstgBinder mainIdent [liftedR] (Just False))
      (MClosure "reentrant" "current" [] params body (Just [liftedR]) Nothing)

oneParam :: [MstgBinder]
oneParam = [b "p" 40 [liftedR]]

twoParams :: [MstgBinder]
twoParams = [b "p" 40 [liftedR], b "q" 41 [liftedR]]

pVar :: MstgArg
pVar = MVarArg (localIdent "p" 40)

pExpr :: MstgExpr
pExpr = MVar (localIdent "p" 40)

qExpr :: MstgExpr
qExpr = MVar (localIdent "q" 41)

wildI :: String -> Integer -> MstgBinder
wildI name ord = b name ord [intR]

lit5 :: MstgLit
lit5 = NumberLit "int" "5"

lit6 :: MstgLit
lit6 = NumberLit "int" "6"

lit7 :: MstgLit
lit7 = NumberLit "int" "7"

lit5b :: MstgLit
lit5b = NumberLit "int" "05"

mkPrimAlts :: MstgExpr -> MstgExpr -> [MstgAlt]
mkPrimAlts hit miss =
  [ MstgAlt (MLitAlt lit5) [] hit
  , MstgAlt (MLitAlt lit6) [] miss
  , MstgAlt MDefaultAlt [] miss
  ]

directHitBody :: MstgExpr
directHitBody =
  MCase (MLit lit5) (wildI "wild" 65) (MPrimAlt intR) (mkPrimAlts pExpr qExpr)

directDefaultBody :: MstgExpr
directDefaultBody =
  MCase (MLit lit7) (wildI "wild" 65) (MPrimAlt intR) (mkPrimAlts pExpr qExpr)

letBoundHitBody :: MstgExpr
letBoundHitBody =
  MLet False [MstgBind (b "n" 64 [intR]) (MSingleEntry (MLit lit5))]
    (MCase (MVar (localIdent "n" 64)) (wildI "wild" 65)
      (MPrimAlt intR) (mkPrimAlts pExpr qExpr))

spellingBody :: MstgExpr
spellingBody =
  MCase (MLit lit5) (wildI "wild" 65) (MPrimAlt intR)
    [ MstgAlt (MLitAlt lit5b) [] pExpr
    , MstgAlt MDefaultAlt [] qExpr
    ]

defaultBinderBody :: MstgExpr
defaultBinderBody =
  MCase (MLit lit7) (wildI "wild" 65) (MPrimAlt intR)
    [ MstgAlt (MLitAlt lit5) [] pExpr
    , MstgAlt MDefaultAlt [b "d" 66 [intR]] (MVar (localIdent "d" 66))
    ]

floatKeptBody :: MstgExpr
floatKeptBody =
  MCase (MLit (DoubleBits "4008000000000000")) (b "wild" 67 [doubleR])
    (MPrimAlt doubleR)
    [ MstgAlt (MLitAlt (DoubleBits "4008000000000000")) [] pExpr
    , MstgAlt (MLitAlt (DoubleBits "4010000000000000")) [] qExpr
    , MstgAlt MDefaultAlt [] qExpr
    ]

trapKeptBody :: MstgExpr
trapKeptBody =
  MCase (MLit lit7) (wildI "wild" 65) (MPrimAlt intR)
    [ MstgAlt (MLitAlt lit5) [] pExpr ]

closureBailBody :: MstgExpr
closureBailBody =
  MLet False [MstgBind (b "b" 68 [intR]) (MSingleEntry (MLit lit5))]
    (MLet False [MstgBind (b "k" 69 [liftedR])
      (MClosure "reentrant" "current" []
        [b "q" 42 [liftedR]]
        (MCase (MVar (localIdent "b" 68)) (wildI "wild" 70)
          (MPrimAlt intR)
          [ MstgAlt (MLitAlt lit5) []
              (MLet False [MstgBind (b "j" 71 [liftedR])
                (MClosure "reentrant" "current" [] [b "z" 72 [liftedR]]
                  (MVar (localIdent "wild" 70)) (Just [liftedR]) Nothing)]
                (MVar (localIdent "j" 71)))
          , MstgAlt MDefaultAlt [] pExpr
          ])
        (Just [liftedR]) Nothing)]
      (MVar (localIdent "k" 69)))

voidKeptBody :: MstgExpr
voidKeptBody =
  MLet False
    [MstgBind (MstgBinder (localIdent "v" 80) [] Nothing)
      (MSingleEntry (MLit lit5))]
    (MCase (MVar (localIdent "v" 80)) (wildI "wild" 81)
      (MPrimAlt intR) (mkPrimAlts pExpr pExpr))

entryBodyOf :: MstgModule -> MstgExpr
entryBodyOf m = case mstgItems m of
  [MBindGroup False [MstgBind _ (MClosure _ _ _ _ body _ _)]] -> body
  _ -> error "probe: unexpected top-level shape"

hasPrimCaseExpr :: MstgExpr -> Bool
hasPrimCaseExpr expr = case expr of
  MApp _ _ -> False
  MVar _ -> False
  MLit _ -> False
  MCon _ _ -> False
  MOp _ _ _ _ -> False
  MCase _ _ altType alts ->
    case altType of
      MPrimAlt _ -> True
      _ -> any hasPrimCaseAlt alts
  MLet _ binds body ->
    any (\\(MstgBind _ rhs) -> hasPrimCaseRhs rhs) binds
      || hasPrimCaseExpr body
  MLetNoEscape _ binds body ->
    any (\\(MstgBind _ rhs) -> hasPrimCaseRhs rhs) binds
      || hasPrimCaseExpr body
  MTick _ sub -> hasPrimCaseExpr sub
  MDirectCall _ _ _ -> False
  MPureRecCall _ _ _ _ -> False
  MUnboxedReturn _ _ -> False
  MAllocCon _ _ _ -> False
  MAllocSelector _ _ _ -> False
  MSpeculativeEval _ fast slow ->
    hasPrimCaseExpr fast || hasPrimCaseExpr slow
  MRegionVirtualCon _ _ -> False
  MTmcLoop _ _ body _ _ _ -> hasPrimCaseExpr body
  MManagedSlice _ _ _ -> False
  MSimdCountedLoop _ _ _ body -> hasPrimCaseExpr body
  MMakeHaskellWeak _ _ _ -> False
  MChargeBytes _ sub -> hasPrimCaseExpr sub

hasPrimCaseAlt :: MstgAlt -> Bool
hasPrimCaseAlt (MstgAlt _ _ body) = hasPrimCaseExpr body

hasPrimCaseRhs :: MstgRhs -> Bool
hasPrimCaseRhs rhs = case rhs of
  MClosure _ _ _ _ body _ _ -> hasPrimCaseExpr body
  MThunk sub -> hasPrimCaseExpr sub
  MSingleEntry sub -> hasPrimCaseExpr sub
  MConRhs _ _ _ _ -> False
  MSelector _ _ _ -> False

countInstr :: (Instr -> Bool) -> [Instr] -> Int
countInstr p = sum . map go
  where
    go i = (if p i then 1 else 0) + case i of
      I_Block _ xs -> countInstr p xs
      I_Loop _ xs -> countInstr p xs
      I_If _ xs ys -> countInstr p xs + countInstr p ys
      _ -> 0

isIf :: Instr -> Bool
isIf i = case i of
  I_If _ _ _ -> True
  _ -> False

isSet :: Instr -> Bool
isSet i = case i of
  I_LocalSet _ -> True
  _ -> False

census :: WasmModule -> (Int, Int)
census wmod =
  let codes = concatMap wfBody (wmFuncs wmod)
  in (countInstr isIf codes, countInstr isSet codes)

check :: String -> Bool -> IO ()
check label ok =
  if ok
    then putStrLn (label ++ ": OK")
    else do
      hPutStrLn stderr (label ++ ": FAILED")
      exitFailure

checkLeft :: String -> String -> Either String a -> IO ()
checkLeft label needle result = case result of
  Left err
    | "refuse-wasmgc:" `isInfixOf` err && needle `isInfixOf` err ->
        putStrLn (label ++ ": OK")
    | otherwise -> do
        hPutStrLn stderr (label ++ " WRONG REFUSAL: " ++ err)
        exitFailure
  Right _ -> do
    hPutStrLn stderr (label ++ ": UNEXPECTEDLY ACCEPTED")
    exitFailure

runShape :: String -> [MstgBinder] -> MstgExpr -> Int -> Int -> IO ()
runShape name params body wantIf wantSet = do
  let mod_ = mkModule name params body
  case compileModule wasmGcProfile mod_ mainIdent of
    Left err -> do
      hPutStrLn stderr (name ++ " refused: " ++ err)
      exitFailure
    Right wmod -> do
      check (name ++ "-compiles") True
      case emitAndVerify wmod of
        Left err -> do
          hPutStrLn stderr (name ++ " verify: " ++ err)
          exitFailure
        Right _ -> check (name ++ "-verifies") True
      case compileModule wasmGcProfile mod_ mainIdent of
        Right wmod2 ->
          check (name ++ "-deterministic") (wmod2 == wmod)
        Left err -> do
          hPutStrLn stderr (name ++ " relower: " ++ err)
          exitFailure
      let (nIf, nSet) = census wmod
      check (name ++ "-if=" ++ show nIf) (nIf == wantIf)
      check (name ++ "-set=" ++ show nSet) (nSet == wantSet)
      case layoutClosureModule wasmGcProfile mod_ mainIdent of
        Left err -> do
          hPutStrLn stderr (name ++ " layout: " ++ err)
          exitFailure
        Right _ -> check (name ++ "-layout") True

runMstgDrop :: String -> [MstgBinder] -> MstgExpr -> IO ()
runMstgDrop name params body =
  check (name ++ "-dropped")
    (not (hasPrimCaseExpr (entryBodyOf (optKnownLit (mkModule name params body)))))

runMstgKeep :: String -> [MstgBinder] -> MstgExpr -> IO ()
runMstgKeep name params body =
  check (name ++ "-kept")
    (hasPrimCaseExpr (entryBodyOf (optKnownLit (mkModule name params body))))

runPos :: IO ()
runPos = do
  runShape "direct-hit" twoParams directHitBody 0 0
  runShape "direct-default" twoParams directDefaultBody 0 0
  runShape "let-bound-hit" twoParams letBoundHitBody 0 0
  runShape "spelling" twoParams spellingBody 0 0
  runShape "default-binder" twoParams defaultBinderBody 0 0
  runShape "float-kept" twoParams floatKeptBody 2 1
  runShape "trap-kept" twoParams trapKeptBody 1 1
  runMstgDrop "mstg-direct-hit" twoParams directHitBody
  runMstgDrop "mstg-direct-default" twoParams directDefaultBody
  runMstgDrop "mstg-let-bound" twoParams letBoundHitBody
  runMstgDrop "mstg-spelling" twoParams spellingBody
  runMstgDrop "mstg-default-binder" twoParams defaultBinderBody
  runMstgKeep "mstg-float" twoParams floatKeptBody
  runMstgKeep "mstg-closure" twoParams closureBailBody
  runMstgKeep "mstg-void" oneParam voidKeptBody
  runMstgKeep "mstg-trap" twoParams trapKeptBody
  check "mstg-spelling-picks-first"
    (entryBodyOf (optKnownLit (mkModule "s" twoParams spellingBody))
      == pExpr)
  check "mstg-default-binder-subst"
    (entryBodyOf (optKnownLit (mkModule "d" twoParams defaultBinderBody))
      == MLit lit7)
  putStrLn "POS-OK"

runNeg :: IO ()
runNeg = do
  checkLeft "neg-rec-let" "single-binding"
    (compileModule wasmGcProfile (mkModule "NegRec" twoParams
      (MLet True [MstgBind (b "j" 70 [liftedR])
        (MConRhs "caf" justC [pVar] Nothing)]
        (MVar (localIdent "j" 70)))) mainIdent)
  checkLeft "neg-multi-let" "single-binding"
    (compileModule wasmGcProfile (mkModule "NegMulti" twoParams
      (MLet False
        [ MstgBind (b "j" 71 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)
        , MstgBind (b "k" 72 [liftedR]) (MConRhs "caf" justC [pVar] Nothing)
        ]
        (MVar (localIdent "j" 71)))) mainIdent)
  checkLeft "neg-unknown-live" "unknown constructor"
    (compileModule wasmGcProfile (mkModule "NegUnknown" twoParams
      (MLet False [MstgBind (b "j" 73 [liftedR])
        (MConRhs "caf" unknownC [pVar] Nothing)]
        (MVar (localIdent "j" 73)))) mainIdent)
  checkLeft "neg-multi-default" "literal alternative"
    (compileModule wasmGcProfile (mkModule "NegMultiDef" twoParams
      (MCase (MLit lit5) (wildI "wild" 74) (MPrimAlt intR)
        [ MstgAlt (MLitAlt lit5) [] pExpr
        , MstgAlt MDefaultAlt [] pExpr
        , MstgAlt MDefaultAlt [] qExpr
        ])) mainIdent)
  checkLeft "neg-data-alt-prim" "literal alternative"
    (compileModule wasmGcProfile (mkModule "NegDataPrim" twoParams
      (MCase (MLit lit5) (wildI "wild" 75) (MPrimAlt intR)
        [ MstgAlt (MDataAlt justC) [] pExpr ])) mainIdent)
  putStrLn "NEG-OK"

dumpShapes :: FilePath -> IO ()
dumpShapes dir = mapM_ dumpOne shapes
  where
    shapes =
      [ ("direct-hit", twoParams, directHitBody)
      , ("direct-default", twoParams, directDefaultBody)
      , ("let-bound-hit", twoParams, letBoundHitBody)
      , ("spelling", twoParams, spellingBody)
      , ("default-binder", twoParams, defaultBinderBody)
      , ("float-kept", twoParams, floatKeptBody)
      , ("trap-kept", twoParams, trapKeptBody)
      ]
    dumpOne (name, params, body) =
      case compileModule wasmGcProfile (mkModule name params body) mainIdent of
        Left err -> do
          hPutStrLn stderr (name ++ " refused: " ++ err)
          exitFailure
        Right wmod -> case emitAndVerify wmod of
          Left err -> do
            hPutStrLn stderr (name ++ " verify: " ++ err)
            exitFailure
          Right (bytes, _) -> do
            B.writeFile (dir </> name ++ ".wasm") bytes
            putStrLn (name ++ "-dumped: OK")

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["pos"] -> runPos
    ["neg"] -> runNeg
    ["dump", dir] -> dumpShapes dir
    _ -> do
      hPutStrLn stderr "probe needs one mode argument (pos | neg | dump DIR)"
      exitFailure
"""


def _build_probe(ghc: str, tmpdir: Path) -> Path:
    src = tmpdir / "Tier4B4Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmpdir / "obj"
    objdir.mkdir(exist_ok=True)
    binary = tmpdir / "probe"
    cmd = [ghc, "--make", "-j2", "-O0"]
    for inc in (WASMGHC, ROOT / "native-hs" / "mstg",
                ROOT / "native-hs" / "jstg"):
        cmd.append(f"-i{inc}")
    cmd += [str(src), "-outputdir", str(objdir), "-o", str(binary)]
    build = subprocess.run(
        cmd, capture_output=True, text=True, timeout=280,
        cwd=str(ROOT), env=_sdk_env(),
    )
    if build.returncode != 0:
        raise AssertionError(
            "probe build failed:\n" + build.stdout + build.stderr)
    return binary


def _fix_parent_and_rev() -> tuple[str | None, str]:
    """(parent, rev) of the oldest commit changing the MARKER count.

    Returns (None, "HEAD") while the fix is still uncommitted,
    mirroring _pre_change_source.
    """
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%H %P",
         "-S", MARKER, "--", str(LOWER_SRC.relative_to(ROOT))],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    words = (log.stdout or "").strip().split()
    if len(words) >= 2:
        return words[1], words[0]
    return None, "HEAD"


def _new_code_chunk() -> str:
    """Added lines of the new lowering (fix diff only, never the file).

    Scanning exactly the fix diff's added lines keeps the forbidden-name
    assertion at full strength on precisely the new lowering, committed
    or not.
    """
    parent, rev = _fix_parent_and_rev()
    if parent is None:
        diff = subprocess.run(
            ["git", "diff", "HEAD", "--",
             str(LOWER_SRC.relative_to(ROOT))],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
    else:
        diff = subprocess.run(
            ["git", "diff", parent, rev, "--",
             str(LOWER_SRC.relative_to(ROOT))],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
    added = [
        line[1:] for line in (diff.stdout or "").splitlines()
        if line.startswith("+") and not line.startswith("+++")
    ]
    if not added:
        raise unittest.SkipTest("cannot materialize the new-lowering diff")
    return "\n".join(added)


def _dump_shapes(ghc: str, tmpdir: Path) -> Path:
    binary = _build_probe(ghc, tmpdir)
    outdir = tmpdir / "wasm"
    outdir.mkdir(exist_ok=True)
    run = subprocess.run(
        [str(binary), "dump", str(outdir)], capture_output=True,
        text=True, timeout=120,
    )
    if run.returncode != 0:
        raise AssertionError("probe dump failed:\n" + run.stderr)
    return outdir


class RegressionDefectsTest(unittest.TestCase):
    """Exact reproducers that failed before the fix and pass after."""

    def test_bare_marker_absent_before_fix(self) -> None:
        rel = "native-hs/wasmgc/MstgToWasmGc.hs"
        old = _pre_change_source(rel, MARKER)
        self.assertNotIn(MARKER, old)

    def test_opt_marker_present_after_fix(self) -> None:
        now = LOWER_SRC.read_text(encoding="utf-8")
        self.assertIn(MARKER, now)
        self.assertIn("Note [%s]" % NOTE_TITLE, now)
        # The long-standing fail-closed vocabulary survives: shapes the
        # pass must leave alone still refuse downstream.
        self.assertIn("literal alternative", now)

    def test_probe_pos_passes(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp))
            run = subprocess.run(
                [str(binary), "pos"], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            self.assertIn("POS-OK", run.stdout)


class PositiveBehaviorTest(unittest.TestCase):
    def test_lit_shapes_verify(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp))
            run = subprocess.run(
                [str(binary), "pos"], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            for line in (
                "direct-hit-compiles: OK",
                "direct-hit-verifies: OK",
                "direct-hit-deterministic: OK",
                "direct-hit-if=0: OK",
                "direct-hit-set=0: OK",
                "direct-hit-layout: OK",
                "direct-default-compiles: OK",
                "direct-default-verifies: OK",
                "direct-default-deterministic: OK",
                "direct-default-if=0: OK",
                "direct-default-set=0: OK",
                "direct-default-layout: OK",
                "let-bound-hit-compiles: OK",
                "let-bound-hit-verifies: OK",
                "let-bound-hit-deterministic: OK",
                "let-bound-hit-if=0: OK",
                "let-bound-hit-set=0: OK",
                "let-bound-hit-layout: OK",
                "spelling-compiles: OK",
                "spelling-verifies: OK",
                "spelling-deterministic: OK",
                "spelling-if=0: OK",
                "spelling-set=0: OK",
                "spelling-layout: OK",
                "default-binder-compiles: OK",
                "default-binder-verifies: OK",
                "default-binder-deterministic: OK",
                "default-binder-if=0: OK",
                "default-binder-set=0: OK",
                "default-binder-layout: OK",
                "float-kept-compiles: OK",
                "float-kept-verifies: OK",
                "float-kept-deterministic: OK",
                "float-kept-if=2: OK",
                "float-kept-set=1: OK",
                "float-kept-layout: OK",
                "trap-kept-compiles: OK",
                "trap-kept-verifies: OK",
                "trap-kept-deterministic: OK",
                "trap-kept-if=1: OK",
                "trap-kept-set=1: OK",
                "trap-kept-layout: OK",
                "mstg-direct-hit-dropped: OK",
                "mstg-direct-default-dropped: OK",
                "mstg-let-bound-dropped: OK",
                "mstg-spelling-dropped: OK",
                "mstg-default-binder-dropped: OK",
                "mstg-float-kept: OK",
                "mstg-closure-kept: OK",
                "mstg-void-kept: OK",
                "mstg-trap-kept: OK",
                "mstg-spelling-picks-first: OK",
                "mstg-default-binder-subst: OK",
                "POS-OK",
            ):
                self.assertIn(line, run.stdout)

    def test_touched_modules_wall_werror_clean(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            objdir = tmpdir / "obj"
            objdir.mkdir()
            proc = _typecheck(ghc, [LOWER_SRC], objdir)
            self.assertEqual(
                proc.returncode, 0,
                "touched modules not -Wall -Werror clean:\n"
                + proc.stdout + proc.stderr,
            )

    def test_note_cross_reference_resolves(self) -> None:
        lower = LOWER_SRC.read_text(encoding="utf-8")
        defs = re.findall(r"-- Note \[([^\]\n]+)\]", lower)
        self.assertEqual(
            defs.count(NOTE_TITLE), 1,
            msg="Note [%s] must be defined exactly once" % NOTE_TITLE)
        self.assertGreater(
            len(re.findall(
                r"See Note \[%s\]" % re.escape(NOTE_TITLE), lower)),
            0,
            msg="%s must reference the new Note" % LOWER_SRC.name)

    def test_litfold_runs_between_copyprop_and_knowncon(self) -> None:
        lower = LOWER_SRC.read_text(encoding="utf-8")
        self.assertIn(
            "optKnownCon (optKnownLit (optCopyProp (optDeadLet (normalizeModuleForWasmGc mod_))))",
            lower,
            msg="known-literal folding must run after copy propagation "
                "and before constructor folding so exposed literals "
                "fold and folded sites keep their existing censuses")

    def test_no_benchmark_special_casing(self) -> None:
        chunk = _new_code_chunk()
        for name in FORBIDDEN_NAMES:
            self.assertIsNone(
                re.search(r"(?<![\w$-])" + re.escape(name)
                          + r"(?![\w$-])", chunk),
                msg="new lowering mentions benchmark %r" % name)


class NegativeRefusalTest(unittest.TestCase):
    def test_malformed_shapes_fail_closed(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp))
            run = subprocess.run(
                [str(binary), "neg"], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            for line in (
                "neg-rec-let: OK",
                "neg-multi-let: OK",
                "neg-unknown-live: OK",
                "neg-multi-default: OK",
                "neg-data-alt-prim: OK",
                "NEG-OK",
            ):
                self.assertIn(line, run.stdout)


class ExternalValidatorTest(unittest.TestCase):
    """Real wasm-tools / wasmtime validation of dumped modules."""

    def test_dumped_modules_validate_externally(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        wasm_tools = shutil.which("wasm-tools")
        wasmtime = shutil.which("wasmtime")
        if wasm_tools is None and wasmtime is None:
            raise unittest.SkipTest("neither wasm-tools nor wasmtime on PATH")
        with tempfile.TemporaryDirectory() as tmp:
            outdir = _dump_shapes(ghc, Path(tmp))
            dumped = sorted(outdir.glob("*.wasm"))
            self.assertEqual(
                len(dumped), 7,
                msg="probe must dump one .wasm per compiled shape")
            for mod in dumped:
                if wasm_tools is not None:
                    proc = subprocess.run(
                        [wasm_tools, "validate", str(mod)],
                        capture_output=True, text=True, timeout=120,
                    )
                    self.assertEqual(
                        proc.returncode, 0,
                        msg="wasm-tools validate failed for %s:\n%s%s"
                        % (mod.name, proc.stdout, proc.stderr))
                if wasmtime is not None:
                    cwasm = mod.with_suffix(".cwasm")
                    proc = subprocess.run(
                        [wasmtime, "compile", str(mod),
                         "-o", str(cwasm)],
                        capture_output=True, text=True, timeout=180,
                    )
                    self.assertEqual(
                        proc.returncode, 0,
                        msg="wasmtime compile failed for %s:\n%s%s"
                        % (mod.name, proc.stdout, proc.stderr))


if __name__ == "__main__":
    unittest.main()

